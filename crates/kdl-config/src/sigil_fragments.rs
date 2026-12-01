use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

use kdl::{KdlDocument, KdlEntry, KdlNode, KdlValue};

use crate::error::{KdlConfigError, suggest_similar};
use crate::fragments::{FragmentExpansion, LocationProvider};
use crate::node_ext::{KdlNodeExt, remove_attr_entries, update_entry_value};
use crate::types::Modifier;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct FragmentKey {
    target: String,
    name: String,
}

impl FragmentKey {
    fn new(target: impl Into<String>, name: impl Into<String>) -> Self {
        Self {
            target: target.into(),
            name: name.into(),
        }
    }

    fn label(&self) -> String {
        format!("{}::{}", self.target, self.name)
    }
}

#[derive(Debug, Clone)]
struct SigilFragmentDef {
    key: FragmentKey,
    entries: Vec<KdlEntry>,
    children: Vec<KdlNode>,
    source: Option<PathBuf>,
    location: Option<crate::NodeLocation>,
    origins: HashMap<usize, crate::NodeLocation>,
    local: bool,
}

#[derive(Debug, Clone, Default)]
struct SigilRegistry {
    definitions: HashMap<FragmentKey, SigilFragmentDef>,
}

#[derive(Debug, Clone)]
pub(crate) struct SigilSnapshot {
    registry: SigilRegistry,
}

#[derive(Debug, Clone)]
struct ResolvedFragment {
    entries: Vec<KdlEntry>,
    children: Vec<KdlNode>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum EntryOrigin {
    Fragment,
    Local,
}

pub(crate) fn is_sigil_definition(node: &KdlNode) -> bool {
    unquoted_node_name(node).is_some_and(|name| name.starts_with('&'))
}

pub(crate) fn is_import_node(node: &KdlNode) -> bool {
    unquoted_node_name(node) == Some("@import")
}

pub(crate) fn expand_sigil_fragments(
    doc: &mut KdlDocument,
    location: Option<&dyn LocationProvider>,
    origin: Option<&Path>,
) -> Result<FragmentExpansion, KdlConfigError> {
    let (expansion, _) = expand_sigil_fragments_with_snapshot(doc, location, origin)?;
    Ok(expansion)
}

pub(crate) fn expand_sigil_fragments_with_snapshot(
    doc: &mut KdlDocument,
    location: Option<&dyn LocationProvider>,
    origin: Option<&Path>,
) -> Result<(FragmentExpansion, SigilSnapshot), KdlConfigError> {
    let mut registry = SigilRegistry::default();
    let mut loaded = HashSet::new();
    let mut stack = origin
        .filter(|path| !path.is_dir())
        .and_then(|path| path.canonicalize().ok())
        .into_iter()
        .collect();
    let had_imports = doc.nodes().iter().any(is_import_node);
    collect_imports(doc, origin, &mut registry, &mut loaded, &mut stack)?;

    let mut had_fragments = had_imports;
    collect_local_definitions(doc, &mut registry, location, origin, &mut had_fragments)?;

    let mut expansion = FragmentExpansion {
        had_fragments,
        had_uses: false,
    };
    let mut fragment_stack = Vec::new();
    for node in doc.nodes_mut() {
        expand_node(
            node,
            &registry,
            location,
            &mut expansion,
            &mut fragment_stack,
        )?;
    }

    Ok((expansion, SigilSnapshot { registry }))
}

fn collect_imports(
    doc: &mut KdlDocument,
    origin: Option<&Path>,
    registry: &mut SigilRegistry,
    loaded: &mut HashSet<PathBuf>,
    stack: &mut Vec<PathBuf>,
) -> Result<(), KdlConfigError> {
    let imports = take_imports(doc)?;
    if imports.is_empty() {
        return Ok(());
    }
    let origin = origin.ok_or_else(import_needs_source_error)?;
    for import in imports {
        let resolved = resolve_import(origin, &import)?;
        load_sigil_library(&resolved, registry, loaded, stack)?;
    }
    Ok(())
}

fn load_sigil_library(
    path: &Path,
    registry: &mut SigilRegistry,
    loaded: &mut HashSet<PathBuf>,
    stack: &mut Vec<PathBuf>,
) -> Result<(), KdlConfigError> {
    if let Some(pos) = stack.iter().position(|candidate| candidate == path) {
        let mut chain: Vec<String> = stack[pos..]
            .iter()
            .map(|item| item.display().to_string())
            .collect();
        chain.push(path.display().to_string());
        return Err(fragment_error(format!(
            "fragment import cycle detected: {}",
            chain.join(" -> ")
        )));
    }
    if loaded.contains(path) {
        return Ok(());
    }

    let contents = std::fs::read_to_string(path).map_err(|err| {
        fragment_error(format!(
            "failed to read fragment import {}: {err}",
            path.display()
        ))
    })?;
    let mut doc = crate::parse_kdl_document(&contents, "KDL fragment library").map_err(|err| {
        let mut error = err.with_source_path(path);
        error.struct_name = format!("fragment library {}", path.display());
        error
    })?;

    for node in doc.nodes() {
        if !is_import_node(node) && !is_sigil_definition(node) {
            return Err(fragment_error(format!(
                "fragment library {} may contain only top-level @import directives and &name declarations; found {:?}",
                path.display(),
                node.name().value()
            )));
        }
    }

    stack.push(path.to_path_buf());
    collect_imports(&mut doc, Some(path), registry, loaded, stack)?;
    let source = crate::Source::with_path(contents, path);
    let mut had_fragments = false;
    collect_definitions(
        &mut doc,
        registry,
        Some(&source),
        Some(path),
        false,
        &mut had_fragments,
    )?;
    stack.pop();
    loaded.insert(path.to_path_buf());
    Ok(())
}

fn take_imports(doc: &mut KdlDocument) -> Result<Vec<String>, KdlConfigError> {
    if !doc.nodes().iter().any(is_import_node) {
        return Ok(Vec::new());
    }
    let mut imports = Vec::new();
    let mut kept = Vec::with_capacity(doc.nodes().len());
    for node in doc.nodes_mut().drain(..) {
        if is_import_node(&node) {
            imports.push(parse_import(&node)?);
        } else {
            kept.push(node);
        }
    }
    *doc.nodes_mut() = kept;
    Ok(imports)
}

fn parse_import(node: &KdlNode) -> Result<String, KdlConfigError> {
    if node.ty().is_some()
        || node.modifier() != Modifier::Inherit
        || node.entries().len() != 1
        || node.entries()[0].name().is_some()
        || node.children().is_some()
    {
        return Err(fragment_error(
            "@import must have exactly one positional path and no properties or children",
        ));
    }
    match node.entries()[0].value() {
        KdlValue::String(path) => Ok(path.clone()),
        value => Err(fragment_error(format!(
            "@import path must be a string, found {}",
            value_kind(value)
        ))),
    }
}

fn resolve_import(origin: &Path, import: &str) -> Result<PathBuf, KdlConfigError> {
    let import_path = Path::new(import);
    if import_path.is_absolute() {
        return Err(fragment_error(format!(
            "fragment imports must use relative paths, found {import:?}"
        )));
    }
    let base = if origin.is_dir() {
        origin
    } else {
        origin.parent().unwrap_or_else(|| Path::new("."))
    };
    base.join(import_path).canonicalize().map_err(|err| {
        fragment_error(format!(
            "failed to resolve fragment import {import:?} from {}: {err}",
            origin.display()
        ))
    })
}

fn import_needs_source_error() -> KdlConfigError {
    fragment_error(
        "@import requires a source file path; use a file-based parse or loader entry point",
    )
}

fn collect_local_definitions(
    doc: &mut KdlDocument,
    registry: &mut SigilRegistry,
    location: Option<&dyn LocationProvider>,
    source: Option<&Path>,
    had_fragments: &mut bool,
) -> Result<(), KdlConfigError> {
    collect_definitions(doc, registry, location, source, true, had_fragments)
}

fn collect_definitions(
    doc: &mut KdlDocument,
    registry: &mut SigilRegistry,
    location: Option<&dyn LocationProvider>,
    source: Option<&Path>,
    local: bool,
    had_fragments: &mut bool,
) -> Result<(), KdlConfigError> {
    if !doc.nodes().iter().any(is_sigil_definition) {
        return Ok(());
    }
    let mut kept = Vec::with_capacity(doc.nodes().len());
    for node in doc.nodes_mut().drain(..) {
        if is_sigil_definition(&node) {
            *had_fragments = true;
            let def = parse_definition(&node, location, source, local)?;
            if let Some(existing) = registry.definitions.get(&def.key) {
                let mut first = existing.source.as_ref().map_or_else(
                    || {
                        if existing.local {
                            "the current document".to_string()
                        } else {
                            "an imported fragment library".to_string()
                        }
                    },
                    |path| path.display().to_string(),
                );
                if let Some(location) = existing.location.as_ref() {
                    first.push_str(&format!(
                        " at line {}, column {}",
                        location.line, location.column
                    ));
                }
                return Err(fragment_error(format!(
                    "duplicate fragment {:?} for target {:?}; first defined in {first}",
                    def.key.name, def.key.target
                )));
            }
            registry.definitions.insert(def.key.clone(), def);
        } else {
            kept.push(node);
        }
    }
    *doc.nodes_mut() = kept;
    Ok(())
}

fn parse_definition(
    node: &KdlNode,
    location: Option<&dyn LocationProvider>,
    source: Option<&Path>,
    local: bool,
) -> Result<SigilFragmentDef, KdlConfigError> {
    if node.modifier() != Modifier::Inherit || node.ty().is_some() {
        return Err(fragment_error(
            "fragment declarations do not accept modifiers or type annotations",
        ));
    }
    let raw_name = unquoted_node_name(node).expect("definition already identified");
    let name = raw_name.trim_start_matches('&');
    if name.is_empty() {
        return Err(fragment_error("fragment declaration name cannot be empty"));
    }
    let target_index = node
        .entries()
        .iter()
        .position(|entry| entry.name().is_none())
        .ok_or_else(|| fragment_error(format!("&{name} must declare a target type")))?;
    let target = match node.entries()[target_index].value() {
        KdlValue::String(value) => value.clone(),
        value => {
            return Err(fragment_error(format!(
                "fragment target type must be a string, found {}",
                value_kind(value)
            )));
        }
    };
    if node.entries()[..target_index]
        .iter()
        .any(|entry| entry.name().is_some())
    {
        return Err(fragment_error(
            "fragment target type must be the first entry in a declaration",
        ));
    }
    let mut entries = node.entries().to_vec();
    entries.remove(target_index);
    let children = node
        .children()
        .map(|children| children.nodes().to_vec())
        .unwrap_or_default();
    validate_definition_children(&children)?;
    let origins = collect_origin_locations(&entries, &children, location);
    Ok(SigilFragmentDef {
        key: FragmentKey::new(target, name),
        entries,
        children,
        source: source.map(Path::to_path_buf),
        location: location.map(|provider| provider.location(node.span().offset())),
        origins,
        local,
    })
}

fn collect_origin_locations(
    entries: &[KdlEntry],
    children: &[KdlNode],
    location: Option<&dyn LocationProvider>,
) -> HashMap<usize, crate::NodeLocation> {
    fn collect_node(
        node: &KdlNode,
        location: &dyn LocationProvider,
        origins: &mut HashMap<usize, crate::NodeLocation>,
    ) {
        origins.insert(
            node.span().offset(),
            location.location(node.span().offset()),
        );
        for entry in node.entries() {
            origins.insert(
                entry.span().offset(),
                location.location(entry.span().offset()),
            );
        }
        if let Some(children) = node.children() {
            for child in children.nodes() {
                collect_node(child, location, origins);
            }
        }
    }

    let Some(location) = location else {
        return HashMap::new();
    };
    let mut origins = HashMap::new();
    for entry in entries {
        origins.insert(
            entry.span().offset(),
            location.location(entry.span().offset()),
        );
    }
    for child in children {
        collect_node(child, location, &mut origins);
    }
    origins
}

fn validate_definition_children(children: &[KdlNode]) -> Result<(), KdlConfigError> {
    for child in children {
        if is_import_node(child) {
            return Err(fragment_error(
                "@import is allowed only at the top level of a source file",
            ));
        }
        if is_sigil_definition(child) {
            return Err(fragment_error(
                "&name fragment declarations are allowed only at the top level",
            ));
        }
        if let Some(grandchildren) = child.children() {
            validate_definition_children(grandchildren.nodes())?;
        }
    }
    Ok(())
}

fn expand_node(
    node: &mut KdlNode,
    registry: &SigilRegistry,
    location: Option<&dyn LocationProvider>,
    expansion: &mut FragmentExpansion,
    stack: &mut Vec<FragmentKey>,
) -> Result<(), KdlConfigError> {
    if is_import_node(node) {
        return Err(fragment_error(
            "@import is allowed only at the top level of a source file",
        ));
    }
    if is_sigil_definition(node) {
        return Err(fragment_error(
            "&name fragment declarations are allowed only at the top level",
        ));
    }
    if matches!(unquoted_node_name(node), Some("@unset" | "@arg")) {
        return Err(fragment_error(
            "@unset and @arg are allowed only as children of a node containing a fragment splat",
        ));
    }

    let mut has_splat = false;
    for entry in node.entries() {
        if entry.name().is_none()
            && !quoted_entry(entry)
            && matches!(entry.value(), KdlValue::String(value) if value == "*")
        {
            return Err(fragment_error("fragment splat name cannot be empty"));
        }
        if splat_name(entry).is_some() {
            has_splat = true;
            break;
        }
    }

    if !has_splat {
        if let Some(children) = node.children_mut() {
            for child in children.nodes_mut() {
                expand_node(child, registry, location, expansion, stack)?;
            }
        }
        return Ok(());
    }

    let target = node.base_name().to_string();
    let original_entries = std::mem::take(node.entries_mut());
    let mut entries: Vec<(KdlEntry, EntryOrigin)> = Vec::with_capacity(original_entries.len());
    let mut fragment_children = Vec::new();
    let mut saw_local_property = false;
    let mut had_splat = false;
    let mut local_property_keys = HashSet::new();

    for entry in original_entries {
        if entry.name().is_none()
            && !quoted_entry(&entry)
            && matches!(entry.value(), KdlValue::String(value) if value == "*")
        {
            return Err(fragment_error("fragment splat name cannot be empty"));
        }
        if let Some(name) = splat_name(&entry) {
            had_splat = true;
            if saw_local_property {
                return Err(fragment_error(format!(
                    "fragment splat *{name} on {target:?} must appear before local properties"
                )));
            }
            let key = FragmentKey::new(&target, &name);
            let resolved = resolve_fragment(&key, registry, location, expansion, stack, node)?;
            expansion.had_uses = true;
            insert_fragment_entries(&mut entries, resolved.entries);
            merge_child_sequence(
                &mut fragment_children,
                resolved.children,
                registry,
                location,
                expansion,
                stack,
            )?;
            continue;
        }

        if had_splat && entry.name().is_none() {
            return Err(fragment_error(format!(
                "local positional arguments on {target:?} must appear before fragment splats"
            )));
        }

        if let Some(property) = entry.name() {
            saw_local_property = true;
            let property = property.value().to_string();
            local_property_keys.insert(property.clone());
            entries.retain(|(existing, origin)| {
                !(*origin == EntryOrigin::Fragment
                    && existing.name().is_some_and(|name| name.value() == property))
            });
        }
        entries.push((entry, EntryOrigin::Local));
    }
    *node.entries_mut() = entries.into_iter().map(|(entry, _)| entry).collect();

    let local_children = node
        .children_mut()
        .take()
        .map(|mut children| std::mem::take(children.nodes_mut()))
        .unwrap_or_default();

    let mut ordinary_local = Vec::new();
    let mut unsets = Vec::new();
    let mut args = Vec::new();
    for child in local_children {
        match unquoted_node_name(&child) {
            Some("@unset") => unsets.push(child),
            Some("@arg") => args.push(child),
            _ => ordinary_local.push(child),
        }
    }

    apply_unsets(node, &unsets, &local_property_keys)?;
    apply_arg_directives(node, &args)?;
    merge_child_sequence(
        &mut fragment_children,
        ordinary_local,
        registry,
        location,
        expansion,
        stack,
    )?;
    if fragment_children.is_empty() {
        node.clear_children();
    } else {
        let mut children = KdlDocument::new();
        children.nodes_mut().extend(fragment_children);
        node.set_children(children);
    }
    Ok(())
}

fn resolve_fragment(
    key: &FragmentKey,
    registry: &SigilRegistry,
    location: Option<&dyn LocationProvider>,
    expansion: &mut FragmentExpansion,
    stack: &mut Vec<FragmentKey>,
    use_node: &KdlNode,
) -> Result<ResolvedFragment, KdlConfigError> {
    let Some(definition) = registry.definitions.get(key) else {
        let mut same_name: Vec<&str> = registry
            .definitions
            .keys()
            .filter(|candidate| candidate.name == key.name)
            .map(|candidate| candidate.target.as_str())
            .collect();
        same_name.sort_unstable();
        same_name.dedup();
        if !same_name.is_empty() {
            return Err(fragment_error(format!(
                "fragment {:?} exists for target(s) {} but was used on {:?}",
                key.name,
                same_name.join(", "),
                key.target
            )));
        }
        let candidates: Vec<&str> = registry
            .definitions
            .keys()
            .filter(|candidate| candidate.target == key.target)
            .map(|candidate| candidate.name.as_str())
            .collect();
        let mut message = format!(
            "unknown fragment {:?} for target {:?}",
            key.name, key.target
        );
        if let Some(suggestion) = suggest_similar(&key.name, &candidates) {
            message.push_str(&format!(" (did you mean {suggestion:?}?)"));
        }
        return Err(fragment_error(message));
    };
    if let Some(pos) = stack.iter().position(|candidate| candidate == key) {
        let mut chain: Vec<String> = stack[pos..].iter().map(FragmentKey::label).collect();
        chain.push(key.label());
        return Err(fragment_error(format!(
            "fragment recursion detected: {}",
            chain.join(" -> ")
        )));
    }

    stack.push(key.clone());
    let mut materialized = KdlNode::new(key.target.clone());
    materialized
        .entries_mut()
        .extend(definition.entries.clone());
    if !definition.children.is_empty() {
        let mut children = KdlDocument::new();
        children.nodes_mut().extend(definition.children.clone());
        materialized.set_children(children);
    }
    if !definition.local {
        if let (Some(definition_location), Some(location)) = (definition.location.clone(), location)
            && let Some(offset) = location.register_location(definition_location)
        {
            materialized.set_span((offset, materialized.span().len()));
        }
        remap_materialized_origins(&mut materialized, &definition.origins, location);
    }
    let result = expand_node(&mut materialized, registry, location, expansion, stack);
    stack.pop();
    result?;
    let entries = materialized.entries().to_vec();
    let children = materialized
        .children()
        .map(|children| children.nodes().to_vec())
        .unwrap_or_default();
    let _ = use_node;
    Ok(ResolvedFragment { entries, children })
}

fn remap_materialized_origins(
    node: &mut KdlNode,
    origins: &HashMap<usize, crate::NodeLocation>,
    location: Option<&dyn LocationProvider>,
) {
    fn remap_span(
        offset: usize,
        len: usize,
        origins: &HashMap<usize, crate::NodeLocation>,
        location: &dyn LocationProvider,
    ) -> Option<(usize, usize)> {
        let origin = origins.get(&offset)?.clone();
        let virtual_offset = location.register_location(origin)?;
        Some((virtual_offset, len))
    }

    let Some(location) = location else {
        return;
    };
    for entry in node.entries_mut() {
        if let Some(span) = remap_span(entry.span().offset(), entry.span().len(), origins, location)
        {
            entry.set_span(span);
        }
    }
    if let Some(children) = node.children_mut() {
        for child in children.nodes_mut() {
            if let Some(span) =
                remap_span(child.span().offset(), child.span().len(), origins, location)
            {
                child.set_span(span);
            }
            remap_materialized_origins(child, origins, Some(location));
        }
    }
}

fn insert_fragment_entries(entries: &mut Vec<(KdlEntry, EntryOrigin)>, incoming: Vec<KdlEntry>) {
    let property_keys: HashSet<String> = incoming
        .iter()
        .filter_map(|entry| entry.name().map(|name| name.value().to_string()))
        .collect();
    entries.retain(|(existing, origin)| {
        !(*origin == EntryOrigin::Fragment
            && existing
                .name()
                .is_some_and(|name| property_keys.contains(name.value())))
    });
    entries.extend(
        incoming
            .into_iter()
            .map(|entry| (entry, EntryOrigin::Fragment)),
    );
}

fn merge_child_sequence(
    target: &mut Vec<KdlNode>,
    patches: Vec<KdlNode>,
    registry: &SigilRegistry,
    location: Option<&dyn LocationProvider>,
    expansion: &mut FragmentExpansion,
    stack: &mut Vec<FragmentKey>,
) -> Result<(), KdlConfigError> {
    for patch in patches {
        let modifier = patch.modifier();
        let name = patch.base_name().to_string();
        match modifier {
            Modifier::Remove => target.retain(|node| node.base_name() != name),
            Modifier::Replace => {
                target.retain(|node| node.base_name() != name);
                let mut patch = strip_modifier(patch);
                expand_node(&mut patch, registry, location, expansion, stack)?;
                target.push(patch);
            }
            Modifier::Append => {
                let mut patch = strip_modifier(patch);
                expand_node(&mut patch, registry, location, expansion, stack)?;
                target.push(patch);
            }
            Modifier::Flatten | Modifier::Inherit => {
                let mut patch = strip_modifier(patch);
                expand_node(&mut patch, registry, location, expansion, stack)?;
                if let Some(existing) = target
                    .iter_mut()
                    .find(|candidate| candidate.base_name() == name)
                {
                    merge_node_last_wins(existing, patch, registry, location, expansion, stack)?;
                } else {
                    target.push(patch);
                }
            }
        }
    }
    Ok(())
}

fn merge_node_last_wins(
    target: &mut KdlNode,
    patch: KdlNode,
    registry: &SigilRegistry,
    location: Option<&dyn LocationProvider>,
    expansion: &mut FragmentExpansion,
    stack: &mut Vec<FragmentKey>,
) -> Result<(), KdlConfigError> {
    if let Some(ty) = patch.ty() {
        target.set_ty(ty.value().to_string());
    }
    let patch_property_keys: HashSet<String> = patch
        .entries()
        .iter()
        .filter_map(|entry| entry.name().map(|name| name.value().to_string()))
        .collect();
    for key in patch_property_keys {
        remove_attr_entries(target, &key);
    }
    target.entries_mut().extend(
        patch
            .entries()
            .iter()
            .filter(|entry| entry.name().is_some())
            .cloned(),
    );
    let mut target_positional: Vec<usize> = target
        .entries()
        .iter()
        .enumerate()
        .filter_map(|(idx, entry)| entry.name().is_none().then_some(idx))
        .collect();
    for (position, entry) in patch
        .entries()
        .iter()
        .filter(|entry| entry.name().is_none())
        .enumerate()
    {
        if let Some(idx) = target_positional.get(position).copied() {
            target.entries_mut()[idx] = entry.clone();
        } else {
            target.entries_mut().push(entry.clone());
            target_positional.push(target.entries().len() - 1);
        }
    }
    let mut children = target
        .children_mut()
        .take()
        .map(|children| children.nodes().to_vec())
        .unwrap_or_default();
    let patches = patch
        .children()
        .map(|children| children.nodes().to_vec())
        .unwrap_or_default();
    merge_child_sequence(&mut children, patches, registry, location, expansion, stack)?;
    if children.is_empty() {
        target.clear_children();
    } else {
        let mut doc = KdlDocument::new();
        doc.nodes_mut().extend(children);
        target.set_children(doc);
    }
    Ok(())
}

fn apply_unsets(
    node: &mut KdlNode,
    directives: &[KdlNode],
    local_property_keys: &HashSet<String>,
) -> Result<(), KdlConfigError> {
    for directive in directives {
        if directive.ty().is_some()
            || directive.modifier() != Modifier::Inherit
            || directive.children().is_some()
            || directive
                .entries()
                .iter()
                .any(|entry| entry.name().is_some())
        {
            return Err(fragment_error(
                "@unset accepts only positional property names and no children",
            ));
        }
        if directive.entries().is_empty() {
            return Err(fragment_error("@unset requires at least one property name"));
        }
        for entry in directive.entries() {
            let KdlValue::String(key) = entry.value() else {
                return Err(fragment_error(format!(
                    "@unset property name must be a string, found {}",
                    value_kind(entry.value())
                )));
            };
            if !local_property_keys.contains(key) {
                remove_attr_entries(node, key);
            }
        }
    }
    Ok(())
}

fn apply_arg_directives(node: &mut KdlNode, directives: &[KdlNode]) -> Result<(), KdlConfigError> {
    let positional_indices: Vec<usize> = node
        .entries()
        .iter()
        .enumerate()
        .filter_map(|(idx, entry)| entry.name().is_none().then_some(idx))
        .collect();
    let mut changes: HashMap<usize, Option<KdlValue>> = HashMap::new();
    for directive in directives {
        if directive.ty().is_some()
            || directive.modifier() != Modifier::Inherit
            || directive.children().is_some()
            || directive
                .entries()
                .iter()
                .any(|entry| entry.name().is_some())
            || !(1..=2).contains(&directive.entries().len())
        {
            return Err(fragment_error(
                "@arg requires an index and optional replacement value, with no properties or children",
            ));
        }
        let index = match directive.entries()[0].value() {
            KdlValue::Integer(value) if *value >= 0 => {
                usize::try_from(*value).map_err(|_| fragment_error("@arg index is too large"))?
            }
            value => {
                return Err(fragment_error(format!(
                    "@arg index must be a non-negative integer, found {}",
                    value_kind(value)
                )));
            }
        };
        if index >= positional_indices.len() {
            return Err(fragment_error(format!(
                "@arg index {index} is outside the final positional argument list (length {})",
                positional_indices.len()
            )));
        }
        let value = directive
            .entries()
            .get(1)
            .map(|entry| entry.value().clone());
        if changes.insert(index, value).is_some() {
            return Err(fragment_error(format!(
                "duplicate @arg directive for positional index {index}"
            )));
        }
    }
    for (&index, value) in &changes {
        if let Some(value) = value {
            update_entry_value(
                &mut node.entries_mut()[positional_indices[index]],
                value.clone(),
            );
        }
    }
    let mut removals: Vec<usize> = changes
        .into_iter()
        .filter_map(|(index, value)| value.is_none().then_some(positional_indices[index]))
        .collect();
    removals.sort_unstable_by(|left, right| right.cmp(left));
    for index in removals {
        node.entries_mut().remove(index);
    }
    Ok(())
}

fn strip_modifier(mut node: KdlNode) -> KdlNode {
    if node.modifier() != Modifier::Inherit {
        node.set_name(node.base_name().to_string());
    }
    node
}

fn splat_name(entry: &KdlEntry) -> Option<String> {
    if entry.name().is_some() || entry.ty().is_some() || quoted_entry(entry) {
        return None;
    }
    let KdlValue::String(value) = entry.value() else {
        return None;
    };
    let name = value.strip_prefix('*')?;
    (!name.is_empty()).then(|| name.to_string())
}

fn quoted_entry(entry: &KdlEntry) -> bool {
    entry
        .format()
        .map(|format| quoted_repr(format.value_repr.trim()))
        .unwrap_or(false)
}

fn unquoted_node_name(node: &KdlNode) -> Option<&str> {
    let quoted = node
        .name()
        .repr()
        .map(|repr| quoted_repr(repr.trim()))
        .unwrap_or(false);
    (!quoted).then(|| node.name().value())
}

fn quoted_repr(repr: &str) -> bool {
    repr.starts_with('"') || repr.starts_with('#') || repr.starts_with('r') || repr.is_empty()
}

fn value_kind(value: &KdlValue) -> &'static str {
    match value {
        KdlValue::String(_) => "string",
        KdlValue::Integer(_) => "integer",
        KdlValue::Float(_) => "float",
        KdlValue::Bool(_) => "boolean",
        KdlValue::Null => "null",
    }
}

fn fragment_error(message: impl Into<String>) -> KdlConfigError {
    KdlConfigError::custom("fragment preprocessor", message)
}

impl SigilSnapshot {
    pub(crate) fn expand_document(
        &self,
        doc: &mut KdlDocument,
    ) -> Result<FragmentExpansion, KdlConfigError> {
        let mut expansion = FragmentExpansion::default();
        let mut stack = Vec::new();
        for node in doc.nodes_mut() {
            expand_node(node, &self.registry, None, &mut expansion, &mut stack)?;
        }
        Ok(expansion)
    }
}

pub(crate) fn apply_sigil_roundtrip_updates(
    original: &mut KdlDocument,
    baseline: &KdlDocument,
    updated: &KdlDocument,
    snapshot: &SigilSnapshot,
) -> Result<(), KdlConfigError> {
    let mut uses = Vec::new();
    collect_splat_nodes(original.nodes(), &mut uses);
    let mut key_counts: HashMap<FragmentKey, usize> = HashMap::new();
    for (target, _, _, splats) in &uses {
        for splat in splats {
            *key_counts
                .entry(FragmentKey::new(target, splat))
                .or_default() += 1;
        }
    }

    reconcile_nodes(
        original.nodes_mut(),
        baseline.nodes(),
        updated.nodes(),
        snapshot,
    )?;

    for (name, target, offset, splats) in uses {
        if splats.len() == 1 {
            let key = FragmentKey::new(&target, &splats[0]);
            if key_counts.get(&key) == Some(&1)
                && snapshot
                    .registry
                    .definitions
                    .get(&key)
                    .is_some_and(|definition| definition.local)
            {
                absorb_single_local_use(original, &name, offset, &key)?;
            }
        }
    }
    Ok(())
}

fn reconcile_nodes(
    original: &mut Vec<KdlNode>,
    baseline: &[KdlNode],
    updated: &[KdlNode],
    snapshot: &SigilSnapshot,
) -> Result<(), KdlConfigError> {
    let raw_nodes = std::mem::take(original);
    let mut raw_ordinary = Vec::new();
    let mut anchored_directives = Vec::new();
    for raw in raw_nodes {
        if is_import_node(&raw) || is_sigil_definition(&raw) {
            anchored_directives.push((raw_ordinary.len(), raw));
        } else {
            raw_ordinary.push(raw);
        }
    }

    let mut rebuilt_ordinary = Vec::with_capacity(updated.len());
    for updated_node in updated {
        let Some(baseline_node) = baseline
            .iter()
            .find(|candidate| same_source_node(candidate, updated_node))
        else {
            rebuilt_ordinary.push(updated_node.clone());
            continue;
        };
        let Some(mut raw) = raw_ordinary
            .iter()
            .find(|candidate| same_source_node(candidate, baseline_node))
            .cloned()
        else {
            rebuilt_ordinary.push(updated_node.clone());
            continue;
        };
        reconcile_node(&mut raw, baseline_node, updated_node, snapshot)?;
        rebuilt_ordinary.push(raw);
    }

    let mut rebuilt = Vec::with_capacity(rebuilt_ordinary.len() + anchored_directives.len());
    let mut directives = anchored_directives.into_iter().peekable();
    for index in 0..=rebuilt_ordinary.len() {
        while directives
            .peek()
            .is_some_and(|(anchor, _)| (*anchor).min(rebuilt_ordinary.len()) == index)
        {
            rebuilt.push(directives.next().expect("peeked directive").1);
        }
        if let Some(node) = rebuilt_ordinary.get(index) {
            rebuilt.push(node.clone());
        }
    }
    *original = rebuilt;
    Ok(())
}

fn reconcile_node(
    original: &mut KdlNode,
    baseline: &KdlNode,
    updated: &KdlNode,
    snapshot: &SigilSnapshot,
) -> Result<(), KdlConfigError> {
    if original
        .entries()
        .iter()
        .any(|entry| splat_name(entry).is_some())
    {
        return rewrite_splat_use(original, baseline, updated, snapshot);
    }

    let mut original_children = original
        .children_mut()
        .take()
        .map(|children| children.nodes().to_vec())
        .unwrap_or_default();
    let baseline_children = baseline
        .children()
        .map(|children| children.nodes())
        .unwrap_or(&[]);
    let updated_children = updated
        .children()
        .map(|children| children.nodes())
        .unwrap_or(&[]);
    reconcile_nodes(
        &mut original_children,
        baseline_children,
        updated_children,
        snapshot,
    )?;

    let mut replacement = updated.clone();
    if original_children.is_empty() {
        replacement.clear_children();
    } else {
        let mut children = KdlDocument::new();
        children.nodes_mut().extend(original_children);
        replacement.set_children(children);
    }
    *original = replacement;
    Ok(())
}

fn same_source_node(left: &KdlNode, right: &KdlNode) -> bool {
    left.base_name() == right.base_name() && left.span().offset() == right.span().offset()
}

fn collect_splat_nodes(nodes: &[KdlNode], uses: &mut Vec<(String, String, usize, Vec<String>)>) {
    for node in nodes {
        let splats: Vec<String> = node.entries().iter().filter_map(splat_name).collect();
        if !splats.is_empty() {
            uses.push((
                node.base_name().to_string(),
                node.base_name().to_string(),
                node.span().offset(),
                splats,
            ));
        }
        if let Some(children) = node.children() {
            collect_splat_nodes(children.nodes(), uses);
        }
    }
}

#[derive(Debug)]
struct LocalAbsorbPatch {
    properties: Vec<KdlEntry>,
    unsets: Vec<String>,
    args: Vec<(usize, Option<KdlValue>)>,
    children: Vec<KdlNode>,
    local_identity_count: usize,
}

fn absorb_single_local_use(
    doc: &mut KdlDocument,
    use_name: &str,
    use_offset: usize,
    key: &FragmentKey,
) -> Result<(), KdlConfigError> {
    let patch = {
        let Some(use_node) = find_node_by_source(doc.nodes(), use_name, use_offset) else {
            return Ok(());
        };
        let first_splat = use_node
            .entries()
            .iter()
            .position(|entry| splat_name(entry).as_deref() == Some(key.name.as_str()))
            .expect("selected splat exists");
        let local_identity_count = use_node.entries()[..first_splat]
            .iter()
            .filter(|entry| entry.name().is_none())
            .count();
        let properties = use_node
            .entries()
            .iter()
            .filter(|entry| entry.name().is_some())
            .cloned()
            .collect();
        let mut unsets = Vec::new();
        let mut args = Vec::new();
        let mut children = Vec::new();
        if let Some(child_doc) = use_node.children() {
            for child in child_doc.nodes() {
                match unquoted_node_name(child) {
                    Some("@unset") => {
                        unsets.extend(child.entries().iter().filter_map(
                            |entry| match entry.value() {
                                KdlValue::String(value) => Some(value.clone()),
                                _ => None,
                            },
                        ));
                    }
                    Some("@arg") => {
                        if let Some(KdlValue::Integer(index)) = child.arg(0)
                            && let Ok(index) = usize::try_from(*index)
                        {
                            args.push((index, child.arg(1).cloned()));
                        }
                    }
                    _ => children.push(child.clone()),
                }
            }
        }
        LocalAbsorbPatch {
            properties,
            unsets,
            args,
            children,
            local_identity_count,
        }
    };

    let Some(definition) = find_definition_mut(doc.nodes_mut(), key) else {
        return Ok(());
    };
    let property_keys: HashSet<String> = patch
        .properties
        .iter()
        .map(|property| {
            property
                .name()
                .expect("filtered property")
                .value()
                .to_string()
        })
        .collect();
    for key in property_keys {
        remove_attr_entries(definition, &key);
    }
    definition.entries_mut().extend(patch.properties);
    for key in patch.unsets {
        remove_attr_entries(definition, &key);
    }
    for (index, value) in patch.args {
        if index < patch.local_identity_count {
            continue;
        }
        let definition_index = index - patch.local_identity_count + 1;
        let positional_indices: Vec<usize> = definition
            .entries()
            .iter()
            .enumerate()
            .filter_map(|(entry_index, entry)| entry.name().is_none().then_some(entry_index))
            .collect();
        let Some(entry_index) = positional_indices.get(definition_index).copied() else {
            continue;
        };
        if let Some(value) = value {
            update_entry_value(&mut definition.entries_mut()[entry_index], value);
        } else {
            definition.entries_mut().remove(entry_index);
        }
    }
    let mut definition_children = definition
        .children_mut()
        .take()
        .map(|children| children.nodes().to_vec())
        .unwrap_or_default();
    apply_written_child_overrides(&mut definition_children, patch.children);
    if definition_children.is_empty() {
        definition.clear_children();
    } else {
        let mut children = KdlDocument::new();
        children.nodes_mut().extend(definition_children);
        definition.set_children(children);
    }

    if let Some(use_node) = find_node_by_source_mut(doc.nodes_mut(), use_name, use_offset) {
        use_node
            .entries_mut()
            .retain(|entry| entry.name().is_none());
        use_node.clear_children();
    }
    Ok(())
}

fn find_definition_mut<'a>(nodes: &'a mut [KdlNode], key: &FragmentKey) -> Option<&'a mut KdlNode> {
    for node in nodes {
        if unquoted_node_name(node) == Some(&format!("&{}", key.name))
            && node.arg(0) == Some(&KdlValue::String(key.target.clone()))
        {
            return Some(node);
        }
        if let Some(children) = node.children_mut().as_mut()
            && let Some(found) = find_definition_mut(children.nodes_mut(), key)
        {
            return Some(found);
        }
    }
    None
}

fn apply_written_child_overrides(target: &mut Vec<KdlNode>, overrides: Vec<KdlNode>) {
    for override_node in overrides {
        let name = override_node.base_name().to_string();
        match override_node.modifier() {
            Modifier::Remove => target.retain(|node| node.base_name() != name),
            Modifier::Replace => {
                target.retain(|node| node.base_name() != name);
                target.push(strip_modifier(override_node));
            }
            Modifier::Append => target.push(strip_modifier(override_node)),
            Modifier::Flatten | Modifier::Inherit => {
                target.retain(|node| node.base_name() != name);
                target.push(strip_modifier(override_node));
            }
        }
    }
}

fn find_node_by_source<'a>(nodes: &'a [KdlNode], name: &str, offset: usize) -> Option<&'a KdlNode> {
    for node in nodes {
        if node.base_name() == name && node.span().offset() == offset {
            return Some(node);
        }
        if let Some(children) = node.children()
            && let Some(found) = find_node_by_source(children.nodes(), name, offset)
        {
            return Some(found);
        }
    }
    None
}

fn find_node_by_source_mut<'a>(
    nodes: &'a mut [KdlNode],
    name: &str,
    offset: usize,
) -> Option<&'a mut KdlNode> {
    for node in nodes {
        if node.base_name() == name && node.span().offset() == offset {
            return Some(node);
        }
        if let Some(children) = node.children_mut().as_mut()
            && let Some(found) = find_node_by_source_mut(children.nodes_mut(), name, offset)
        {
            return Some(found);
        }
    }
    None
}

fn rewrite_splat_use(
    original: &mut KdlNode,
    _baseline: &KdlNode,
    updated: &KdlNode,
    snapshot: &SigilSnapshot,
) -> Result<(), KdlConfigError> {
    let original_entries = original.entries().to_vec();
    let first_splat = original_entries
        .iter()
        .position(|entry| splat_name(entry).is_some())
        .expect("splat use was prefiltered");
    let local_identity_count = original_entries[..first_splat]
        .iter()
        .filter(|entry| entry.name().is_none())
        .count();

    let mut inherited_source = original.clone();
    inherited_source
        .entries_mut()
        .retain(|entry| entry.name().is_none());
    inherited_source.clear_children();
    let mut inherited_doc = KdlDocument::new();
    inherited_doc.nodes_mut().push(inherited_source);
    snapshot.expand_document(&mut inherited_doc)?;
    let inherited = &inherited_doc.nodes()[0];

    let updated_positionals: Vec<KdlValue> = updated
        .entries()
        .iter()
        .filter(|entry| entry.name().is_none())
        .map(|entry| entry.value().clone())
        .collect();
    let inherited_positionals: Vec<KdlValue> = inherited
        .entries()
        .iter()
        .filter(|entry| entry.name().is_none())
        .map(|entry| entry.value().clone())
        .collect();
    if updated_positionals.len() > inherited_positionals.len() {
        return Err(fragment_error(
            "fragment-aware round-trip cannot add positional arguments after a splat; declare identity positionals before the splat or add them to the fragment",
        ));
    }

    let mut rebuilt_entries = Vec::new();
    let mut identity_index = 0usize;
    for mut entry in original_entries {
        if entry.name().is_some() {
            continue;
        }
        if splat_name(&entry).is_some() {
            rebuilt_entries.push(entry);
            continue;
        }
        if identity_index < local_identity_count {
            if let Some(value) = updated_positionals.get(identity_index) {
                update_entry_value(&mut entry, value.clone());
            }
            identity_index += 1;
        }
        rebuilt_entries.push(entry);
    }

    let inherited_attrs = attrs_grouped(inherited);
    let updated_attrs = attrs_grouped(updated);
    let changed_attrs: HashSet<&str> = updated_attrs
        .iter()
        .filter_map(|(key, values)| {
            (inherited_attrs.get(key) != Some(values)).then_some(key.as_str())
        })
        .collect();
    for entry in updated.entries() {
        if let Some(name) = entry.name()
            && changed_attrs.contains(name.value())
        {
            rebuilt_entries.push(entry.clone());
        }
    }
    *original.entries_mut() = rebuilt_entries;

    let mut directives = Vec::new();
    for key in attr_key_order(inherited) {
        if !updated_attrs.contains_key(key) {
            let mut unset = KdlNode::new("@unset");
            unset.entries_mut().push(KdlEntry::new(key));
            directives.push(unset);
        }
    }

    if inherited_positionals.len() == updated_positionals.len() {
        for index in local_identity_count..inherited_positionals.len() {
            if inherited_positionals[index] != updated_positionals[index] {
                directives.push(arg_directive(
                    index,
                    Some(updated_positionals[index].clone()),
                ));
            }
        }
    } else if inherited_positionals.len() > updated_positionals.len() {
        if updated_positionals.len() < local_identity_count {
            return Err(fragment_error(
                "fragment-aware round-trip cannot remove identity positional arguments before a splat",
            ));
        }
        for index in local_identity_count..updated_positionals.len() {
            if inherited_positionals[index] != updated_positionals[index] {
                directives.push(arg_directive(
                    index,
                    Some(updated_positionals[index].clone()),
                ));
            }
        }
        for index in updated_positionals.len()..inherited_positionals.len() {
            directives.push(arg_directive(index, None));
        }
    }

    let inherited_children = inherited
        .children()
        .map(|children| children.nodes())
        .unwrap_or(&[]);
    let updated_children = updated
        .children()
        .map(|children| children.nodes())
        .unwrap_or(&[]);
    directives.extend(diff_children(inherited_children, updated_children));
    if directives.is_empty() {
        original.clear_children();
    } else {
        let mut children = KdlDocument::new();
        children.nodes_mut().extend(directives);
        original.set_children(children);
    }
    Ok(())
}

fn attrs_grouped(node: &KdlNode) -> HashMap<String, Vec<KdlValue>> {
    let mut attrs = HashMap::new();
    for entry in node.entries() {
        if let Some(name) = entry.name() {
            attrs
                .entry(name.value().to_string())
                .or_insert_with(Vec::new)
                .push(entry.value().clone());
        }
    }
    attrs
}

fn attr_key_order(node: &KdlNode) -> Vec<&str> {
    let mut seen = HashSet::new();
    node.entries()
        .iter()
        .filter_map(|entry| entry.name().map(|name| name.value()))
        .filter(|key| seen.insert(*key))
        .collect()
}

fn arg_directive(index: usize, value: Option<KdlValue>) -> KdlNode {
    let mut node = KdlNode::new("@arg");
    node.entries_mut().push(KdlEntry::new(index as i128));
    if let Some(value) = value {
        node.entries_mut().push(KdlEntry::new(value));
    }
    node
}

fn diff_children(inherited: &[KdlNode], updated: &[KdlNode]) -> Vec<KdlNode> {
    if inherited == updated {
        return Vec::new();
    }
    let inherited_order: Vec<&str> = inherited.iter().map(|node| node.base_name()).collect();
    let updated_order: Vec<&str> = updated.iter().map(|node| node.base_name()).collect();
    if inherited_order != updated_order {
        let mut result = Vec::new();
        let mut removed = HashSet::new();
        for node in inherited {
            let name = node.base_name();
            if removed.insert(name.to_string()) {
                result.push(KdlNode::new(format!("-{name}")));
            }
        }
        for node in updated {
            let mut appended = node.clone();
            appended.set_name(format!("+{}", node.base_name()));
            result.push(appended);
        }
        return result;
    }
    let mut result = Vec::new();
    let mut inherited_counts: HashMap<String, usize> = HashMap::new();
    let mut updated_counts: HashMap<String, usize> = HashMap::new();
    for node in inherited {
        *inherited_counts
            .entry(node.base_name().to_string())
            .or_default() += 1;
    }
    for node in updated {
        *updated_counts
            .entry(node.base_name().to_string())
            .or_default() += 1;
    }

    let mut visited = HashSet::new();
    for inherited_node in inherited {
        let name = inherited_node.base_name();
        if !visited.insert(name.to_string()) {
            continue;
        }
        let inherited_count = inherited_counts.get(name).copied().unwrap_or(0);
        let updated_count = updated_counts.get(name).copied().unwrap_or(0);
        if updated_count == 0 {
            result.push(KdlNode::new(format!("-{name}")));
        } else if inherited_count == 1 && updated_count == 1 {
            let before = inherited
                .iter()
                .find(|node| node.base_name() == name)
                .expect("counted child");
            let after = updated
                .iter()
                .find(|node| node.base_name() == name)
                .expect("counted child");
            if before != after {
                let mut replacement = after.clone();
                replacement.set_name(format!("!{name}"));
                result.push(replacement);
            }
        } else if inherited
            .iter()
            .filter(|node| node.base_name() == name)
            .ne(updated.iter().filter(|node| node.base_name() == name))
        {
            result.push(KdlNode::new(format!("-{name}")));
            for node in updated.iter().filter(|node| node.base_name() == name) {
                let mut appended = node.clone();
                appended.set_name(format!("+{name}"));
                result.push(appended);
            }
        }
    }
    for node in updated {
        if !inherited_counts.contains_key(node.base_name()) {
            result.push(node.clone());
        }
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn removing_an_import_reports_fragment_preprocessing_changed_the_document() {
        let dir = std::env::temp_dir().join(format!(
            "kdl-config-import-expansion-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("empty.kdl"), "").unwrap();
        let origin = dir.join("main.kdl");
        let mut document: KdlDocument = "@import \"empty.kdl\"\nsource app\n".parse().unwrap();

        let expansion = expand_sigil_fragments(&mut document, None, Some(&origin)).unwrap();
        assert!(expansion.had_fragments);
        assert!(expansion.modified());
        assert_eq!(document.nodes().len(), 1);
        assert_eq!(document.nodes()[0].name().value(), "source");
        std::fs::remove_dir_all(dir).unwrap();
    }
}
