use crate::{
    DecodeContext, FragmentSyntax, KdlArena, KdlConfigError, KdlDecode, KdlDecodeIn, KdlDocument,
    KdlNode, KdlUpdate, ParseConfig, RootMode, Source, UpdateContext,
};

/// How the top-level document was wrapped (if at all) when the AST was
/// parsed. Round-trip render uses this to decide whether to emit the
/// inner-body form (flat) or the full document (wrapped/strict).
#[derive(Debug, Clone)]
enum RootWrap {
    /// Single explicit top-level node (Strict or successful WrapExpectedNode
    /// non-fallback path). Render emits the full document.
    Single,
    /// Document was wrapped in `name { ... }` at parse time. Render emits
    /// the body of the wrapper (flat top-level nodes, like the original
    /// source). The `name` is the synthetic wrapper name; it is kept for
    /// diagnostics and round-trip parity even though render strips it.
    Wrapped {
        #[allow(dead_code)]
        name: String,
    },
}

#[derive(Debug, Clone)]
pub struct RoundTripAst<T> {
    value: T,
    doc: Option<KdlDocument>,
    root_index: usize,
    original: String,
    dirty: bool,
    config: ParseConfig,
    wrap: RootWrap,
    expanded_baseline: Option<KdlDocument>,
    sigil_snapshot: Option<crate::sigil_fragments::SigilSnapshot>,
}

impl<T> RoundTripAst<T> {
    pub fn value(&self) -> &T {
        &self.value
    }

    pub fn value_mut(&mut self) -> &mut T {
        self.dirty = true;
        &mut self.value
    }

    pub fn into_inner(self) -> T {
        self.value
    }

    pub fn original(&self) -> &str {
        &self.original
    }

    fn ensure_doc(&mut self) -> Result<&mut KdlDocument, KdlConfigError> {
        if self.doc.is_none() {
            let raw_doc =
                crate::kdl_parser::parse_document_preserving(&self.original, "KDL Document")?;
            let (doc, root_index) = match &self.wrap {
                RootWrap::Wrapped { name } => (wrap_document(raw_doc, name), 0),
                RootWrap::Single => {
                    let idx = find_root_index(&raw_doc, &self.config)?;
                    (raw_doc, idx)
                }
            };
            self.root_index = root_index;
            self.doc = Some(doc);
        }
        Ok(self.doc.as_mut().expect("doc initialized"))
    }
}

fn try_stream_patch<T: KdlUpdate>(
    original: &str,
    value: &T,
    ctx: &UpdateContext,
    out: &mut String,
) -> Result<bool, KdlConfigError> {
    let mut cursor = crate::fast_dom::PatchCursor::new(original);
    let Some(hdr) = cursor.next_node_header(false)? else {
        return Ok(false);
    };
    if !value.patch_stream(&mut cursor, &hdr, ctx, out)? {
        return Ok(false);
    }
    if cursor.next_node_header(false)?.is_some() {
        return Ok(false);
    }
    cursor.finish_document(out);
    Ok(true)
}

impl<T: KdlUpdate> RoundTripAst<T> {
    pub fn to_kdl(&mut self) -> Result<String, KdlConfigError> {
        if !self.dirty {
            return Ok(self.original.clone());
        }
        let mut out = String::with_capacity(self.original.len() + 64);
        self.to_kdl_into(&mut out)?;
        Ok(out)
    }

    /// Serialize the (possibly mutated) value into an existing `String` buffer (`out` is cleared
    /// first), avoiding output allocation when `out` has sufficient capacity.
    pub fn to_kdl_into(&mut self, out: &mut String) -> Result<(), KdlConfigError> {
        out.clear();
        if !self.dirty {
            out.push_str(&self.original);
            return Ok(());
        }
        if self.doc.is_none()
            && T::SUPPORTS_STREAM_PATCH
            && matches!(self.wrap, RootWrap::Single)
        {
            let ctx = UpdateContext::new(&self.config);
            if try_stream_patch(&self.original, &self.value, &ctx, out)? {
                return Ok(());
            }
            out.clear();
        }
        let _ = self.ensure_doc()?;
        let ctx = UpdateContext::new(&self.config);
        let doc = self.doc.as_mut().expect("doc initialized");
        if let Some(node) = doc.nodes_mut().get_mut(self.root_index) {
            self.value.update(node, &ctx)?;
        }
        match &self.wrap {
            RootWrap::Single => write_kdl_document(out, doc, 0),
            RootWrap::Wrapped { .. } => out.push_str(&render_wrapped_body(doc, self.root_index)),
        }
        Ok(())
    }

    pub fn to_kdl_fragment_aware(&mut self) -> Result<String, KdlConfigError> {
        if !self.config.expand_fragments {
            return self.to_kdl();
        }
        if !self.dirty {
            return Ok(self.original.clone());
        }

        if self.config.fragment_syntax == FragmentSyntax::Sigil {
            let (Some(baseline), Some(snapshot)) = (
                self.expanded_baseline.as_ref(),
                self.sigil_snapshot.as_ref(),
            ) else {
                return self.to_kdl();
            };
            let mut updated = baseline.clone();
            let ctx = UpdateContext::new(&self.config);
            let node = updated.nodes_mut().first_mut().ok_or_else(|| {
                KdlConfigError::custom("KDL Document", "failed to locate round-trip root")
            })?;
            self.value.update(node, &ctx)?;
            let mut result = self.doc.as_ref().expect("fragment doc initialized").clone();
            crate::sigil_fragments::apply_sigil_roundtrip_updates(
                &mut result,
                baseline,
                &updated,
                snapshot,
            )?;
            self.doc = Some(result.clone());
            return match &self.wrap {
                RootWrap::Single => Ok(result.to_string()),
                RootWrap::Wrapped { .. } => Ok(render_wrapped_body(&result, self.root_index)),
            };
        }

        let source = Source::new(self.original.clone());
        let mut expanded = self.ensure_doc()?.clone();
        let (_expansion, map) =
            crate::fragments::expand_fragments_with_map(&mut expanded, Some(&source))?;
        let baseline = expanded.clone();

        let ctx = UpdateContext::new(&self.config);
        let nodes = expanded.nodes_mut();
        if nodes.is_empty() {
            return Err(KdlConfigError::custom(
                "KDL Document",
                "expected a single top-level node, found none",
            ));
        }
        if nodes.len() != 1 {
            return Err(KdlConfigError::custom(
                "KDL Document",
                format!("expected a single top-level node, found {}", nodes.len()),
            ));
        }
        self.value.update(&mut nodes[0], &ctx)?;

        let mut result = expanded.clone();
        crate::fragments::apply_fragment_aware_updates(&mut result, &baseline, &expanded, &map)?;
        self.doc = Some(result.clone());
        Ok(result.to_string())
    }
}

pub fn parse_str_roundtrip<T: KdlDecode + KdlUpdate>(
    contents: &str,
) -> Result<RoundTripAst<T>, KdlConfigError> {
    parse_str_roundtrip_with_config(contents, &ParseConfig::default())
}

pub fn parse_str_roundtrip_with_config<T: KdlDecode + KdlUpdate>(
    contents: &str,
    config: &ParseConfig,
) -> Result<RoundTripAst<T>, KdlConfigError> {
    parse_roundtrip_with_config_and_origin(contents, config, None)
}

fn parse_roundtrip_with_config_and_origin<T: KdlDecode + KdlUpdate>(
    contents: &str,
    config: &ParseConfig,
    origin: Option<&std::path::Path>,
) -> Result<RoundTripAst<T>, KdlConfigError> {
    let owned_cfg;
    let config = if T::EXPAND_FRAGMENTS || !config.expand_fragments {
        config
    } else {
        owned_cfg = ParseConfig {
            expand_fragments: false,
            ..config.clone()
        };
        &owned_cfg
    };
    let run_expansion = config.expand_fragments
        && (config.fragment_syntax != FragmentSyntax::Sigil
            || crate::source_may_have_sigil_fragments(contents));

    // Fast streaming parse path when no fragment expansion is needed:
    // avoids constructing a `KdlDocument` up-front (lazy materialization or zero-copy streaming
    // patch on `to_kdl`).
    if !run_expansion && T::SUPPORTS_STREAM_DECODE {
        let map_origin = |err: KdlConfigError| match origin {
            Some(path) => err.with_source_path(path),
            None => err,
        };
        match &config.root_mode {
            RootMode::Document { name } => {
                let value =
                    crate::decode_stream_root::<T>(contents, config, origin, None).map_err(map_origin)?;
                return Ok(RoundTripAst {
                    value,
                    doc: None,
                    root_index: 0,
                    original: contents.to_owned(),
                    dirty: false,
                    config: config.clone(),
                    wrap: RootWrap::Wrapped { name: name.clone() },
                    expanded_baseline: None,
                    sigil_snapshot: None,
                });
            }
            RootMode::Strict => {
                let value =
                    crate::decode_stream_root::<T>(contents, config, origin, None).map_err(map_origin)?;
                return Ok(RoundTripAst {
                    value,
                    doc: None,
                    root_index: 0,
                    original: contents.to_owned(),
                    dirty: false,
                    config: config.clone(),
                    wrap: RootWrap::Single,
                    expanded_baseline: None,
                    sigil_snapshot: None,
                });
            }
            RootMode::WrapExpectedNode { name } => {
                let mut strict = config.clone();
                strict.root_mode = RootMode::Strict;
                match crate::decode_stream_root::<T>(contents, &strict, origin, None) {
                    Ok(value) => {
                        return Ok(RoundTripAst {
                            value,
                            doc: None,
                            root_index: 0,
                            original: contents.to_owned(),
                            dirty: false,
                            config: config.clone(),
                            wrap: RootWrap::Single,
                            expanded_baseline: None,
                            sigil_snapshot: None,
                        });
                    }
                    Err(err)
                        if matches!(&err.kind, crate::ErrorKind::NodeNameMismatch { .. })
                            || matches!(&err.kind, crate::ErrorKind::Custom(message) if message.starts_with("expected a single top-level node")) =>
                    {
                        let mut doc_cfg = config.clone();
                        doc_cfg.root_mode = RootMode::Document { name: name.clone() };
                        let value =
                            crate::decode_stream_root::<T>(contents, &doc_cfg, origin, None)
                                .map_err(map_origin)?;
                        return Ok(RoundTripAst {
                            value,
                            doc: None,
                            root_index: 0,
                            original: contents.to_owned(),
                            dirty: false,
                            config: config.clone(),
                            wrap: RootWrap::Wrapped { name: name.clone() },
                            expanded_baseline: None,
                            sigil_snapshot: None,
                        });
                    }
                    Err(err) => return Err(map_origin(err)),
                }
            }
        }
    }

    let raw_doc: KdlDocument =
        crate::kdl_parser::parse_document_preserving(contents, "KDL Document").map_err(|err| {
            match origin {
                Some(path) => err.with_source_path(path),
                None => err,
            }
        })?;
    let source = origin.map_or_else(
        || Source::new(contents.to_string()),
        |path| Source::with_path(contents.to_string(), path),
    );
    let mut sigil_snapshot = None;
    let mut expanded = if run_expansion {
        let mut exp = raw_doc.clone();
        match config.fragment_syntax {
            FragmentSyntax::Sigil => {
                let (_, snapshot) = crate::sigil_fragments::expand_sigil_fragments_with_snapshot(
                    &mut exp,
                    Some(&source),
                    origin,
                )?;
                sigil_snapshot = Some(snapshot);
            }
            FragmentSyntax::LegacyKeywords => {
                crate::fragments::expand_fragments(&mut exp, Some(&source))?;
            }
        }
        Some(exp)
    } else {
        None
    };

    let (doc, expanded, wrap, root_index) = match &config.root_mode {
        RootMode::Document { name } => (
            wrap_document(raw_doc, name),
            expanded.take().map(|exp| wrap_document(exp, name)),
            RootWrap::Wrapped { name: name.clone() },
            0,
        ),
        _ => {
            let root_index = find_root_index(&raw_doc, config)?;
            (raw_doc, expanded, RootWrap::Single, root_index)
        }
    };

    let ctx = DecodeContext::new(config, Some(&source));
    let decode_doc = expanded.as_ref().unwrap_or(&doc);
    let nodes = decode_doc.nodes();
    let decoded = match nodes.len() {
        0 => Err(KdlConfigError::custom(
            "KDL Document",
            "expected a single top-level node, found none",
        )),
        1 => T::decode(&nodes[0], &ctx.with_root_node(&nodes[0], 0)),
        count => Err(KdlConfigError::custom(
            "KDL Document",
            format!("expected a single top-level node, found {count}"),
        )),
    };

    let value = match decoded {
        Ok(value) => value,
        Err(err)
            if matches!(config.root_mode, RootMode::WrapExpectedNode { .. })
                && (matches!(&err.kind, crate::ErrorKind::NodeNameMismatch { .. })
                    || matches!(&err.kind, crate::ErrorKind::Custom(message) if message.starts_with("expected a single top-level node"))) =>
        {
            let RootMode::WrapExpectedNode { name } = &config.root_mode else {
                unreachable!()
            };
            let wrapped_doc = wrap_document(doc, name);
            let wrapped_expanded = expanded.map(|exp| wrap_document(exp, name));
            let node = &wrapped_expanded.as_ref().unwrap_or(&wrapped_doc).nodes()[0];
            let value = T::decode(node, &ctx.with_root_node(node, 0))?;
            return Ok(RoundTripAst {
                value,
                doc: Some(wrapped_doc),
                root_index: 0,
                original: source.text,
                dirty: false,
                config: config.clone(),
                wrap: RootWrap::Wrapped { name: name.clone() },
                expanded_baseline: wrapped_expanded,
                sigil_snapshot,
            });
        }
        Err(err) => return Err(err),
    };
    Ok(RoundTripAst {
        value,
        doc: Some(doc),
        root_index,
        original: source.text,
        dirty: false,
        config: config.clone(),
        wrap,
        expanded_baseline: expanded,
        sigil_snapshot,
    })
}

/// Zero-allocation formatter for `KdlDocument` matching `kdl 6.5.0`'s `Display` output
/// without invoking `KdlIdentifier::fmt` (which clones strings and runs `winnow`).
fn write_kdl_document(out: &mut String, doc: &KdlDocument, indent: usize) {
    if let Some(fmt) = doc.format() {
        out.push_str(&fmt.leading);
    }
    for node in doc.nodes() {
        write_kdl_node(out, node, indent);
    }
    if let Some(fmt) = doc.format() {
        out.push_str(&fmt.trailing);
    }
}

fn write_kdl_ident(out: &mut String, ident: &kdl::KdlIdentifier) {
    if let Some(repr) = ident.repr() {
        out.push_str(repr);
    } else {
        let s = ident.value();
        if crate::LenientIdentifier::is_bare_str(s) {
            out.push_str(s);
        } else {
            let _ = crate::render::write_escaped_string(out, s);
        }
    }
}

fn write_kdl_raw_value(out: &mut String, value: &kdl::KdlValue) {
    use std::fmt::Write;
    match value {
        kdl::KdlValue::Null => out.push_str("#null"),
        kdl::KdlValue::Bool(true) => out.push_str("#true"),
        kdl::KdlValue::Bool(false) => out.push_str("#false"),
        kdl::KdlValue::Integer(n) => {
            let _ = write!(out, "{n}");
        }
        kdl::KdlValue::Float(f) => {
            if f.is_nan() {
                out.push_str("#nan");
            } else if *f == f64::INFINITY {
                out.push_str("#inf");
            } else if *f == f64::NEG_INFINITY {
                out.push_str("#-inf");
            } else {
                let _ = crate::render::write_float(out, *f);
            }
        }
        kdl::KdlValue::String(s) => {
            if crate::LenientIdentifier::is_bare_str(s) {
                out.push_str(s);
            } else {
                let _ = crate::render::write_escaped_string(out, s);
            }
        }
    }
}

fn write_kdl_entry(out: &mut String, entry: &kdl::KdlEntry) {
    let fmt = entry.format();
    if let Some(f) = fmt {
        out.push_str(&f.leading);
    }
    if let Some(name) = entry.name() {
        write_kdl_ident(out, name);
        if let Some(f) = fmt {
            out.push_str(&f.after_key);
            out.push('=');
            out.push_str(&f.after_eq);
        } else {
            out.push('=');
        }
    }
    if let Some(ty) = entry.ty() {
        out.push('(');
        if let Some(f) = fmt {
            out.push_str(&f.before_ty_name);
        }
        write_kdl_ident(out, ty);
        if let Some(f) = fmt {
            out.push_str(&f.after_ty_name);
        }
        out.push(')');
    }
    if let Some(f) = fmt {
        out.push_str(&f.after_ty);
        out.push_str(&f.value_repr);
        out.push_str(&f.trailing);
    } else {
        write_kdl_raw_value(out, entry.value());
    }
}

fn write_kdl_node(out: &mut String, node: &KdlNode, indent: usize) {
    let fmt = node.format();
    if let Some(f) = fmt {
        out.push_str(&f.leading);
    } else {
        for _ in 0..indent {
            out.push(' ');
        }
    }
    if let Some(ty) = node.ty() {
        out.push('(');
        write_kdl_ident(out, ty);
        out.push(')');
    }
    write_kdl_ident(out, node.name());
    let mut space_before_children = true;
    for entry in node.entries() {
        if entry.format().is_none() {
            out.push(' ');
        }
        write_kdl_entry(out, entry);
        space_before_children = entry.format().is_none();
    }
    if let Some(children) = node.children() {
        if let Some(f) = fmt {
            out.push_str(&f.before_children);
        } else if space_before_children {
            out.push(' ');
        }
        out.push('{');
        if children.format().is_none() {
            out.push('\n');
        }
        write_kdl_document(out, children, indent + 4);
        if children.format().is_none() {
            for _ in 0..indent {
                out.push(' ');
            }
        }
        out.push('}');
    }
    if let Some(f) = fmt {
        out.push_str(&f.before_terminator);
        out.push_str(&f.terminator);
        out.push_str(&f.trailing);
    }
}

fn wrap_document(doc: KdlDocument, name: &str) -> KdlDocument {
    let mut node = KdlNode::new(name);
    node.set_children(doc);
    let mut wrapped = KdlDocument::new();
    wrapped.nodes_mut().push(node);
    wrapped
}

/// Parse a typed KDL file into a round-trip AST using default configuration.
pub fn parse_file_roundtrip<T: KdlDecode + KdlUpdate>(
    path: impl AsRef<std::path::Path>,
) -> Result<RoundTripAst<T>, KdlConfigError> {
    parse_file_roundtrip_with_config(path, &ParseConfig::default())
}

/// Parse a typed KDL file into a round-trip AST, snapshotting imported fragments.
pub fn parse_file_roundtrip_with_config<T: KdlDecode + KdlUpdate>(
    path: impl AsRef<std::path::Path>,
    config: &ParseConfig,
) -> Result<RoundTripAst<T>, KdlConfigError> {
    let path = path.as_ref();
    let contents = std::fs::read_to_string(path).map_err(|err| {
        KdlConfigError::custom(
            "KDL file",
            format!("failed to read {}: {err}", path.display()),
        )
    })?;
    parse_roundtrip_with_config_and_origin(&contents, config, Some(path))
}

/// Render only the children of the wrapper node at `root_index`, dedented one
/// level. Round-trip counterpart to [`RootMode::Document`]: the parser
/// internally wrapped a flat document, so render strips that wrapper back out.
fn render_wrapped_body(doc: &KdlDocument, root_index: usize) -> String {
    let Some(node) = doc.nodes().get(root_index) else {
        return doc.to_string();
    };
    let Some(children) = node.children() else {
        return String::new();
    };
    let rendered = children.to_string();
    // `KdlDocument::to_string` for a child block emits each top-level child
    // node on its own line. Strip one indent level so the output matches the
    // original flat-document indentation.
    let mut out = String::with_capacity(rendered.len());
    for line in rendered.lines() {
        let dedented = line.strip_prefix("    ").unwrap_or(line);
        if !dedented.is_empty() || !out.is_empty() {
            out.push_str(dedented);
            out.push('\n');
        }
    }
    let trimmed = out.trim().to_string();
    if trimmed.is_empty() {
        trimmed
    } else {
        trimmed + "\n"
    }
}

fn find_root_index(doc: &KdlDocument, config: &ParseConfig) -> Result<usize, KdlConfigError> {
    let mut root_index = None;
    for (idx, node) in doc.nodes().iter().enumerate() {
        if config.expand_fragments {
            let is_directive = match config.fragment_syntax {
                FragmentSyntax::Sigil => {
                    crate::sigil_fragments::is_sigil_definition(node)
                        || crate::sigil_fragments::is_import_node(node)
                }
                FragmentSyntax::LegacyKeywords => crate::fragments::is_definition_node(node),
            };
            if is_directive {
                continue;
            }
        }
        if root_index.is_some() {
            return Err(KdlConfigError::custom(
                "KDL Document",
                "expected a single top-level node, found multiple",
            ));
        }
        root_index = Some(idx);
    }
    root_index.ok_or_else(|| {
        KdlConfigError::custom(
            "KDL Document",
            "expected a single top-level node, found none",
        )
    })
}

/// Arena-backed format-preserving round-trip handle borrowing the original KDL source `&'a str`.
///
/// Decodes `T` into [`KdlArena`] without cloning the source string or allocating a [`KdlDocument`],
/// allows in-place mutations via [`Self::value_mut`], and serializes formatting-preserving edits
/// via streaming patch directly into a single output buffer.
#[derive(Debug)]
pub struct RoundTripIn<'a, T> {
    value: T,
    original: &'a str,
    dirty: bool,
    config: ParseConfig,
    wrap: RootWrap,
}

impl<'a, T> RoundTripIn<'a, T> {
    #[inline]
    pub fn value(&self) -> &T {
        &self.value
    }

    #[inline]
    pub fn value_mut(&mut self) -> &mut T {
        self.dirty = true;
        &mut self.value
    }

    #[inline]
    pub fn into_inner(self) -> T {
        self.value
    }

    #[inline]
    pub fn original(&self) -> &'a str {
        self.original
    }
}

impl<'a, T: KdlUpdate> RoundTripIn<'a, T> {
    /// Serialize the (possibly mutated) value back into KDL, preserving original comments,
    /// whitespace, and untouched nodes.
    pub fn to_kdl(&mut self) -> Result<String, KdlConfigError> {
        let mut out = String::with_capacity(self.original.len() + 64);
        self.to_kdl_into(&mut out)?;
        Ok(out)
    }

    /// Serialize the (possibly mutated) value into an existing `String` buffer (`out` is cleared
    /// first), performing zero allocations when `out` has sufficient capacity.
    pub fn to_kdl_into(&mut self, out: &mut String) -> Result<(), KdlConfigError> {
        out.clear();
        if !self.dirty {
            out.push_str(self.original);
            return Ok(());
        }
        if T::SUPPORTS_STREAM_PATCH && matches!(self.wrap, RootWrap::Single) {
            let ctx = UpdateContext::new(&self.config);
            if try_stream_patch(self.original, &self.value, &ctx, out)? {
                return Ok(());
            }
            out.clear();
        }
        let raw_doc =
            crate::kdl_parser::parse_document_preserving(self.original, "KDL Document")?;
        let (mut doc, root_index) = match &self.wrap {
            RootWrap::Wrapped { name } => (wrap_document(raw_doc, name), 0),
            RootWrap::Single => {
                let idx = find_root_index(&raw_doc, &self.config)?;
                (raw_doc, idx)
            }
        };
        let ctx = UpdateContext::new(&self.config);
        if let Some(node) = doc.nodes_mut().get_mut(root_index) {
            self.value.update(node, &ctx)?;
        }
        match &self.wrap {
            RootWrap::Single => write_kdl_document(out, &doc, 0),
            RootWrap::Wrapped { .. } => out.push_str(&render_wrapped_body(&doc, root_index)),
        }
        Ok(())
    }
}

/// Parse a KDL string into an arena-backed round-trip handle using default config.
pub fn parse_str_roundtrip_in<'a, T: KdlDecodeIn<'a> + KdlUpdate>(
    arena: &'a KdlArena,
    contents: &'a str,
) -> Result<RoundTripIn<'a, T>, KdlConfigError> {
    parse_str_roundtrip_in_with_config(arena, contents, &ParseConfig::default())
}

/// Parse a KDL string into an arena-backed round-trip handle using the provided config.
pub fn parse_str_roundtrip_in_with_config<'a, T: KdlDecodeIn<'a> + KdlUpdate>(
    arena: &'a KdlArena,
    contents: &'a str,
    config: &ParseConfig,
) -> Result<RoundTripIn<'a, T>, KdlConfigError> {
    let owned_cfg;
    let config = if T::EXPAND_FRAGMENTS || !config.expand_fragments {
        config
    } else {
        owned_cfg = ParseConfig {
            expand_fragments: false,
            ..config.clone()
        };
        &owned_cfg
    };

    match &config.root_mode {
        RootMode::Document { name } => {
            let value = crate::parse_str_in_with_config::<T>(arena, contents, config)?;
            Ok(RoundTripIn {
                value,
                original: contents,
                dirty: false,
                config: config.clone(),
                wrap: RootWrap::Wrapped { name: name.clone() },
            })
        }
        RootMode::Strict => {
            let value = crate::parse_str_in_with_config::<T>(arena, contents, config)?;
            Ok(RoundTripIn {
                value,
                original: contents,
                dirty: false,
                config: config.clone(),
                wrap: RootWrap::Single,
            })
        }
        RootMode::WrapExpectedNode { name } => {
            let mut strict = config.clone();
            strict.root_mode = RootMode::Strict;
            match crate::parse_str_in_with_config::<T>(arena, contents, &strict) {
                Ok(value) => Ok(RoundTripIn {
                    value,
                    original: contents,
                    dirty: false,
                    config: config.clone(),
                    wrap: RootWrap::Single,
                }),
                Err(err)
                    if matches!(&err.kind, crate::ErrorKind::NodeNameMismatch { .. })
                        || matches!(&err.kind, crate::ErrorKind::Custom(message) if message.starts_with("expected a single top-level node")) =>
                {
                    let mut doc_cfg = config.clone();
                    doc_cfg.root_mode = RootMode::Document { name: name.clone() };
                    let value = crate::parse_str_in_with_config::<T>(arena, contents, &doc_cfg)?;
                    Ok(RoundTripIn {
                        value,
                        original: contents,
                        dirty: false,
                        config: config.clone(),
                        wrap: RootWrap::Wrapped { name: name.clone() },
                    })
                }
                Err(err) => Err(err),
            }
        }
    }
}
