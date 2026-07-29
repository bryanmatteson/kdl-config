use crate::{
    DecodeContext, FragmentSyntax, KdlConfigError, KdlDecode, KdlDocument, KdlNode, KdlUpdate,
    ParseConfig, RootMode, Source, UpdateContext,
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
    doc: KdlDocument,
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
}

impl<T: KdlUpdate> RoundTripAst<T> {
    pub fn to_kdl(&mut self) -> Result<String, KdlConfigError> {
        if !self.dirty {
            return Ok(self.original.clone());
        }
        let ctx = UpdateContext::new(&self.config);
        if let Some(node) = self.doc.nodes_mut().get_mut(self.root_index) {
            self.value.update(node, &ctx)?;
        }
        match &self.wrap {
            RootWrap::Single => Ok(self.doc.to_string()),
            RootWrap::Wrapped { .. } => Ok(render_wrapped_body(&self.doc, self.root_index)),
        }
    }

    pub fn to_kdl_fragment_aware(&mut self) -> Result<String, KdlConfigError> {
        if !self.config.expand_fragments {
            return self.to_kdl();
        }
        if !self.dirty {
            return Ok(self.original.clone());
        }

        if self.config.fragment_syntax == FragmentSyntax::Sigil {
            let baseline = self.expanded_baseline.as_ref().ok_or_else(|| {
                KdlConfigError::custom("KDL Document", "missing sigil round-trip baseline")
            })?;
            let snapshot = self.sigil_snapshot.as_ref().ok_or_else(|| {
                KdlConfigError::custom("KDL Document", "missing sigil fragment registry snapshot")
            })?;
            let mut updated = baseline.clone();
            let ctx = UpdateContext::new(&self.config);
            let node = updated.nodes_mut().first_mut().ok_or_else(|| {
                KdlConfigError::custom("KDL Document", "failed to locate round-trip root")
            })?;
            self.value.update(node, &ctx)?;
            let mut result = self.doc.clone();
            crate::sigil_fragments::apply_sigil_roundtrip_updates(
                &mut result,
                baseline,
                &updated,
                snapshot,
            )?;
            self.doc = result.clone();
            return match &self.wrap {
                RootWrap::Single => Ok(result.to_string()),
                RootWrap::Wrapped { .. } => Ok(render_wrapped_body(&result, self.root_index)),
            };
        }

        let source = Source::new(self.original.clone());
        let mut expanded = self.doc.clone();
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
        self.doc = result.clone();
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
    let mut effective_config = config.clone();
    effective_config.expand_fragments &= T::EXPAND_FRAGMENTS;
    let config = &effective_config;
    let raw_doc: KdlDocument = contents.parse().map_err(|e: kdl::KdlError| {
        let error = KdlConfigError::from_kdl_parse_error("KDL Document", e);
        match origin {
            Some(path) => error.with_source_path(path),
            None => error,
        }
    })?;
    let source = origin.map_or_else(
        || Source::new(contents.to_string()),
        |path| Source::with_path(contents.to_string(), path),
    );
    let mut expanded = raw_doc.clone();
    let mut sigil_snapshot = None;
    if config.expand_fragments {
        match config.fragment_syntax {
            FragmentSyntax::Sigil => {
                let (_, snapshot) = crate::sigil_fragments::expand_sigil_fragments_with_snapshot(
                    &mut expanded,
                    Some(&source),
                    origin,
                )?;
                sigil_snapshot = Some(snapshot);
            }
            FragmentSyntax::LegacyKeywords => {
                crate::fragments::expand_fragments(&mut expanded, Some(&source))?;
            }
        }
    }

    let (doc, expanded, wrap, root_index) = match &config.root_mode {
        RootMode::Document { name } => (
            wrap_document(raw_doc, name),
            wrap_document(expanded, name),
            RootWrap::Wrapped { name: name.clone() },
            0,
        ),
        _ => {
            let root_index = find_root_index(&raw_doc, config)?;
            (raw_doc, expanded, RootWrap::Single, root_index)
        }
    };

    let ctx = DecodeContext::new(config, Some(&source));
    let nodes = expanded.nodes();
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
            let wrapped_expanded = wrap_document(expanded, name);
            let node = &wrapped_expanded.nodes()[0];
            let value = T::decode(node, &ctx.with_root_node(node, 0))?;
            return Ok(RoundTripAst {
                value,
                doc: wrapped_doc,
                root_index: 0,
                original: contents.to_string(),
                dirty: false,
                config: config.clone(),
                wrap: RootWrap::Wrapped { name: name.clone() },
                expanded_baseline: config.expand_fragments.then_some(wrapped_expanded),
                sigil_snapshot,
            });
        }
        Err(err) => return Err(err),
    };
    Ok(RoundTripAst {
        value,
        doc,
        root_index,
        original: contents.to_string(),
        dirty: false,
        config: config.clone(),
        wrap,
        expanded_baseline: config.expand_fragments.then_some(expanded),
        sigil_snapshot,
    })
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
