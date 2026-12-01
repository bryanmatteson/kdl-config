//! Zero-copy arena-backed KDL v2 DOM and zero-allocation decode context.
//!
//! Used internally by [`crate::parse_str`] / [`crate::parse_file`] to decode
//! KDL v2 documents into typed Rust structs without constructing an
//! intermediate [`kdl::KdlDocument`] or allocating per-node [`NodePath`]
//! `Arc`s on the happy path.

use std::borrow::Cow;
use std::collections::BTreeMap;
use std::path::Path;

use kdl::{KdlDocument, KdlEntry, KdlEntryFormat, KdlIdentifier, KdlNode, KdlValue};

use crate::config::{FlagStyle, ParseConfig};
use crate::context::{DecodeContext, LineIndex, Source};
use crate::error::{KdlConfigError, NodeLocation};
use crate::helpers::Claims;
use crate::node_path::NodePath;
use crate::types::{Modifier, Value};

pub use crate::kdl_parser::{
    PatchCursor, PatchEntry, PatchNodeHeader, StreamCursor, StreamNodeHeader,
};

pub(crate) const ENTRY_FLAG_NAME_QUOTED_OR_RAW: u8 = 1 << 0;
pub(crate) const ENTRY_FLAG_VAL_QUOTED_OR_RAW: u8 = 1 << 1;
pub(crate) const ENTRY_FLAG_HAS_TY: u8 = 1 << 2;

pub(crate) const NODE_FLAG_NAME_QUOTED_OR_RAW: u8 = 1 << 0;
pub(crate) const NODE_FLAG_HAS_TY: u8 = 1 << 1;
pub(crate) const NODE_FLAG_HAS_CHILDREN_BLOCK: u8 = 1 << 2;

/// Borrowed KDL v2 scalar value inside a [`FastDoc`].
#[derive(Debug, Clone, PartialEq)]
pub enum FastValue<'a> {
    String(Cow<'a, str>),
    Int(i128),
    Float(f64),
    Bool(bool),
    Null,
}

impl<'a> FastValue<'a> {
    #[inline]
    pub fn type_name(&self) -> &'static str {
        match self {
            Self::Null => "null",
            Self::Bool(_) => "bool",
            Self::Int(_) => "int",
            Self::Float(_) => "float",
            Self::String(_) => "string",
        }
    }

    #[inline]
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Self::String(s) => Some(s.as_ref()),
            _ => None,
        }
    }

    #[inline]
    pub fn as_bool(&self) -> Option<bool> {
        match self {
            Self::Bool(b) => Some(*b),
            _ => None,
        }
    }

    #[inline]
    pub fn is_null(&self) -> bool {
        matches!(self, Self::Null)
    }

    #[inline]
    pub fn to_kdl_value(&self) -> KdlValue {
        match self {
            Self::String(s) => KdlValue::String(s.as_ref().to_owned()),
            Self::Int(n) => KdlValue::Integer(*n),
            Self::Float(f) => KdlValue::Float(*f),
            Self::Bool(b) => KdlValue::Bool(*b),
            Self::Null => KdlValue::Null,
        }
    }

    #[inline]
    pub fn to_value(&self) -> Value {
        match self {
            Self::String(s) => Value::String(crate::KdlStr::from(s.as_ref())),
            Self::Int(n) => Value::Int(*n),
            Self::Float(f) => Value::Float(*f),
            Self::Bool(b) => Value::Bool(*b),
            Self::Null => Value::Null,
        }
    }
}

/// A single entry (positional argument or keyed property) stored contiguously in [`FastDoc`].
#[derive(Debug, Clone)]
pub struct FastEntry<'a> {
    pub name: Option<Cow<'a, str>>,
    pub value: FastValue<'a>,
    pub start: u32,
    pub len: u32,
    pub flags: u8,
}

impl<'a> FastEntry<'a> {
    #[inline]
    pub fn name_str(&self) -> Option<&str> {
        self.name.as_deref()
    }

    #[inline]
    pub fn value(&self) -> &FastValue<'a> {
        &self.value
    }

    #[inline]
    pub fn span_offset(&self) -> usize {
        self.start as usize
    }
}

/// A single KDL node stored in [`FastDoc`]'s flat node arena.
#[derive(Debug, Clone)]
pub struct FastNode<'a> {
    pub name: Cow<'a, str>,
    pub entries_start: u32,
    pub entries_len: u32,
    pub children_start: u32,
    pub children_len: u32,
    pub start: u32,
    pub len: u32,
    pub flags: u8,
}

/// Flat, arena-backed KDL v2 document borrowing unmodified slices from `source`.
pub struct FastDoc<'a> {
    pub source: &'a str,
    pub nodes: Vec<FastNode<'a>>,
    pub entries: Vec<FastEntry<'a>>,
    pub child_indices: Vec<u32>,
    pub root_start: u32,
    pub root_len: u32,
    /// True if any unquoted node starts with `&` / equals `@import`, or any unquoted positional
    /// string starts with `*` (no false positives from comments or quoted strings).
    pub has_sigils: bool,
    /// Sparse `(node_idx, type_annotation)` side table (empty when no node has `(type)`).
    pub node_tys: Vec<(u32, Cow<'a, str>)>,
    /// Sparse `(entry_idx, type_annotation)` side table (empty when no entry has `(type)`).
    pub entry_tys: Vec<(u32, Cow<'a, str>)>,
    /// Sparse `(node_idx, (start, len))` for quoted/raw node name reprs.
    pub node_name_reprs: Vec<(u32, (u32, u32))>,
    /// Sparse `(entry_idx, (start, len))` for quoted/raw entry key reprs.
    pub entry_name_reprs: Vec<(u32, (u32, u32))>,
    /// Sparse `(entry_idx, (start, len))` for quoted/raw entry value reprs.
    pub entry_val_reprs: Vec<(u32, (u32, u32))>,
}

impl<'a> FastDoc<'a> {
    #[inline]
    pub fn root_indices(&self) -> &[u32] {
        let start = self.root_start as usize;
        let end = start + self.root_len as usize;
        &self.child_indices[start..end]
    }

    #[inline]
    pub fn root_len(&self) -> usize {
        self.root_len as usize
    }

    #[inline]
    pub fn node(&self, idx: u32) -> FastNodeRef<'a, '_> {
        FastNodeRef { doc: self, idx }
    }

    /// Wrap the current root nodes in a synthetic parent node without cloning any child nodes.
    pub fn wrap_root(&mut self, name: &str) -> u32 {
        let idx = self.nodes.len() as u32;
        self.nodes.push(FastNode {
            name: Cow::Owned(name.to_owned()),
            entries_start: 0,
            entries_len: 0,
            children_start: self.root_start,
            children_len: self.root_len,
            start: 0,
            len: self.source.len() as u32,
            flags: NODE_FLAG_HAS_CHILDREN_BLOCK,
        });
        let new_root_start = self.child_indices.len() as u32;
        self.child_indices.push(idx);
        self.root_start = new_root_start;
        self.root_len = 1;
        idx
    }

    /// Fast in-arena expansion for simple local sigil fragments (`&name target ...` + `*name`).
    ///
    /// Returns `true` when expansion succeeded in-place inside the arena (zero `KdlNode` clones).
    /// Returns `false` for `@import`, errors, modifiers, nested definitions, chained splats, or
    /// any edge case so the caller falls back to full `sigil_fragments::expand_sigil_fragments`.
    pub fn try_expand_local_sigils(&mut self) -> bool {
        #[derive(Clone, Copy)]
        struct DefInfo {
            target_entry: u32,
            def_node: u32,
            entries_start: u32,
            entries_len: u32,
            children_start: u32,
            children_len: u32,
        }

        let roots: Vec<u32> = self.root_indices().to_vec();
        let mut def_list: Vec<DefInfo> = Vec::new();
        let mut kept_roots: Vec<u32> = Vec::with_capacity(roots.len());

        // Pass 1: validate and collect top-level `&name target ...` definitions.
        for &idx in &roots {
            let n = &self.nodes[idx as usize];
            let unquoted = (n.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) == 0;
            let raw = n.name.as_ref();
            if unquoted && raw == "@import" {
                return false;
            }
            if unquoted && let Some(frag_name) = raw.strip_prefix('&') {
                if frag_name.is_empty() || n.entries_len == 0 {
                    return false;
                }
                let e_start = n.entries_start as usize;
                let e_end = e_start + n.entries_len as usize;
                let first = &self.entries[e_start];
                if first.name.is_some() {
                    return false;
                }
                let FastValue::String(ref target) = first.value else {
                    return false;
                };
                for e in &self.entries[e_start + 1..e_end] {
                    if e.name.is_none()
                        && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                        && matches!(&e.value, FastValue::String(s) if s.starts_with('*'))
                    {
                        return false;
                    }
                }
                let c_start = n.children_start as usize;
                let c_end = c_start + n.children_len as usize;
                for &c_idx in &self.child_indices[c_start..c_end] {
                    let cn = &self.nodes[c_idx as usize];
                    if (cn.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) == 0
                        && matches!(
                            cn.name.as_bytes().first().copied(),
                            Some(b'+' | b'-' | b'!' | b'~' | b'&' | b'@')
                        )
                    {
                        return false;
                    }
                    if cn.children_len > 0 {
                        return false;
                    }
                    let ce_s = cn.entries_start as usize;
                    let ce_e = ce_s + cn.entries_len as usize;
                    for ce in &self.entries[ce_s..ce_e] {
                        if ce.name.is_none()
                            && (ce.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                            && matches!(&ce.value, FastValue::String(s) if s.starts_with('*'))
                        {
                            return false;
                        }
                    }
                }
                for existing in &def_list {
                    let other_name = &self.nodes[existing.def_node as usize].name[1..];
                    let FastValue::String(ref other_target) =
                        self.entries[existing.target_entry as usize].value
                    else {
                        return false;
                    };
                    if other_name == frag_name && other_target.as_ref() == target.as_ref() {
                        return false;
                    }
                }
                def_list.push(DefInfo {
                    target_entry: n.entries_start,
                    def_node: idx,
                    entries_start: (e_start + 1) as u32,
                    entries_len: (e_end - (e_start + 1)) as u32,
                    children_start: n.children_start,
                    children_len: n.children_len,
                });
            } else {
                kept_roots.push(idx);
            }
        }

        fn expand_node_rec<'a>(
            doc: &mut FastDoc<'a>,
            node_idx: u32,
            def_list: &[DefInfo],
            entry_scratch: &mut Vec<FastEntry<'a>>,
            child_scratch: &mut Vec<u32>,
            matched_defs: &mut Vec<DefInfo>,
        ) -> bool {
            let n = &doc.nodes[node_idx as usize];
            if (n.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) == 0
                && (n.name.starts_with('&') || n.name.as_ref() == "@import")
            {
                return false;
            }
            let e_start = n.entries_start as usize;
            let e_end = e_start + n.entries_len as usize;
            let c_start = n.children_start as usize;
            let c_end = c_start + n.children_len as usize;

            let mut has_splat = false;
            for e in &doc.entries[e_start..e_end] {
                if e.name.is_none()
                    && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                    && matches!(&e.value, FastValue::String(s) if s.starts_with('*'))
                {
                    has_splat = true;
                    break;
                }
            }

            if has_splat {
                if (n.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) == 0
                    && matches!(
                        n.name.as_bytes().first().copied(),
                        Some(b'+' | b'-' | b'!' | b'~')
                    )
                {
                    return false;
                }
                for &ci in &doc.child_indices[c_start..c_end] {
                    let cn = &doc.nodes[ci as usize];
                    if (cn.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) == 0
                        && matches!(
                            cn.name.as_bytes().first().copied(),
                            Some(b'+' | b'-' | b'!' | b'~')
                        )
                    {
                        return false;
                    }
                }

                matched_defs.clear();
                for e_idx in e_start..e_end {
                    let e = &doc.entries[e_idx];
                    if e.name.is_none()
                        && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                        && let FastValue::String(ref s) = e.value
                        && let Some(splat_name) = s.strip_prefix('*')
                    {
                        let target_name = doc.nodes[node_idx as usize].name.as_ref();
                        let mut found = None;
                        for info in def_list {
                            let d_name = &doc.nodes[info.def_node as usize].name[1..];
                            let FastValue::String(ref d_target) =
                                doc.entries[info.target_entry as usize].value
                            else {
                                return false;
                            };
                            if d_name == splat_name && d_target.as_ref() == target_name {
                                found = Some(*info);
                                break;
                            }
                        }
                        let Some(info) = found else {
                            return false;
                        };
                        matched_defs.push(info);
                    }
                }

                // Merge fragment entries + local non-splat entries (zero String clones!).
                entry_scratch.clear();
                for info in matched_defs.iter() {
                    let ds = info.entries_start as usize;
                    let de = ds + info.entries_len as usize;
                    for i in ds..de {
                        let fe = doc.entries[i].clone();
                        if let Some(ref k) = fe.name {
                            entry_scratch
                                .retain(|existing| existing.name.as_deref() != Some(k.as_ref()));
                        }
                        entry_scratch.push(fe);
                    }
                }
                for i in e_start..e_end {
                    let le = &doc.entries[i];
                    if le.name.is_none()
                        && (le.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                        && matches!(&le.value, FastValue::String(s) if s.starts_with('*'))
                    {
                        continue;
                    }
                    let le = le.clone();
                    if let Some(ref k) = le.name {
                        entry_scratch
                            .retain(|existing| existing.name.as_deref() != Some(k.as_ref()));
                    }
                    entry_scratch.push(le);
                }

                let new_e_start = doc.entries.len() as u32;
                let new_e_len = entry_scratch.len() as u32;
                doc.entries.append(entry_scratch);

                // Share fragment children by copying u32 node indices (zero child cloning!).
                child_scratch.clear();
                for info in matched_defs.iter() {
                    let cs = info.children_start as usize;
                    let ce = cs + info.children_len as usize;
                    child_scratch.extend_from_slice(&doc.child_indices[cs..ce]);
                }
                child_scratch.extend_from_slice(&doc.child_indices[c_start..c_end]);
                let new_c_start = doc.child_indices.len() as u32;
                let new_c_len = child_scratch.len() as u32;
                doc.child_indices.extend_from_slice(child_scratch);

                let n_mut = &mut doc.nodes[node_idx as usize];
                n_mut.entries_start = new_e_start;
                n_mut.entries_len = new_e_len;
                n_mut.children_start = new_c_start;
                n_mut.children_len = new_c_len;
                if new_c_len > 0 {
                    n_mut.flags |= NODE_FLAG_HAS_CHILDREN_BLOCK;
                }
            }

            if c_end > c_start {
                for offset in 0..(c_end - c_start) {
                    let ci = doc.child_indices[c_start + offset];
                    if !expand_node_rec(
                        doc,
                        ci,
                        def_list,
                        entry_scratch,
                        child_scratch,
                        matched_defs,
                    ) {
                        return false;
                    }
                }
            }
            true
        }

        let mut entry_scratch: Vec<FastEntry<'a>> = Vec::with_capacity(16);
        let mut child_scratch: Vec<u32> = Vec::with_capacity(8);
        let mut matched_defs: Vec<DefInfo> = Vec::with_capacity(4);
        for &idx in &kept_roots {
            if !expand_node_rec(
                self,
                idx,
                &def_list,
                &mut entry_scratch,
                &mut child_scratch,
                &mut matched_defs,
            ) {
                return false;
            }
        }

        let new_root_start = self.child_indices.len() as u32;
        self.child_indices.extend_from_slice(&kept_roots);
        self.root_start = new_root_start;
        self.root_len = kept_roots.len() as u32;
        self.has_sigils = false;
        true
    }

    /// Materialize a single node subtree into a [`KdlNode`] on demand (for fallback decode or
    /// `#[kdl(rest_children)]`).
    pub fn to_kdl_node(&self, idx: u32) -> KdlNode {
        let n = &self.nodes[idx as usize];
        let mut name_ident = KdlIdentifier::from(n.name.as_ref().to_owned());
        if (n.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) != 0
            && let Ok(pos) = self.node_name_reprs.binary_search_by_key(&idx, |(k, _)| *k)
        {
            let (s, l) = self.node_name_reprs[pos].1;
            name_ident.set_span((s as usize, l as usize));
            name_ident.set_repr(&self.source[s as usize..(s + l) as usize]);
        }
        let mut node = KdlNode::new(name_ident);
        node.set_span((n.start as usize, n.len as usize));

        if (n.flags & NODE_FLAG_HAS_TY) != 0
            && let Ok(pos) = self.node_tys.binary_search_by_key(&idx, |(k, _)| *k)
        {
            node.set_ty(KdlIdentifier::from(self.node_tys[pos].1.as_ref().to_owned()));
        }

        let e_start = n.entries_start as usize;
        let e_end = e_start + n.entries_len as usize;
        if e_end > e_start {
            let entries_out = node.entries_mut();
            entries_out.reserve(e_end - e_start);
            for (offset, e) in self.entries[e_start..e_end].iter().enumerate() {
                let entry_idx = (e_start + offset) as u32;
                let kdl_val = e.value.to_kdl_value();
                let mut entry = if let Some(ref key) = e.name {
                    let mut key_ident = KdlIdentifier::from(key.as_ref().to_owned());
                    if (e.flags & ENTRY_FLAG_NAME_QUOTED_OR_RAW) != 0
                        && let Ok(pos) = self
                            .entry_name_reprs
                            .binary_search_by_key(&entry_idx, |(k, _)| *k)
                    {
                        let (s, l) = self.entry_name_reprs[pos].1;
                        key_ident.set_span((s as usize, l as usize));
                        key_ident.set_repr(&self.source[s as usize..(s + l) as usize]);
                    }
                    KdlEntry::new_prop(key_ident, kdl_val)
                } else {
                    KdlEntry::new(kdl_val)
                };
                entry.set_span((e.start as usize, e.len as usize));
                if (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) != 0
                    && let Ok(pos) = self
                        .entry_val_reprs
                        .binary_search_by_key(&entry_idx, |(k, _)| *k)
                {
                    let (s, l) = self.entry_val_reprs[pos].1;
                    entry.set_format(KdlEntryFormat {
                        value_repr: self.source[s as usize..(s + l) as usize].to_owned(),
                        leading: " ".to_owned(),
                        ..Default::default()
                    });
                }
                if (e.flags & ENTRY_FLAG_HAS_TY) != 0
                    && let Ok(pos) = self.entry_tys.binary_search_by_key(&entry_idx, |(k, _)| *k)
                {
                    entry.set_ty(KdlIdentifier::from(
                        self.entry_tys[pos].1.as_ref().to_owned(),
                    ));
                }
                entries_out.push(entry);
            }
        }

        if (n.flags & NODE_FLAG_HAS_CHILDREN_BLOCK) != 0 || n.children_len > 0 {
            let c_start = n.children_start as usize;
            let c_end = c_start + n.children_len as usize;
            let mut child_doc = KdlDocument::new();
            let out_children = child_doc.nodes_mut();
            out_children.reserve(c_end - c_start);
            for &child_idx in &self.child_indices[c_start..c_end] {
                out_children.push(self.to_kdl_node(child_idx));
            }
            node.set_children(child_doc);
        }

        node
    }

    /// Convert the entire [`FastDoc`] into a [`KdlDocument`].
    pub fn to_kdl_document(&self) -> KdlDocument {
        let mut doc = KdlDocument::new();
        let roots = self.root_indices();
        let out = doc.nodes_mut();
        out.reserve(roots.len());
        for &idx in roots {
            out.push(self.to_kdl_node(idx));
        }
        doc.set_span((0, self.source.len()));
        doc
    }
}

/// Lightweight `Copy` handle to a node inside a [`FastDoc`].
#[derive(Clone, Copy)]
pub struct FastNodeRef<'a, 'doc> {
    pub doc: &'doc FastDoc<'a>,
    pub idx: u32,
}

impl<'a, 'doc> FastNodeRef<'a, 'doc> {
    #[inline]
    pub fn node(&self) -> &'doc FastNode<'a> {
        &self.doc.nodes[self.idx as usize]
    }

    #[inline]
    pub fn raw_name(&self) -> &'doc str {
        self.node().name.as_ref()
    }

    #[inline]
    pub fn is_name_quoted_or_raw(&self) -> bool {
        (self.node().flags & NODE_FLAG_NAME_QUOTED_OR_RAW) != 0
    }

    #[inline]
    pub fn modifier(&self) -> Modifier {
        let n = self.node();
        if (n.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) != 0 {
            return Modifier::Inherit;
        }
        match n.name.as_bytes().first().copied() {
            Some(b'+') => Modifier::Append,
            Some(b'-') => Modifier::Remove,
            Some(b'!') => Modifier::Replace,
            Some(b'~') => Modifier::Flatten,
            _ => Modifier::Inherit,
        }
    }

    #[inline]
    pub fn base_name(&self) -> &'doc str {
        let n = self.node();
        let raw = n.name.as_ref();
        if (n.flags & NODE_FLAG_NAME_QUOTED_OR_RAW) != 0 {
            return raw;
        }
        match raw.as_bytes().first().copied() {
            Some(b'+' | b'-' | b'!' | b'~') => &raw[1..],
            _ => raw,
        }
    }

    #[inline]
    pub fn name_str(&self) -> &'doc str {
        self.base_name()
    }

    #[inline]
    pub fn span_offset(&self) -> usize {
        self.node().start as usize
    }

    #[inline]
    pub fn entries(&self) -> &'doc [FastEntry<'a>] {
        let n = self.node();
        let start = n.entries_start as usize;
        let end = start + n.entries_len as usize;
        &self.doc.entries[start..end]
    }

    #[inline]
    pub fn arg(&self, index: usize) -> Option<&'doc FastValue<'a>> {
        let mut seen = 0usize;
        for entry in self.entries() {
            if entry.name.is_none() {
                if seen == index {
                    return Some(&entry.value);
                }
                seen += 1;
            }
        }
        None
    }

    #[inline]
    pub fn arg_entry(&self, index: usize) -> Option<&'doc FastEntry<'a>> {
        let mut seen = 0usize;
        for entry in self.entries() {
            if entry.name.is_none() {
                if seen == index {
                    return Some(entry);
                }
                seen += 1;
            }
        }
        None
    }

    #[inline]
    pub fn arg_count(&self) -> usize {
        self.entries().iter().filter(|e| e.name.is_none()).count()
    }

    #[inline]
    pub fn has_named_entries(&self) -> bool {
        self.entries().iter().any(|e| e.name.is_some())
    }

    #[inline]
    pub fn child_indices(&self) -> &'doc [u32] {
        let n = self.node();
        let start = n.children_start as usize;
        let end = start + n.children_len as usize;
        &self.doc.child_indices[start..end]
    }

    #[inline]
    pub fn child_count(&self) -> usize {
        self.node().children_len as usize
    }

    #[inline]
    pub fn has_children(&self) -> bool {
        self.node().children_len > 0
    }

    #[inline]
    pub fn child(&self, child_idx: u32) -> FastNodeRef<'a, 'doc> {
        FastNodeRef {
            doc: self.doc,
            idx: child_idx,
        }
    }

    #[inline]
    pub fn to_kdl_node(&self) -> KdlNode {
        self.doc.to_kdl_node(self.idx)
    }
}

/// Stack-linked path frame used by [`FastDecodeContext`] (zero heap allocations).
#[derive(Clone, Copy)]
pub struct FastPathFrame<'a> {
    pub parent: Option<&'a FastPathFrame<'a>>,
    pub name: &'a str,
    pub index: usize,
}

/// Zero-allocation decode context for [`crate::KdlDecode::decode_fast`].
#[derive(Clone, Copy)]
pub struct FastDecodeContext<'a> {
    pub config: &'a ParseConfig,
    pub source: &'a str,
    pub source_path: Option<&'a Path>,
    pub path: Option<&'a FastPathFrame<'a>>,
    pub allow_any_name: bool,
}

impl<'a> FastDecodeContext<'a> {
    #[inline]
    pub fn new(config: &'a ParseConfig, source: &'a str, source_path: Option<&'a Path>) -> Self {
        Self {
            config,
            source,
            source_path,
            path: None,
            allow_any_name: false,
        }
    }

    #[inline]
    pub fn with_frame(&self, frame: &'a FastPathFrame<'a>) -> Self {
        Self {
            config: self.config,
            source: self.source,
            source_path: self.source_path,
            path: Some(frame),
            allow_any_name: false,
        }
    }

    #[inline]
    pub fn with_any_name(&self) -> Self {
        Self {
            allow_any_name: true,
            ..*self
        }
    }

    /// Materialize the stack-linked path into a [`NodePath`] (called only on error or fallback).
    pub fn materialize_path(&self) -> Option<NodePath> {
        let mut frames = Vec::new();
        let mut cur = self.path;
        while let Some(frame) = cur {
            frames.push((frame.name, frame.index));
            cur = frame.parent;
        }
        if frames.is_empty() {
            return None;
        }
        frames.reverse();
        let mut iter = frames.into_iter();
        let (root_name, root_idx) = iter.next().unwrap();
        let mut path = NodePath::root(root_name, root_idx);
        for (name, idx) in iter {
            path = path.child(name, idx);
        }
        Some(path)
    }

    /// Compute a [`NodeLocation`] for `offset` on demand (called only on error).
    #[cold]
    pub fn location(&self, offset: usize) -> NodeLocation {
        let index = LineIndex::new(self.source);
        let mut loc = index.location(offset);
        if let Some(path) = self.source_path {
            loc.source = Some(path.to_path_buf());
        }
        loc
    }

    /// Attach materialized path and source location to an error (cold path).
    #[cold]
    pub fn enrich_error(&self, mut err: KdlConfigError, offset: usize) -> KdlConfigError {
        if err.node_path.is_none()
            && let Some(path) = self.materialize_path()
        {
            err.node_path = Some(path);
        }
        if err.location.is_none() {
            err.location = Some(self.location(offset));
        }
        err
    }

    /// Fallback helper: materialize a full [`KdlNode`], [`Source`], and [`DecodeContext`] and
    /// invoke `T::decode`.
    #[cold]
    pub fn decode_via_kdl_node<T: crate::KdlDecode>(
        &self,
        node: FastNodeRef<'_, '_>,
    ) -> Result<T, KdlConfigError> {
        let kdl_node = node.to_kdl_node();
        let root_kdl = node
            .doc
            .root_indices()
            .first()
            .map(|&root_idx| node.doc.to_kdl_node(root_idx));
        let source = match self.source_path {
            Some(path) => Source::with_path(self.source.to_owned(), path),
            None => Source::new(self.source.to_owned()),
        };
        let mut ctx = DecodeContext::new(self.config, Some(&source));
        ctx.root = root_kdl.as_ref();
        ctx.root_path = node
            .doc
            .root_indices()
            .first()
            .map(|&root_idx| NodePath::root(node.doc.node(root_idx).name_str(), 0));
        ctx.path = self.materialize_path();
        ctx.allow_any_name = self.allow_any_name;
        T::decode(&kdl_node, &ctx)
    }

    /// Fallback helper for streaming decode: invoke `T::decode` on an already-materialized
    /// [`KdlNode`], reconstructing root context lazily from `self.source` if needed.
    #[cold]
    pub fn decode_via_kdl_node_owned<T: crate::KdlDecode>(
        &self,
        kdl_node: &KdlNode,
    ) -> Result<T, KdlConfigError> {
        let root_doc = crate::kdl_parser::parse_document(self.source, "KDL Document").ok();
        let root_kdl = root_doc
            .as_ref()
            .and_then(|doc| doc.nodes().first());
        let source = match self.source_path {
            Some(path) => Source::with_path(self.source.to_owned(), path),
            None => Source::new(self.source.to_owned()),
        };
        let mut ctx = DecodeContext::new(self.config, Some(&source));
        ctx.root = root_kdl;
        ctx.root_path = root_kdl.map(|n| {
            use crate::node_ext::KdlNodeExt as _;
            NodePath::root(n.name_str(), 0)
        });
        ctx.path = self.materialize_path();
        ctx.allow_any_name = self.allow_any_name;
        T::decode(kdl_node, &ctx)
    }
}

/// Zero-allocation decode context wrapping a [`DecodeContext`] with a stack-linked
/// [`FastPathFrame`] chain for `&KdlNode` decoding (`KdlDecode::decode_kdl_lazy`).
#[derive(Clone, Copy)]
pub struct KdlLazyContext<'a> {
    pub base: &'a DecodeContext<'a>,
    pub frame: Option<&'a FastPathFrame<'a>>,
    pub allow_any_name: bool,
}

impl<'a> KdlLazyContext<'a> {
    #[inline]
    pub fn new(base: &'a DecodeContext<'a>) -> Self {
        Self {
            base,
            frame: None,
            allow_any_name: base.allow_any_name,
        }
    }

    #[inline]
    pub fn config(&self) -> &'a ParseConfig {
        self.base.config
    }

    #[inline]
    pub fn with_frame(&self, frame: &'a FastPathFrame<'a>) -> Self {
        Self {
            base: self.base,
            frame: Some(frame),
            allow_any_name: false,
        }
    }

    #[inline]
    pub fn with_any_name(&self) -> Self {
        Self {
            allow_any_name: true,
            ..*self
        }
    }

    #[cold]
    pub fn materialize_path(&self) -> Option<NodePath> {
        let mut frames = Vec::new();
        let mut cur = self.frame;
        while let Some(f) = cur {
            frames.push((f.name, f.index));
            cur = f.parent;
        }
        frames.reverse();
        let mut path = self.base.path.clone();
        for (name, idx) in frames {
            path = match path {
                Some(p) => Some(p.child(name, idx)),
                None => Some(NodePath::root(name, idx)),
            };
        }
        path
    }

    #[cold]
    pub fn enrich_error(&self, err: KdlConfigError, node: &KdlNode) -> KdlConfigError {
        let path = self.materialize_path();
        err.with_node_context(self.base.source, path.as_ref(), node)
    }

    #[cold]
    pub fn decode_via_materialized<T: crate::KdlDecode>(
        &self,
        node: &KdlNode,
    ) -> Result<T, KdlConfigError> {
        let mut ctx = DecodeContext::new(self.base.config, self.base.source);
        ctx.root = self.base.root;
        ctx.root_path = self.base.root_path.clone();
        ctx.path = self.materialize_path();
        ctx.allow_any_name = self.allow_any_name;
        T::decode(node, &ctx)
    }
}

/// Fast-path claim helper for `&KdlNode` matching `fast_claim_attr_on`.
#[inline]
pub fn kdl_claim_attr_on(claims: &mut Claims, node: &KdlNode, key: &str) {
    for (idx, entry) in node.entries().iter().enumerate() {
        if entry.name().is_some_and(|n| n.value() == key) {
            claims.claim_entry(idx);
        }
    }
}

/// Stack-allocated flag accumulator for single-pass entry scanning in `decode_fast`.
#[derive(Default)]
pub struct FastFlagAcc {
    pos_bits: u128,
    pos_overflow: Vec<usize>,
    neg_bits: u128,
    neg_overflow: Vec<usize>,
    invalid_style: bool,
}

impl FastFlagAcc {
    #[inline]
    pub fn new() -> Self {
        Self::default()
    }

    #[inline]
    pub fn feed(
        &mut self,
        token: &str,
        arg_index: usize,
        key: &str,
        style: FlagStyle,
        custom_pos: Option<&str>,
        custom_neg: Option<&str>,
    ) {
        let matched = if let (Some(pos), Some(neg)) = (custom_pos, custom_neg) {
            if token == pos {
                Some(true)
            } else if token == neg {
                Some(false)
            } else {
                None
            }
        } else {
            let vn_pos = token == key;
            let vn_neg = !vn_pos && token.strip_prefix("no-") == Some(key);
            let ww_pos = !vn_pos && !vn_neg && token.strip_prefix("with-") == Some(key);
            let ww_neg =
                !vn_pos && !vn_neg && !ww_pos && token.strip_prefix("without-") == Some(key);

            match style {
                FlagStyle::ValueNo => {
                    if ww_pos || ww_neg {
                        self.invalid_style = true;
                        None
                    } else if vn_pos {
                        Some(true)
                    } else if vn_neg {
                        Some(false)
                    } else {
                        None
                    }
                }
                FlagStyle::WithWithout => {
                    if vn_pos || vn_neg {
                        self.invalid_style = true;
                        None
                    } else if ww_pos {
                        Some(true)
                    } else if ww_neg {
                        Some(false)
                    } else {
                        None
                    }
                }
                FlagStyle::Both => {
                    if vn_pos || ww_pos {
                        Some(true)
                    } else if vn_neg || ww_neg {
                        Some(false)
                    } else {
                        None
                    }
                }
            }
        };

        match matched {
            Some(true) => {
                if arg_index < 128 {
                    self.pos_bits |= 1u128 << arg_index;
                } else {
                    self.pos_overflow.push(arg_index);
                }
            }
            Some(false) => {
                if arg_index < 128 {
                    self.neg_bits |= 1u128 << arg_index;
                } else {
                    self.neg_overflow.push(arg_index);
                }
            }
            None => {}
        }
    }

    #[inline]
    pub fn finish(
        self,
        key: &str,
        style: FlagStyle,
        custom_pos: Option<&str>,
        custom_neg: Option<&str>,
        struct_name: &str,
        field_name: &str,
    ) -> Result<Option<FastFlagMatch>, KdlConfigError> {
        if self.invalid_style {
            return Err(KdlConfigError::incompatible_placement(
                struct_name,
                field_name,
                "flag token is not valid for the configured flag style",
            ));
        }
        let has_pos = self.pos_bits != 0 || !self.pos_overflow.is_empty();
        let has_neg = self.neg_bits != 0 || !self.neg_overflow.is_empty();
        match (has_pos, has_neg) {
            (true, true) => {
                let (pos, neg) = if let (Some(p), Some(n)) = (custom_pos, custom_neg) {
                    (p.to_owned(), n.to_owned())
                } else {
                    crate::helpers::flag_names_for_key(key, style)
                };
                Err(KdlConfigError::conflicting_flags(
                    struct_name,
                    field_name,
                    pos,
                    neg,
                ))
            }
            (true, false) => Ok(Some(FastFlagMatch {
                value: true,
                bits: self.pos_bits,
                overflow: self.pos_overflow,
            })),
            (false, true) => Ok(Some(FastFlagMatch {
                value: false,
                bits: self.neg_bits,
                overflow: self.neg_overflow,
            })),
            (false, false) => Ok(None),
        }
    }
}

/// Matched flag result from [`FastFlagAcc::finish`].
pub struct FastFlagMatch {
    pub value: bool,
    bits: u128,
    overflow: Vec<usize>,
}

impl FastFlagMatch {
    #[inline]
    pub fn claim_all(self, claims: &mut Claims) {
        let mut bits = self.bits;
        while bits != 0 {
            let idx = bits.trailing_zeros() as usize;
            claims.claim_arg(idx);
            bits &= bits - 1;
        }
        for idx in self.overflow {
            claims.claim_arg(idx);
        }
    }
}

/// Claim all keyed entries on a [`FastNodeRef`] matching `key`.
#[inline]
pub fn fast_claim_attr_on(claims: &mut Claims, node: FastNodeRef<'_, '_>, key: &str) {
    for (idx, entry) in node.entries().iter().enumerate() {
        if entry.name_str() == Some(key) {
            claims.claim_entry(idx);
        }
    }
}

/// Fast-DOM counterpart to [`crate::capture_rest_attrs`].
pub fn fast_capture_rest_attrs(
    node: FastNodeRef<'_, '_>,
    claims: &mut Claims,
) -> BTreeMap<String, Value> {
    let mut extra = BTreeMap::new();
    for (entry_index, entry) in node.entries().iter().enumerate() {
        let Some(key) = entry.name_str() else {
            continue;
        };
        if claims.is_entry_claimed(entry_index, key) {
            continue;
        }
        claims.claim_entry(entry_index);
        let value = entry.value.to_value();
        match extra.get_mut(key) {
            Some(Value::Array(values)) => values.push(value),
            Some(existing) => {
                let first = std::mem::replace(existing, Value::Null);
                *existing = Value::Array(vec![first, value]);
            }
            None => {
                extra.insert(key.to_owned(), value);
            }
        }
    }
    extra
}

/// Fast-DOM counterpart to [`crate::capture_rest_children`].
pub fn fast_capture_rest_children(node: FastNodeRef<'_, '_>, claims: &mut Claims) -> Vec<KdlNode> {
    let mut extra = Vec::new();
    for (index, &child_idx) in node.child_indices().iter().enumerate() {
        if claims.is_child_claimed(index) {
            continue;
        }
        claims.claim_child(index);
        extra.push(node.doc.to_kdl_node(child_idx));
    }
    extra
}

/// Fast-DOM counterpart to [`Claims::check_unknowns`].
pub fn fast_check_unknowns(
    claims: &Claims,
    node: FastNodeRef<'_, '_>,
    struct_name: &str,
    valid_attrs: &[&str],
    valid_children: &[&str],
) -> Result<(), KdlConfigError> {
    let mut arg_index = 0usize;
    for (entry_index, entry) in node.entries().iter().enumerate() {
        if let Some(key) = entry.name_str() {
            if !claims.is_entry_claimed(entry_index, key) {
                return Err(KdlConfigError::unknown_attribute(
                    struct_name,
                    key,
                    valid_attrs,
                ));
            }
        } else {
            if claims.is_arg_claimed(arg_index) {
                arg_index += 1;
                continue;
            }
            return Err(KdlConfigError::unknown_argument(struct_name, arg_index));
        }
    }

    for (index, &child_idx) in node.child_indices().iter().enumerate() {
        if !claims.is_child_claimed(index) {
            return Err(KdlConfigError::unknown_child(
                struct_name,
                node.doc.node(child_idx).raw_name(),
                valid_children,
            ));
        }
    }

    Ok(())
}

/// Stack-allocated sibling index tracker for streaming decode (zero allocations for up to
/// 8 distinct borrowed child names).
pub struct StreamSiblingTracker<'a> {
    small: [(&'a str, usize); 8],
    small_len: usize,
    overflow: Option<std::collections::HashMap<String, usize>>,
}

impl<'a> Default for StreamSiblingTracker<'a> {
    #[inline]
    fn default() -> Self {
        Self::new()
    }
}

impl<'a> StreamSiblingTracker<'a> {
    #[inline]
    pub fn new() -> Self {
        Self {
            small: [("", 0); 8],
            small_len: 0,
            overflow: None,
        }
    }

    #[inline]
    pub fn next_index(&mut self, borrowed: Option<&'a str>, fallback_name: &str) -> usize {
        if let Some(map) = self.overflow.as_mut() {
            if let Some(count) = map.get_mut(fallback_name) {
                let idx = *count;
                *count += 1;
                return idx;
            }
            map.insert(fallback_name.to_owned(), 1);
            return 0;
        }
        if let Some(name) = borrowed {
            for i in 0..self.small_len {
                if self.small[i].0 == name {
                    let idx = self.small[i].1;
                    self.small[i].1 = idx + 1;
                    return idx;
                }
            }
            if self.small_len < self.small.len() {
                self.small[self.small_len] = (name, 1);
                self.small_len += 1;
                return 0;
            }
        }
        let mut map = std::collections::HashMap::with_capacity(self.small_len + 4);
        for &(k, v) in &self.small[..self.small_len] {
            map.insert(k.to_owned(), v);
        }
        let idx = if let Some(count) = map.get_mut(fallback_name) {
            let cur = *count;
            *count += 1;
            cur
        } else {
            map.insert(fallback_name.to_owned(), 1);
            0
        };
        self.overflow = Some(map);
        idx
    }
}

/// Streaming counterpart to [`fast_capture_rest_attrs`] operating on a [`FastEntry`] slice.
pub fn stream_capture_rest_attrs(
    entries: &[FastEntry<'_>],
    claims: &mut Claims,
) -> BTreeMap<String, Value> {
    let mut extra = BTreeMap::new();
    for (entry_index, entry) in entries.iter().enumerate() {
        let Some(key) = entry.name_str() else {
            continue;
        };
        if claims.is_entry_claimed(entry_index, key) {
            continue;
        }
        claims.claim_entry(entry_index);
        let value = entry.value.to_value();
        match extra.get_mut(key) {
            Some(Value::Array(values)) => values.push(value),
            Some(existing) => {
                let first = std::mem::replace(existing, Value::Null);
                *existing = Value::Array(vec![first, value]);
            }
            None => {
                extra.insert(key.to_owned(), value);
            }
        }
    }
    extra
}

/// Arena-backed counterpart to [`stream_capture_rest_attrs`] allocating slices directly in `arena`
/// with zero heap allocations.
pub fn stream_capture_rest_attrs_in<'a>(
    entries: &[FastEntry<'a>],
    claims: &mut Claims,
    arena: &'a crate::KdlArena,
) -> &'a mut [(&'a str, crate::ArenaValue<'a>)] {
    let mut pairs: crate::ArenaCollector<'a, (&'a str, crate::ArenaValue<'a>)> =
        crate::ArenaCollector::new();
    let mut has_dup = false;
    for (entry_index, entry) in entries.iter().enumerate() {
        let Some(ref raw_name) = entry.name else {
            continue;
        };
        let key_ref = raw_name.as_ref();
        if claims.is_entry_claimed(entry_index, key_ref) {
            continue;
        }
        claims.claim_entry(entry_index);
        let key: &'a str = match raw_name {
            Cow::Borrowed(s) => s,
            Cow::Owned(s) => arena.alloc_str(s),
        };
        let value = crate::ArenaValue::from_fast_in(&entry.value, arena);
        if !has_dup {
            for i in 0..pairs.len() {
                if let Some((k, _)) = pairs.get_mut(i)
                    && *k == key
                {
                    has_dup = true;
                    break;
                }
            }
        }
        pairs.push(arena, (key, value));
    }
    let slice = pairs.finish(arena);
    if !has_dup || slice.len() <= 1 {
        return slice;
    }
    // Deduplicate repeated keys into `ArenaValue::Array` slices inside `arena`.
    let mut out: crate::ArenaCollector<'a, (&'a str, crate::ArenaValue<'a>)> =
        crate::ArenaCollector::new();
    for (i, &(key, val)) in slice.iter().enumerate() {
        if slice[..i].iter().any(|(k, _)| *k == key) {
            continue;
        }
        let count = 1 + slice[i + 1..].iter().filter(|(k, _)| *k == key).count();
        if count == 1 {
            out.push(arena, (key, val));
        } else {
            let mut arr: crate::ArenaCollector<'a, crate::ArenaValue<'a>> =
                crate::ArenaCollector::new();
            arr.reserve_in(arena, count);
            arr.push(arena, val);
            for &(k, v) in &slice[i + 1..] {
                if k == key {
                    arr.push(arena, v);
                }
            }
            out.push(arena, (key, crate::ArenaValue::Array(arr.finish(arena))));
        }
    }
    out.finish(arena)
}

/// Write arena `rest_attrs` entries in canonical sorted key order without allocating for `<= 16`
/// entries.
#[doc(hidden)]
pub fn write_rest_attrs_slice<W: std::fmt::Write>(
    w: &mut W,
    rest: &[(&str, crate::ArenaValue<'_>)],
) -> std::fmt::Result {
    if rest.is_empty() {
        return Ok(());
    }
    let write_one = |w: &mut W, key: &str, val: &crate::ArenaValue<'_>| -> std::fmt::Result {
        match val {
            crate::ArenaValue::Array(items) => {
                for item in *items {
                    w.write_str(" ")?;
                    if crate::render::is_valid_identifier(key) {
                        w.write_str(key)?;
                    } else {
                        crate::render::write_escaped_string(w, key)?;
                    }
                    w.write_str("=")?;
                    item.write_atom(w)?;
                }
                Ok(())
            }
            other => {
                w.write_str(" ")?;
                if crate::render::is_valid_identifier(key) {
                    w.write_str(key)?;
                } else {
                    crate::render::write_escaped_string(w, key)?;
                }
                w.write_str("=")?;
                other.write_atom(w)
            }
        }
    };
    if rest.len() == 1 {
        return write_one(w, rest[0].0, &rest[0].1);
    }
    if rest.len() <= 16 {
        let mut order = [0usize; 16];
        let len = rest.len();
        for (i, slot) in order[..len].iter_mut().enumerate() {
            *slot = i;
        }
        // Insertion sort by key name
        for i in 1..len {
            let cur = order[i];
            let key = rest[cur].0;
            let mut j = i;
            while j > 0 && rest[order[j - 1]].0 > key {
                order[j] = order[j - 1];
                j -= 1;
            }
            order[j] = cur;
        }
        for &idx in &order[..len] {
            write_one(w, rest[idx].0, &rest[idx].1)?;
        }
        Ok(())
    } else {
        let mut order: Vec<usize> = (0..rest.len()).collect();
        order.sort_by(|&a, &b| rest[a].0.cmp(rest[b].0));
        for idx in order {
            write_one(w, rest[idx].0, &rest[idx].1)?;
        }
        Ok(())
    }
}

/// Streaming counterpart to the entry-checking portion of [`fast_check_unknowns`].
pub fn stream_check_unknown_entries(
    claims: &Claims,
    entries: &[FastEntry<'_>],
    struct_name: &str,
    valid_attrs: &[&str],
) -> Result<(), KdlConfigError> {
    let mut arg_index = 0usize;
    for (entry_index, entry) in entries.iter().enumerate() {
        if let Some(key) = entry.name_str() {
            if !claims.is_entry_claimed(entry_index, key) {
                return Err(KdlConfigError::unknown_attribute(
                    struct_name,
                    key,
                    valid_attrs,
                ));
            }
        } else {
            if claims.is_arg_claimed(arg_index) {
                arg_index += 1;
                continue;
            }
            return Err(KdlConfigError::unknown_argument(struct_name, arg_index));
        }
    }
    Ok(())
}

#[inline]
pub fn write_kdl_ident_str(out: &mut String, s: &str) {
    if crate::LenientIdentifier::is_bare_str(s) {
        out.push_str(s);
    } else {
        let _ = crate::render::write_escaped_string(out, s);
    }
}

/// Zero-allocation scalar comparison and formatting for streaming round-trip patching.
#[doc(hidden)]
pub trait KdlPatchScalar {
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool;

    fn write_kdl_repr(&self, out: &mut String, mode: u8);
}

#[inline]
fn patch_str_matches(
    s: &str,
    val: &FastValue<'_>,
    src_repr: &str,
    val_quoted_or_raw: bool,
    mode: u8,
) -> bool {
    let FastValue::String(cur) = val else {
        return false;
    };
    if cur.as_ref() != s {
        return false;
    }
    let want_bare = match mode {
        1 => true,
        2 => crate::LenientIdentifier::is_bare_str(s),
        _ => crate::render::bare_identifiers_enabled() && crate::render::is_valid_identifier(s),
    };
    if want_bare {
        !val_quoted_or_raw && src_repr == s
    } else {
        true
    }
}

#[inline]
fn patch_str_write(s: &str, out: &mut String, mode: u8) {
    let want_bare = match mode {
        1 => true,
        2 => crate::LenientIdentifier::is_bare_str(s),
        _ => crate::render::bare_identifiers_enabled() && crate::render::is_valid_identifier(s),
    };
    if want_bare {
        out.push_str(s);
    } else {
        let _ = crate::render::write_escaped_string(out, s);
    }
}

impl KdlPatchScalar for &str {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self, val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self, out, mode);
    }
}

impl KdlPatchScalar for Cow<'_, str> {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_ref(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_ref(), out, mode);
    }
}

impl KdlPatchScalar for crate::KdlStr {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_str(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_str(), out, mode);
    }
}

impl KdlPatchScalar for crate::ArenaIdent<'_> {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_str(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_str(), out, mode);
    }
}

impl KdlPatchScalar for crate::ArenaLenientIdent<'_> {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_str(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_str(), out, mode);
    }
}

impl KdlPatchScalar for String {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_str(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_str(), out, mode);
    }
}

impl KdlPatchScalar for crate::Identifier {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_str(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_str(), out, mode);
    }
}

impl KdlPatchScalar for crate::LenientIdentifier {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        src_repr: &str,
        val_quoted_or_raw: bool,
        mode: u8,
    ) -> bool {
        patch_str_matches(self.as_str(), val, src_repr, val_quoted_or_raw, mode)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        patch_str_write(self.as_str(), out, mode);
    }
}

impl KdlPatchScalar for bool {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        _src_repr: &str,
        _val_quoted_or_raw: bool,
        _mode: u8,
    ) -> bool {
        matches!(val, FastValue::Bool(b) if b == self)
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, _mode: u8) {
        out.push_str(if *self { "#true" } else { "#false" });
    }
}

macro_rules! impl_patch_int {
    ($($ty:ty),+ $(,)?) => {
        $(
            impl KdlPatchScalar for $ty {
                #[inline]
                fn matches_fast_value(
                    &self,
                    val: &FastValue<'_>,
                    _src_repr: &str,
                    _val_quoted_or_raw: bool,
                    _mode: u8,
                ) -> bool {
                    matches!(val, FastValue::Int(n) if *n == *self as i128)
                }

                #[inline]
                fn write_kdl_repr(&self, out: &mut String, _mode: u8) {
                    use std::fmt::Write;
                    let _ = write!(out, "{self}");
                }
            }
        )+
    };
}

impl_patch_int!(i8, i16, i32, i64, i128, isize, u8, u16, u32, u64, usize);

impl KdlPatchScalar for f64 {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        _src_repr: &str,
        _val_quoted_or_raw: bool,
        _mode: u8,
    ) -> bool {
        matches!(val, FastValue::Float(f) if *f == *self || (f.is_nan() && self.is_nan()))
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, _mode: u8) {
        if self.is_nan() {
            out.push_str("#nan");
        } else if *self == f64::INFINITY {
            out.push_str("#inf");
        } else if *self == f64::NEG_INFINITY {
            out.push_str("#-inf");
        } else {
            let _ = crate::render::write_float(out, *self);
        }
    }
}

impl KdlPatchScalar for f32 {
    #[inline]
    fn matches_fast_value(
        &self,
        val: &FastValue<'_>,
        _src_repr: &str,
        _val_quoted_or_raw: bool,
        _mode: u8,
    ) -> bool {
        let want = *self as f64;
        matches!(val, FastValue::Float(f) if *f == want || (f.is_nan() && want.is_nan()))
    }

    #[inline]
    fn write_kdl_repr(&self, out: &mut String, mode: u8) {
        (*self as f64).write_kdl_repr(out, mode);
    }
}

/// Check whether a bool flag/attr field already matches `entries` exactly (zero allocs).
/// Marks any matching entry index in `claimed_mask`.
#[doc(hidden)]
#[allow(clippy::too_many_arguments)]
#[inline]
pub fn patch_bool_flag_unchanged(
    entries: &[PatchEntry<'_>],
    claimed_mask: &mut u32,
    key: &str,
    no_key: &str,
    with_key: &str,
    without_key: &str,
    bool_mode: crate::BoolMode,
    flag_style: crate::FlagStyle,
    value_opt: Option<bool>,
) -> bool {
    let (pos_flag, neg_flag, alt_pos, alt_neg) = match flag_style {
        crate::FlagStyle::Both | crate::FlagStyle::ValueNo => (key, no_key, with_key, without_key),
        crate::FlagStyle::WithWithout => (with_key, without_key, key, no_key),
    };
    let desired_flag: Option<&str> = match bool_mode {
        crate::BoolMode::ValueOnly => None,
        crate::BoolMode::PresenceOnly => match value_opt {
            Some(true) => Some(pos_flag),
            _ => None,
        },
        crate::BoolMode::PresenceAndValue => value_opt.map(|v| if v { pos_flag } else { neg_flag }),
    };

    let mut flag_count = 0usize;
    let mut has_exact_flag = false;
    let mut keyed_count = 0usize;
    let mut has_exact_keyed = false;
    let mut matched_idx = None;

    for (idx, entry) in entries.iter().enumerate() {
        if let Some(name) = entry.name_str() {
            if name == key {
                keyed_count += 1;
                matched_idx = Some(idx);
                if bool_mode == crate::BoolMode::ValueOnly
                    && let Some(want) = value_opt
                    && matches!(entry.value, FastValue::Bool(cur) if cur == want)
                {
                    has_exact_keyed = true;
                }
            }
        } else if let FastValue::String(ref s) = entry.value
            && (s.as_ref() == pos_flag
                || s.as_ref() == neg_flag
                || s.as_ref() == alt_pos
                || s.as_ref() == alt_neg)
        {
            flag_count += 1;
            matched_idx = Some(idx);
            if desired_flag.is_some_and(|want| s.as_ref() == want) {
                has_exact_flag = true;
            }
        }
    }

    let ok = match bool_mode {
        crate::BoolMode::ValueOnly => {
            flag_count == 0
                && ((value_opt.is_none() && keyed_count == 0)
                    || (value_opt.is_some() && keyed_count == 1 && has_exact_keyed))
        }
        crate::BoolMode::PresenceOnly | crate::BoolMode::PresenceAndValue => {
            keyed_count == 0
                && ((desired_flag.is_none() && flag_count == 0)
                    || (desired_flag.is_some() && flag_count == 1 && has_exact_flag))
        }
    };
    if ok && let Some(idx) = matched_idx {
        *claimed_mask |= 1u32 << idx;
    }
    ok
}

/// Compare a [`Value`] against a [`FastValue`] without allocating.
#[inline]
fn value_eq_fast(v: &Value, f: &FastValue<'_>) -> bool {
    match (v, f) {
        (Value::Null, FastValue::Null) => true,
        (Value::Bool(a), FastValue::Bool(b)) => a == b,
        (Value::Int(a), FastValue::Int(b)) => a == b,
        (Value::Float(a), FastValue::Float(b)) => a == b || (a.is_nan() && b.is_nan()),
        (Value::String(a), FastValue::String(b)) => a.as_str() == b.as_ref(),
        (Value::Identifier(a), FastValue::String(b)) => a.as_str() == b.as_ref(),
        (Value::LenientIdentifier(a), FastValue::String(b)) => a.as_str() == b.as_ref(),
        _ => false,
    }
}

#[inline]
fn arena_value_eq_fast(v: &crate::ArenaValue<'_>, f: &FastValue<'_>) -> bool {
    match (v, f) {
        (crate::ArenaValue::Null, FastValue::Null) => true,
        (crate::ArenaValue::Bool(a), FastValue::Bool(b)) => a == b,
        (crate::ArenaValue::Int(a), FastValue::Int(b)) => a == b,
        (crate::ArenaValue::Float(a), FastValue::Float(b)) => a == b || (a.is_nan() && b.is_nan()),
        (crate::ArenaValue::String(a), FastValue::String(b)) => *a == b.as_ref(),
        (crate::ArenaValue::Identifier(a), FastValue::String(b)) => a.as_str() == b.as_ref(),
        (crate::ArenaValue::LenientIdentifier(a), FastValue::String(b)) => a.as_str() == b.as_ref(),
        _ => false,
    }
}

/// Verify that all unclaimed keyed entries on `entries` match arena `rest` slice exactly
/// (zero heap allocations).
#[doc(hidden)]
pub fn patch_rest_attrs_slice_unchanged(
    entries: &[PatchEntry<'_>],
    claimed_mask: u32,
    rest: &[(&str, crate::ArenaValue<'_>)],
) -> bool {
    let mut unclaimed_count = 0usize;
    for (idx, entry) in entries.iter().enumerate() {
        if (claimed_mask & (1u32 << idx)) != 0 {
            continue;
        }
        let Some(key) = entry.name_str() else {
            continue;
        };
        unclaimed_count += 1;
        let Some((_, want)) = rest.iter().find(|(k, _)| *k == key) else {
            return false;
        };
        if matches!(want, crate::ArenaValue::Array(_)) || !arena_value_eq_fast(want, &entry.value) {
            return false;
        }
    }
    unclaimed_count == rest.len()
}

/// Fallback `&mut KdlNode` updater for arena `rest_children` slices.
#[doc(hidden)]
pub fn update_rest_children_arena(
    node: &mut KdlNode,
    previous: &[KdlNode],
    current: &[crate::ArenaNode<'_>],
) {
    let current_nodes: Vec<KdlNode> = current
        .iter()
        .map(|n| crate::KdlEncode::encode(n, n.name))
        .collect();
    crate::update_rest_children(node, previous, &current_nodes);
}

/// Fallback `&mut KdlNode` updater for arena `rest_attrs` slices.
#[doc(hidden)]
pub fn update_rest_attrs_slice(
    node: &mut KdlNode,
    previous: &BTreeMap<String, Value>,
    current: &[(&str, crate::ArenaValue<'_>)],
) {
    let current_map: BTreeMap<String, Value> = current
        .iter()
        .map(|(k, v)| ((*k).to_owned(), v.to_owned_value()))
        .collect();
    crate::update_rest_attrs(node, previous, &current_map);
}

/// Verify that all unclaimed keyed entries on `entries` match `rest` exactly (zero allocs).
#[doc(hidden)]
pub fn patch_rest_attrs_unchanged(
    entries: &[PatchEntry<'_>],
    claimed_mask: u32,
    rest: &BTreeMap<String, Value>,
) -> bool {
    let mut unclaimed_count = 0usize;
    for (idx, entry) in entries.iter().enumerate() {
        if (claimed_mask & (1u32 << idx)) != 0 {
            continue;
        }
        let Some(key) = entry.name_str() else {
            continue;
        };
        unclaimed_count += 1;
        let Some(want) = rest.get(key) else {
            return false;
        };
        if matches!(want, Value::Array(_)) || !value_eq_fast(want, &entry.value) {
            return false;
        }
    }
    unclaimed_count == rest.len()
}
