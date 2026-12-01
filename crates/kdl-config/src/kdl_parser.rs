//! Complete, single-pass KDL v2 parser producing [`kdl::KdlDocument`].
//!
//! This replaces stock `kdl::KdlDocument::parse` on all non-round-trip parse
//! paths (`parse_str`, `parse_file`, `parse_config`, `parse_node`, `KdlLoader`)
//! with no fallback to `winnow`. It implements the full KDL v2.0.0 grammar:
//!
//! - Optional UTF-8 BOM, Unicode whitespace and newlines, disallowed scalar checks
//! - `//` line comments, nested `/* ... */` block comments, and `/-` slashdash
//! - `\` line continuations (`escline`) and `;` node terminators
//! - `(type)` annotations on nodes and entry values
//! - Bare Unicode identifiers, quoted strings with full escapes & whitespace
//!   escapes, multiline `"""` strings with dedentation, and raw `#"..."#` /
//!   `#"""..."""#` strings with dedentation
//! - Decimal integers/floats with `_` separators, hex (`0x`), octal (`0o`),
//!   binary (`0b`), and `#true`, `#false`, `#null`, `#inf`, `#-inf`, `#nan`
//! - Exact byte `SourceSpan`s and quoted/raw repr preservation for modifiers
//!   and fragment directives, without allocating formatting whitespace strings.

use std::borrow::Cow;

use kdl::{
    KdlDocument, KdlDocumentFormat, KdlEntry, KdlEntryFormat, KdlIdentifier, KdlNode,
    KdlNodeFormat, KdlValue,
};

use crate::context::LineIndex;
use crate::error::{ErrorKind, KdlConfigError, Placement};
use crate::fast_dom::{
    ENTRY_FLAG_HAS_TY, ENTRY_FLAG_NAME_QUOTED_OR_RAW, ENTRY_FLAG_VAL_QUOTED_OR_RAW, FastDoc,
    FastEntry, FastNode, FastValue, NODE_FLAG_HAS_CHILDREN_BLOCK, NODE_FLAG_HAS_TY,
    NODE_FLAG_NAME_QUOTED_OR_RAW,
};

/// Parse a complete KDL v2 document directly into a semantic [`KdlDocument`].
pub(crate) fn parse_document(
    source: &str,
    struct_name: &str,
) -> Result<KdlDocument, KdlConfigError> {
    let mut parser = Parser::new(source);
    match parser.parse_document() {
        Ok(doc) => Ok(doc),
        Err(err) => Err(err.into_config_error(source, struct_name)),
    }
}

/// Parse a complete KDL v2 document into a zero-copy arena-backed [`FastDoc`].
pub(crate) fn parse_fast_document<'a>(
    source: &'a str,
    struct_name: &str,
) -> Result<FastDoc<'a>, KdlConfigError> {
    let mut parser = Parser::new(source);
    match parser.parse_fast_document() {
        Ok(doc) => Ok(doc),
        Err(err) => Err(err.into_config_error(source, struct_name)),
    }
}

/// Parse a complete KDL v2 document into a lossless format-preserving [`KdlDocument`]
/// (preserving all whitespace, comments, slashdashes, raw value/key reprs, and terminators).
pub(crate) fn parse_document_preserving(
    source: &str,
    struct_name: &str,
) -> Result<KdlDocument, KdlConfigError> {
    let mut parser = Parser::new(source);
    match parser.parse_document_preserving() {
        Ok(doc) => Ok(doc),
        Err(err) => Err(err.into_config_error(source, struct_name)),
    }
}

/// Header of a node yielded by [`StreamCursor`] before its child block (if any) is streamed.
pub struct StreamNodeHeader<'a> {
    pub name: Cow<'a, str>,
    pub name_quoted_or_raw: bool,
    pub start: usize,
    pub entries_start: usize,
    pub entries_len: usize,
    pub has_children_block: bool,
    pub is_document_root: bool,
    pub nested: bool,
    pub spliced_resume_at: Option<usize>,
}

impl<'a> StreamNodeHeader<'a> {
    #[inline]
    pub fn document_root(name: &'a str) -> Self {
        Self {
            name: Cow::Borrowed(name),
            name_quoted_or_raw: false,
            start: 0,
            entries_start: 0,
            entries_len: 0,
            has_children_block: true,
            is_document_root: true,
            nested: false,
            spliced_resume_at: None,
        }
    }

    #[inline]
    pub fn raw_name(&self) -> &str {
        self.name.as_ref()
    }

    #[inline]
    pub fn base_name(&self) -> &str {
        let raw = self.name.as_ref();
        if self.name_quoted_or_raw {
            return raw;
        }
        match raw.as_bytes().first().copied() {
            Some(b'+' | b'-' | b'!' | b'~') => &raw[1..],
            _ => raw,
        }
    }

    #[inline]
    pub fn name_str(&self) -> &str {
        self.base_name()
    }

    #[inline]
    pub fn borrowed_name_str(&self) -> Option<&'a str> {
        match self.name {
            Cow::Borrowed(raw) => {
                if self.name_quoted_or_raw {
                    Some(raw)
                } else {
                    match raw.as_bytes().first().copied() {
                        Some(b'+' | b'-' | b'!' | b'~') => Some(&raw[1..]),
                        _ => Some(raw),
                    }
                }
            }
            Cow::Owned(_) => None,
        }
    }

    #[inline]
    pub fn modifier(&self) -> crate::types::Modifier {
        if self.name_quoted_or_raw {
            return crate::types::Modifier::Inherit;
        }
        match self.name.as_bytes().first().copied() {
            Some(b'+') => crate::types::Modifier::Append,
            Some(b'-') => crate::types::Modifier::Remove,
            Some(b'!') => crate::types::Modifier::Replace,
            Some(b'~') => crate::types::Modifier::Flatten,
            _ => crate::types::Modifier::Inherit,
        }
    }

    #[inline]
    pub fn span_offset(&self) -> usize {
        self.start
    }
}

/// Fixed-capacity stack buffer that spills transparently to a heap `Vec` only when
/// `N` elements are exceeded (zero heap allocations on the common path).
struct StackBuf<T, const N: usize> {
    inline: [std::mem::MaybeUninit<T>; N],
    len: usize,
    heap: Vec<T>,
    spilled: bool,
}

impl<T, const N: usize> StackBuf<T, N> {
    #[inline]
    fn new() -> Self {
        Self {
            inline: [const { std::mem::MaybeUninit::uninit() }; N],
            len: 0,
            heap: Vec::new(),
            spilled: false,
        }
    }

    #[inline]
    fn len(&self) -> usize {
        if !self.spilled {
            self.len
        } else {
            self.heap.len()
        }
    }

    #[inline]
    fn as_slice(&self) -> &[T] {
        if !self.spilled {
            // SAFETY: `inline[..self.len]` are all initialized.
            unsafe { std::slice::from_raw_parts(self.inline.as_ptr().cast::<T>(), self.len) }
        } else {
            self.heap.as_slice()
        }
    }

    #[inline]
    fn push(&mut self, value: T) {
        if !self.spilled {
            if self.len < N {
                self.inline[self.len].write(value);
                self.len += 1;
                return;
            }
            self.spill_to_heap();
        }
        self.heap.push(value);
    }

    #[cold]
    fn spill_to_heap(&mut self) {
        let mut heap = Vec::with_capacity((N * 2).max(8));
        for i in 0..self.len {
            // SAFETY: `inline[i]` is initialized and moved out once.
            heap.push(unsafe { self.inline[i].assume_init_read() });
        }
        self.len = 0;
        self.spilled = true;
        self.heap = heap;
    }

    #[inline]
    fn truncate(&mut self, new_len: usize) {
        if !self.spilled {
            while self.len > new_len {
                self.len -= 1;
                // SAFETY: `inline[self.len]` is initialized and dropped once.
                unsafe { self.inline[self.len].assume_init_drop() };
            }
        } else {
            self.heap.truncate(new_len);
        }
    }

    #[inline]
    fn clear(&mut self) {
        self.truncate(0);
    }

    fn retain(&mut self, mut keep: impl FnMut(&T) -> bool) {
        if !self.spilled {
            let mut write = 0usize;
            for read in 0..self.len {
                // SAFETY: `inline[read]` is initialized.
                let keep_item = keep(unsafe { self.inline[read].assume_init_ref() });
                if keep_item {
                    if write != read {
                        // SAFETY: move initialized element from `read` to uninitialized `write`.
                        let v = unsafe { self.inline[read].assume_init_read() };
                        self.inline[write].write(v);
                    }
                    write += 1;
                } else {
                    // SAFETY: drop discarded initialized element at `read`.
                    unsafe { self.inline[read].assume_init_drop() };
                }
            }
            self.len = write;
        } else {
            self.heap.retain(keep);
        }
    }

    fn append_from<const M: usize>(&mut self, other: &mut StackBuf<T, M>) {
        if !other.spilled {
            let count = other.len;
            other.len = 0;
            for i in 0..count {
                // SAFETY: `other.inline[i]` was initialized; `other.len` is now 0 so it won't double-drop.
                self.push(unsafe { other.inline[i].assume_init_read() });
            }
        } else {
            for item in other.heap.drain(..) {
                self.push(item);
            }
        }
    }
}

impl<T, const N: usize> std::ops::Deref for StackBuf<T, N> {
    type Target = [T];

    #[inline]
    fn deref(&self) -> &[T] {
        self.as_slice()
    }
}

impl<T, const N: usize> Drop for StackBuf<T, N> {
    #[inline]
    fn drop(&mut self) {
        if !self.spilled {
            self.truncate(0);
        }
    }
}

struct StreamSigilDef<'a> {
    frag_name: &'a str,
    target: &'a str,
    entries_start: usize,
    entries_len: usize,
    children_start: Option<usize>,
}

/// Pre-scanned table of simple top-level local `&name target` sigil definitions for
/// zero-arena streaming expansion in [`StreamCursor`].
pub struct StreamSigilTable<'a> {
    defs: StackBuf<StreamSigilDef<'a>, 4>,
    def_entries: StackBuf<FastEntry<'a>, 16>,
    splice_scratch: StackBuf<FastEntry<'a>, 16>,
}

impl<'a> StreamSigilTable<'a> {
    #[inline]
    fn find_def(&self, frag_name: &str, target: &str) -> Option<usize> {
        self.defs
            .iter()
            .position(|d| d.frag_name == frag_name && d.target == target)
    }

    /// Scan `source` for simple local `&name target` definitions and validate that every
    /// splat in the document can be expanded directly while streaming (zero `FastDoc` arena).
    ///
    /// Returns `Ok(None)` for `@import`, modifiers, chained/nested definitions, conflicting
    /// children, or any diagnostic edge case so the caller falls back to full expansion.
    pub fn try_scan(source: &'a str) -> Result<Option<Self>, KdlConfigError> {
        let mut parser = Parser::new(source);
        let mut defs: StackBuf<StreamSigilDef<'a>, 4> = StackBuf::new();
        let mut def_entries: StackBuf<FastEntry<'a>, 16> = StackBuf::new();

        // Pass 1: collect top-level `&name target` definitions.
        loop {
            parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            let Some(b) = parser.peek() else {
                break;
            };
            if b == b'}' {
                return Err(parser
                    .err("unexpected closing brace '}' outside of a child block")
                    .into_config_error(source, "KDL Document"));
            }
            if b == b';' {
                return Err(parser
                    .err("unexpected standalone semicolon ';'")
                    .into_config_error(source, "KDL Document"));
            }
            if parser.starts_slashdash() {
                let sd_pos = parser.at;
                parser.at += 2;
                parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if parser.done() {
                    return Err(parser
                        .err_at(sd_pos, "expected a node after '/-' slashdash")
                        .into_config_error(source, "KDL Document"));
                }
                parser
                    .skip_node(false)
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                continue;
            }

            let node_start = parser.at;
            if parser.peek() == Some(b'(') {
                parser
                    .skip_type_annotation()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                parser
                    .skip_node_space()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            }
            let name_str = parser
                .parse_string("node name")
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;

            if !name_str.quoted_or_raw && name_str.value.as_ref() == "@import" {
                return Ok(None);
            }

            if !name_str.quoted_or_raw && name_str.value.starts_with('&') {
                let Cow::Borrowed(raw_name) = name_str.value else {
                    return Ok(None);
                };
                let frag_name = &raw_name[1..];
                if frag_name.is_empty() {
                    return Ok(None);
                }
                let entries_before = def_entries.len();
                let has_children = parser
                    .parse_stream_node_tail(false, &mut def_entries)
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if def_entries.len() == entries_before {
                    return Ok(None);
                }
                // First entry must be positional target name (borrowed).
                let target = {
                    let first = &def_entries[entries_before];
                    if first.name.is_some() {
                        return Ok(None);
                    }
                    match first.value {
                        FastValue::String(Cow::Borrowed(t)) => t,
                        _ => return Ok(None),
                    }
                };
                let e_start = entries_before + 1;
                let e_end = def_entries.len();
                // Reject chained splats or duplicate keys inside a single def.
                for i in e_start..e_end {
                    let e = &def_entries[i];
                    if e.name.is_none()
                        && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                        && matches!(&e.value, FastValue::String(s) if s.starts_with('*'))
                    {
                        return Ok(None);
                    }
                    if let Some(k) = e.name_str() {
                        for prev in &def_entries[e_start..i] {
                            if prev.name_str() == Some(k) {
                                return Ok(None);
                            }
                        }
                    }
                }
                let children_start = if has_children {
                    let c_start = parser.at;
                    if !validate_def_children_block(&mut parser, source)? {
                        return Ok(None);
                    }
                    // Consume '}' and trailing terminator for this top-level def node.
                    consume_closing_brace_and_terminator(&mut parser, source, node_start, false)?;
                    Some(c_start)
                } else {
                    None
                };
                if defs
                    .iter()
                    .any(|d| d.frag_name == frag_name && d.target == target)
                {
                    return Ok(None);
                }
                defs.push(StreamSigilDef {
                    frag_name,
                    target,
                    entries_start: e_start,
                    entries_len: e_end - e_start,
                    children_start,
                });
            } else {
                parser.at = node_start;
                parser
                    .skip_node(false)
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            }
        }

        let mut table = Self {
            defs,
            def_entries,
            splice_scratch: StackBuf::new(),
        };

        // Pass 2: validate all non-def nodes for streaming splat eligibility.
        let mut p2 = Parser::new(source);
        let mut scratch: StackBuf<FastEntry<'a>, 16> = StackBuf::new();
        if !validate_stream_sigil_nodes(&mut p2, source, false, &table, &mut scratch)? {
            return Ok(None);
        }
        table.splice_scratch = scratch;
        Ok(Some(table))
    }
}

fn consume_closing_brace_and_terminator(
    parser: &mut Parser<'_>,
    source: &str,
    node_start: usize,
    nested: bool,
) -> Result<(), KdlConfigError> {
    if parser.peek() != Some(b'}') {
        return Err(parser
            .err_at(node_start, "unclosed child block '{'")
            .with_help("add a matching '}' to close the child block")
            .into_config_error(source, "KDL Document"));
    }
    parser.at += 1;
    loop {
        parser
            .skip_node_space()
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        let Some(b) = parser.peek() else {
            return Ok(());
        };
        match b {
            b'\n' | b'\r' => {
                parser.consume_newline();
                return Ok(());
            }
            b';' => {
                parser.at += 1;
                return Ok(());
            }
            b'}' => {
                if !nested {
                    return Err(parser
                        .err("unexpected closing brace '}' outside of a child block")
                        .into_config_error(source, "KDL Document"));
                }
                return Ok(());
            }
            b'/' if parser.peek_at(1) == Some(b'/') => {
                parser
                    .skip_single_line_comment()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                parser.consume_newline();
                return Ok(());
            }
            b'/' if parser.peek_at(1) == Some(b'-') => {
                let sd_pos = parser.at;
                parser.at += 2;
                parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if parser.peek() == Some(b'{') {
                    parser
                        .skip_children_block()
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                } else {
                    return Err(parser
                        .err_at(
                            sd_pos,
                            "only a child block may be slashdashed after a node's child block",
                        )
                        .into_config_error(source, "KDL Document"));
                }
            }
            b'{' => {
                return Err(parser
                    .err("node cannot have multiple child blocks")
                    .into_config_error(source, "KDL Document"));
            }
            _ => {
                if parser.is_unicode_newline() {
                    parser.consume_newline();
                    return Ok(());
                }
                return Err(parser
                    .err("unexpected token after child block; expected newline, ';', or '}'")
                    .with_help("terminate the node with a newline or ';' before starting another node")
                    .into_config_error(source, "KDL Document"));
            }
        }
    }
}

fn validate_def_children_block<'a>(
    parser: &mut Parser<'a>,
    source: &'a str,
) -> Result<bool, KdlConfigError> {
    let mut entries: StackBuf<FastEntry<'a>, 8> = StackBuf::new();
    loop {
        parser
            .skip_linespace()
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        let Some(b) = parser.peek() else {
            return Ok(true);
        };
        if b == b'}' {
            return Ok(true);
        }
        if b == b';' {
            return Err(parser
                .err("unexpected standalone semicolon ';'")
                .into_config_error(source, "KDL Document"));
        }
        if parser.starts_slashdash() {
            let sd_pos = parser.at;
            parser.at += 2;
            parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            if parser.done() || parser.peek() == Some(b'}') {
                return Err(parser
                    .err_at(sd_pos, "expected a node after '/-' slashdash")
                    .into_config_error(source, "KDL Document"));
            }
            parser
                .skip_node(true)
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            continue;
        }
        if parser.peek() == Some(b'(') {
            parser
                .skip_type_annotation()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            parser
                .skip_node_space()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        }
        let name_str = parser
            .parse_string("node name")
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        if !name_str.quoted_or_raw
            && matches!(
                name_str.value.as_bytes().first().copied(),
                Some(b'+' | b'-' | b'!' | b'~' | b'&' | b'@')
            )
        {
            return Ok(false);
        }
        entries.clear();
        let has_children = parser
            .parse_stream_node_tail(true, &mut entries)
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        if has_children {
            return Ok(false);
        }
        for e in entries.iter() {
            if e.name.is_none()
                && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                && matches!(&e.value, FastValue::String(s) if s.starts_with('*'))
            {
                return Ok(false);
            }
        }
    }
}

fn validate_stream_sigil_nodes<'a, const N: usize>(
    parser: &mut Parser<'a>,
    source: &'a str,
    nested: bool,
    table: &StreamSigilTable<'a>,
    scratch: &mut StackBuf<FastEntry<'a>, N>,
) -> Result<bool, KdlConfigError> {
    loop {
        parser
            .skip_linespace()
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        let Some(b) = parser.peek() else {
            return Ok(true);
        };
        if b == b'}' {
            return if nested {
                Ok(true)
            } else {
                Err(parser
                    .err("unexpected closing brace '}' outside of a child block")
                    .into_config_error(source, "KDL Document"))
            };
        }
        if b == b';' {
            return Err(parser
                .err("unexpected standalone semicolon ';'")
                .into_config_error(source, "KDL Document"));
        }
        if parser.starts_slashdash() {
            let sd_pos = parser.at;
            parser.at += 2;
            parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            if parser.done() || parser.peek() == Some(b'}') {
                return Err(parser
                    .err_at(sd_pos, "expected a node after '/-' slashdash")
                    .into_config_error(source, "KDL Document"));
            }
            parser
                .skip_node(nested)
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            continue;
        }

        let node_start = parser.at;
        if parser.peek() == Some(b'(') {
            parser
                .skip_type_annotation()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            parser
                .skip_node_space()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        }
        let name_str = parser
            .parse_string("node name")
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;

        if !name_str.quoted_or_raw && name_str.value.starts_with('&') {
            if nested {
                return Ok(false);
            }
            parser.at = node_start;
            parser
                .skip_node(false)
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            continue;
        }
        if !name_str.quoted_or_raw && name_str.value.as_ref() == "@import" {
            return Ok(false);
        }

        scratch.clear();
        let has_children = parser
            .parse_stream_node_tail(nested, scratch)
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;

        let mut saw_keyed = false;
        let mut saw_splat = false;
        let mut matched_children_count = 0usize;
        for e in scratch.iter() {
            if e.name.is_some() {
                saw_keyed = true;
            } else if (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                && let FastValue::String(ref s) = e.value
                && let Some(splat_name) = s.strip_prefix('*')
            {
                if saw_keyed {
                    return Ok(false);
                }
                saw_splat = true;
                if !name_str.quoted_or_raw
                    && matches!(
                        name_str.value.as_bytes().first().copied(),
                        Some(b'+' | b'-' | b'!' | b'~')
                    )
                {
                    return Ok(false);
                }
                let Some(def_idx) = table.find_def(splat_name, name_str.value.as_ref()) else {
                    return Ok(false);
                };
                if table.defs[def_idx].children_start.is_some() {
                    matched_children_count += 1;
                }
            } else if saw_splat {
                // Local positional after splat -> let full expander report exact error.
                return Ok(false);
            }
        }

        if matched_children_count > 1 || (matched_children_count > 0 && has_children) {
            return Ok(false);
        }

        if has_children {
            if !validate_stream_sigil_nodes(parser, source, true, table, scratch)? {
                return Ok(false);
            }
            consume_closing_brace_and_terminator(parser, source, node_start, nested)?;
        }
    }
}

/// Single-pass streaming KDL v2 cursor reusing a stack-backed entry scratch buffer
/// (zero heap allocations for nodes with up to 16 entries).
pub struct StreamCursor<'a> {
    parser: Parser<'a>,
    entries: StackBuf<FastEntry<'a>, 16>,
    sigils: Option<StreamSigilTable<'a>>,
}

impl<'a> StreamCursor<'a> {
    #[inline]
    pub fn new(source: &'a str) -> Self {
        Self {
            parser: Parser::new(source),
            entries: StackBuf::new(),
            sigils: None,
        }
    }

    #[inline]
    pub fn with_sigils(source: &'a str, sigils: StreamSigilTable<'a>) -> Self {
        Self {
            parser: Parser::new(source),
            entries: StackBuf::new(),
            sigils: Some(sigils),
        }
    }

    #[inline]
    pub fn reset(&mut self) {
        self.parser = Parser::new(self.parser.source);
        self.entries.clear();
    }

    #[inline]
    pub fn source(&self) -> &'a str {
        self.parser.source
    }

    #[inline]
    pub fn pos(&self) -> usize {
        self.parser.at
    }

    #[inline]
    pub fn remaining_bytes(&self) -> usize {
        self.parser.bytes.len().saturating_sub(self.parser.at)
    }

    #[inline]
    pub fn checkpoint(&self) -> (usize, usize) {
        (self.parser.at, self.entries.len())
    }

    #[inline]
    pub fn rewind(&mut self, cp: (usize, usize)) {
        self.parser.at = cp.0;
        self.entries.truncate(cp.1);
    }

    #[inline]
    pub fn entries_of<'s>(&'s self, header: &StreamNodeHeader<'a>) -> &'s [FastEntry<'a>] {
        &self.entries[header.entries_start..header.entries_start + header.entries_len]
    }

    #[inline]
    pub fn release_entries(&mut self, header: &StreamNodeHeader<'a>) {
        self.entries.truncate(header.entries_start);
    }

    /// Parse the next node's header and entries (stopping immediately after `{` if it has a
    /// child block, or after its terminator if not).
    pub fn next_node_header(
        &mut self,
        nested: bool,
    ) -> Result<Option<StreamNodeHeader<'a>>, KdlConfigError> {
        let source = self.parser.source;
        let (node_start, name_str) = loop {
            loop {
                self.parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                let Some(b) = self.parser.peek() else {
                    return Ok(None);
                };
                if b == b'}' {
                    return if nested {
                        Ok(None)
                    } else {
                        Err(self
                            .parser
                            .err("unexpected closing brace '}' outside of a child block")
                            .into_config_error(source, "KDL Document"))
                    };
                }
                if b == b';' {
                    return Err(self
                        .parser
                        .err("unexpected standalone semicolon ';'")
                        .into_config_error(source, "KDL Document"));
                }
                if self.parser.starts_slashdash() {
                    let sd_pos = self.parser.at;
                    self.parser.at += 2;
                    self.parser
                        .skip_linespace()
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    if self.parser.done() || self.parser.peek() == Some(b'}') {
                        return Err(self
                            .parser
                            .err_at(sd_pos, "expected a node after '/-' slashdash")
                            .into_config_error(source, "KDL Document"));
                    }
                    self.parser
                        .skip_node(nested)
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    continue;
                }
                break;
            }

            let node_start = self.parser.at;
            if self.parser.peek() == Some(b'(') {
                self.parser
                    .skip_type_annotation()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                self.parser
                    .skip_node_space()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            }
            let name_str = self
                .parser
                .parse_string("node name")
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;

            if self.sigils.is_some()
                && !nested
                && !name_str.quoted_or_raw
                && name_str.value.starts_with('&')
            {
                self.parser.at = node_start;
                self.parser
                    .skip_node(false)
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                continue;
            }
            break (node_start, name_str);
        };

        let entries_start = self.entries.len();
        let mut has_children_block = self
            .parser
            .parse_stream_node_tail(nested, &mut self.entries)
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;

        let mut spliced_resume_at = None;
        if let Some(ref mut table) = self.sigils {
            let has_splat = self.entries[entries_start..].iter().any(|e| {
                e.name.is_none()
                    && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                    && matches!(&e.value, FastValue::String(s) if s.starts_with('*'))
            });
            if has_splat {
                table.splice_scratch.clear();
                let mut spliced_child_start = None;
                // 1. Copy local positionals before splats, then expand splats in order.
                for i in entries_start..self.entries.len() {
                    let e = &self.entries[i];
                    if e.name.is_none()
                        && (e.flags & ENTRY_FLAG_VAL_QUOTED_OR_RAW) == 0
                        && let FastValue::String(ref s) = e.value
                        && let Some(splat_name) = s.strip_prefix('*')
                    {
                        if let Some(def_idx) = table.find_def(splat_name, name_str.value.as_ref()) {
                            let def = &table.defs[def_idx];
                            if def.children_start.is_some() {
                                spliced_child_start = def.children_start;
                            }
                            let ds = def.entries_start;
                            let de = ds + def.entries_len;
                            for j in ds..de {
                                let fe = table.def_entries[j].clone();
                                if let Some(ref k) = fe.name {
                                    table
                                        .splice_scratch
                                        .retain(|ex| ex.name.as_deref() != Some(k.as_ref()));
                                }
                                table.splice_scratch.push(fe);
                            }
                        }
                    } else if e.name.is_none() {
                        table.splice_scratch.push(e.clone());
                    }
                }
                // 2. Apply local keyed entries (local overrides fragment).
                for i in entries_start..self.entries.len() {
                    let e = &self.entries[i];
                    if let Some(ref k) = e.name {
                        table
                            .splice_scratch
                            .retain(|ex| ex.name.as_deref() != Some(k.as_ref()));
                        table.splice_scratch.push(e.clone());
                    }
                }
                self.entries.truncate(entries_start);
                self.entries.append_from(&mut table.splice_scratch);
                if let Some(c_start) = spliced_child_start {
                    spliced_resume_at = Some(self.parser.at);
                    self.parser.at = c_start;
                    has_children_block = true;
                }
            }
        }

        let entries_len = self.entries.len() - entries_start;
        Ok(Some(StreamNodeHeader {
            name: name_str.value,
            name_quoted_or_raw: name_str.quoted_or_raw,
            start: node_start,
            entries_start,
            entries_len,
            has_children_block,
            is_document_root: false,
            nested,
            spliced_resume_at,
        }))
    }

    /// Consume closing `}` (if not synthetic document root) and trailing node terminator.
    pub fn finish_children_block(
        &mut self,
        header: &StreamNodeHeader<'a>,
    ) -> Result<(), KdlConfigError> {
        if !header.has_children_block {
            return Ok(());
        }
        if let Some(resume_at) = header.spliced_resume_at {
            self.parser.at = resume_at;
            return Ok(());
        }
        let source = self.parser.source;
        if header.is_document_root {
            if !self.parser.done() {
                return Err(self
                    .parser
                    .err("unexpected trailing input")
                    .into_config_error(source, "KDL Document"));
            }
            return Ok(());
        }
        if self.parser.peek() != Some(b'}') {
            return Err(self
                .parser
                .err_at(header.start, "unclosed child block '{'")
                .with_help("add a matching '}' to close the child block")
                .into_config_error(source, "KDL Document"));
        }
        self.parser.at += 1; // consume '}'

        // Consume trailing node-space, optional slashdashed child blocks, and terminator.
        loop {
            self.parser
                .skip_node_space()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            let Some(b) = self.parser.peek() else {
                return Ok(());
            };
            match b {
                b'\n' | b'\r' => {
                    self.parser.consume_newline();
                    return Ok(());
                }
                b';' => {
                    self.parser.at += 1;
                    return Ok(());
                }
                b'}' => {
                    if !header.nested {
                        return Err(self
                            .parser
                            .err("unexpected closing brace '}' outside of a child block")
                            .into_config_error(source, "KDL Document"));
                    }
                    return Ok(());
                }
                b'/' if self.parser.peek_at(1) == Some(b'/') => {
                    self.parser
                        .skip_single_line_comment()
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    self.parser.consume_newline();
                    return Ok(());
                }
                b'/' if self.parser.peek_at(1) == Some(b'-') => {
                    let sd_pos = self.parser.at;
                    self.parser.at += 2;
                    self.parser
                        .skip_linespace()
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    if self.parser.peek() == Some(b'{') {
                        self.parser
                            .skip_children_block()
                            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    } else {
                        return Err(self
                            .parser
                            .err_at(
                                sd_pos,
                                "only a child block may be slashdashed after a node's child block",
                            )
                            .into_config_error(source, "KDL Document"));
                    }
                }
                b'{' => {
                    return Err(self
                        .parser
                        .err("node cannot have multiple child blocks")
                        .into_config_error(source, "KDL Document"));
                }
                _ => {
                    if self.parser.is_unicode_newline() {
                        self.parser.consume_newline();
                        return Ok(());
                    }
                    return Err(self
                        .parser
                        .err("unexpected token after child block; expected newline, ';', or '}'")
                        .with_help("terminate the node with a newline or ';' before starting another node")
                        .into_config_error(source, "KDL Document"));
                }
            }
        }
    }

    /// Skip the remaining children of `header` with zero allocations.
    pub fn skip_node_body(&mut self, header: &StreamNodeHeader<'a>) -> Result<(), KdlConfigError> {
        self.release_entries(header);
        if !header.has_children_block {
            return Ok(());
        }
        if let Some(resume_at) = header.spliced_resume_at {
            self.parser.at = resume_at;
            return Ok(());
        }
        let source = self.parser.source;
        loop {
            self.parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            let Some(b) = self.parser.peek() else {
                break;
            };
            if b == b'}' {
                break;
            }
            if b == b';' {
                return Err(self
                    .parser
                    .err("unexpected standalone semicolon ';'")
                    .into_config_error(source, "KDL Document"));
            }
            if self.parser.starts_slashdash() {
                let sd_pos = self.parser.at;
                self.parser.at += 2;
                self.parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if self.parser.done() || self.parser.peek() == Some(b'}') {
                    return Err(self
                        .parser
                        .err_at(sd_pos, "expected a node after '/-' slashdash")
                        .into_config_error(source, "KDL Document"));
                }
            }
            self.parser
                .skip_node(!header.is_document_root)
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        }
        self.finish_children_block(header)
    }

    /// Consume the child block (if any) of `header` and return whether it contained at least
    /// one non-slashdashed child node. Also releases `header`'s entries.
    pub fn consume_node_body_check_children(
        &mut self,
        header: &StreamNodeHeader<'a>,
    ) -> Result<bool, KdlConfigError> {
        self.release_entries(header);
        if !header.has_children_block {
            return Ok(false);
        }
        let mut had_child = false;
        let source = self.parser.source;
        loop {
            self.parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            let Some(b) = self.parser.peek() else {
                break;
            };
            if b == b'}' {
                break;
            }
            if b == b';' {
                return Err(self
                    .parser
                    .err("unexpected standalone semicolon ';'")
                    .into_config_error(source, "KDL Document"));
            }
            if self.parser.starts_slashdash() {
                let sd_pos = self.parser.at;
                self.parser.at += 2;
                self.parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if self.parser.done() || self.parser.peek() == Some(b'}') {
                    return Err(self
                        .parser
                        .err_at(sd_pos, "expected a node after '/-' slashdash")
                        .into_config_error(source, "KDL Document"));
                }
                self.parser
                    .skip_node(!header.is_document_root)
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                continue;
            }
            had_child = true;
            self.parser
                .skip_node(!header.is_document_root)
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        }
        self.finish_children_block(header)?;
        Ok(had_child)
    }

    /// Rewind to `header.start` and skip the entire node (entries + child block + terminator).
    /// Safe to call regardless of how far the cursor advanced after reading `header`.
    pub fn skip_whole_node(&mut self, header: &StreamNodeHeader<'a>) -> Result<(), KdlConfigError> {
        self.release_entries(header);
        if let Some(resume_at) = header.spliced_resume_at {
            self.parser.at = resume_at;
            return Ok(());
        }
        if header.is_document_root {
            self.parser.at = self.parser.bytes.len();
            return Ok(());
        }
        self.parser.at = header.start;
        self.parser
            .skip_node(header.nested)
            .map_err(|e| e.into_config_error(self.parser.source, "KDL Document"))
    }

    /// Materialize the node described by `header` (and its entire subtree) into a [`KdlNode`],
    /// advancing the cursor past that node.
    #[cold]
    pub fn materialize_kdl_node(
        &mut self,
        header: &StreamNodeHeader<'a>,
    ) -> Result<KdlNode, KdlConfigError> {
        self.release_entries(header);
        if header.is_document_root {
            self.parser = Parser::new(self.parser.source);
            let doc = self
                .parser
                .parse_document()
                .map_err(|e| e.into_config_error(self.parser.source, "KDL Document"))?;
            let mut wrapper = KdlNode::new(header.name.as_ref());
            wrapper.set_children(doc);
            return Ok(wrapper);
        }
        self.parser.at = header.start;
        self.parser
            .parse_node_preserving(header.nested, "")
            .map_err(|e| e.into_config_error(self.parser.source, "KDL Document"))
    }

    /// Materialize the node described by `header` (and its entire subtree) directly into
    /// `arena` as an [`crate::ArenaNode`] with zero heap allocations.
    pub fn materialize_arena_node(
        &mut self,
        header: &StreamNodeHeader<'a>,
        arena: &'a crate::KdlArena,
    ) -> Result<crate::ArenaNode<'a>, KdlConfigError> {
        let name: &'a str = match &header.name {
            Cow::Borrowed(s) => s,
            Cow::Owned(s) => arena.alloc_str(s),
        };
        let mut args = crate::ArenaCollector::new();
        let mut attrs = crate::ArenaCollector::new();
        for entry in self.entries_of(header) {
            let val = crate::ArenaValue::from_fast_in(&entry.value, arena);
            if let Some(ref key_cow) = entry.name {
                let k: &'a str = match key_cow {
                    Cow::Borrowed(s) => s,
                    Cow::Owned(s) => arena.alloc_str(s),
                };
                attrs.push(arena, (k, val));
            } else {
                args.push(arena, val);
            }
        }
        self.release_entries(header);
        let mut children = crate::ArenaCollector::new();
        if header.has_children_block {
            while let Some(ch) = self.next_node_header(!header.is_document_root)? {
                let child_node = self.materialize_arena_node(&ch, arena)?;
                children.push(arena, child_node);
            }
            self.finish_children_block(header)?;
        }
        Ok(crate::ArenaNode {
            name,
            modifier: header.modifier(),
            args: args.finish(arena),
            attrs: attrs.finish(arena),
            extra_attrs: &[],
            flags: &[],
            children: children.finish(arena),
            field_order: crate::FieldOrder::Canonical,
            bare_identifiers: false,
        })
    }
}

/// Span-annotated KDL entry used by [`PatchCursor`] for zero-allocation round-trip updates.
pub struct PatchEntry<'a> {
    pub full_start: usize,
    pub val_start: usize,
    pub val_end: usize,
    pub full_end: usize,
    pub name: Option<Cow<'a, str>>,
    pub value: FastValue<'a>,
    pub val_quoted_or_raw: bool,
}

impl<'a> PatchEntry<'a> {
    #[inline]
    pub fn name_str(&self) -> Option<&str> {
        self.name.as_deref()
    }
}

/// Span-annotated node header yielded by [`PatchCursor`] for lossless surgical patching.
pub struct PatchNodeHeader<'a> {
    pub leading_start: usize,
    pub node_start: usize,
    pub name_start: usize,
    pub name_end: usize,
    pub name: Cow<'a, str>,
    pub name_quoted_or_raw: bool,
    pub entries_start: usize,
    pub entries_len: usize,
    pub after_entries: usize,
    pub open_brace_after: Option<usize>,
    pub node_end: usize,
    pub nested: bool,
}

impl<'a> PatchNodeHeader<'a> {
    #[inline]
    pub fn base_name(&self) -> &str {
        let raw = self.name.as_ref();
        if self.name_quoted_or_raw {
            return raw;
        }
        match raw.as_bytes().first().copied() {
            Some(b'+' | b'-' | b'!' | b'~') => &raw[1..],
            _ => raw,
        }
    }

    #[inline]
    pub fn name_str(&self) -> &str {
        self.base_name()
    }
}

/// Zero-copy streaming cursor for format-preserving round-trip updates.
///
/// Reuses a stack-backed entry scratch buffer (zero heap allocations for nodes with up to
/// 16 entries) and emits unchanged source slices directly into the output `String`.
pub struct PatchCursor<'a> {
    parser: Parser<'a>,
    entries: StackBuf<PatchEntry<'a>, 16>,
    trailing_start: usize,
}

impl<'a> PatchCursor<'a> {
    #[inline]
    pub fn new(source: &'a str) -> Self {
        Self {
            parser: Parser::new(source),
            entries: StackBuf::new(),
            trailing_start: 0,
        }
    }

    #[inline]
    pub fn source(&self) -> &'a str {
        self.parser.source
    }

    #[inline]
    pub fn entries_of<'s>(&'s self, header: &PatchNodeHeader<'a>) -> &'s [PatchEntry<'a>] {
        &self.entries[header.entries_start..header.entries_start + header.entries_len]
    }

    #[inline]
    pub fn release_entries(&mut self, header: &PatchNodeHeader<'a>) {
        self.entries.truncate(header.entries_start);
    }

    /// Parse the next node header and entries with exact source byte spans.
    pub fn next_node_header(
        &mut self,
        nested: bool,
    ) -> Result<Option<PatchNodeHeader<'a>>, KdlConfigError> {
        let source = self.parser.source;
        let leading_start = self.parser.at;
        loop {
            self.parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            let Some(b) = self.parser.peek() else {
                self.trailing_start = leading_start;
                return Ok(None);
            };
            if b == b'}' {
                return if nested {
                    self.trailing_start = leading_start;
                    Ok(None)
                } else {
                    Err(self
                        .parser
                        .err("unexpected closing brace '}' outside of a child block")
                        .into_config_error(source, "KDL Document"))
                };
            }
            if b == b';' {
                return Err(self
                    .parser
                    .err("unexpected standalone semicolon ';'")
                    .into_config_error(source, "KDL Document"));
            }
            if self.parser.starts_slashdash() {
                let sd_pos = self.parser.at;
                self.parser.at += 2;
                self.parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if self.parser.done() || self.parser.peek() == Some(b'}') {
                    return Err(self
                        .parser
                        .err_at(sd_pos, "expected a node after '/-' slashdash")
                        .into_config_error(source, "KDL Document"));
                }
                self.parser
                    .skip_node(nested)
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                continue;
            }
            break;
        }

        let node_start = self.parser.at;
        if self.parser.peek() == Some(b'(') {
            self.parser
                .skip_type_annotation()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            self.parser
                .skip_node_space()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        }
        let name_str = self
            .parser
            .parse_string("node name")
            .map_err(|e| e.into_config_error(source, "KDL Document"))?;

        let entries_start = self.entries.len();
        let mut after_entries = self.parser.at;
        let mut had_space = false;
        let open_brace_after;
        let node_end;

        loop {
            let ws_before = self.parser.at;
            self.parser
                .skip_node_space()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            if self.parser.at > ws_before {
                had_space = true;
            }

            let Some(b) = self.parser.peek() else {
                open_brace_after = None;
                node_end = self.parser.at;
                break;
            };

            match b {
                b'\n' | b'\r' => {
                    self.parser.consume_newline();
                    open_brace_after = None;
                    node_end = self.parser.at;
                    break;
                }
                b';' => {
                    self.parser.at += 1;
                    open_brace_after = None;
                    node_end = self.parser.at;
                    break;
                }
                b'}' => {
                    if !nested {
                        return Err(self
                            .parser
                            .err("unexpected closing brace '}' outside of a child block")
                            .into_config_error(source, "KDL Document"));
                    }
                    open_brace_after = None;
                    node_end = self.parser.at;
                    break;
                }
                b'/' if self.parser.peek_at(1) == Some(b'/') => {
                    self.parser
                        .skip_single_line_comment()
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    self.parser.consume_newline();
                    open_brace_after = None;
                    node_end = self.parser.at;
                    break;
                }
                b'/' if self.parser.peek_at(1) == Some(b'-') => {
                    if !had_space {
                        return Err(self
                            .parser
                            .err("expected whitespace before '/-' slashdash")
                            .into_config_error(source, "KDL Document"));
                    }
                    self.parser.at += 2;
                    self.parser
                        .skip_linespace()
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    if self.parser.peek() == Some(b'{') {
                        self.parser
                            .skip_children_block()
                            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                        had_space = true;
                    } else {
                        self.parser
                            .skip_entry()
                            .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                        had_space = false;
                    }
                    after_entries = self.parser.at;
                }
                b'{' => {
                    self.parser.at += 1;
                    open_brace_after = Some(self.parser.at);
                    node_end = self.parser.at;
                    break;
                }
                _ => {
                    if self.parser.is_unicode_newline() {
                        self.parser.consume_newline();
                        open_brace_after = None;
                        node_end = self.parser.at;
                        break;
                    }
                    if !had_space {
                        return Err(self
                            .parser
                            .err("expected whitespace between node items")
                            .into_config_error(source, "KDL Document"));
                    }
                    self.parser
                        .parse_patch_entry(&mut self.entries, ws_before)
                        .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                    after_entries = self.parser.at;
                    had_space = false;
                }
            }
        }

        let entries_len = self.entries.len() - entries_start;
        Ok(Some(PatchNodeHeader {
            leading_start,
            node_start,
            name_start: name_str.start,
            name_end: name_str.end,
            name: name_str.value,
            name_quoted_or_raw: name_str.quoted_or_raw,
            entries_start,
            entries_len,
            after_entries,
            open_brace_after,
            node_end,
            nested,
        }))
    }

    /// Consume closing `}` + trailing terminator and emit the trailing child-block slice verbatim.
    #[inline]
    pub fn finish_children_block(
        &mut self,
        header: &PatchNodeHeader<'a>,
        out: &mut String,
    ) -> Result<(), KdlConfigError> {
        if header.open_brace_after.is_none() {
            return Ok(());
        }
        let tail_start = self.trailing_start;
        let source = self.parser.source;
        consume_closing_brace_and_terminator(
            &mut self.parser,
            source,
            header.node_start,
            header.nested,
        )?;
        out.push_str(&source[tail_start..self.parser.at]);
        Ok(())
    }

    /// Copy the remaining child block (everything after `{`, including `}` + terminator) verbatim.
    pub fn copy_children_block_verbatim(
        &mut self,
        header: &PatchNodeHeader<'a>,
        out: &mut String,
    ) -> Result<(), KdlConfigError> {
        let Some(after_brace) = header.open_brace_after else {
            return Ok(());
        };
        let source = self.parser.source;
        loop {
            self.parser
                .skip_linespace()
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
            let Some(b) = self.parser.peek() else {
                break;
            };
            if b == b'}' {
                break;
            }
            if b == b';' {
                return Err(self
                    .parser
                    .err("unexpected standalone semicolon ';'")
                    .into_config_error(source, "KDL Document"));
            }
            if self.parser.starts_slashdash() {
                let sd_pos = self.parser.at;
                self.parser.at += 2;
                self.parser
                    .skip_linespace()
                    .map_err(|e| e.into_config_error(source, "KDL Document"))?;
                if self.parser.done() || self.parser.peek() == Some(b'}') {
                    return Err(self
                        .parser
                        .err_at(sd_pos, "expected a node after '/-' slashdash")
                        .into_config_error(source, "KDL Document"));
                }
            }
            self.parser
                .skip_node(true)
                .map_err(|e| e.into_config_error(source, "KDL Document"))?;
        }
        consume_closing_brace_and_terminator(
            &mut self.parser,
            source,
            header.node_start,
            header.nested,
        )?;
        out.push_str(&source[after_brace..self.parser.at]);
        Ok(())
    }

    /// Copy an entire node (leading + header + optional child block + terminator) verbatim.
    pub fn copy_node_verbatim(
        &mut self,
        header: &PatchNodeHeader<'a>,
        out: &mut String,
    ) -> Result<(), KdlConfigError> {
        self.release_entries(header);
        if header.open_brace_after.is_some() {
            self.parser.at = header.node_start;
            self.parser
                .skip_node(header.nested)
                .map_err(|e| e.into_config_error(self.parser.source, "KDL Document"))?;
            out.push_str(&self.parser.source[header.leading_start..self.parser.at]);
        } else {
            out.push_str(&self.parser.source[header.leading_start..header.node_end]);
        }
        Ok(())
    }

    /// Emit any remaining trailing whitespace/comments at the end of the document.
    #[inline]
    pub fn finish_document(&self, out: &mut String) {
        out.push_str(&self.parser.source[self.trailing_start..]);
    }
}

#[derive(Debug)]
struct ParseError {
    offset: usize,
    detail: String,
    help: Option<&'static str>,
}

impl ParseError {
    fn new(offset: usize, detail: impl Into<String>) -> Self {
        Self {
            offset,
            detail: detail.into(),
            help: None,
        }
    }

    fn with_help(mut self, help: &'static str) -> Self {
        self.help = Some(help);
        self
    }

    fn into_config_error(self, source: &str, struct_name: &str) -> KdlConfigError {
        let index = LineIndex::new(source);
        let location = index.location(self.offset);
        let snippet = line_snippet(source, self.offset);

        let mut message = format!("detail: {}", self.detail);
        if !snippet.is_empty() {
            message.push_str(&format!("; near: {snippet:?}"));
        }
        if let Some(help) = self.help {
            message.push_str(&format!("; help: {help}"));
        }

        KdlConfigError {
            struct_name: struct_name.to_string(),
            field_name: None,
            kdl_key: None,
            placement: Placement::Unknown,
            required: true,
            kind: ErrorKind::Parse(message),
            node_path: None,
            location: Some(location),
        }
    }
}

fn line_snippet(source: &str, offset: usize) -> &str {
    let clamped = offset.min(source.len());
    let mut start = clamped;
    while start > 0 && !source.is_char_boundary(start) {
        start -= 1;
    }
    let line_start = source[..start]
        .rfind(['\n', '\r'])
        .map_or(0, |pos| pos + 1);
    let line_end = source[start..]
        .find(['\n', '\r'])
        .map_or(source.len(), |rel| start + rel);
    let line = source[line_start..line_end].trim();
    if line.len() <= 80 {
        line
    } else {
        let mut end = 80;
        while end > 0 && !line.is_char_boundary(end) {
            end -= 1;
        }
        &line[..end]
    }
}

struct Parser<'a> {
    source: &'a str,
    bytes: &'a [u8],
    at: usize,
}

struct ParsedString<'a> {
    value: Cow<'a, str>,
    start: usize,
    end: usize,
    quoted_or_raw: bool,
    raw_slice: &'a str,
}

enum ParsedToken<'a> {
    String(ParsedString<'a>),
    Value {
        value: KdlValue,
        start: usize,
        end: usize,
    },
}

impl<'a> Parser<'a> {
    #[inline]
    fn new(source: &'a str) -> Self {
        let mut at = 0;
        if source.starts_with('\u{FEFF}') {
            at = '\u{FEFF}'.len_utf8();
        }
        Self {
            source,
            bytes: source.as_bytes(),
            at,
        }
    }

    #[inline]
    fn done(&self) -> bool {
        self.at >= self.bytes.len()
    }

    #[inline]
    fn peek(&self) -> Option<u8> {
        self.bytes.get(self.at).copied()
    }

    #[inline]
    fn peek_at(&self, delta: usize) -> Option<u8> {
        self.bytes.get(self.at + delta).copied()
    }

    #[inline]
    fn peek_char(&self) -> Option<char> {
        let b = self.peek()?;
        if b < 0x80 {
            Some(b as char)
        } else {
            self.source[self.at..].chars().next()
        }
    }

    fn err(&self, detail: impl Into<String>) -> ParseError {
        ParseError::new(self.at, detail)
    }

    fn err_at(&self, offset: usize, detail: impl Into<String>) -> ParseError {
        ParseError::new(offset, detail)
    }

    fn parse_document(&mut self) -> Result<KdlDocument, ParseError> {
        let nodes = self.parse_nodes(false)?;
        if !self.done() {
            return Err(self.err("unexpected trailing input"));
        }
        let mut doc = KdlDocument::new();
        *doc.nodes_mut() = nodes;
        doc.set_span((0, self.source.len()));
        Ok(doc)
    }

    fn parse_document_preserving(&mut self) -> Result<KdlDocument, ParseError> {
        let bom_leading = &self.source[0..self.at];
        let mut doc = self.parse_nodes_preserving(false, bom_leading)?;
        if !self.done() {
            return Err(self.err("unexpected trailing input"));
        }
        doc.set_span((0, self.source.len()));
        Ok(doc)
    }

    fn parse_nodes_preserving(
        &mut self,
        nested: bool,
        doc_leading: &str,
    ) -> Result<KdlDocument, ParseError> {
        let mut nodes = Vec::new();
        let trailing: String;
        loop {
            let leading_start = self.at;
            loop {
                self.skip_linespace()?;
                if self.starts_slashdash() {
                    let sd_pos = self.at;
                    self.at += 2;
                    self.skip_linespace()?;
                    if self.done() || self.peek() == Some(b'}') {
                        return Err(self.err_at(sd_pos, "expected a node after '/-' slashdash"));
                    }
                    self.skip_node(nested)?;
                    continue;
                }
                break;
            }
            let Some(b) = self.peek() else {
                trailing = self.source[leading_start..self.at].to_owned();
                break;
            };
            if b == b'}' {
                if nested {
                    trailing = self.source[leading_start..self.at].to_owned();
                    break;
                } else {
                    return Err(
                        self.err("unexpected closing brace '}' outside of a child block")
                    );
                }
            }
            if b == b';' {
                return Err(self.err("unexpected standalone semicolon ';'"));
            }
            let node_leading = &self.source[leading_start..self.at];
            nodes.push(self.parse_node_preserving(nested, node_leading)?);
        }

        let mut doc = KdlDocument::new();
        *doc.nodes_mut() = nodes;
        doc.set_format(KdlDocumentFormat {
            leading: doc_leading.to_owned(),
            trailing,
        });
        Ok(doc)
    }

    fn parse_type_annotation_preserving(
        &mut self,
    ) -> Result<(KdlIdentifier, &'a str, &'a str, &'a str), ParseError> {
        let open_pos = self.at;
        debug_assert_eq!(self.peek(), Some(b'('));
        self.at += 1;
        let bt_start = self.at;
        self.skip_node_space()?;
        let before_ty_name = &self.source[bt_start..self.at];
        let ty_str = self.parse_string("type annotation")?;
        let atn_start = self.at;
        self.skip_node_space()?;
        let after_ty_name = &self.source[atn_start..self.at];
        if self.peek() != Some(b')') {
            return Err(self
                .err_at(open_pos, "unclosed type annotation '('")
                .with_help("close the type annotation with ')'"));
        }
        self.at += 1;
        let at_start = self.at;
        self.skip_node_space()?;
        let after_ty = &self.source[at_start..self.at];
        let mut ident = KdlIdentifier::from(ty_str.value.into_owned());
        ident.set_span((ty_str.start, ty_str.end - ty_str.start));
        if ty_str.quoted_or_raw {
            ident.set_repr(ty_str.raw_slice);
        }
        Ok((ident, before_ty_name, after_ty_name, after_ty))
    }

    fn parse_node_preserving(
        &mut self,
        nested: bool,
        leading: &str,
    ) -> Result<KdlNode, ParseError> {
        let node_start = self.at;
        let mut fmt = KdlNodeFormat {
            leading: leading.to_owned(),
            ..Default::default()
        };

        let ty = if self.peek() == Some(b'(') {
            let (ty_ident, bt, atn, at) = self.parse_type_annotation_preserving()?;
            fmt.before_ty_name = bt.to_owned();
            fmt.after_ty_name = atn.to_owned();
            fmt.after_ty = at.to_owned();
            Some(ty_ident)
        } else {
            None
        };

        let name_str = self.parse_string("node name")?;
        let mut name_ident = KdlIdentifier::from(name_str.value.into_owned());
        name_ident.set_span((name_str.start, name_str.end - name_str.start));
        if name_str.quoted_or_raw {
            name_ident.set_repr(name_str.raw_slice);
        }

        let mut node = KdlNode::new(name_ident);
        if let Some(ty_ident) = ty {
            node.set_ty(ty_ident);
        }

        let mut saw_children_block = false;
        let mut had_space = false;
        let mut ws_start = self.at;

        loop {
            let s0 = self.at;
            self.skip_node_space()?;
            if self.at > s0 {
                had_space = true;
            }

            let Some(b) = self.peek() else {
                fmt.before_terminator = self.source[ws_start..self.at].to_owned();
                break;
            };

            match b {
                b'\n' | b'\r' => {
                    fmt.before_terminator = self.source[ws_start..self.at].to_owned();
                    let t0 = self.at;
                    self.consume_newline();
                    fmt.terminator = self.source[t0..self.at].to_owned();
                    break;
                }
                b';' => {
                    fmt.before_terminator = self.source[ws_start..self.at].to_owned();
                    self.at += 1;
                    fmt.terminator = ";".to_owned();
                    break;
                }
                b'}' => {
                    if !nested {
                        return Err(
                            self.err("unexpected closing brace '}' outside of a child block")
                        );
                    }
                    fmt.before_terminator = self.source[ws_start..self.at].to_owned();
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'/') => {
                    self.skip_single_line_comment()?;
                    fmt.before_terminator = self.source[ws_start..self.at].to_owned();
                    let t0 = self.at;
                    self.consume_newline();
                    fmt.terminator = self.source[t0..self.at].to_owned();
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'-') => {
                    if !had_space && !saw_children_block {
                        return Err(self.err("expected whitespace before '/-' slashdash"));
                    }
                    let sd_pos = self.at;
                    self.at += 2;
                    self.skip_linespace()?;
                    if self.peek() == Some(b'{') {
                        self.skip_children_block()?;
                        had_space = true;
                    } else if saw_children_block {
                        return Err(self.err_at(
                            sd_pos,
                            "only a child block may be slashdashed after a node's child block",
                        ));
                    } else {
                        self.skip_entry()?;
                        had_space = false;
                    }
                }
                b'{' => {
                    if saw_children_block {
                        return Err(self.err("node cannot have multiple child blocks"));
                    }
                    fmt.before_children = self.source[ws_start..self.at].to_owned();
                    let open_pos = self.at;
                    self.at += 1;
                    let inner_start = self.at;
                    let mut child_doc = self.parse_nodes_preserving(true, "")?;
                    if self.peek() != Some(b'}') {
                        return Err(self
                            .err_at(open_pos, "unclosed child block '{'")
                            .with_help("add a matching '}' to close the child block"));
                    }
                    let inner_end = self.at;
                    self.at += 1;
                    child_doc.set_span((inner_start, inner_end - inner_start));
                    node.set_children(child_doc);
                    saw_children_block = true;
                    had_space = true;
                    ws_start = self.at;
                }
                _ => {
                    if self.is_unicode_newline() {
                        fmt.before_terminator = self.source[ws_start..self.at].to_owned();
                        let t0 = self.at;
                        self.consume_newline();
                        fmt.terminator = self.source[t0..self.at].to_owned();
                        break;
                    }
                    if saw_children_block {
                        return Err(self
                            .err(
                                "unexpected token after child block; expected newline, ';', or '}'",
                            )
                            .with_help(
                                "terminate the node with a newline or ';' before starting another node",
                            ));
                    }
                    if !had_space {
                        return Err(self.err("expected whitespace between node items"));
                    }
                    let entry_leading = &self.source[ws_start..self.at];
                    node.entries_mut()
                        .push(self.parse_entry_preserving(entry_leading)?);
                    had_space = false;
                    ws_start = self.at;
                }
            }
        }

        node.set_span((node_start, self.at - node_start));
        node.set_format(fmt);
        Ok(node)
    }

    fn parse_entry_preserving(&mut self, leading: &str) -> Result<KdlEntry, ParseError> {
        let entry_start = self.at;
        let mut fmt = KdlEntryFormat {
            leading: leading.to_owned(),
            ..Default::default()
        };

        if self.peek() == Some(b'(') {
            let (ty, bt, atn, at) = self.parse_type_annotation_preserving()?;
            fmt.before_ty_name = bt.to_owned();
            fmt.after_ty_name = atn.to_owned();
            fmt.after_ty = at.to_owned();
            let tok = self.parse_token()?;
            let (value, val_start, val_end) = match tok {
                ParsedToken::String(s) => (KdlValue::String(s.value.into_owned()), s.start, s.end),
                ParsedToken::Value { value, start, end } => (value, start, end),
            };
            fmt.value_repr = self.source[val_start..val_end].to_owned();
            let mut entry = KdlEntry::new(value);
            entry.set_ty(ty);
            entry.set_span((entry_start, val_end - entry_start));
            entry.set_format(fmt);
            return Ok(entry);
        }

        let first = self.parse_token()?;
        let checkpoint = self.at;
        self.skip_node_space()?;
        if self.peek() == Some(b'=') {
            let ParsedToken::String(key_str) = first else {
                return Err(self.err_at(entry_start, "property key must be a string or identifier"));
            };
            fmt.after_key = self.source[checkpoint..self.at].to_owned();
            self.at += 1; // consume '='
            let after_eq_start = self.at;
            self.skip_node_space()?;
            fmt.after_eq = self.source[after_eq_start..self.at].to_owned();

            let val_ty = if self.peek() == Some(b'(') {
                let (ty, bt, atn, at) = self.parse_type_annotation_preserving()?;
                fmt.before_ty_name = bt.to_owned();
                fmt.after_ty_name = atn.to_owned();
                fmt.after_ty = at.to_owned();
                Some(ty)
            } else {
                None
            };

            let val_tok = self.parse_token()?;
            let (value, val_start, val_end) = match val_tok {
                ParsedToken::String(s) => (KdlValue::String(s.value.into_owned()), s.start, s.end),
                ParsedToken::Value { value, start, end } => (value, start, end),
            };
            fmt.value_repr = self.source[val_start..val_end].to_owned();

            let mut key_ident = KdlIdentifier::from(key_str.value.into_owned());
            key_ident.set_span((key_str.start, key_str.end - key_str.start));
            if key_str.quoted_or_raw {
                key_ident.set_repr(key_str.raw_slice);
            }
            let mut entry = KdlEntry::new_prop(key_ident, value);
            if let Some(ty) = val_ty {
                entry.set_ty(ty);
            }
            entry.set_span((entry_start, val_end - entry_start));
            entry.set_format(fmt);
            return Ok(entry);
        }

        self.at = checkpoint;
        let (value, val_start, val_end) = match first {
            ParsedToken::String(s) => (KdlValue::String(s.value.into_owned()), s.start, s.end),
            ParsedToken::Value { value, start, end } => (value, start, end),
        };
        fmt.value_repr = self.source[val_start..val_end].to_owned();
        let mut entry = KdlEntry::new(value);
        entry.set_span((entry_start, val_end - entry_start));
        entry.set_format(fmt);
        Ok(entry)
    }

    fn parse_fast_document(&mut self) -> Result<FastDoc<'a>, ParseError> {
        let len = self.source.len();
        let mut doc = FastDoc {
            source: self.source,
            nodes: Vec::with_capacity((len / 56).max(8)),
            entries: Vec::with_capacity((len / 12).max(16)),
            child_indices: Vec::with_capacity((len / 56).max(8)),
            root_start: 0,
            root_len: 0,
            has_sigils: false,
            node_tys: Vec::new(),
            entry_tys: Vec::new(),
            node_name_reprs: Vec::new(),
            entry_name_reprs: Vec::new(),
            entry_val_reprs: Vec::new(),
        };
        let mut child_stack: Vec<u32> = Vec::with_capacity((len / 256).max(64));
        let (root_start, root_len) = self.parse_fast_nodes(false, &mut doc, &mut child_stack)?;
        if !self.done() {
            return Err(self.err("unexpected trailing input"));
        }
        doc.root_start = root_start;
        doc.root_len = root_len;
        Ok(doc)
    }

    fn parse_fast_nodes(
        &mut self,
        nested: bool,
        doc: &mut FastDoc<'a>,
        child_stack: &mut Vec<u32>,
    ) -> Result<(u32, u32), ParseError> {
        let mark = child_stack.len();
        loop {
            self.skip_linespace()?;
            let Some(b) = self.peek() else {
                break;
            };
            if b == b'}' {
                if nested {
                    break;
                } else {
                    return Err(
                        self.err("unexpected closing brace '}' outside of a child block")
                    );
                }
            }
            if b == b';' {
                return Err(self.err("unexpected standalone semicolon ';'"));
            }

            let slashed = if self.starts_slashdash() {
                let sd_pos = self.at;
                self.at += 2;
                self.skip_linespace()?;
                if self.done() || self.peek() == Some(b'}') {
                    return Err(self.err_at(sd_pos, "expected a node after '/-' slashdash"));
                }
                true
            } else {
                false
            };

            if slashed {
                self.skip_node(nested)?;
            } else {
                let idx = self.parse_fast_node(nested, doc, child_stack)?;
                child_stack.push(idx);
            }
        }
        let start = doc.child_indices.len() as u32;
        doc.child_indices.extend_from_slice(&child_stack[mark..]);
        child_stack.truncate(mark);
        let count = doc.child_indices.len() as u32 - start;
        Ok((start, count))
    }

    fn parse_fast_node(
        &mut self,
        nested: bool,
        doc: &mut FastDoc<'a>,
        child_stack: &mut Vec<u32>,
    ) -> Result<u32, ParseError> {
        let node_start = self.at;
        let node_idx = doc.nodes.len() as u32;

        let mut flags = 0u8;
        if self.peek() == Some(b'(') {
            let ty_str = self.parse_fast_type_annotation()?;
            self.skip_node_space()?;
            doc.node_tys.push((node_idx, ty_str));
            flags |= NODE_FLAG_HAS_TY;
        }

        let name_str = self.parse_string("node name")?;
        if name_str.quoted_or_raw {
            flags |= NODE_FLAG_NAME_QUOTED_OR_RAW;
            doc.node_name_reprs.push((
                node_idx,
                (name_str.start as u32, (name_str.end - name_str.start) as u32),
            ));
        } else if matches!(name_str.value.as_bytes().first().copied(), Some(b'&' | b'@')) {
            doc.has_sigils = true;
        }

        let entries_start = doc.entries.len() as u32;
        doc.nodes.push(FastNode {
            name: name_str.value,
            entries_start,
            entries_len: 0,
            children_start: 0,
            children_len: 0,
            start: node_start as u32,
            len: 0,
            flags,
        });

        let mut saw_children_block = false;
        let mut had_space = false;
        let mut children_start = 0u32;
        let mut children_len = 0u32;
        let mut entries_finalized = false;

        loop {
            let ws_before = self.at;
            self.skip_node_space()?;
            if self.at > ws_before {
                had_space = true;
            }

            let Some(b) = self.peek() else {
                break;
            };

            match b {
                b'\n' | b'\r' => {
                    self.consume_newline();
                    break;
                }
                b';' => {
                    self.at += 1;
                    break;
                }
                b'}' => {
                    if !nested {
                        return Err(
                            self.err("unexpected closing brace '}' outside of a child block")
                        );
                    }
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'/') => {
                    self.skip_single_line_comment()?;
                    self.consume_newline();
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'-') => {
                    if !had_space && !saw_children_block {
                        return Err(self.err("expected whitespace before '/-' slashdash"));
                    }
                    let sd_pos = self.at;
                    self.at += 2;
                    self.skip_linespace()?;
                    if self.peek() == Some(b'{') {
                        self.skip_children_block()?;
                        had_space = true;
                    } else if saw_children_block {
                        return Err(self.err_at(
                            sd_pos,
                            "only a child block may be slashdashed after a node's child block",
                        ));
                    } else {
                        self.skip_entry()?;
                        had_space = false;
                    }
                }
                b'{' => {
                    if saw_children_block {
                        return Err(self.err("node cannot have multiple child blocks"));
                    }
                    if !entries_finalized {
                        doc.nodes[node_idx as usize].entries_len =
                            doc.entries.len() as u32 - entries_start;
                        entries_finalized = true;
                    }
                    let open_pos = self.at;
                    self.at += 1;
                    let (cs, cl) = self.parse_fast_nodes(true, doc, child_stack)?;
                    if self.peek() != Some(b'}') {
                        return Err(self
                            .err_at(open_pos, "unclosed child block '{'")
                            .with_help("add a matching '}' to close the child block"));
                    }
                    self.at += 1;
                    children_start = cs;
                    children_len = cl;
                    saw_children_block = true;
                    had_space = true;
                }
                _ => {
                    if self.is_unicode_newline() {
                        self.consume_newline();
                        break;
                    }
                    if saw_children_block {
                        return Err(self
                            .err(
                                "unexpected token after child block; expected newline, ';', or '}'",
                            )
                            .with_help(
                                "terminate the node with a newline or ';' before starting another node",
                            ));
                    }
                    if !had_space {
                        return Err(self.err("expected whitespace between node items"));
                    }
                    self.parse_fast_entry(doc)?;
                    had_space = false;
                }
            }
        }

        let node_end = self.at;
        let n = &mut doc.nodes[node_idx as usize];
        if !entries_finalized {
            n.entries_len = doc.entries.len() as u32 - entries_start;
        }
        if saw_children_block {
            n.children_start = children_start;
            n.children_len = children_len;
            n.flags |= NODE_FLAG_HAS_CHILDREN_BLOCK;
        }
        n.len = (node_end - node_start) as u32;
        Ok(node_idx)
    }

    fn parse_fast_type_annotation(&mut self) -> Result<Cow<'a, str>, ParseError> {
        let open_pos = self.at;
        debug_assert_eq!(self.peek(), Some(b'('));
        self.at += 1;
        self.skip_node_space()?;
        let ty_str = self.parse_string("type annotation")?;
        self.skip_node_space()?;
        if self.peek() != Some(b')') {
            return Err(self
                .err_at(open_pos, "unclosed type annotation '('")
                .with_help("close the type annotation with ')'"));
        }
        self.at += 1;
        Ok(ty_str.value)
    }

    #[inline]
    fn fast_value_from_kdl(v: KdlValue) -> FastValue<'a> {
        match v {
            KdlValue::Integer(n) => FastValue::Int(n),
            KdlValue::Float(f) => FastValue::Float(f),
            KdlValue::Bool(b) => FastValue::Bool(b),
            KdlValue::Null => FastValue::Null,
            KdlValue::String(s) => FastValue::String(Cow::Owned(s)),
        }
    }

    fn parse_fast_entry(&mut self, doc: &mut FastDoc<'a>) -> Result<(), ParseError> {
        let entry_start = self.at;
        let entry_idx = doc.entries.len() as u32;

        if self.peek() == Some(b'(') {
            let ty = self.parse_fast_type_annotation()?;
            self.skip_node_space()?;
            let tok = self.parse_token()?;
            let (value, val_end, mut flags) = match tok {
                ParsedToken::String(s) => {
                    let f = if s.quoted_or_raw {
                        doc.entry_val_reprs
                            .push((entry_idx, (s.start as u32, (s.end - s.start) as u32)));
                        ENTRY_FLAG_VAL_QUOTED_OR_RAW
                    } else {
                        if s.value.as_bytes().first() == Some(&b'*') {
                            doc.has_sigils = true;
                        }
                        0
                    };
                    (FastValue::String(s.value), s.end, f)
                }
                ParsedToken::Value { value, end, .. } => (Self::fast_value_from_kdl(value), end, 0),
            };
            doc.entry_tys.push((entry_idx, ty));
            flags |= ENTRY_FLAG_HAS_TY;
            doc.entries.push(FastEntry {
                name: None,
                value,
                start: entry_start as u32,
                len: (val_end - entry_start) as u32,
                flags,
            });
            return Ok(());
        }

        let first = self.parse_token()?;
        let checkpoint = self.at;
        self.skip_node_space()?;
        if self.peek() == Some(b'=') {
            let ParsedToken::String(key_str) = first else {
                return Err(self.err_at(entry_start, "property key must be a string or identifier"));
            };
            self.at += 1;
            self.skip_node_space()?;

            let mut flags = if key_str.quoted_or_raw {
                doc.entry_name_reprs.push((
                    entry_idx,
                    (key_str.start as u32, (key_str.end - key_str.start) as u32),
                ));
                ENTRY_FLAG_NAME_QUOTED_OR_RAW
            } else {
                0
            };
            if self.peek() == Some(b'(') {
                let ty = self.parse_fast_type_annotation()?;
                self.skip_node_space()?;
                doc.entry_tys.push((entry_idx, ty));
                flags |= ENTRY_FLAG_HAS_TY;
            }

            let val_tok = self.parse_token()?;
            let (value, val_end) = match val_tok {
                ParsedToken::String(s) => {
                    if s.quoted_or_raw {
                        flags |= ENTRY_FLAG_VAL_QUOTED_OR_RAW;
                    }
                    (FastValue::String(s.value), s.end)
                }
                ParsedToken::Value { value, end, .. } => (Self::fast_value_from_kdl(value), end),
            };
            doc.entries.push(FastEntry {
                name: Some(key_str.value),
                value,
                start: entry_start as u32,
                len: (val_end - entry_start) as u32,
                flags,
            });
            return Ok(());
        }

        self.at = checkpoint;
        let (value, val_end, flags) = match first {
            ParsedToken::String(s) => {
                let f = if s.quoted_or_raw {
                    if s.value.as_bytes().first() == Some(&b'*') {
                        doc.entry_val_reprs
                            .push((entry_idx, (s.start as u32, (s.end - s.start) as u32)));
                    }
                    ENTRY_FLAG_VAL_QUOTED_OR_RAW
                } else {
                    if s.value.as_bytes().first() == Some(&b'*') {
                        doc.has_sigils = true;
                    }
                    0
                };
                (FastValue::String(s.value), s.end, f)
            }
            ParsedToken::Value { value, end, .. } => (Self::fast_value_from_kdl(value), end, 0),
        };
        doc.entries.push(FastEntry {
            name: None,
            value,
            start: entry_start as u32,
            len: (val_end - entry_start) as u32,
            flags,
        });
        Ok(())
    }

    fn parse_stream_node_tail<const N: usize>(
        &mut self,
        nested: bool,
        out: &mut StackBuf<FastEntry<'a>, N>,
    ) -> Result<bool, ParseError> {
        let mut had_space = false;
        loop {
            let ws_before = self.at;
            self.skip_node_space()?;
            if self.at > ws_before {
                had_space = true;
            }

            let Some(b) = self.peek() else {
                return Ok(false);
            };

            match b {
                b'\n' | b'\r' => {
                    self.consume_newline();
                    return Ok(false);
                }
                b';' => {
                    self.at += 1;
                    return Ok(false);
                }
                b'}' => {
                    if !nested {
                        return Err(
                            self.err("unexpected closing brace '}' outside of a child block")
                        );
                    }
                    return Ok(false);
                }
                b'/' if self.peek_at(1) == Some(b'/') => {
                    self.skip_single_line_comment()?;
                    self.consume_newline();
                    return Ok(false);
                }
                b'/' if self.peek_at(1) == Some(b'-') => {
                    if !had_space {
                        return Err(self.err("expected whitespace before '/-' slashdash"));
                    }
                    self.at += 2;
                    self.skip_linespace()?;
                    if self.peek() == Some(b'{') {
                        self.skip_children_block()?;
                        had_space = true;
                    } else {
                        self.skip_entry()?;
                        had_space = false;
                    }
                }
                b'{' => {
                    self.at += 1;
                    return Ok(true);
                }
                _ => {
                    if self.is_unicode_newline() {
                        self.consume_newline();
                        return Ok(false);
                    }
                    if !had_space {
                        return Err(self.err("expected whitespace between node items"));
                    }
                    self.parse_stream_entry(out)?;
                    had_space = false;
                }
            }
        }
    }

    fn parse_patch_entry<const N: usize>(
        &mut self,
        out: &mut StackBuf<PatchEntry<'a>, N>,
        full_start: usize,
    ) -> Result<(), ParseError> {
        let entry_start = self.at;
        if self.peek() == Some(b'(') {
            self.skip_type_annotation()?;
            self.skip_node_space()?;
            let tok = self.parse_token()?;
            let (value, val_start, val_end, val_quoted_or_raw) = match tok {
                ParsedToken::String(s) => (
                    FastValue::String(s.value),
                    s.start,
                    s.end,
                    s.quoted_or_raw,
                ),
                ParsedToken::Value { value, start, end } => {
                    (Self::fast_value_from_kdl(value), start, end, false)
                }
            };
            out.push(PatchEntry {
                full_start,
                val_start,
                val_end,
                full_end: val_end,
                name: None,
                value,
                val_quoted_or_raw,
            });
            return Ok(());
        }

        let first = self.parse_token()?;
        let checkpoint = self.at;
        self.skip_node_space()?;
        if self.peek() == Some(b'=') {
            let ParsedToken::String(key_str) = first else {
                return Err(self.err_at(entry_start, "property key must be a string or identifier"));
            };
            self.at += 1;
            self.skip_node_space()?;
            if self.peek() == Some(b'(') {
                self.skip_type_annotation()?;
                self.skip_node_space()?;
            }
            let val_tok = self.parse_token()?;
            let (value, val_start, val_end, val_quoted_or_raw) = match val_tok {
                ParsedToken::String(s) => (
                    FastValue::String(s.value),
                    s.start,
                    s.end,
                    s.quoted_or_raw,
                ),
                ParsedToken::Value { value, start, end } => {
                    (Self::fast_value_from_kdl(value), start, end, false)
                }
            };
            out.push(PatchEntry {
                full_start,
                val_start,
                val_end,
                full_end: val_end,
                name: Some(key_str.value),
                value,
                val_quoted_or_raw,
            });
            return Ok(());
        }

        self.at = checkpoint;
        let (value, val_start, val_end, val_quoted_or_raw) = match first {
            ParsedToken::String(s) => (
                FastValue::String(s.value),
                s.start,
                s.end,
                s.quoted_or_raw,
            ),
            ParsedToken::Value { value, start, end } => {
                (Self::fast_value_from_kdl(value), start, end, false)
            }
        };
        out.push(PatchEntry {
            full_start,
            val_start,
            val_end,
            full_end: val_end,
            name: None,
            value,
            val_quoted_or_raw,
        });
        Ok(())
    }

    fn parse_stream_entry<const N: usize>(
        &mut self,
        out: &mut StackBuf<FastEntry<'a>, N>,
    ) -> Result<(), ParseError> {
        let entry_start = self.at;
        if self.peek() == Some(b'(') {
            self.skip_type_annotation()?;
            self.skip_node_space()?;
            let tok = self.parse_token()?;
            let (value, val_end, flags) = match tok {
                ParsedToken::String(s) => (
                    FastValue::String(s.value),
                    s.end,
                    if s.quoted_or_raw {
                        ENTRY_FLAG_VAL_QUOTED_OR_RAW
                    } else {
                        0
                    },
                ),
                ParsedToken::Value { value, end, .. } => (Self::fast_value_from_kdl(value), end, 0),
            };
            out.push(FastEntry {
                name: None,
                value,
                start: entry_start as u32,
                len: (val_end - entry_start) as u32,
                flags,
            });
            return Ok(());
        }

        let first = self.parse_token()?;
        let checkpoint = self.at;
        self.skip_node_space()?;
        if self.peek() == Some(b'=') {
            let ParsedToken::String(key_str) = first else {
                return Err(self.err_at(entry_start, "property key must be a string or identifier"));
            };
            self.at += 1;
            self.skip_node_space()?;
            if self.peek() == Some(b'(') {
                self.skip_type_annotation()?;
                self.skip_node_space()?;
            }
            let val_tok = self.parse_token()?;
            let (value, val_end, val_quoted) = match val_tok {
                ParsedToken::String(s) => (FastValue::String(s.value), s.end, s.quoted_or_raw),
                ParsedToken::Value { value, end, .. } => {
                    (Self::fast_value_from_kdl(value), end, false)
                }
            };
            let mut flags = if key_str.quoted_or_raw {
                ENTRY_FLAG_NAME_QUOTED_OR_RAW
            } else {
                0
            };
            if val_quoted {
                flags |= ENTRY_FLAG_VAL_QUOTED_OR_RAW;
            }
            out.push(FastEntry {
                name: Some(key_str.value),
                value,
                start: entry_start as u32,
                len: (val_end - entry_start) as u32,
                flags,
            });
            return Ok(());
        }

        self.at = checkpoint;
        let (value, val_end, flags) = match first {
            ParsedToken::String(s) => (
                FastValue::String(s.value),
                s.end,
                if s.quoted_or_raw {
                    ENTRY_FLAG_VAL_QUOTED_OR_RAW
                } else {
                    0
                },
            ),
            ParsedToken::Value { value, end, .. } => (Self::fast_value_from_kdl(value), end, 0),
        };
        out.push(FastEntry {
            name: None,
            value,
            start: entry_start as u32,
            len: (val_end - entry_start) as u32,
            flags,
        });
        Ok(())
    }

    fn parse_nodes(&mut self, nested: bool) -> Result<Vec<KdlNode>, ParseError> {
        let mut nodes = Vec::new();
        loop {
            self.skip_linespace()?;
            let Some(b) = self.peek() else {
                return Ok(nodes);
            };
            if b == b'}' {
                return if nested {
                    Ok(nodes)
                } else {
                    Err(self.err("unexpected closing brace '}' outside of a child block"))
                };
            }
            if b == b';' {
                return Err(self.err("unexpected standalone semicolon ';'"));
            }

            let slashed = if self.starts_slashdash() {
                let sd_pos = self.at;
                self.at += 2;
                self.skip_linespace()?;
                if self.done() || self.peek() == Some(b'}') {
                    return Err(self.err_at(sd_pos, "expected a node after '/-' slashdash"));
                }
                true
            } else {
                false
            };

            if slashed {
                self.skip_node(nested)?;
            } else {
                nodes.push(self.parse_node(nested)?);
            }
        }
    }

    fn skip_node(&mut self, nested: bool) -> Result<(), ParseError> {
        if self.peek() == Some(b'(') {
            self.skip_type_annotation()?;
            self.skip_node_space()?;
        }
        let _ = self.parse_string("node name")?;

        let mut saw_children_block = false;
        let mut had_space = false;

        loop {
            let ws_before = self.at;
            self.skip_node_space()?;
            if self.at > ws_before {
                had_space = true;
            }

            let Some(b) = self.peek() else {
                break;
            };

            match b {
                b'\n' | b'\r' => {
                    self.consume_newline();
                    break;
                }
                b';' => {
                    self.at += 1;
                    break;
                }
                b'}' => {
                    if !nested {
                        return Err(
                            self.err("unexpected closing brace '}' outside of a child block")
                        );
                    }
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'/') => {
                    self.skip_single_line_comment()?;
                    self.consume_newline();
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'-') => {
                    if !had_space && !saw_children_block {
                        return Err(self.err("expected whitespace before '/-' slashdash"));
                    }
                    let sd_pos = self.at;
                    self.at += 2;
                    self.skip_linespace()?;
                    if self.peek() == Some(b'{') {
                        self.skip_children_block()?;
                        had_space = true;
                    } else if saw_children_block {
                        return Err(self.err_at(
                            sd_pos,
                            "only a child block may be slashdashed after a node's child block",
                        ));
                    } else {
                        self.skip_entry()?;
                        had_space = false;
                    }
                }
                b'{' => {
                    if saw_children_block {
                        return Err(self.err("node cannot have multiple child blocks"));
                    }
                    self.skip_children_block()?;
                    saw_children_block = true;
                    had_space = true;
                }
                _ => {
                    if self.is_unicode_newline() {
                        self.consume_newline();
                        break;
                    }
                    if saw_children_block {
                        return Err(self
                            .err(
                                "unexpected token after child block; expected newline, ';', or '}'",
                            )
                            .with_help(
                                "terminate the node with a newline or ';' before starting another node",
                            ));
                    }
                    if !had_space {
                        return Err(self.err("expected whitespace between node items"));
                    }
                    self.skip_entry()?;
                    had_space = false;
                }
            }
        }
        Ok(())
    }

    fn skip_children_block(&mut self) -> Result<(), ParseError> {
        let open_pos = self.at;
        debug_assert_eq!(self.peek(), Some(b'{'));
        self.at += 1;
        loop {
            self.skip_linespace()?;
            let Some(b) = self.peek() else {
                return Err(self
                    .err_at(open_pos, "unclosed child block '{'")
                    .with_help("add a matching '}' to close the child block"));
            };
            if b == b'}' {
                self.at += 1;
                return Ok(());
            }
            if b == b';' {
                return Err(self.err("unexpected standalone semicolon ';'"));
            }
            if self.starts_slashdash() {
                let sd_pos = self.at;
                self.at += 2;
                self.skip_linespace()?;
                if self.done() || self.peek() == Some(b'}') {
                    return Err(self.err_at(sd_pos, "expected a node after '/-' slashdash"));
                }
            }
            self.skip_node(true)?;
        }
    }

    fn skip_type_annotation(&mut self) -> Result<(), ParseError> {
        let open_pos = self.at;
        debug_assert_eq!(self.peek(), Some(b'('));
        self.at += 1;
        self.skip_node_space()?;
        let _ = self.parse_string("type annotation")?;
        self.skip_node_space()?;
        if self.peek() != Some(b')') {
            return Err(self
                .err_at(open_pos, "unclosed type annotation '('")
                .with_help("close the type annotation with ')'"));
        }
        self.at += 1;
        Ok(())
    }

    fn skip_entry(&mut self) -> Result<(), ParseError> {
        let entry_start = self.at;
        if self.peek() == Some(b'(') {
            self.skip_type_annotation()?;
            self.skip_node_space()?;
            let _ = self.parse_token()?;
            return Ok(());
        }
        let first = self.parse_token()?;
        let checkpoint = self.at;
        self.skip_node_space()?;
        if self.peek() == Some(b'=') {
            if !matches!(first, ParsedToken::String(_)) {
                return Err(self.err_at(entry_start, "property key must be a string or identifier"));
            }
            self.at += 1;
            self.skip_node_space()?;
            if self.peek() == Some(b'(') {
                self.skip_type_annotation()?;
                self.skip_node_space()?;
            }
            let _ = self.parse_token()?;
            return Ok(());
        }
        self.at = checkpoint;
        Ok(())
    }

    fn parse_node(&mut self, nested: bool) -> Result<KdlNode, ParseError> {
        let node_start = self.at;

        // Optional `(type)` annotation before node name.
        let ty = if self.peek() == Some(b'(') {
            let ty_ident = self.parse_type_annotation()?;
            self.skip_node_space()?;
            Some(ty_ident)
        } else {
            None
        };

        let name_str = self.parse_string("node name")?;
        let mut name_ident = KdlIdentifier::from(name_str.value.into_owned());
        name_ident.set_span((name_str.start, name_str.end - name_str.start));
        if name_str.quoted_or_raw {
            name_ident.set_repr(name_str.raw_slice);
        }

        let mut node = KdlNode::new(name_ident);
        if let Some(ty_ident) = ty {
            node.set_ty(ty_ident);
        }

        let mut saw_children_block = false;
        let mut had_space = false;

        loop {
            let ws_before = self.at;
            self.skip_node_space()?;
            if self.at > ws_before {
                had_space = true;
            }

            let Some(b) = self.peek() else {
                break;
            };

            match b {
                b'\n' | b'\r' => {
                    self.consume_newline();
                    break;
                }
                b';' => {
                    self.at += 1;
                    break;
                }
                b'}' => {
                    if !nested {
                        return Err(self.err("unexpected closing brace '}' outside of a child block"));
                    }
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'/') => {
                    self.skip_single_line_comment()?;
                    self.consume_newline();
                    break;
                }
                b'/' if self.peek_at(1) == Some(b'-') => {
                    // Slashdashed entry or child block.
                    if !had_space && !saw_children_block {
                        return Err(self.err("expected whitespace before '/-' slashdash"));
                    }
                    let sd_pos = self.at;
                    self.at += 2;
                    self.skip_linespace()?;
                    if self.peek() == Some(b'{') {
                        self.skip_children_block()?;
                        had_space = true;
                    } else if saw_children_block {
                        return Err(self.err_at(
                            sd_pos,
                            "only a child block may be slashdashed after a node's child block",
                        ));
                    } else {
                        self.skip_entry()?;
                        had_space = false;
                    }
                }
                b'{' => {
                    if saw_children_block {
                        return Err(self.err("node cannot have multiple child blocks"));
                    }
                    let children = self.parse_children_block()?;
                    node.set_children(children);
                    saw_children_block = true;
                    had_space = true;
                }
                _ => {
                    if self.is_unicode_newline() {
                        self.consume_newline();
                        break;
                    }
                    if saw_children_block {
                        return Err(self
                            .err("unexpected token after child block; expected newline, ';', or '}'")
                            .with_help("terminate the node with a newline or ';' before starting another node"));
                    }
                    if !had_space {
                        return Err(self.err("expected whitespace between node items"));
                    }
                    let entry = self.parse_entry()?;
                    node.entries_mut().push(entry);
                    had_space = false;
                }
            }
        }

        let node_end = self.at;
        node.set_span((node_start, node_end - node_start));
        Ok(node)
    }

    fn parse_children_block(&mut self) -> Result<KdlDocument, ParseError> {
        let open_pos = self.at;
        debug_assert_eq!(self.peek(), Some(b'{'));
        self.at += 1;
        let inner_start = self.at;
        let child_nodes = self.parse_nodes(true)?;
        if self.peek() != Some(b'}') {
            return Err(self
                .err_at(open_pos, "unclosed child block '{'")
                .with_help("add a matching '}' to close the child block"));
        }
        let inner_end = self.at;
        self.at += 1;
        let mut child_doc = KdlDocument::new();
        *child_doc.nodes_mut() = child_nodes;
        child_doc.set_span((inner_start, inner_end - inner_start));
        Ok(child_doc)
    }

    fn parse_type_annotation(&mut self) -> Result<KdlIdentifier, ParseError> {
        let open_pos = self.at;
        debug_assert_eq!(self.peek(), Some(b'('));
        self.at += 1;
        self.skip_node_space()?;
        let ty_str = self.parse_string("type annotation")?;
        self.skip_node_space()?;
        if self.peek() != Some(b')') {
            return Err(self
                .err_at(open_pos, "unclosed type annotation '('")
                .with_help("close the type annotation with ')'"));
        }
        self.at += 1;
        let mut ident = KdlIdentifier::from(ty_str.value.into_owned());
        ident.set_span((ty_str.start, ty_str.end - ty_str.start));
        if ty_str.quoted_or_raw {
            ident.set_repr(ty_str.raw_slice);
        }
        Ok(ident)
    }

    fn parse_entry(&mut self) -> Result<KdlEntry, ParseError> {
        let entry_start = self.at;

        // If the entry starts with `(type)`, it must be a typed positional argument.
        if self.peek() == Some(b'(') {
            let ty = self.parse_type_annotation()?;
            self.skip_node_space()?;
            let tok = self.parse_token()?;
            let (value, end, quoted_splat_repr) = match tok {
                ParsedToken::String(s) => {
                    let repr = (s.quoted_or_raw && s.value.starts_with('*'))
                        .then(|| s.raw_slice.to_string());
                    (KdlValue::String(s.value.into_owned()), s.end, repr)
                }
                ParsedToken::Value { value, end, .. } => (value, end, None),
            };
            let mut entry = KdlEntry::new(value);
            entry.set_ty(ty);
            entry.set_span((entry_start, end - entry_start));
            if let Some(value_repr) = quoted_splat_repr {
                entry.set_format(KdlEntryFormat {
                    value_repr,
                    ..Default::default()
                });
            }
            return Ok(entry);
        }

        let first = self.parse_token()?;

        // Check for `=` (with optional KDL v2 `node-space*` around `=`).
        let checkpoint = self.at;
        self.skip_node_space()?;
        if self.peek() == Some(b'=') {
            let ParsedToken::String(key_str) = first else {
                return Err(self.err_at(entry_start, "property key must be a string or identifier"));
            };
            self.at += 1; // consume '='
            self.skip_node_space()?;

            let val_ty = if self.peek() == Some(b'(') {
                let ty = self.parse_type_annotation()?;
                self.skip_node_space()?;
                Some(ty)
            } else {
                None
            };

            let val_tok = self.parse_token()?;
            let (value, val_end) = match val_tok {
                ParsedToken::String(s) => (KdlValue::String(s.value.into_owned()), s.end),
                ParsedToken::Value { value, end, .. } => (value, end),
            };

            let mut key_ident = KdlIdentifier::from(key_str.value.into_owned());
            key_ident.set_span((key_str.start, key_str.end - key_str.start));
            if key_str.quoted_or_raw {
                key_ident.set_repr(key_str.raw_slice);
            }
            let mut entry = KdlEntry::new_prop(key_ident, value);
            if let Some(ty) = val_ty {
                entry.set_ty(ty);
            }
            entry.set_span((entry_start, val_end - entry_start));
            return Ok(entry);
        }

        // Not a property — restore position before trailing whitespace so the
        // outer node loop can see the whitespace boundary!
        self.at = checkpoint;

        let mut entry = match first {
            ParsedToken::String(s) => {
                let needs_quoted_splat_repr = s.quoted_or_raw && s.value.starts_with('*');
                let mut entry = KdlEntry::new(KdlValue::String(s.value.into_owned()));
                entry.set_span((s.start, s.end - s.start));
                if needs_quoted_splat_repr {
                    entry.set_format(KdlEntryFormat {
                        value_repr: s.raw_slice.to_string(),
                        ..Default::default()
                    });
                }
                entry
            }
            ParsedToken::Value { value, start, end } => {
                let mut entry = KdlEntry::new(value);
                entry.set_span((start, end - start));
                entry
            }
        };
        let _ = &mut entry;
        Ok(entry)
    }

    fn parse_string(&mut self, expected: &'static str) -> Result<ParsedString<'a>, ParseError> {
        let start = self.at;
        match self.parse_token()? {
            ParsedToken::String(s) => Ok(s),
            ParsedToken::Value { .. } => {
                Err(self.err_at(start, format!("Expected a {expected} string or identifier")))
            }
        }
    }

    fn parse_token(&mut self) -> Result<ParsedToken<'a>, ParseError> {
        let start = self.at;
        let Some(b) = self.peek() else {
            return Err(self.err("Expected a value or identifier, found end of input"));
        };

        match b {
            b'"' => {
                let value = if self.peek_at(1) == Some(b'"') && self.peek_at(2) == Some(b'"') {
                    Cow::Owned(self.parse_multiline_quoted_string()?)
                } else {
                    self.parse_single_line_quoted_string()?
                };
                let end = self.at;
                Ok(ParsedToken::String(ParsedString {
                    value,
                    start,
                    end,
                    quoted_or_raw: true,
                    raw_slice: &self.source[start..end],
                }))
            }
            b'#' => self.parse_hash_token(),
            b'(' | b')' | b'{' | b'}' | b'[' | b']' | b';' | b'=' | b'\\' | b'/' => Err(self
                .err(format!(
                    "Expected a value or identifier, found '{}'",
                    b as char
                ))),
            _ => {
                let raw = self.parse_bare_token()?;
                let end = self.at;

                if matches!(raw, "true" | "false" | "null" | "inf" | "-inf" | "nan") {
                    return Err(self
                        .err_at(
                            start,
                            format!("invalid bare keyword '{raw}'; KDL v2 requires '#{raw}' or quotes"),
                        )
                        .with_help("prefix keywords with '#' (e.g. #true) or quote them as strings"));
                }

                if starts_dot_number(raw) {
                    return Err(self
                        .err_at(
                            start,
                            format!("invalid number '{raw}'; leading zero required before decimal point"),
                        )
                        .with_help("write 0.5 instead of .5, or quote it as a string"));
                }

                if starts_number(raw) {
                    let value = self.parse_number(raw, start)?;
                    Ok(ParsedToken::Value { value, start, end })
                } else {
                    Ok(ParsedToken::String(ParsedString {
                        value: Cow::Borrowed(raw),
                        start,
                        end,
                        quoted_or_raw: false,
                        raw_slice: raw,
                    }))
                }
            }
        }
    }

    fn parse_hash_token(&mut self) -> Result<ParsedToken<'a>, ParseError> {
        let start = self.at;
        // Count leading `#` to distinguish raw strings (`#"..."#`, `##"""..."""##`)
        // from hash keywords (`#true`, `#false`, `#null`, `#inf`, `#-inf`, `#nan`).
        let mut hashes = 0usize;
        while self.peek_at(hashes) == Some(b'#') {
            hashes += 1;
        }
        if self.peek_at(hashes) == Some(b'"') {
            let value = self.parse_raw_string(hashes)?;
            let end = self.at;
            return Ok(ParsedToken::String(ParsedString {
                value,
                start,
                end,
                quoted_or_raw: true,
                raw_slice: &self.source[start..end],
            }));
        }

        if hashes != 1 {
            return Err(self.err_at(start, "invalid '#' token; expected a raw string or keyword"));
        }

        self.at += 1; // skip '#'
        let word_start = self.at;
        while let Some(b) = self.peek() {
            if b.is_ascii_alphabetic() || b == b'-' {
                self.at += 1;
            } else {
                break;
            }
        }
        let word = &self.source[word_start..self.at];
        let value = match word {
            "true" => KdlValue::Bool(true),
            "false" => KdlValue::Bool(false),
            "null" => KdlValue::Null,
            "inf" => KdlValue::Float(f64::INFINITY),
            "-inf" => KdlValue::Float(f64::NEG_INFINITY),
            "nan" => KdlValue::Float(f64::NAN),
            _ => {
                return Err(self
                    .err_at(start, format!("invalid keyword '#{word}'"))
                    .with_help("valid KDL v2 keywords are #true, #false, #null, #inf, #-inf, #nan"));
            }
        };
        Ok(ParsedToken::Value {
            value,
            start,
            end: self.at,
        })
    }

    fn parse_bare_token(&mut self) -> Result<&'a str, ParseError> {
        let start = self.at;
        while let Some(b) = self.peek() {
            if b < 0x80 {
                if is_bare_ascii_byte(b) {
                    self.at += 1;
                } else {
                    break;
                }
            } else {
                let ch = self.source[self.at..].chars().next().unwrap();
                if is_unicode_space(ch) || is_unicode_newline(ch) {
                    break;
                }
                if is_disallowed_codepoint(ch) {
                    return Err(self.err(format!(
                        "invalid disallowed Unicode scalar U+{:04X}",
                        ch as u32
                    )));
                }
                self.at += ch.len_utf8();
            }
        }
        if self.at == start {
            return Err(self.err("Expected an identifier or value"));
        }
        Ok(&self.source[start..self.at])
    }

    fn parse_number(&self, raw: &str, start: usize) -> Result<KdlValue, ParseError> {
        let bytes = raw.as_bytes();
        let (negative, unsigned) = match bytes.first() {
            Some(b'-') => (true, &raw[1..]),
            Some(b'+') => (false, &raw[1..]),
            _ => (false, raw),
        };

        // Hexadecimal, octal, or binary integer.
        if let Some(rest) = unsigned.strip_prefix("0x") {
            return parse_radix_int(rest, 16, negative, start, raw);
        }
        if let Some(rest) = unsigned.strip_prefix("0o") {
            return parse_radix_int(rest, 8, negative, start, raw);
        }
        if let Some(rest) = unsigned.strip_prefix("0b") {
            return parse_radix_int(rest, 2, negative, start, raw);
        }

        // Decimal integer or float — single pass validates and classifies.
        let Some((is_float, has_underscore)) = classify_decimal_number(unsigned) else {
            return Err(self.err_at(start, format!("invalid numeric literal '{raw}'")));
        };

        if is_float {
            let parsed = if has_underscore {
                parse_f64_ignoring_underscores(raw)
            } else {
                raw.parse::<f64>()
            };
            let f = parsed
                .map_err(|_| self.err_at(start, format!("invalid floating-point literal '{raw}'")))?;
            Ok(KdlValue::Float(f))
        } else if has_underscore {
            parse_radix_int(unsigned, 10, negative, start, raw)
        } else {
            let n = raw
                .parse::<i128>()
                .map_err(|_| self.err_at(start, format!("invalid integer literal '{raw}'")))?;
            Ok(KdlValue::Integer(n))
        }
    }

    fn parse_single_line_quoted_string(&mut self) -> Result<Cow<'a, str>, ParseError> {
        let quote_pos = self.at;
        self.at += 1; // skip opening '"'
        let content_start = self.at;

        // Fast scan for unescaped single-line strings.
        while let Some(b) = self.peek() {
            match b {
                b'"' => {
                    let s = &self.source[content_start..self.at];
                    self.at += 1;
                    return Ok(Cow::Borrowed(s));
                }
                b'\\' => break,
                b'\n' | b'\r' => {
                    return Err(self
                        .err("invalid newline inside single-line quoted string")
                        .with_help("use '\\n' or a multiline \"\"\" string"));
                }
                0x00..=0x08 | 0x0b..=0x1f | 0x7f => {
                    return Err(self.err(format!(
                        "invalid control character 0x{b:02X} inside string literal"
                    )));
                }
                b if b >= 0x80 => {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_unicode_newline(ch) {
                        return Err(self
                            .err("invalid newline inside single-line quoted string")
                            .with_help("use '\\n' or a multiline \"\"\" string"));
                    }
                    if is_disallowed_codepoint(ch) {
                        return Err(self.err(format!(
                            "invalid disallowed Unicode scalar U+{:04X} inside string",
                            ch as u32
                        )));
                    }
                    self.at += ch.len_utf8();
                }
                _ => self.at += 1,
            }
        }

        if self.done() {
            return Err(self
                .err_at(quote_pos, "invalid unterminated quoted string")
                .with_help("add a closing '\"'"));
        }

        let mut out = String::from(&self.source[content_start..self.at]);
        loop {
            let Some(b) = self.peek() else {
                return Err(self
                    .err_at(quote_pos, "invalid unterminated quoted string")
                    .with_help("add a closing '\"'"));
            };
            match b {
                b'"' => {
                    self.at += 1;
                    return Ok(Cow::Owned(out));
                }
                b'\\' => self.parse_escape(&mut out, true)?,
                b'\n' | b'\r' => {
                    return Err(self
                        .err("invalid newline inside single-line quoted string")
                        .with_help("use '\\n' or a multiline \"\"\" string"));
                }
                0x00..=0x08 | 0x0b..=0x1f | 0x7f => {
                    return Err(self.err(format!(
                        "invalid control character 0x{b:02X} inside string literal"
                    )));
                }
                b if b >= 0x80 => {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_unicode_newline(ch) {
                        return Err(self
                            .err("invalid newline inside single-line quoted string")
                            .with_help("use '\\n' or a multiline \"\"\" string"));
                    }
                    if is_disallowed_codepoint(ch) {
                        return Err(self.err(format!(
                            "invalid disallowed Unicode scalar U+{:04X} inside string",
                            ch as u32
                        )));
                    }
                    out.push(ch);
                    self.at += ch.len_utf8();
                }
                _ => {
                    out.push(b as char);
                    self.at += 1;
                }
            }
        }
    }

    fn parse_multiline_quoted_string(&mut self) -> Result<String, ParseError> {
        let open_pos = self.at;
        self.at += 3; // skip opening `"""`
        if !self.consume_newline() {
            return Err(self
                .err_at(open_pos, "invalid multiline string; opening '\"\"\"' must be followed by a newline")
                .with_help("put a newline immediately after '\"\"\"'"));
        }

        // Collect logical lines as `(line_content, had_non_whitespace_escape)` so we
        // preserve escaped whitespace while dedenting unescaped indentation.
        // KDL v2: whitespace escapes (`\<ws>`) are resolved BEFORE dedenting?
        // Actually in KDL v2: dedent strips the closing-line's literal prefix from
        // each raw line, then escapes are processed on the dedented content!
        // Let's track each segment carefully:
        // Wait — in KDL v2.0.0 spec:
        // - Escaped characters (`\n`, `\s`, `\t`, etc.) are NOT stripped as indentation
        //   and do NOT make a line count as whitespace-only!
        // - Whitespace escape (`\<ws>` including newlines) removes the backslash and
        //   all following whitespace/newlines across lines; after whitespace escape,
        //   if it crossed lines, the leading whitespace on the next line was already
        //   consumed by the whitespace escape!
        // Therefore, parsing line-by-line while distinguishing raw whitespace from
        // escaped characters gives 100% KDL v2 spec compliance!
        let mut lines: Vec<Vec<MultilinePiece>> = vec![Vec::new()];

        loop {
            let Some(b) = self.peek() else {
                return Err(self
                    .err_at(open_pos, "invalid unterminated multiline string")
                    .with_help("add a closing '\"\"\"' on its own line"));
            };

            if b == b'"' && self.peek_at(1) == Some(b'"') && self.peek_at(2) == Some(b'"') {
                // Closing `"""` must not be followed immediately by another `"`
                // unless those extra quotes are part of the content? No: in KDL v2,
                // closing `"""` is valid only when preceded only by literal whitespace
                // on the current line!
                let closing_line = lines.last().unwrap();
                let is_closing_line = closing_line
                    .iter()
                    .all(|piece| matches!(piece, MultilinePiece::LiteralSpace(_)));
                if is_closing_line && self.peek_at(3) != Some(b'"') {
                    self.at += 3;
                    break;
                }
            }

            if b == b'\\' {
                let mut escaped = String::new();
                self.parse_escape(&mut escaped, true)?;
                if !escaped.is_empty() {
                    lines
                        .last_mut()
                        .unwrap()
                        .push(MultilinePiece::Content(escaped));
                }
                continue;
            }

            if b == b'\n' || b == b'\r' || self.is_unicode_newline() {
                self.consume_newline();
                lines.push(Vec::new());
                continue;
            }

            if b == b' ' || b == b'\t' {
                self.at += 1;
                lines
                    .last_mut()
                    .unwrap()
                    .push(MultilinePiece::LiteralSpace(b as char));
                continue;
            }

            if b < 0x80 {
                if matches!(b, 0x00..=0x08 | 0x0b..=0x1f | 0x7f) {
                    return Err(self.err(format!(
                        "invalid control character 0x{b:02X} inside multiline string"
                    )));
                }
                self.at += 1;
                push_multiline_char(lines.last_mut().unwrap(), b as char);
            } else {
                let ch = self.source[self.at..].chars().next().unwrap();
                if is_disallowed_codepoint(ch) {
                    return Err(self.err(format!(
                        "invalid disallowed Unicode scalar U+{:04X} inside multiline string",
                        ch as u32
                    )));
                }
                self.at += ch.len_utf8();
                if is_unicode_space(ch) {
                    lines
                        .last_mut()
                        .unwrap()
                        .push(MultilinePiece::LiteralSpace(ch));
                } else {
                    push_multiline_char(lines.last_mut().unwrap(), ch);
                }
            }
        }

        let closing_line = lines.pop().unwrap();
        let prefix: String = closing_line
            .into_iter()
            .map(|piece| match piece {
                MultilinePiece::LiteralSpace(ch) => ch,
                MultilinePiece::Content(_) => unreachable!(),
            })
            .collect();

        dedent_multiline_pieces(lines, &prefix, open_pos)
    }

    fn parse_raw_string(&mut self, hashes: usize) -> Result<Cow<'a, str>, ParseError> {
        let open_pos = self.at;
        self.at += hashes; // skip opening `#`s
        debug_assert_eq!(self.peek(), Some(b'"'));

        let is_multiline = self.peek_at(1) == Some(b'"') && self.peek_at(2) == Some(b'"');
        if is_multiline {
            self.at += 3; // skip `"""`
            if !self.consume_newline() {
                return Err(self
                    .err_at(open_pos, "invalid multiline raw string; opening must be followed by a newline")
                    .with_help("put a newline immediately after the opening quotes"));
            }
            let content_start = self.at;
            loop {
                let Some(b) = self.peek() else {
                    return Err(self
                        .err_at(open_pos, "invalid unterminated multiline raw string")
                        .with_help("add matching closing quotes and '#' characters"));
                };
                if b == b'"'
                    && self.peek_at(1) == Some(b'"')
                    && self.peek_at(2) == Some(b'"')
                    && self.has_hashes_at(3, hashes)
                {
                    let content_end = self.at;
                    self.at += 3 + hashes;
                    return dedent_raw_multiline(&self.source[content_start..content_end], open_pos)
                        .map(Cow::Owned);
                }
                if b < 0x80 {
                    if matches!(b, 0x00..=0x08 | 0x0b..=0x1f | 0x7f) && !matches!(b, b'\n' | b'\r') {
                        return Err(self.err(format!(
                            "invalid control character 0x{b:02X} inside raw string"
                        )));
                    }
                    self.at += 1;
                } else {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_disallowed_codepoint(ch) {
                        return Err(self.err(format!(
                            "invalid disallowed Unicode scalar U+{:04X} inside raw string",
                            ch as u32
                        )));
                    }
                    self.at += ch.len_utf8();
                }
            }
        } else {
            self.at += 1; // skip `"`
            let content_start = self.at;
            loop {
                let Some(b) = self.peek() else {
                    return Err(self
                        .err_at(open_pos, "invalid unterminated raw string")
                        .with_help("add matching closing '\"' and '#' characters"));
                };
                if b == b'"' && self.has_hashes_at(1, hashes) {
                    let s = &self.source[content_start..self.at];
                    self.at += 1 + hashes;
                    return Ok(Cow::Borrowed(s));
                }
                if b == b'\n' || b == b'\r' {
                    return Err(self
                        .err("invalid newline inside single-line raw string")
                        .with_help("use a multiline raw string (#\"\"\"...\"\"\"#)"));
                }
                if b < 0x80 {
                    if matches!(b, 0x00..=0x08 | 0x0b..=0x1f | 0x7f) {
                        return Err(self.err(format!(
                            "invalid control character 0x{b:02X} inside raw string"
                        )));
                    }
                    self.at += 1;
                } else {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_unicode_newline(ch) {
                        return Err(self
                            .err("invalid newline inside single-line raw string")
                            .with_help("use a multiline raw string (#\"\"\"...\"\"\"#)"));
                    }
                    if is_disallowed_codepoint(ch) {
                        return Err(self.err(format!(
                            "invalid disallowed Unicode scalar U+{:04X} inside raw string",
                            ch as u32
                        )));
                    }
                    self.at += ch.len_utf8();
                }
            }
        }
    }

    #[inline]
    fn has_hashes_at(&self, offset: usize, count: usize) -> bool {
        let start = self.at + offset;
        if start + count > self.bytes.len() {
            return false;
        }
        self.bytes[start..start + count]
            .iter()
            .all(|&b| b == b'#')
    }

    fn parse_escape(&mut self, out: &mut String, allow_newlines: bool) -> Result<(), ParseError> {
        let esc_pos = self.at;
        self.at += 1; // skip '\'
        let Some(ch) = self.peek_char() else {
            return Err(self.err_at(esc_pos, "invalid unfinished escape sequence at end of input"));
        };

        // KDL v2 whitespace escape: `\` followed by one or more whitespace chars
        // (and newlines when inside a multiline string).
        if is_unicode_space(ch) || (allow_newlines && is_unicode_newline(ch)) {
            while let Some(ws) = self.peek_char() {
                if is_unicode_space(ws) || (allow_newlines && is_unicode_newline(ws)) {
                    self.at += ws.len_utf8();
                } else {
                    break;
                }
            }
            return Ok(());
        }

        self.at += ch.len_utf8();
        match ch {
            '"' => out.push('"'),
            '\\' => out.push('\\'),
            'n' => out.push('\n'),
            'r' => out.push('\r'),
            't' => out.push('\t'),
            'b' => out.push('\x08'),
            'f' => out.push('\x0c'),
            's' => out.push(' '),
            'u' => {
                if self.peek() != Some(b'{') {
                    return Err(self.err_at(esc_pos, "invalid unicode escape; expected '{' after '\\u'"));
                }
                self.at += 1;
                let hex_start = self.at;
                while self.peek().is_some_and(|b| b.is_ascii_hexdigit()) {
                    self.at += 1;
                }
                let hex_len = self.at - hex_start;
                if hex_len == 0 || hex_len > 6 || self.peek() != Some(b'}') {
                    return Err(self.err_at(
                        esc_pos,
                        "invalid unicode escape; expected 1 to 6 hex digits inside '\\u{...}'",
                    ));
                }
                let code = u32::from_str_radix(&self.source[hex_start..self.at], 16)
                    .map_err(|_| self.err_at(esc_pos, "invalid unicode escape codepoint"))?;
                self.at += 1; // skip '}'
                let scalar = char::from_u32(code).ok_or_else(|| {
                    self.err_at(esc_pos, format!("invalid unicode scalar U+{code:04X}"))
                })?;
                out.push(scalar);
            }
            _ => {
                return Err(self.err_at(
                    esc_pos,
                    format!("invalid string escape sequence '\\{ch}'"),
                ));
            }
        }
        Ok(())
    }

    #[inline]
    fn starts_slashdash(&self) -> bool {
        self.peek() == Some(b'/') && self.peek_at(1) == Some(b'-')
    }

    /// Skip `node-space*`: inline whitespace, `/* ... */` block comments, and `\` line continuations.
    fn skip_node_space(&mut self) -> Result<(), ParseError> {
        loop {
            let Some(b) = self.peek() else {
                return Ok(());
            };
            match b {
                b' ' | b'\t' => self.at += 1,
                b'/' if self.peek_at(1) == Some(b'*') => self.skip_block_comment()?,
                b'\\' => self.skip_escline()?,
                b if b >= 0x80 => {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_unicode_space(ch) {
                        self.at += ch.len_utf8();
                    } else {
                        return Ok(());
                    }
                }
                _ => return Ok(()),
            }
        }
    }

    /// Skip `linespace*`: newlines, `//` line comments, inline whitespace, `/* ... */` block comments.
    fn skip_linespace(&mut self) -> Result<(), ParseError> {
        loop {
            let Some(b) = self.peek() else {
                return Ok(());
            };
            match b {
                b' ' | b'\t' | b'\n' | b'\r' => self.at += 1,
                b'/' if self.peek_at(1) == Some(b'/') => self.skip_single_line_comment()?,
                b'/' if self.peek_at(1) == Some(b'*') => self.skip_block_comment()?,
                b if b >= 0x80 => {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_unicode_space(ch) || is_unicode_newline(ch) {
                        self.at += ch.len_utf8();
                    } else {
                        return Ok(());
                    }
                }
                _ => return Ok(()),
            }
        }
    }

    /// Skip a `\` line continuation (`escline`): `\` ws* (single-line-comment | newline | eof).
    fn skip_escline(&mut self) -> Result<(), ParseError> {
        let esc_pos = self.at;
        self.at += 1; // skip '\'
        loop {
            let Some(b) = self.peek() else {
                return Ok(());
            };
            match b {
                b' ' | b'\t' => self.at += 1,
                b'/' if self.peek_at(1) == Some(b'*') => self.skip_block_comment()?,
                b'/' if self.peek_at(1) == Some(b'/') => {
                    self.skip_single_line_comment()?;
                    self.consume_newline();
                    return Ok(());
                }
                b'\n' | b'\r' => {
                    self.consume_newline();
                    return Ok(());
                }
                b if b >= 0x80 => {
                    let ch = self.source[self.at..].chars().next().unwrap();
                    if is_unicode_space(ch) {
                        self.at += ch.len_utf8();
                    } else if is_unicode_newline(ch) {
                        self.at += ch.len_utf8();
                        return Ok(());
                    } else {
                        return Err(self.err_at(
                            esc_pos,
                            "invalid line continuation '\\'; expected newline after '\\'",
                        ));
                    }
                }
                _ => {
                    return Err(self.err_at(
                        esc_pos,
                        "invalid line continuation '\\'; expected newline after '\\'",
                    ));
                }
            }
        }
    }

    fn skip_single_line_comment(&mut self) -> Result<(), ParseError> {
        self.at += 2; // skip "//"
        while let Some(b) = self.peek() {
            if b == b'\n' || b == b'\r' {
                return Ok(());
            }
            if b < 0x80 {
                if matches!(b, 0x00..=0x08 | 0x0b..=0x1f | 0x7f) {
                    if b == 0x0b || b == 0x0c {
                        return Ok(());
                    }
                    return Err(self.err(format!(
                        "invalid control character 0x{b:02X} inside comment"
                    )));
                }
                self.at += 1;
            } else {
                let ch = self.source[self.at..].chars().next().unwrap();
                if is_unicode_newline(ch) {
                    return Ok(());
                }
                if is_disallowed_codepoint(ch) {
                    return Err(self.err(format!(
                        "invalid disallowed Unicode scalar U+{:04X} inside comment",
                        ch as u32
                    )));
                }
                self.at += ch.len_utf8();
            }
        }
        Ok(())
    }

    fn skip_block_comment(&mut self) -> Result<(), ParseError> {
        let open_pos = self.at;
        self.at += 2; // skip "/*"
        let mut depth = 1usize;
        while depth > 0 {
            let Some(b) = self.peek() else {
                return Err(self
                    .err_at(open_pos, "invalid unterminated block comment '/*'")
                    .with_help("add a matching '*/'"));
            };
            if b == b'/' && self.peek_at(1) == Some(b'*') {
                depth += 1;
                self.at += 2;
            } else if b == b'*' && self.peek_at(1) == Some(b'/') {
                depth -= 1;
                self.at += 2;
            } else if b < 0x80 {
                self.at += 1;
            } else {
                let ch = self.source[self.at..].chars().next().unwrap();
                if is_disallowed_codepoint(ch) {
                    return Err(self.err(format!(
                        "invalid disallowed Unicode scalar U+{:04X} inside block comment",
                        ch as u32
                    )));
                }
                self.at += ch.len_utf8();
            }
        }
        Ok(())
    }

    #[inline]
    fn is_unicode_newline(&self) -> bool {
        self.is_newline_at(self.at)
    }

    #[inline]
    fn is_newline_at(&self, pos: usize) -> bool {
        match self.bytes.get(pos).copied() {
            Some(b'\n' | b'\r' | 0x0b | 0x0c) => true,
            Some(b) if b >= 0x80 => self.source[pos..]
                .chars()
                .next()
                .is_some_and(is_unicode_newline),
            _ => false,
        }
    }

    #[inline]
    fn consume_newline(&mut self) -> bool {
        match self.peek() {
            Some(b'\r') => {
                self.at += 1;
                if self.peek() == Some(b'\n') {
                    self.at += 1;
                }
                true
            }
            Some(b'\n' | 0x0b | 0x0c) => {
                self.at += 1;
                true
            }
            Some(b) if b >= 0x80 => {
                if let Some(ch) = self.source[self.at..].chars().next()
                    && is_unicode_newline(ch)
                {
                    self.at += ch.len_utf8();
                    return true;
                }
                false
            }
            _ => false,
        }
    }
}

enum MultilinePiece {
    LiteralSpace(char),
    Content(String),
}

fn push_multiline_char(line: &mut Vec<MultilinePiece>, ch: char) {
    if let Some(MultilinePiece::Content(buf)) = line.last_mut() {
        buf.push(ch);
    } else {
        let mut s = String::new();
        s.push(ch);
        line.push(MultilinePiece::Content(s));
    }
}

fn dedent_multiline_pieces(
    lines: Vec<Vec<MultilinePiece>>,
    prefix: &str,
    open_pos: usize,
) -> Result<String, ParseError> {
    let prefix_chars: Vec<char> = prefix.chars().collect();
    let mut out = String::new();

    for (line_idx, pieces) in lines.into_iter().enumerate() {
        if line_idx > 0 {
            out.push('\n');
        }
        let is_whitespace_only = pieces
            .iter()
            .all(|piece| matches!(piece, MultilinePiece::LiteralSpace(_)));
        if is_whitespace_only {
            continue;
        }

        // Verify leading literal spaces match `prefix_chars` exactly.
        let mut matched = 0usize;
        let mut rest_start = 0usize;
        for (i, piece) in pieces.iter().enumerate() {
            if matched == prefix_chars.len() {
                rest_start = i;
                break;
            }
            match piece {
                MultilinePiece::LiteralSpace(ch) if *ch == prefix_chars[matched] => {
                    matched += 1;
                    rest_start = i + 1;
                }
                _ => {
                    return Err(ParseError::new(
                        open_pos,
                        "invalid multiline string indentation; content line does not start with the closing delimiter's whitespace prefix",
                    ));
                }
            }
        }
        if matched < prefix_chars.len() {
            return Err(ParseError::new(
                open_pos,
                "invalid multiline string indentation; content line does not start with the closing delimiter's whitespace prefix",
            ));
        }

        for piece in &pieces[rest_start..] {
            match piece {
                MultilinePiece::LiteralSpace(ch) => out.push(*ch),
                MultilinePiece::Content(s) => out.push_str(s),
            }
        }
    }

    Ok(out)
}

fn dedent_raw_multiline(content: &str, open_pos: usize) -> Result<String, ParseError> {
    let mut raw_lines: Vec<&str> = Vec::new();
    let bytes = content.as_bytes();
    let mut line_start = 0usize;
    let mut i = 0usize;
    while i < bytes.len() {
        let b = bytes[i];
        if b == b'\r' {
            raw_lines.push(&content[line_start..i]);
            i += 1;
            if bytes.get(i) == Some(&b'\n') {
                i += 1;
            }
            line_start = i;
        } else if b == b'\n' || b == 0x0b || b == 0x0c {
            raw_lines.push(&content[line_start..i]);
            i += 1;
            line_start = i;
        } else if b >= 0x80 {
            let ch = content[i..].chars().next().unwrap();
            if is_unicode_newline(ch) {
                raw_lines.push(&content[line_start..i]);
                i += ch.len_utf8();
                line_start = i;
            } else {
                i += ch.len_utf8();
            }
        } else {
            i += 1;
        }
    }
    raw_lines.push(&content[line_start..]);

    let closing_prefix = raw_lines.pop().unwrap();
    if !closing_prefix.chars().all(is_unicode_space) {
        return Err(ParseError::new(
            open_pos,
            "invalid multiline raw string; closing delimiter must be preceded only by whitespace",
        ));
    }

    let mut out = String::new();
    for (idx, line) in raw_lines.into_iter().enumerate() {
        if idx > 0 {
            out.push('\n');
        }
        if line.chars().all(is_unicode_space) {
            continue;
        }
        let Some(dedented) = line.strip_prefix(closing_prefix) else {
            return Err(ParseError::new(
                open_pos,
                "invalid multiline raw string indentation; content line does not match closing prefix",
            ));
        };
        out.push_str(dedented);
    }
    Ok(out)
}

fn parse_radix_int(
    digits: &str,
    radix: u32,
    negative: bool,
    start: usize,
    raw: &str,
) -> Result<KdlValue, ParseError> {
    if digits.is_empty() || digits.starts_with('_') {
        return Err(ParseError::new(start, format!("invalid numeric literal '{raw}'")));
    }
    let mut acc: u128 = 0;
    let mut saw_digit = false;
    for ch in digits.chars() {
        if ch == '_' {
            continue;
        }
        let Some(d) = ch.to_digit(radix) else {
            return Err(ParseError::new(start, format!("invalid numeric literal '{raw}'")));
        };
        saw_digit = true;
        acc = acc
            .checked_mul(radix as u128)
            .and_then(|v| v.checked_add(d as u128))
            .ok_or_else(|| ParseError::new(start, format!("integer literal out of range '{raw}'")))?;
    }
    if !saw_digit {
        return Err(ParseError::new(start, format!("invalid numeric literal '{raw}'")));
    }
    let value = if negative {
        if acc == (i128::MAX as u128) + 1 {
            i128::MIN
        } else if acc <= i128::MAX as u128 {
            -(acc as i128)
        } else {
            return Err(ParseError::new(
                start,
                format!("integer literal out of range '{raw}'"),
            ));
        }
    } else if acc <= i128::MAX as u128 {
        acc as i128
    } else {
        return Err(ParseError::new(
            start,
            format!("integer literal out of range '{raw}'"),
        ));
    };
    Ok(KdlValue::Integer(value))
}

#[inline]
fn is_bare_ascii_byte(byte: u8) -> bool {
    byte > b' '
        && byte < 0x7f
        && !matches!(
            byte,
            b'\\' | b'/' | b'(' | b')' | b'{' | b'}' | b';' | b'[' | b']' | b'"' | b'=' | b'#'
        )
}

#[inline]
fn is_unicode_space(ch: char) -> bool {
    matches!(
        ch,
        '\u{0009}'
            | '\u{0020}'
            | '\u{00A0}'
            | '\u{1680}'
            | '\u{2000}'..='\u{200A}'
            | '\u{202F}'
            | '\u{205F}'
            | '\u{3000}'
    )
}

#[inline]
fn is_unicode_newline(ch: char) -> bool {
    matches!(
        ch,
        '\u{000A}'
            | '\u{000B}'
            | '\u{000C}'
            | '\u{000D}'
            | '\u{0085}'
            | '\u{2028}'
            | '\u{2029}'
    )
}

#[inline]
fn is_disallowed_codepoint(ch: char) -> bool {
    matches!(
        ch,
        '\u{0000}'..='\u{0008}'
            | '\u{000E}'..='\u{001F}'
            | '\u{007F}'
            | '\u{200E}'..='\u{200F}'
            | '\u{202A}'..='\u{202E}'
            | '\u{2066}'..='\u{2069}'
            | '\u{FEFF}'
    )
}

#[inline]
fn starts_number(token: &str) -> bool {
    let bytes = token.as_bytes();
    bytes.first().is_some_and(u8::is_ascii_digit)
        || matches!(bytes.first(), Some(b'+' | b'-'))
            && bytes.get(1).is_some_and(u8::is_ascii_digit)
}

#[inline]
fn starts_dot_number(token: &str) -> bool {
    let bytes = token.as_bytes();
    (bytes.first() == Some(&b'.') && bytes.get(1).is_some_and(u8::is_ascii_digit))
        || (matches!(bytes.first(), Some(b'+' | b'-'))
            && bytes.get(1) == Some(&b'.')
            && bytes.get(2).is_some_and(u8::is_ascii_digit))
}

fn parse_f64_ignoring_underscores(raw: &str) -> Result<f64, std::num::ParseFloatError> {
    let mut stack = [0u8; 64];
    let mut len = 0usize;
    if raw.len() <= stack.len() {
        for &b in raw.as_bytes() {
            if b != b'_' {
                stack[len] = b;
                len += 1;
            }
        }
        // `raw` was validated as ASCII decimal float bytes.
        let s = std::str::from_utf8(&stack[..len]).expect("ASCII decimal float");
        return s.parse::<f64>();
    }
    let stripped: String = raw.chars().filter(|&c| c != '_').collect();
    stripped.parse::<f64>()
}

/// Validate a decimal number (without leading sign) in one pass, returning
/// `Some((is_float, has_underscore))`.
fn classify_decimal_number(unsigned: &str) -> Option<(bool, bool)> {
    let bytes = unsigned.as_bytes();
    let mut at = 0usize;
    let mut is_float = false;
    let mut has_underscore = false;

    if !bytes.get(at).is_some_and(u8::is_ascii_digit) {
        return None;
    }
    at += 1;
    while let Some(&b) = bytes.get(at) {
        if b.is_ascii_digit() {
            at += 1;
        } else if b == b'_' {
            has_underscore = true;
            at += 1;
        } else {
            break;
        }
    }
    if bytes.get(at) == Some(&b'.') {
        is_float = true;
        at += 1;
        if !bytes.get(at).is_some_and(u8::is_ascii_digit) {
            return None;
        }
        at += 1;
        while let Some(&b) = bytes.get(at) {
            if b.is_ascii_digit() {
                at += 1;
            } else if b == b'_' {
                has_underscore = true;
                at += 1;
            } else {
                break;
            }
        }
    }
    if matches!(bytes.get(at), Some(b'e' | b'E')) {
        is_float = true;
        at += 1;
        if matches!(bytes.get(at), Some(b'+' | b'-')) {
            at += 1;
        }
        if !bytes.get(at).is_some_and(u8::is_ascii_digit) {
            return None;
        }
        at += 1;
        while let Some(&b) = bytes.get(at) {
            if b.is_ascii_digit() {
                at += 1;
            } else if b == b'_' {
                has_underscore = true;
                at += 1;
            } else {
                break;
            }
        }
    }
    (at == bytes.len()).then_some((is_float, has_underscore))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn assert_semantically_equal_docs(source: &str) {
        let ours = parse_document(source, "KDL Document")
            .unwrap_or_else(|e| panic!("native parser failed on {source:?}: {e}"));
        let stock: KdlDocument = source
            .parse()
            .unwrap_or_else(|e| panic!("stock kdl failed on {source:?}: {e}"));
        assert_nodes_equal(ours.nodes(), stock.nodes(), source);
    }

    fn assert_nodes_equal(left: &[KdlNode], right: &[KdlNode], source: &str) {
        assert_eq!(left.len(), right.len(), "node count mismatch on {source:?}");
        for (l, r) in left.iter().zip(right.iter()) {
            assert_eq!(l.name().value(), r.name().value(), "name mismatch on {source:?}");
            assert_eq!(
                l.ty().map(|t| t.value()),
                r.ty().map(|t| t.value()),
                "node ty mismatch on {source:?}"
            );
            assert_eq!(
                l.entries().len(),
                r.entries().len(),
                "entry count mismatch on node {:?} in {source:?}",
                l.name().value()
            );
            for (le, re) in l.entries().iter().zip(r.entries().iter()) {
                assert_eq!(
                    le.name().map(|n| n.value()),
                    re.name().map(|n| n.value()),
                    "entry key mismatch on {source:?}"
                );
                assert_eq!(
                    le.ty().map(|t| t.value()),
                    re.ty().map(|t| t.value()),
                    "entry ty mismatch on {source:?}"
                );
                match (le.value(), re.value()) {
                    (KdlValue::Float(a), KdlValue::Float(b)) if a.is_nan() && b.is_nan() => {}
                    (a, b) => assert_eq!(a, b, "entry value mismatch on {source:?}"),
                }
            }
            match (l.children(), r.children()) {
                (Some(lc), Some(rc)) => assert_nodes_equal(lc.nodes(), rc.nodes(), source),
                (None, None) => {}
                (Some(lc), None) if lc.nodes().is_empty() => {}
                (None, Some(rc)) if rc.nodes().is_empty() => {}
                _ => panic!("children presence mismatch on node {:?} in {source:?}", l.name().value()),
            }
        }
    }

    #[test]
    fn full_kdl_v2_feature_parity_with_stock_kdl() {
        let cases = [
            // Basic + comments + nested block comments
            "/* outer /* nested */ comment */ node 1 2 key=\"val\" // eol\n",
            // Semicolons + inline multiple nodes
            "a 1; b 2; c { d 3; e 4 }\n",
            // Slashdash on node, entry, child block
            "/- skipped a=1 { child }\nkept /- skipped_arg 42 /- skipped=1 key=2 /- { gone } {\n    child ok\n}\n",
            // Type annotations on node and entries
            "(cfg)node (u8)42 key=(uuid)\"abc\" (\"custom type\")#true\n",
            // Spaces around '='
            "node a = 1 b= 2 c =3\n",
            // Line continuations (escline)
            "node 1 \\\n    2 \\ // comment after escline\n    key=3\n",
            // All number formats & keywords
            "nums 1_000 -2_500 +3_000 0xdead_beef -0x10 0o755 0b1010_0101 1_0.5_0e+1_0 #true #false #null #inf #-inf #nan\n",
            // Raw strings single-line and multiline
            "raw #\"hello \"world\"\"# ##\"a \"# b\"## #\"\"\"\n    line 1\n    \"quoted\"\n    \"\"\"#\n",
            // Multiline quoted strings with escapes & dedentation
            "multi \"\"\"\n    hello\n    \\tworld\n\n    end\n    \"\"\"\n",
            // Whitespace escapes in single-line and multiline strings
            "ws \"hello\\   world\" \"a\\s\\b\\f\\u{41}\" \"\"\"\n    foo\\   \n    bar\n    \"\"\"\n",
            // BOM + Unicode identifiers & values
            "\u{FEFF}café naïve=π \"🚀\"=1\n",
            // Bare identifiers with punctuation
            "foreach! $subject.hostname a,b +append -remove !replace ~flatten\n",
            // Empty child blocks and slashdashed blocks before & after real block
            "a {}; b { }; c { // comment\n }\nd /- { x } { real 1 } /- { y }\n",
            // Block comments around '=' and inside type annotations
            "( /* t */ u32 /* t */ ) node ( u8 ) 1 a/*c*/=/*c*/2 b=(#\"my type\"#)#\"raw\"#\n",
            // Multiple slashdashed entries + multiple semicolons / trailing semicolon
            "n /- a /- b=1 2;\n",
            // Multiline quoted strings with embedded quotes, blank lines, and escapes
            "q \"\"\"\n    line \"one\"\n    line \"\"two\"\"\n  \n    \\\"\"\"not closing\n    \"\"\"\n",
            // Extreme i128 bounds supported by stock kdl
            "bounds 170141183460469231731687303715884105727 -170141183460469231731687303715884105727\n",
            // Duplicate properties preserved in order
            "dup key=1 key=2 key=3\n",
            // Single-line string with whitespace escape spanning a newline
            "s \"hello\\   \n    world\"\n",
        ];

        for source in cases {
            assert_semantically_equal_docs(source);
        }

        // Native parser also handles i128::MIN cleanly.
        let min_doc = parse_document(
            "min -170141183460469231731687303715884105728\n",
            "KDL Document",
        )
        .unwrap();
        assert_eq!(
            min_doc.nodes()[0].entries()[0].value(),
            &KdlValue::Integer(i128::MIN)
        );
    }

    #[test]
    fn rejects_invalid_kdl_v2_inputs_with_locations() {
        let invalid = [
            "node 1.",
            "node .5",
            "node true",
            "node false",
            "node null",
            "node inf",
            "node \"unterminated",
            "node \"line\nbreak\"",
            "node /* unclosed",
            "node { unclosed",
            "node } extra",
            "node 0x_10",
            "node 0b2",
            "node 1._0",
            "node \"\"\"no newline\"\"\"",
            "node #bad",
            "node (unclosed 1",
            "/-",
            ";",
        ];

        for source in invalid {
            let err = parse_document(source, "KDL Document")
                .expect_err(&format!("expected error on invalid input: {source:?}"));
            assert!(err.location.is_some(), "missing location for {source:?}: {err}");
            assert!(
                source.parse::<KdlDocument>().is_err(),
                "stock kdl accepted {source:?} while native parser rejected it: {err}"
            );
        }
    }

    mod proptests {
        use super::*;
        use proptest::prelude::*;

        fn arb_ident() -> impl Strategy<Value = String> {
            prop_oneof![
                "[a-zA-Z_][a-zA-Z0-9_-]{0,12}",
                Just("café".to_string()),
                Just("$ref.path".to_string()),
                Just("foreach!".to_string()),
            ]
        }

        fn arb_value_token() -> impl Strategy<Value = String> {
            prop_oneof![
                any::<i64>().prop_map(|n| n.to_string()),
                (0u32..100000).prop_map(|n| format!("0x{n:x}")),
                (0u32..10000).prop_map(|n| format!("0o{n:o}")),
                (0u16..512).prop_map(|n| format!("0b{n:b}")),
                (0u32..9999, 0u32..999).prop_map(|(a, b)| format!("{a}_{b:03}")),
                (-1000i32..1000, 0u32..999).prop_map(|(a, b)| format!("{a}.{b}")),
                Just("#true".to_string()),
                Just("#false".to_string()),
                Just("#null".to_string()),
                Just("#inf".to_string()),
                Just("#-inf".to_string()),
                Just("#nan".to_string()),
                "[a-zA-Z0-9 _-]{0,16}".prop_map(|s| format!("\"{s}\"")),
                "[a-zA-Z0-9 \"_-]{0,16}"
                    .prop_filter("valid single-line raw string", |s| {
                        !s.starts_with("\"\"") && s != "\""
                    })
                    .prop_map(|s| format!("#\"{s}\"#")),
                arb_ident(),
            ]
        }

        fn arb_entry() -> impl Strategy<Value = String> {
            prop_oneof![
                arb_value_token(),
                (arb_ident(), arb_value_token()).prop_map(|(k, v)| format!("{k}={v}")),
                (arb_ident(), arb_value_token()).prop_map(|(k, v)| format!("({k}){v}")),
                (arb_ident(), arb_ident(), arb_value_token())
                    .prop_map(|(k, ty, v)| format!("{k}=({ty}){v}")),
                arb_value_token().prop_map(|v| format!("/- {v}")),
            ]
        }

        fn arb_leaf_node() -> impl Strategy<Value = String> {
            (
                prop::option::of(arb_ident()),
                arb_ident(),
                prop::collection::vec(arb_entry(), 0..5),
                any::<bool>(),
            )
                .prop_map(|(ty, name, entries, slashed)| {
                    let mut s = String::new();
                    if slashed {
                        s.push_str("/- ");
                    }
                    if let Some(ty) = ty {
                        s.push('(');
                        s.push_str(&ty);
                        s.push(')');
                    }
                    s.push_str(&name);
                    for entry in entries {
                        s.push(' ');
                        s.push_str(&entry);
                    }
                    s
                })
        }

        fn arb_doc() -> impl Strategy<Value = String> {
            prop::collection::vec(
                (
                    arb_leaf_node(),
                    prop::collection::vec(arb_leaf_node(), 0..4),
                    any::<bool>(),
                ),
                0..6,
            )
            .prop_map(|nodes| {
                let mut out = String::new();
                for (header, children, use_semi) in nodes {
                    out.push_str(&header);
                    if !children.is_empty() {
                        out.push_str(" {\n");
                        for child in children {
                            out.push_str("    ");
                            out.push_str(&child);
                            out.push('\n');
                        }
                        out.push('}');
                    }
                    if use_semi && !header.starts_with("/-") {
                        out.push_str("; ");
                    } else {
                        out.push('\n');
                    }
                }
                out
            })
        }

        proptest! {
            #[test]
            fn random_kdl_v2_documents_match_stock_kdl(doc in arb_doc()) {
                assert_semantically_equal_docs(&doc);
                let preserved = parse_document_preserving(&doc, "proptest")
                    .expect("preserving parse failed");
                prop_assert_eq!(preserved.to_string(), doc.clone());
                let fast = parse_fast_document(&doc, "proptest")
                    .expect("fast parse failed");
                let fast_kdl = fast.to_kdl_document();
                prop_assert_eq!(fast_kdl.nodes().len(), preserved.nodes().len());
            }
        }
    }
}
