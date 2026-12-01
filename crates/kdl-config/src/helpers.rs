use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use crate::KdlDecode;
use crate::config::{ConflictPolicy, FlagStyle};
use crate::error::{ErrorKind, KdlConfigError, Placement};
use crate::node_ext::KdlNodeExt;
use crate::node_path::NodePath;
use kdl::{KdlNode, KdlValue};

#[derive(Debug, Clone)]
pub struct PathCandidate<'a> {
    pub node: &'a KdlNode,
    pub path: Option<NodePath>,
}

pub fn resolve_path_candidates<'a>(
    start: &'a KdlNode,
    start_path: Option<&NodePath>,
    segments: &[&str],
) -> Vec<PathCandidate<'a>> {
    if segments.is_empty() {
        return vec![PathCandidate {
            node: start,
            path: start_path.cloned(),
        }];
    }

    let mut current = vec![PathCandidate {
        node: start,
        path: start_path.cloned(),
    }];

    for segment in segments {
        let mut next: Vec<PathCandidate<'a>> = Vec::new();
        for candidate in current {
            for (idx, child) in candidate.node.iter_children().enumerate() {
                if child.name_str() == *segment {
                    let next_path = candidate
                        .path
                        .as_ref()
                        .map(|path| path.child(child.name_str(), idx));
                    next.push(PathCandidate {
                        node: child,
                        path: next_path,
                    });
                }
            }
        }
        if next.is_empty() {
            return Vec::new();
        }
        current = next;
    }

    current
}

#[inline]
fn mark_bit(inline: &mut u128, overflow: &mut Vec<u64>, index: usize) {
    if index < 128 {
        *inline |= 1u128 << index;
        return;
    }
    let overflow_index = index - 128;
    let word = overflow_index / 64;
    if overflow.len() <= word {
        overflow.resize(word + 1, 0);
    }
    overflow[word] |= 1u64 << (overflow_index % 64);
}

#[inline]
fn has_bit(inline: u128, overflow: &[u64], index: usize) -> bool {
    if index < 128 {
        (inline & (1u128 << index)) != 0
    } else {
        let overflow_index = index - 128;
        overflow
            .get(overflow_index / 64)
            .is_some_and(|word| (word & (1u64 << (overflow_index % 64))) != 0)
    }
}

#[derive(Debug, Default)]
pub struct Claims {
    entry_attrs: u128,
    entry_attr_overflow: Vec<u64>,
    args: u128,
    arg_overflow: Vec<u64>,
    children: u128,
    child_overflow: Vec<u64>,
    legacy_attrs: Vec<String>,
}

impl Claims {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn claim_attr(&mut self, key: &str) {
        if !self.legacy_attrs.iter().any(|existing| existing == key) {
            self.legacy_attrs.push(key.to_string());
        }
    }

    #[inline]
    pub fn claim_entry(&mut self, entry_index: usize) {
        mark_bit(
            &mut self.entry_attrs,
            &mut self.entry_attr_overflow,
            entry_index,
        );
    }

    #[inline]
    pub fn is_entry_claimed(&self, entry_index: usize, key: &str) -> bool {
        has_bit(self.entry_attrs, &self.entry_attr_overflow, entry_index)
            || (!self.legacy_attrs.is_empty()
                && self.legacy_attrs.iter().any(|existing| existing == key))
    }

    #[inline]
    pub fn claim_attr_on(&mut self, node: &KdlNode, key: &str) {
        for (index, entry) in node.entries().iter().enumerate() {
            if let Some(name) = entry.name()
                && name.value() == key
            {
                mark_bit(&mut self.entry_attrs, &mut self.entry_attr_overflow, index);
            }
        }
    }

    #[inline]
    pub fn claim_all_attrs_on(&mut self, node: &KdlNode) {
        for (index, entry) in node.entries().iter().enumerate() {
            if entry.name().is_some() {
                mark_bit(&mut self.entry_attrs, &mut self.entry_attr_overflow, index);
            }
        }
    }

    #[inline]
    pub fn claim_arg(&mut self, index: usize) {
        mark_bit(&mut self.args, &mut self.arg_overflow, index);
    }

    #[inline]
    pub fn claim_child(&mut self, index: usize) {
        mark_bit(&mut self.children, &mut self.child_overflow, index);
    }

    pub fn is_attr_claimed(&self, key: &str) -> bool {
        self.legacy_attrs.iter().any(|existing| existing == key)
    }

    #[inline]
    pub fn is_attr_claimed_on(&self, node: &KdlNode, key: &str) -> bool {
        if !self.legacy_attrs.is_empty() && self.legacy_attrs.iter().any(|existing| existing == key)
        {
            return true;
        }
        let mut saw_any = false;
        for (index, entry) in node.entries().iter().enumerate() {
            if let Some(name) = entry.name()
                && name.value() == key
            {
                saw_any = true;
                if !has_bit(self.entry_attrs, &self.entry_attr_overflow, index) {
                    return false;
                }
            }
        }
        saw_any
    }

    #[inline]
    pub fn is_child_claimed(&self, index: usize) -> bool {
        has_bit(self.children, &self.child_overflow, index)
    }

    #[inline]
    pub fn is_arg_claimed(&self, index: usize) -> bool {
        has_bit(self.args, &self.arg_overflow, index)
    }

    pub fn check_unknowns(
        &self,
        node: &KdlNode,
        struct_name: &str,
        valid_attrs: &[&str],
        valid_children: &[&str],
    ) -> Result<(), KdlConfigError> {
        let mut arg_index = 0usize;
        for (entry_index, entry) in node.entries().iter().enumerate() {
            if let Some(name) = entry.name() {
                let key = name.value();
                if !has_bit(self.entry_attrs, &self.entry_attr_overflow, entry_index)
                    && (self.legacy_attrs.is_empty()
                        || !self.legacy_attrs.iter().any(|existing| existing == key))
                {
                    return Err(KdlConfigError::unknown_attribute(
                        struct_name,
                        key,
                        valid_attrs,
                    ));
                }
            } else {
                if has_bit(self.args, &self.arg_overflow, arg_index) {
                    arg_index += 1;
                    continue;
                }
                return Err(KdlConfigError::unknown_argument(struct_name, arg_index));
            }
        }

        for (index, child) in node.iter_children().enumerate() {
            if !has_bit(self.children, &self.child_overflow, index) {
                return Err(KdlConfigError::unknown_child(
                    struct_name,
                    child.name().value(),
                    valid_children,
                ));
            }
        }

        Ok(())
    }
}

#[inline]
pub fn has_attr(node: &KdlNode, key: &str) -> bool {
    node.entries()
        .iter()
        .any(|entry| entry.name().is_some_and(|name| name.value() == key))
}

#[inline]
pub fn iter_attr_values<'a>(
    node: &'a KdlNode,
    key: &'a str,
) -> impl Iterator<Item = &'a KdlValue> + 'a {
    node.entries().iter().filter_map(move |entry| {
        if entry.name().is_some_and(|name| name.value() == key) {
            Some(entry.value())
        } else {
            None
        }
    })
}

#[inline]
pub fn iter_attr_entries<'a>(
    node: &'a KdlNode,
    key: &'a str,
) -> impl Iterator<Item = (usize, &'a KdlValue)> + 'a {
    node.entries().iter().enumerate().filter_map(move |(idx, entry)| {
        if entry.name().is_some_and(|name| name.value() == key) {
            Some((idx, entry.value()))
        } else {
            None
        }
    })
}

#[inline]
pub fn has_positional_string(node: &KdlNode) -> bool {
    node.entries()
        .iter()
        .any(|entry| entry.name().is_none() && matches!(entry.value(), KdlValue::String(_)))
}

#[inline]
pub fn iter_args(node: &KdlNode) -> impl Iterator<Item = &KdlValue> {
    node.entries()
        .iter()
        .filter(|entry| entry.name().is_none())
        .map(kdl::KdlEntry::value)
}

#[inline]
pub fn arg_count(node: &KdlNode) -> usize {
    node.entries()
        .iter()
        .filter(|entry| entry.name().is_none())
        .count()
}

/// Tracks name-local sibling indices in `O(1)` per child when iterating a
/// parent's children in order, avoiding `O(n^2)` rescans in [`crate::DecodeContext::with_child_at`].
pub struct SiblingIndexTracker<'a> {
    small: [(&'a str, usize); 8],
    small_len: usize,
    overflow: Option<HashMap<&'a str, usize>>,
}

impl<'a> SiblingIndexTracker<'a> {
    #[inline]
    pub fn new() -> Self {
        Self {
            small: [("", 0); 8],
            small_len: 0,
            overflow: None,
        }
    }

    #[inline]
    pub fn next_index(&mut self, name: &'a str) -> usize {
        if let Some(map) = self.overflow.as_mut() {
            let entry = map.entry(name).or_insert(0);
            let current = *entry;
            *entry += 1;
            return current;
        }
        for (existing, count) in &mut self.small[..self.small_len] {
            if *existing == name {
                let current = *count;
                *count += 1;
                return current;
            }
        }
        if self.small_len < self.small.len() {
            self.small[self.small_len] = (name, 1);
            self.small_len += 1;
            return 0;
        }
        let mut map = HashMap::with_capacity(16);
        for (existing, count) in &self.small[..self.small_len] {
            map.insert(*existing, *count);
        }
        map.insert(name, 1);
        self.overflow = Some(map);
        0
    }
}

impl Default for SiblingIndexTracker<'_> {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug, Default)]
pub struct UsedKeys {
    attrs: HashSet<String>,
    children: HashSet<String>,
    args: HashSet<usize>,
    flags: HashSet<String>,
}

impl UsedKeys {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn mark_attr(&mut self, key: &str) {
        self.attrs.insert(key.to_string());
    }

    pub fn mark_child(&mut self, name: &str) {
        self.children.insert(name.to_string());
    }

    pub fn mark_arg(&mut self, index: usize) {
        self.args.insert(index);
    }

    pub fn mark_flag(&mut self, token: &str) {
        self.flags.insert(token.to_string());
    }

    pub fn check_unknowns(
        &self,
        node: &KdlNode,
        struct_name: &str,
        valid_attrs: &[&str],
        valid_children: &[&str],
    ) -> Result<(), KdlConfigError> {
        let mut arg_index = 0usize;
        for entry in node.entries() {
            if let Some(name) = entry.name() {
                let key = name.value();
                if !self.attrs.contains(key) {
                    return Err(KdlConfigError::unknown_attribute(
                        struct_name,
                        key,
                        valid_attrs,
                    ));
                }
            } else {
                if !self.args.contains(&arg_index) {
                    if let KdlValue::String(token) = entry.value()
                        && self.flags.contains(token)
                    {
                        arg_index += 1;
                        continue;
                    }
                    return Err(KdlConfigError::unknown_argument(struct_name, arg_index));
                }
                arg_index += 1;
            }
        }

        for child in node.iter_children() {
            let name = child.name().value();
            if !self.children.contains(name) {
                return Err(KdlConfigError::unknown_child(
                    struct_name,
                    name,
                    valid_children,
                ));
            }
        }

        Ok(())
    }
}

pub fn flag_names_for_key(key: &str, style: FlagStyle) -> (String, String) {
    match style {
        FlagStyle::ValueNo => (key.to_string(), format!("no-{key}")),
        FlagStyle::WithWithout => (format!("with-{key}"), format!("without-{key}")),
        FlagStyle::Both => (key.to_string(), format!("no-{key}")),
    }
}

pub fn find_flag(
    node: &KdlNode,
    pos: &str,
    neg: &str,
    struct_name: &str,
    field_name: &str,
) -> Result<Option<bool>, KdlConfigError> {
    find_flag_marked(node, pos, neg, struct_name, field_name, None)
}

fn find_flag_marked(
    node: &KdlNode,
    pos: &str,
    neg: &str,
    struct_name: &str,
    field_name: &str,
    mut used_keys: Option<&mut UsedKeys>,
) -> Result<Option<bool>, KdlConfigError> {
    let mut found_pos = false;
    let mut found_neg = false;

    for arg in node.args() {
        if let KdlValue::String(s) = arg {
            if s == pos {
                found_pos = true;
                if let Some(keys) = used_keys.as_deref_mut() {
                    keys.mark_flag(s);
                }
            } else if s == neg {
                found_neg = true;
                if let Some(keys) = used_keys.as_deref_mut() {
                    keys.mark_flag(s);
                }
            }
        }
    }

    match (found_pos, found_neg) {
        (true, true) => Err(KdlConfigError::conflicting_flags(
            struct_name,
            field_name,
            pos,
            neg,
        )),
        (true, false) => Ok(Some(true)),
        (false, true) => Ok(Some(false)),
        (false, false) => Ok(None),
    }
}

pub fn find_flag_with_style(
    node: &KdlNode,
    key: &str,
    style: FlagStyle,
    custom_pos: Option<String>,
    custom_neg: Option<String>,
    struct_name: &str,
    field_name: &str,
) -> Result<Option<bool>, KdlConfigError> {
    find_flag_with_style_marked(
        node,
        key,
        style,
        custom_pos,
        custom_neg,
        struct_name,
        field_name,
        None,
    )
}

#[inline]
fn is_value_no_pos(s: &str, key: &str) -> bool {
    s == key
}

#[inline]
fn is_value_no_neg(s: &str, key: &str) -> bool {
    s.strip_prefix("no-") == Some(key)
}

#[inline]
fn is_with_without_pos(s: &str, key: &str) -> bool {
    s.strip_prefix("with-") == Some(key)
}

#[inline]
fn is_with_without_neg(s: &str, key: &str) -> bool {
    s.strip_prefix("without-") == Some(key)
}

/// Stack-allocated flag match result (zero heap allocations for <= 128 args).
#[derive(Debug, Clone)]
pub struct FlagMatch {
    pub value: bool,
    pub first_arg_index: usize,
    bits: u128,
    overflow: Vec<usize>,
}

impl FlagMatch {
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

/// Zero-allocation flag scan returning a stack-allocated [`FlagMatch`].
#[allow(clippy::too_many_arguments)]
pub fn scan_flag_fast(
    node: &KdlNode,
    key: &str,
    style: FlagStyle,
    custom_pos: Option<&str>,
    custom_neg: Option<&str>,
    struct_name: &str,
    field_name: &str,
) -> Result<Option<FlagMatch>, KdlConfigError> {
    let mut pos_bits = 0u128;
    let mut pos_overflow = Vec::new();
    let mut pos_first = usize::MAX;
    let mut neg_bits = 0u128;
    let mut neg_overflow = Vec::new();
    let mut neg_first = usize::MAX;

    let mut record = |is_pos: bool, idx: usize| {
        if is_pos {
            if pos_first == usize::MAX {
                pos_first = idx;
            }
            if idx < 128 {
                pos_bits |= 1u128 << idx;
            } else {
                pos_overflow.push(idx);
            }
        } else {
            if neg_first == usize::MAX {
                neg_first = idx;
            }
            if idx < 128 {
                neg_bits |= 1u128 << idx;
            } else {
                neg_overflow.push(idx);
            }
        }
    };

    if custom_pos.is_some() || custom_neg.is_some() {
        let pos = custom_pos.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        let neg = custom_neg.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        let mut arg_index = 0usize;
        for entry in node.entries() {
            if entry.name().is_some() {
                continue;
            }
            if let KdlValue::String(s) = entry.value() {
                if s == pos {
                    record(true, arg_index);
                } else if s == neg {
                    record(false, arg_index);
                }
            }
            arg_index += 1;
        }
        return match (pos_first != usize::MAX, neg_first != usize::MAX) {
            (false, false) => Ok(None),
            (true, true) => Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                pos,
                neg,
            )),
            (true, false) => Ok(Some(FlagMatch {
                value: true,
                first_arg_index: pos_first,
                bits: pos_bits,
                overflow: pos_overflow,
            })),
            (false, true) => Ok(Some(FlagMatch {
                value: false,
                first_arg_index: neg_first,
                bits: neg_bits,
                overflow: neg_overflow,
            })),
        };
    }

    let mut arg_index = 0usize;
    for entry in node.entries() {
        if entry.name().is_some() {
            continue;
        }
        if let KdlValue::String(s) = entry.value() {
            let vn_pos = is_value_no_pos(s, key);
            let vn_neg = !vn_pos && is_value_no_neg(s, key);
            let ww_pos = !vn_pos && !vn_neg && is_with_without_pos(s, key);
            let ww_neg = !vn_pos && !vn_neg && !ww_pos && is_with_without_neg(s, key);

            match style {
                FlagStyle::ValueNo => {
                    if ww_pos || ww_neg {
                        return Err(KdlConfigError::incompatible_placement(
                            struct_name,
                            field_name,
                            "flag token is not valid for the configured flag style",
                        ));
                    }
                    if vn_pos {
                        record(true, arg_index);
                    } else if vn_neg {
                        record(false, arg_index);
                    }
                }
                FlagStyle::WithWithout => {
                    if vn_pos || vn_neg {
                        return Err(KdlConfigError::incompatible_placement(
                            struct_name,
                            field_name,
                            "flag token is not valid for the configured flag style",
                        ));
                    }
                    if ww_pos {
                        record(true, arg_index);
                    } else if ww_neg {
                        record(false, arg_index);
                    }
                }
                FlagStyle::Both => {
                    if vn_pos || ww_pos {
                        record(true, arg_index);
                    } else if vn_neg || ww_neg {
                        record(false, arg_index);
                    }
                }
            }
        }
        arg_index += 1;
    }

    match (pos_first != usize::MAX, neg_first != usize::MAX) {
        (false, false) => Ok(None),
        (true, true) => {
            let (pos_label, neg_label) = flag_names_for_key(key, style);
            Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                &pos_label,
                &neg_label,
            ))
        }
        (true, false) => Ok(Some(FlagMatch {
            value: true,
            first_arg_index: pos_first,
            bits: pos_bits,
            overflow: pos_overflow,
        })),
        (false, true) => Ok(Some(FlagMatch {
            value: false,
            first_arg_index: neg_first,
            bits: neg_bits,
            overflow: neg_overflow,
        })),
    }
}

/// Zero-allocation stack accumulator for resolving scalar field candidates.
pub struct ScalarAccumulator<T, S> {
    policy: ConflictPolicy,
    selected: Option<(T, S)>,
    count: usize,
}

impl<T, S> ScalarAccumulator<T, S> {
    #[inline]
    pub fn new(policy: ConflictPolicy) -> Self {
        Self {
            policy,
            selected: None,
            count: 0,
        }
    }

    #[inline]
    pub fn push(&mut self, value: T, source: S) {
        self.count += 1;
        match self.policy {
            ConflictPolicy::First => {
                if self.selected.is_none() {
                    self.selected = Some((value, source));
                }
            }
            ConflictPolicy::Error | ConflictPolicy::Last | ConflictPolicy::Append => {
                self.selected = Some((value, source));
            }
        }
    }

    #[inline]
    pub fn finish(
        self,
        struct_name: &str,
        field_name: &str,
        kdl_key: &str,
    ) -> Result<Option<(T, S)>, KdlConfigError> {
        match self.policy {
            ConflictPolicy::Error => {
                if self.count > 1 {
                    return Err(KdlConfigError::ambiguous(
                        struct_name,
                        field_name,
                        kdl_key,
                        Placement::Unknown,
                        "multiple candidates for scalar field",
                    ));
                }
                Ok(self.selected)
            }
            ConflictPolicy::First | ConflictPolicy::Last => Ok(self.selected),
            ConflictPolicy::Append => Err(KdlConfigError::incompatible_placement(
                struct_name,
                field_name,
                "append conflict policy is not supported for scalar fields",
            )),
        }
    }
}

/// Zero-allocation flag scan that directly marks matched positional argument
/// indices in `claims` when provided.
#[allow(clippy::too_many_arguments)]
pub fn scan_flag_with_style_claimed(
    node: &KdlNode,
    key: &str,
    style: FlagStyle,
    custom_pos: Option<&str>,
    custom_neg: Option<&str>,
    struct_name: &str,
    field_name: &str,
    mut claims: Option<&mut Claims>,
) -> Result<Option<bool>, KdlConfigError> {
    if custom_pos.is_some() || custom_neg.is_some() {
        let pos = custom_pos.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        let neg = custom_neg.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        let mut found_pos = false;
        let mut found_neg = false;
        let mut arg_index = 0usize;
        for entry in node.entries() {
            if entry.name().is_some() {
                continue;
            }
            if let KdlValue::String(s) = entry.value() {
                if s == pos {
                    found_pos = true;
                    if let Some(c) = claims.as_deref_mut() {
                        c.claim_arg(arg_index);
                    }
                } else if s == neg {
                    found_neg = true;
                    if let Some(c) = claims.as_deref_mut() {
                        c.claim_arg(arg_index);
                    }
                }
            }
            arg_index += 1;
        }
        return match (found_pos, found_neg) {
            (false, false) => Ok(None),
            (true, true) => Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                pos,
                neg,
            )),
            (true, false) => Ok(Some(true)),
            (false, true) => Ok(Some(false)),
        };
    }

    let mut found_pos = false;
    let mut found_neg = false;
    let mut arg_index = 0usize;
    for entry in node.entries() {
        if entry.name().is_some() {
            continue;
        }
        if let KdlValue::String(s) = entry.value() {
            let vn_pos = is_value_no_pos(s, key);
            let vn_neg = !vn_pos && is_value_no_neg(s, key);
            let ww_pos = !vn_pos && !vn_neg && is_with_without_pos(s, key);
            let ww_neg = !vn_pos && !vn_neg && !ww_pos && is_with_without_neg(s, key);

            match style {
                FlagStyle::ValueNo => {
                    if ww_pos || ww_neg {
                        return Err(KdlConfigError::incompatible_placement(
                            struct_name,
                            field_name,
                            "flag token is not valid for the configured flag style",
                        ));
                    }
                    if vn_pos {
                        found_pos = true;
                        if let Some(c) = claims.as_deref_mut() {
                            c.claim_arg(arg_index);
                        }
                    } else if vn_neg {
                        found_neg = true;
                        if let Some(c) = claims.as_deref_mut() {
                            c.claim_arg(arg_index);
                        }
                    }
                }
                FlagStyle::WithWithout => {
                    if vn_pos || vn_neg {
                        return Err(KdlConfigError::incompatible_placement(
                            struct_name,
                            field_name,
                            "flag token is not valid for the configured flag style",
                        ));
                    }
                    if ww_pos {
                        found_pos = true;
                        if let Some(c) = claims.as_deref_mut() {
                            c.claim_arg(arg_index);
                        }
                    } else if ww_neg {
                        found_neg = true;
                        if let Some(c) = claims.as_deref_mut() {
                            c.claim_arg(arg_index);
                        }
                    }
                }
                FlagStyle::Both => {
                    if vn_pos || ww_pos {
                        found_pos = true;
                        if let Some(c) = claims.as_deref_mut() {
                            c.claim_arg(arg_index);
                        }
                    } else if vn_neg || ww_neg {
                        found_neg = true;
                        if let Some(c) = claims.as_deref_mut() {
                            c.claim_arg(arg_index);
                        }
                    }
                }
            }
        }
        arg_index += 1;
    }

    match (found_pos, found_neg) {
        (false, false) => Ok(None),
        (true, true) => {
            let (pos_label, neg_label) = flag_names_for_key(key, style);
            Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                &pos_label,
                &neg_label,
            ))
        }
        (true, false) => Ok(Some(true)),
        (false, true) => Ok(Some(false)),
    }
}

/// Scan flag tokens and return the resolved bool plus arg indices (if any).
pub fn scan_flag_with_style(
    node: &KdlNode,
    key: &str,
    style: FlagStyle,
    custom_pos: Option<String>,
    custom_neg: Option<String>,
    struct_name: &str,
    field_name: &str,
) -> Result<Option<(bool, Vec<usize>)>, KdlConfigError> {
    if custom_pos.is_some() || custom_neg.is_some() {
        let pos = custom_pos.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        let neg = custom_neg.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        return scan_flag_tokens(node, &pos, &neg, None, None, struct_name, field_name);
    }

    let mut pos_indices = Vec::new();
    let mut neg_indices = Vec::new();
    let mut arg_index = 0usize;
    for entry in node.entries() {
        if entry.name().is_some() {
            continue;
        }
        if let KdlValue::String(s) = entry.value() {
            let vn_pos = is_value_no_pos(s, key);
            let vn_neg = !vn_pos && is_value_no_neg(s, key);
            let ww_pos = !vn_pos && !vn_neg && is_with_without_pos(s, key);
            let ww_neg = !vn_pos && !vn_neg && !ww_pos && is_with_without_neg(s, key);

            match style {
                FlagStyle::ValueNo => {
                    if ww_pos || ww_neg {
                        return Err(KdlConfigError::incompatible_placement(
                            struct_name,
                            field_name,
                            "flag token is not valid for the configured flag style",
                        ));
                    }
                    if vn_pos {
                        pos_indices.push(arg_index);
                    } else if vn_neg {
                        neg_indices.push(arg_index);
                    }
                }
                FlagStyle::WithWithout => {
                    if vn_pos || vn_neg {
                        return Err(KdlConfigError::incompatible_placement(
                            struct_name,
                            field_name,
                            "flag token is not valid for the configured flag style",
                        ));
                    }
                    if ww_pos {
                        pos_indices.push(arg_index);
                    } else if ww_neg {
                        neg_indices.push(arg_index);
                    }
                }
                FlagStyle::Both => {
                    if vn_pos || ww_pos {
                        pos_indices.push(arg_index);
                    } else if vn_neg || ww_neg {
                        neg_indices.push(arg_index);
                    }
                }
            }
        }
        arg_index += 1;
    }

    match (pos_indices.is_empty(), neg_indices.is_empty()) {
        (true, true) => Ok(None),
        (false, false) => {
            let (pos_label, neg_label) = flag_names_for_key(key, style);
            Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                &pos_label,
                &neg_label,
            ))
        }
        (false, true) => Ok(Some((true, pos_indices))),
        (true, false) => Ok(Some((false, neg_indices))),
    }
}

fn scan_flag_tokens(
    node: &KdlNode,
    pos1: &str,
    neg1: &str,
    other_style: Option<(&str, &str)>,
    alt_style: Option<(&str, &str)>,
    struct_name: &str,
    field_name: &str,
) -> Result<Option<(bool, Vec<usize>)>, KdlConfigError> {
    let mut pos_indices: Vec<usize> = Vec::new();
    let mut neg_indices: Vec<usize> = Vec::new();
    let mut arg_index = 0usize;

    for entry in node.entries() {
        if entry.name().is_some() {
            continue;
        }
        let value = entry.value();
        if let KdlValue::String(s) = value {
            if let Some((other_pos, other_neg)) = other_style
                && (s == other_pos || s == other_neg)
            {
                return Err(KdlConfigError::incompatible_placement(
                    struct_name,
                    field_name,
                    "flag token is not valid for the configured flag style",
                ));
            }

            if s == pos1 {
                pos_indices.push(arg_index);
            } else if s == neg1 {
                neg_indices.push(arg_index);
            } else if let Some((alt_pos, alt_neg)) = alt_style {
                if s == alt_pos {
                    pos_indices.push(arg_index);
                } else if s == alt_neg {
                    neg_indices.push(arg_index);
                }
            }
        }
        arg_index += 1;
    }

    match (pos_indices.is_empty(), neg_indices.is_empty()) {
        (true, true) => Ok(None),
        (false, false) => Err(KdlConfigError::conflicting_flags(
            struct_name,
            field_name,
            pos1,
            neg1,
        )),
        (false, true) => Ok(Some((true, pos_indices))),
        (true, false) => Ok(Some((false, neg_indices))),
    }
}

#[allow(clippy::too_many_arguments)]
pub fn find_flag_with_style_marked(
    node: &KdlNode,
    key: &str,
    style: FlagStyle,
    custom_pos: Option<String>,
    custom_neg: Option<String>,
    struct_name: &str,
    field_name: &str,
    mut used_keys: Option<&mut UsedKeys>,
) -> Result<Option<bool>, KdlConfigError> {
    if custom_pos.is_some() || custom_neg.is_some() {
        let pos = custom_pos.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        let neg = custom_neg.ok_or_else(|| {
            KdlConfigError::custom(struct_name, "flag override requires both flag and neg_flag")
        })?;
        return find_flag_marked(node, &pos, &neg, struct_name, field_name, used_keys);
    }

    let (pos1, neg1) = match style {
        FlagStyle::WithWithout => (format!("with-{}", key), format!("without-{}", key)),
        _ => (key.to_string(), format!("no-{}", key)),
    };

    if style != FlagStyle::Both {
        let (other_pos, other_neg) = match style {
            FlagStyle::WithWithout => (key.to_string(), format!("no-{}", key)),
            FlagStyle::ValueNo => (format!("with-{}", key), format!("without-{}", key)),
            FlagStyle::Both => unreachable!(),
        };

        for arg in node.args() {
            if let KdlValue::String(s) = arg
                && (s == &other_pos || s == &other_neg)
            {
                return Err(KdlConfigError::incompatible_placement(
                    struct_name,
                    field_name,
                    "flag token is not valid for the configured flag style",
                ));
            }
        }

        return find_flag_marked(node, &pos1, &neg1, struct_name, field_name, used_keys);
    }

    let (pos2, neg2) = (format!("with-{}", key), format!("without-{}", key));
    let mut found_pos1 = false;
    let mut found_neg1 = false;
    let mut found_pos2 = false;
    let mut found_neg2 = false;

    for arg in node.args() {
        if let KdlValue::String(s) = arg {
            if s == &pos1 {
                found_pos1 = true;
                if let Some(keys) = used_keys.as_deref_mut() {
                    keys.mark_flag(s);
                }
            } else if s == &neg1 {
                found_neg1 = true;
                if let Some(keys) = used_keys.as_deref_mut() {
                    keys.mark_flag(s);
                }
            } else if s == &pos2 {
                found_pos2 = true;
                if let Some(keys) = used_keys.as_deref_mut() {
                    keys.mark_flag(s);
                }
            } else if s == &neg2 {
                found_neg2 = true;
                if let Some(keys) = used_keys.as_deref_mut() {
                    keys.mark_flag(s);
                }
            }
        }
    }

    let res1 = match (found_pos1, found_neg1) {
        (true, true) => {
            return Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                &pos1,
                &neg1,
            ));
        }
        (true, false) => Some(true),
        (false, true) => Some(false),
        (false, false) => None,
    };

    let res2 = match (found_pos2, found_neg2) {
        (true, true) => {
            return Err(KdlConfigError::conflicting_flags(
                struct_name,
                field_name,
                &pos2,
                &neg2,
            ));
        }
        (true, false) => Some(true),
        (false, true) => Some(false),
        (false, false) => None,
    };

    match (res1, res2) {
        (Some(_), Some(_)) => Err(KdlConfigError::ambiguous(
            struct_name,
            field_name,
            key,
            Placement::AttrFlag,
            "multiple flag candidates",
        )),
        (Some(v), None) => Ok(Some(v)),
        (None, Some(v)) => Ok(Some(v)),
        (None, None) => Ok(None),
    }
}

pub fn parse_flatten<T: KdlDecode>(
    node: &KdlNode,
    ctx: &crate::DecodeContext,
) -> Result<T, KdlConfigError> {
    match T::decode(node, ctx) {
        Ok(val) => Ok(val),
        Err(err) => match &err.kind {
            ErrorKind::NodeNameMismatch { expected, .. } => {
                let mut clone = node.clone();
                clone.set_name(expected.clone());
                T::decode(&clone, ctx)
            }
            _ => Err(err),
        },
    }
}

pub fn canonicalize_node_aliases_cow<'a>(
    node: &'a KdlNode,
    aliases: &[(&str, &str)],
) -> Cow<'a, KdlNode> {
    if aliases.is_empty() {
        return Cow::Borrowed(node);
    }

    let has_entry_alias = node.entries().iter().any(|entry| {
        entry.name().is_some_and(|name| {
            let val = name.value();
            aliases
                .iter()
                .any(|(alias, canonical)| alias != canonical && *alias == val)
        })
    });
    let has_child_alias = !has_entry_alias
        && node.children().is_some_and(|children| {
            children.nodes().iter().any(|child| {
                let base = child.base_name();
                aliases
                    .iter()
                    .any(|(alias, canonical)| alias != canonical && *alias == base)
            })
        });

    if !has_entry_alias && !has_child_alias {
        return Cow::Borrowed(node);
    }

    Cow::Owned(canonicalize_node_aliases(node, aliases))
}

pub fn canonicalize_node_aliases(node: &KdlNode, aliases: &[(&str, &str)]) -> KdlNode {
    if aliases.is_empty() {
        return node.clone();
    }

    let mut alias_map: HashMap<&str, &str> = HashMap::new();
    for (alias, canonical) in aliases {
        if alias != canonical {
            alias_map.insert(*alias, *canonical);
        }
    }
    if alias_map.is_empty() {
        return node.clone();
    }

    let mut clone = node.clone();

    for entry in clone.entries_mut() {
        if let Some(name) = entry.name()
            && let Some(canonical) = alias_map.get(name.value())
        {
            entry.set_name(Some((*canonical).to_string()));
        }
    }

    if let Some(children) = clone.children_mut().as_mut() {
        for child in children.nodes_mut() {
            let base_name = child.base_name().to_string();
            if let Some(canonical) = alias_map.get(base_name.as_str()) {
                let name = match child.modifier() {
                    crate::types::Modifier::Append => format!("+{}", canonical),
                    crate::types::Modifier::Remove => format!("-{}", canonical),
                    crate::types::Modifier::Replace => format!("!{}", canonical),
                    crate::types::Modifier::Flatten => format!("~{}", canonical),
                    crate::types::Modifier::Inherit => canonical.to_string(),
                };
                child.set_name(name);
            }
        }
    }

    clone
}

pub fn expect_arg<'a>(
    node: &'a KdlNode,
    index: usize,
    struct_name: &str,
    field_name: &str,
) -> Result<&'a KdlValue, KdlConfigError> {
    node.arg(index).ok_or_else(|| {
        KdlConfigError::missing_required(
            struct_name,
            field_name,
            format!("arg[{index}]"),
            Placement::AttrPositional,
        )
    })
}

pub fn expect_attr<'a>(
    node: &'a KdlNode,
    key: &str,
    struct_name: &str,
    field_name: &str,
) -> Result<&'a KdlValue, KdlConfigError> {
    node.attr(key).ok_or_else(|| {
        KdlConfigError::missing_required(struct_name, field_name, key, Placement::AttrKeyed)
    })
}

pub fn resolve_scalar<T>(
    policy: ConflictPolicy,
    current: &mut Option<T>,
    candidate: T,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    placement: Placement,
) -> Result<(), KdlConfigError> {
    match policy {
        ConflictPolicy::Error => {
            if current.is_some() {
                return Err(KdlConfigError::ambiguous(
                    struct_name,
                    field_name,
                    kdl_key,
                    placement,
                    "multiple candidates",
                ));
            }
            *current = Some(candidate);
        }
        ConflictPolicy::First => {
            if current.is_none() {
                *current = Some(candidate);
            }
        }
        ConflictPolicy::Last => {
            *current = Some(candidate);
        }
        ConflictPolicy::Append => {
            return Err(KdlConfigError::ambiguous(
                struct_name,
                field_name,
                kdl_key,
                placement,
                "append conflict policy is only valid for Vec fields",
            ));
        }
    }
    Ok(())
}

pub fn resolve_vec<T>(
    policy: ConflictPolicy,
    current: &mut Option<Vec<T>>,
    mut candidate: Vec<T>,
    struct_name: &str,
    field_name: &str,
    kdl_key: &str,
    placement: Placement,
) -> Result<(), KdlConfigError> {
    match policy {
        ConflictPolicy::Error => {
            if current.is_some() {
                return Err(KdlConfigError::ambiguous(
                    struct_name,
                    field_name,
                    kdl_key,
                    placement,
                    "multiple candidates",
                ));
            }
            *current = Some(candidate);
        }
        ConflictPolicy::First => {
            if current.is_none() {
                *current = Some(candidate);
            }
        }
        ConflictPolicy::Last => {
            *current = Some(candidate);
        }
        ConflictPolicy::Append => {
            if let Some(existing) = current.as_mut() {
                existing.append(&mut candidate);
            } else {
                *current = Some(candidate);
            }
        }
    }
    Ok(())
}
