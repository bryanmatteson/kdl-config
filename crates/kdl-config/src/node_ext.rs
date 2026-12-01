use std::collections::HashMap;

use kdl::{KdlEntry, KdlNode, KdlValue};

use crate::types::{Modifier, Value};

pub trait KdlNodeExt {
    fn name_str(&self) -> &str;
    fn base_name(&self) -> &str;
    fn modifier(&self) -> Modifier;
    fn args(&self) -> Vec<&KdlValue>;
    fn arg(&self, index: usize) -> Option<&KdlValue>;
    fn attrs(&self) -> HashMap<String, Vec<&KdlValue>>;
    fn attr_values(&self, key: &str) -> Option<Vec<&KdlValue>>;
    fn attr(&self, key: &str) -> Option<&KdlValue>;
    fn children(&self) -> Vec<&KdlNode>;
    fn children_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a KdlNode> + 'a;
    fn without_attr(&self, key: &str) -> KdlNode;
    fn without_arg(&self, index: usize) -> KdlNode;
    fn without_first_arg(&self) -> KdlNode {
        self.without_arg(0)
    }
}

impl KdlNodeExt for KdlNode {
    fn name_str(&self) -> &str {
        self.base_name()
    }

    fn base_name(&self) -> &str {
        let ident = self.name();
        let raw = ident.value();
        let repr = ident.repr();
        let is_quoted = repr
            .map(|repr| {
                repr.starts_with('"')
                    || repr.starts_with('#')
                    || repr.starts_with('r')
                    || repr.is_empty()
            })
            .unwrap_or(false);
        if is_quoted {
            return raw;
        }
        match raw.as_bytes().first().copied() {
            Some(b'+') | Some(b'-') | Some(b'!') | Some(b'~') => &raw[1..],
            _ => raw,
        }
    }

    fn modifier(&self) -> Modifier {
        let ident = self.name();
        let raw = ident.value();
        let repr = ident.repr();
        let is_quoted = repr
            .map(|repr| {
                repr.starts_with('"')
                    || repr.starts_with('#')
                    || repr.starts_with('r')
                    || repr.is_empty()
            })
            .unwrap_or(false);
        if is_quoted {
            return Modifier::Inherit;
        }
        match raw.as_bytes().first().copied() {
            Some(b'+') => Modifier::Append,
            Some(b'-') => Modifier::Remove,
            Some(b'!') => Modifier::Replace,
            Some(b'~') => Modifier::Flatten,
            _ => Modifier::Inherit,
        }
    }

    fn args(&self) -> Vec<&KdlValue> {
        self.entries()
            .iter()
            .filter(|entry| entry.name().is_none())
            .map(|entry| entry.value())
            .collect()
    }

    fn arg(&self, index: usize) -> Option<&KdlValue> {
        let mut pos = 0usize;
        for entry in self.entries() {
            if entry.name().is_none() {
                if pos == index {
                    return Some(entry.value());
                }
                pos += 1;
            }
        }
        None
    }

    fn attrs(&self) -> HashMap<String, Vec<&KdlValue>> {
        let mut map: HashMap<String, Vec<&KdlValue>> = HashMap::new();
        for entry in self.entries() {
            if let Some(name) = entry.name() {
                map.entry(name.value().to_string())
                    .or_default()
                    .push(entry.value());
            }
        }
        map
    }

    fn attr_values(&self, key: &str) -> Option<Vec<&KdlValue>> {
        let mut values = Vec::new();
        for entry in self.entries() {
            if let Some(name) = entry.name()
                && name.value() == key
            {
                values.push(entry.value());
            }
        }
        if values.is_empty() {
            None
        } else {
            Some(values)
        }
    }

    fn attr(&self, key: &str) -> Option<&KdlValue> {
        for entry in self.entries() {
            if let Some(name) = entry.name()
                && name.value() == key
            {
                return Some(entry.value());
            }
        }
        None
    }

    fn children(&self) -> Vec<&KdlNode> {
        self.iter_children().collect()
    }

    fn children_named<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a KdlNode> + 'a {
        self.iter_children()
            .filter(move |child| child.base_name() == name)
    }

    fn without_attr(&self, key: &str) -> KdlNode {
        let mut clone = self.clone();
        clone
            .entries_mut()
            .retain(|entry| entry.name().map(|name| name.value() != key).unwrap_or(true));
        clone
    }

    fn without_arg(&self, index: usize) -> KdlNode {
        let mut clone = self.clone();
        let mut pos = 0usize;
        let mut remove_idx: Option<usize> = None;
        for (idx, entry) in clone.entries().iter().enumerate() {
            if entry.name().is_none() {
                if pos == index {
                    remove_idx = Some(idx);
                    break;
                }
                pos += 1;
            }
        }
        if let Some(idx) = remove_idx {
            clone.entries_mut().remove(idx);
        }
        clone
    }
}

pub fn arg_entry_index(node: &KdlNode, index: usize) -> Option<usize> {
    let mut pos = 0usize;
    for (idx, entry) in node.entries().iter().enumerate() {
        if entry.name().is_none() {
            if pos == index {
                return Some(idx);
            }
            pos += 1;
        }
    }
    None
}

pub fn attr_entry_indices(node: &KdlNode, key: &str) -> Vec<usize> {
    let mut indices = Vec::new();
    for (idx, entry) in node.entries().iter().enumerate() {
        if let Some(name) = entry.name()
            && name.value() == key
        {
            indices.push(idx);
        }
    }
    indices
}

pub fn remove_entry_indices(node: &mut KdlNode, indices: &[usize]) {
    if indices.is_empty() {
        return;
    }
    if indices.len() == 1 {
        let idx = indices[0];
        if idx < node.entries().len() {
            node.entries_mut().remove(idx);
        }
        return;
    }
    let mut sorted = indices.to_vec();
    sorted.sort_unstable_by(|a, b| b.cmp(a));
    for idx in sorted {
        if idx < node.entries().len() {
            node.entries_mut().remove(idx);
        }
    }
}

pub fn remove_attr_entries(node: &mut KdlNode, key: &str) {
    if node
        .entries()
        .iter()
        .any(|e| e.name().is_some_and(|n| n.value() == key))
    {
        node.entries_mut()
            .retain(|entry| entry.name().is_none_or(|name| name.value() != key));
    }
}

pub fn update_or_insert_attr(node: &mut KdlNode, key: &str, value: KdlValue) {
    if let Some(idx) = node
        .entries()
        .iter()
        .position(|e| e.name().is_some_and(|n| n.value() == key))
    {
        update_entry_value(&mut node.entries_mut()[idx], value);
    } else {
        let mut entry = KdlEntry::new(value);
        entry.set_name(Some(key.to_string()));
        node.entries_mut().push(entry);
    }
}

/// Update or insert an attribute from the untyped value representation,
/// preserving specialized rendering such as bare identifiers.
pub fn update_or_insert_attr_value(node: &mut KdlNode, key: &str, value: &Value) {
    if let Some(idx) = node
        .entries()
        .iter()
        .position(|e| e.name().is_some_and(|n| n.value() == key))
    {
        update_entry_from_value(&mut node.entries_mut()[idx], value);
    } else {
        let mut entry = crate::value_to_kdl_entry(value);
        entry.set_name(Some(key.to_string()));
        node.entries_mut().push(entry);
    }
}

pub fn update_or_insert_positional(node: &mut KdlNode, pos: usize, value: KdlValue) {
    if let Some(idx) = arg_entry_index(node, pos) {
        update_entry_value(&mut node.entries_mut()[idx], value);
        return;
    }

    let mut last_positional = None;
    for (idx, entry) in node.entries().iter().enumerate() {
        if entry.name().is_none() {
            last_positional = Some(idx);
        }
    }
    let insert_at = match last_positional {
        Some(last_idx) => last_idx + 1,
        None => 0,
    };
    node.entries_mut().insert(insert_at, KdlEntry::new(value));
}

/// Update or insert a positional entry from the untyped value representation,
/// preserving specialized rendering such as bare identifiers.
pub fn update_or_insert_positional_value(node: &mut KdlNode, pos: usize, value: &Value) {
    if let Some(idx) = arg_entry_index(node, pos) {
        update_entry_from_value(&mut node.entries_mut()[idx], value);
        return;
    }

    let mut last_positional = None;
    for (idx, entry) in node.entries().iter().enumerate() {
        if entry.name().is_none() {
            last_positional = Some(idx);
        }
    }
    let insert_at = match last_positional {
        Some(last_idx) => last_idx + 1,
        None => 0,
    };
    node.entries_mut()
        .insert(insert_at, crate::value_to_kdl_entry(value));
}

pub fn remove_positional_entry(node: &mut KdlNode, pos: usize) {
    if let Some(idx) = arg_entry_index(node, pos) {
        node.entries_mut().remove(idx);
    }
}

#[inline]
fn kdl_values_equal(a: &KdlValue, b: &KdlValue) -> bool {
    match (a, b) {
        (KdlValue::Null, KdlValue::Null) => true,
        (KdlValue::Bool(x), KdlValue::Bool(y)) => x == y,
        (KdlValue::Integer(x), KdlValue::Integer(y)) => x == y,
        (KdlValue::Float(x), KdlValue::Float(y)) => x.to_bits() == y.to_bits(),
        (KdlValue::String(x), KdlValue::String(y)) => x == y,
        _ => false,
    }
}

#[inline]
fn entry_string_repr_matches(entry: &KdlEntry, s: &str, want_bare: bool) -> bool {
    match entry.format() {
        Some(fmt) => {
            if want_bare {
                fmt.value_repr == s
            } else {
                fmt.value_repr.starts_with('"') || fmt.value_repr.starts_with('#')
            }
        }
        None => false,
    }
}

pub fn update_entry_value(entry: &mut KdlEntry, value: KdlValue) {
    if kdl_values_equal(entry.value(), &value) {
        return;
    }
    let repr = if entry.format().is_some() {
        Some(value.to_string())
    } else {
        None
    };
    entry.set_value(value);
    if let (Some(fmt), Some(repr)) = (entry.format_mut(), repr) {
        fmt.value_repr = repr;
    }
}

/// Update an entry from an untyped value while retaining its rendering intent.
pub fn update_entry_from_value(entry: &mut KdlEntry, value: &Value) {
    let unchanged = match (entry.value(), value) {
        (KdlValue::Null, Value::Null) => true,
        (KdlValue::Bool(a), Value::Bool(b)) => a == b,
        (KdlValue::Integer(a), Value::Int(b)) => a == b,
        (KdlValue::Float(a), Value::Float(b)) => a.to_bits() == b.to_bits(),
        (KdlValue::String(a), Value::String(b)) if a.as_str() == b.as_str() => {
            let want_bare = crate::render::bare_identifiers_enabled()
                && crate::render::is_valid_identifier(b);
            entry_string_repr_matches(entry, b, want_bare)
        }
        (KdlValue::String(a), Value::Identifier(b)) if a == b.as_str() => {
            entry_string_repr_matches(entry, b.as_str(), true)
        }
        (KdlValue::String(a), Value::LenientIdentifier(b)) if a == b.as_str() => {
            entry_string_repr_matches(entry, b.as_str(), b.is_bare())
        }
        _ => false,
    };
    if unchanged {
        return;
    }
    let kdl_val = crate::value_to_kdl(value);
    let value_changed = !kdl_values_equal(entry.value(), &kdl_val);
    if value_changed {
        let repr = if entry.format().is_some()
            && !matches!(
                value,
                Value::String(_)
                    | Value::Path(_)
                    | Value::Identifier(_)
                    | Value::LenientIdentifier(_)
            ) {
            Some(kdl_val.to_string())
        } else {
            None
        };
        entry.set_value(kdl_val);
        if let (Some(fmt), Some(repr)) = (entry.format_mut(), repr) {
            fmt.value_repr = repr;
        }
    }
    crate::render::apply_value_repr(entry, value);
}

/// Zero-clone update helper for string / identifier attributes (`0 = String`, `1 = Identifier`, `2 = LenientIdentifier`).
#[doc(hidden)]
pub fn update_or_insert_attr_str(node: &mut KdlNode, key: &str, s: &str, mode: u8) {
    let want_bare = match mode {
        1 => true,
        2 => crate::LenientIdentifier::is_bare_str(s),
        _ => crate::render::bare_identifiers_enabled() && crate::render::is_valid_identifier(s),
    };
    if let Some(idx) = node
        .entries()
        .iter()
        .position(|e| e.name().is_some_and(|n| n.value() == key))
    {
        let entry = &mut node.entries_mut()[idx];
        if matches!(entry.value(), KdlValue::String(cur) if cur == s)
            && entry_string_repr_matches(entry, s, want_bare)
        {
            return;
        }
        let repr = if want_bare {
            s.to_owned()
        } else {
            crate::escape_string(s)
        };
        entry.set_value(KdlValue::String(s.to_owned()));
        if let Some(fmt) = entry.format_mut() {
            fmt.value_repr = repr;
        } else {
            entry.set_format(kdl::KdlEntryFormat {
                value_repr: repr,
                leading: " ".to_owned(),
                ..Default::default()
            });
        }
        return;
    }
    let repr = if want_bare {
        s.to_owned()
    } else {
        crate::escape_string(s)
    };
    let mut entry = KdlEntry::new(KdlValue::String(s.to_owned()));
    entry.set_name(Some(key.to_owned()));
    entry.set_format(kdl::KdlEntryFormat {
        value_repr: repr,
        leading: " ".to_owned(),
        ..Default::default()
    });
    node.entries_mut().push(entry);
}

/// Zero-clone update helper for string / identifier positionals (`0 = String`, `1 = Identifier`, `2 = LenientIdentifier`).
#[doc(hidden)]
pub fn update_or_insert_positional_str(node: &mut KdlNode, pos: usize, s: &str, mode: u8) {
    let want_bare = match mode {
        1 => true,
        2 => crate::LenientIdentifier::is_bare_str(s),
        _ => crate::render::bare_identifiers_enabled() && crate::render::is_valid_identifier(s),
    };
    if let Some(idx) = arg_entry_index(node, pos) {
        let entry = &mut node.entries_mut()[idx];
        if matches!(entry.value(), KdlValue::String(cur) if cur == s)
            && entry_string_repr_matches(entry, s, want_bare)
        {
            return;
        }
        let repr = if want_bare {
            s.to_owned()
        } else {
            crate::escape_string(s)
        };
        entry.set_value(KdlValue::String(s.to_owned()));
        if let Some(fmt) = entry.format_mut() {
            fmt.value_repr = repr;
        } else {
            entry.set_format(kdl::KdlEntryFormat {
                value_repr: repr,
                leading: " ".to_owned(),
                ..Default::default()
            });
        }
        return;
    }
    let repr = if want_bare {
        s.to_owned()
    } else {
        crate::escape_string(s)
    };
    let mut entry = KdlEntry::new(KdlValue::String(s.to_owned()));
    entry.set_format(kdl::KdlEntryFormat {
        value_repr: repr,
        leading: " ".to_owned(),
        ..Default::default()
    });
    let mut last_positional = None;
    for (idx, e) in node.entries().iter().enumerate() {
        if e.name().is_none() {
            last_positional = Some(idx);
        }
    }
    let insert_at = last_positional.map_or(0, |last| last + 1);
    node.entries_mut().insert(insert_at, entry);
}

/// Zero-allocation in-place update helper for boolean flag / attr fields.
#[doc(hidden)]
#[allow(clippy::too_many_arguments)]
pub fn update_bool_flag_entry(
    node: &mut KdlNode,
    key: &'static str,
    no_key: &'static str,
    with_key: &'static str,
    without_key: &'static str,
    bool_mode: crate::BoolMode,
    flag_style: crate::FlagStyle,
    value_opt: Option<bool>,
) {
    let (pos_flag, neg_flag, alt_pos, alt_neg) = match flag_style {
        crate::FlagStyle::Both | crate::FlagStyle::ValueNo => (key, no_key, with_key, without_key),
        crate::FlagStyle::WithWithout => (with_key, without_key, key, no_key),
    };

    let desired_flag: Option<&'static str> = match bool_mode {
        crate::BoolMode::ValueOnly => None,
        crate::BoolMode::PresenceOnly => match value_opt {
            Some(true) => Some(pos_flag),
            _ => None,
        },
        crate::BoolMode::PresenceAndValue => value_opt.map(|v| if v { pos_flag } else { neg_flag }),
    };

    // Fast no-op check: if entries already match desired state exactly, do zero work & zero allocs!
    let mut flag_count = 0usize;
    let mut has_exact_flag = false;
    let mut keyed_count = 0usize;
    let mut has_exact_keyed = false;
    for entry in node.entries() {
        if let Some(name) = entry.name() {
            if name.value() == key {
                keyed_count += 1;
                if bool_mode == crate::BoolMode::ValueOnly
                    && let Some(want) = value_opt
                    && matches!(entry.value(), KdlValue::Bool(cur) if *cur == want)
                {
                    has_exact_keyed = true;
                }
            }
        } else if let KdlValue::String(s) = entry.value()
            && (s == pos_flag || s == neg_flag || s == alt_pos || s == alt_neg)
        {
            flag_count += 1;
            if desired_flag.is_some_and(|want| s == want) {
                has_exact_flag = true;
            }
        }
    }

    match bool_mode {
        crate::BoolMode::ValueOnly => {
            if flag_count == 0
                && ((value_opt.is_none() && keyed_count == 0)
                    || (value_opt.is_some() && keyed_count == 1 && has_exact_keyed))
            {
                return;
            }
        }
        crate::BoolMode::PresenceOnly | crate::BoolMode::PresenceAndValue => {
            if keyed_count == 0
                && ((desired_flag.is_none() && flag_count == 0)
                    || (desired_flag.is_some() && flag_count == 1 && has_exact_flag))
            {
                return;
            }
        }
    }

    if flag_count > 0 {
        node.entries_mut().retain(|entry| {
            if entry.name().is_some() {
                return true;
            }
            !matches!(entry.value(), KdlValue::String(s) if s == pos_flag || s == neg_flag || s == alt_pos || s == alt_neg)
        });
    }

    match bool_mode {
        crate::BoolMode::ValueOnly => {
            if let Some(value) = value_opt {
                if keyed_count > 1 {
                    remove_attr_entries(node, key);
                }
                update_or_insert_attr(node, key, KdlValue::Bool(value));
            } else if keyed_count > 0 {
                remove_attr_entries(node, key);
            }
        }
        crate::BoolMode::PresenceOnly | crate::BoolMode::PresenceAndValue => {
            if keyed_count > 0 {
                remove_attr_entries(node, key);
            }
            if let Some(token) = desired_flag {
                node.entries_mut()
                    .push(KdlEntry::new(KdlValue::String(token.to_owned())));
            }
        }
    }
}

/// Fast residual-attrs extractor for structs with known modeled attribute keys (no full re-decode).
#[doc(hidden)]
pub fn snapshot_rest_attrs_known(
    node: &KdlNode,
    modeled_attrs: &[&str],
) -> std::collections::BTreeMap<String, Value> {
    let mut extra = std::collections::BTreeMap::new();
    for entry in node.entries() {
        let Some(name) = entry.name() else {
            continue;
        };
        let key = name.value();
        if modeled_attrs.contains(&key) {
            continue;
        }
        let value = Value::from(entry.value());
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

/// Fast residual-children extractor for structs with known modeled child names (no full re-decode).
#[doc(hidden)]
pub fn snapshot_rest_children_known(node: &KdlNode, modeled_children: &[&str]) -> Vec<KdlNode> {
    let mut extra = Vec::new();
    if let Some(children) = node.children() {
        for child in children.nodes() {
            if !modeled_children.contains(&child.base_name()) {
                extra.push(child.clone());
            }
        }
    }
    extra
}
