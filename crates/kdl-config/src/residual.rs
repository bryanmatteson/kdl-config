use std::collections::BTreeMap;

use kdl::KdlNode;

use crate::helpers::Claims;
use crate::{Value, value_to_kdl_entry};

/// Capture keyed attributes that no modeled field claimed.
#[doc(hidden)]
pub fn capture_rest_attrs(node: &KdlNode, claims: &mut Claims) -> BTreeMap<String, Value> {
    let mut captured: BTreeMap<String, Value> = BTreeMap::new();

    for (entry_index, entry) in node.entries().iter().enumerate() {
        let Some(name) = entry.name() else {
            continue;
        };
        let key = name.value();
        if claims.is_entry_claimed(entry_index, key) {
            continue;
        }
        claims.claim_entry(entry_index);
        let value = Value::from(entry.value());
        match captured.get_mut(key) {
            Some(Value::Array(values)) => values.push(value),
            Some(existing) => {
                let first = std::mem::replace(existing, Value::Null);
                *existing = Value::Array(vec![first, value]);
            }
            None => {
                captured.insert(key.to_owned(), value);
            }
        }
    }
    captured
}

/// Capture child nodes that no modeled field claimed.
#[doc(hidden)]
pub fn capture_rest_children(node: &KdlNode, claims: &mut Claims) -> Vec<KdlNode> {
    let mut captured = Vec::new();
    for (index, child) in node.iter_children().enumerate() {
        if claims.is_child_claimed(index) {
            continue;
        }
        claims.claim_child(index);
        captured.push(child.clone());
    }
    captured
}

/// Render a captured node as a canonical embeddable subtree.
///
/// Formatting is normalized on a clone. The stored node remains untouched for
/// round-trip updates.
#[doc(hidden)]
pub fn render_captured_node(node: &KdlNode) -> String {
    let mut node = node.clone();
    node.autoformat();
    if let Some(format) = node.format_mut() {
        format.leading.clear();
        format.before_terminator.clear();
        format.terminator.clear();
        format.trailing.clear();
    }
    node.to_string()
}

/// Update captured keyed attributes while leaving unchanged entries untouched.
#[doc(hidden)]
pub fn update_rest_attrs(
    node: &mut KdlNode,
    previous: &BTreeMap<String, Value>,
    current: &BTreeMap<String, Value>,
) {
    for (key, previous_value) in previous {
        if current.get(key) == Some(previous_value) {
            continue;
        }
        crate::remove_attr_entries(node, key);
    }

    for (key, current_value) in current {
        if previous.get(key) == Some(current_value) {
            continue;
        }
        for value in value_atoms(current_value) {
            let mut entry = value_to_kdl_entry(value);
            entry.set_name(Some(key.clone()));
            node.entries_mut().push(entry);
        }
    }
}

/// Update captured children by their original source-order slots.
///
/// Nodes that are unchanged remain in the parent AST, preserving their exact
/// formatting. Changed nodes replace only their corresponding captured slot.
#[doc(hidden)]
pub fn update_rest_children(node: &mut KdlNode, previous: &[KdlNode], current: &[KdlNode]) {
    let Some(children) = node.children_mut() else {
        if !current.is_empty() {
            let children = node.ensure_children();
            children.nodes_mut().extend(current.iter().cloned());
        }
        return;
    };

    let mut used = vec![false; children.nodes().len()];
    let mut previous_indices = Vec::with_capacity(previous.len());
    for previous_node in previous {
        let found = children
            .nodes()
            .iter()
            .enumerate()
            .find(|(index, child)| !used[*index] && nodes_semantically_equal(child, previous_node))
            .map(|(index, _)| index);
        if let Some(index) = found {
            used[index] = true;
        }
        previous_indices.push(found);
    }

    let shared = previous.len().min(current.len());
    for index in 0..shared {
        if nodes_semantically_equal(&previous[index], &current[index]) {
            continue;
        }
        if let Some(child_index) = previous_indices[index] {
            children.nodes_mut()[child_index] = current[index].clone();
        } else {
            children.nodes_mut().push(current[index].clone());
        }
    }

    let mut removed: Vec<usize> = previous_indices[shared..]
        .iter()
        .flatten()
        .copied()
        .collect();
    removed.sort_unstable_by(|a, b| b.cmp(a));
    for index in removed {
        children.nodes_mut().remove(index);
    }

    children
        .nodes_mut()
        .extend(current[shared..].iter().cloned());
}

/// Replace a captured node only when its KDL meaning changed.
///
/// Leaving semantically unchanged nodes in the source AST preserves their
/// exact representation, comments, and whitespace.
#[doc(hidden)]
pub fn update_captured_node(node: &mut KdlNode, current: &KdlNode) {
    if !nodes_semantically_equal(node, current) {
        *node = current.clone();
    }
}

fn value_atoms(value: &Value) -> Vec<&Value> {
    match value {
        Value::Array(values) => values.iter().flat_map(value_atoms).collect(),
        value => vec![value],
    }
}

fn nodes_semantically_equal(left: &KdlNode, right: &KdlNode) -> bool {
    if left.name().value() != right.name().value()
        || left.ty().map(|t| t.value()) != right.ty().map(|t| t.value())
    {
        return false;
    }

    let left_entries = left.entries();
    let right_entries = right.entries();
    if left_entries.len() != right_entries.len() {
        return false;
    }
    for (le, re) in left_entries.iter().zip(right_entries.iter()) {
        if le.name().map(|n| n.value()) != re.name().map(|n| n.value())
            || le.ty().map(|t| t.value()) != re.ty().map(|t| t.value())
            || le.value() != re.value()
        {
            return false;
        }
    }

    match (left.children(), right.children()) {
        (None, None) => true,
        (Some(lc), None) => lc.nodes().is_empty(),
        (None, Some(rc)) => rc.nodes().is_empty(),
        (Some(lc), Some(rc)) => {
            let ln = lc.nodes();
            let rn = rc.nodes();
            ln.len() == rn.len()
                && ln
                    .iter()
                    .zip(rn.iter())
                    .all(|(l, r)| nodes_semantically_equal(l, r))
        }
    }
}
