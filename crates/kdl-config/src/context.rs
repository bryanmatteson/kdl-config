use crate::KdlNode;
use crate::config::ParseConfig;
use crate::node_ext::KdlNodeExt;
use crate::node_path::NodePath;
use crate::types::NodeLocation;
use std::cell::{Cell, OnceCell, RefCell};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

#[derive(Debug, Clone)]
pub struct LineIndex {
    line_starts: Vec<usize>,
    len: usize,
}

impl LineIndex {
    pub fn new(contents: &str) -> Self {
        let mut line_starts = vec![0];
        for (idx, byte) in contents.bytes().enumerate() {
            if byte == b'\n' {
                line_starts.push(idx + 1);
            }
        }
        Self {
            line_starts,
            len: contents.len(),
        }
    }

    pub fn location(&self, offset: usize) -> NodeLocation {
        let offset = offset.min(self.len);
        let line_idx = match self.line_starts.binary_search(&offset) {
            Ok(idx) => idx,
            Err(idx) => idx.saturating_sub(1),
        };
        let line_start = self.line_starts.get(line_idx).copied().unwrap_or(0);
        NodeLocation {
            source: None,
            line: line_idx + 1,
            column: offset.saturating_sub(line_start) + 1,
        }
    }
}

#[derive(Debug)]
pub struct Source {
    pub text: String,
    index: OnceCell<LineIndex>,
    path: Option<PathBuf>,
    virtual_locations: RefCell<HashMap<usize, NodeLocation>>,
    next_virtual_offset: Cell<usize>,
}

impl Source {
    pub fn new(text: String) -> Self {
        Self::with_optional_path(text, None)
    }

    pub fn with_path(text: String, path: impl AsRef<Path>) -> Self {
        Self::with_optional_path(text, Some(path.as_ref().to_path_buf()))
    }

    fn with_optional_path(text: String, path: Option<PathBuf>) -> Self {
        let next_virtual_offset = Cell::new(text.len().saturating_add(1));
        Self {
            text,
            index: OnceCell::new(),
            path,
            virtual_locations: RefCell::new(HashMap::new()),
            next_virtual_offset,
        }
    }

    pub fn location(&self, offset: usize) -> NodeLocation {
        if let Some(location) = self.virtual_locations.borrow().get(&offset) {
            return location.clone();
        }
        let index = self.index.get_or_init(|| LineIndex::new(&self.text));
        let mut location = index.location(offset);
        location.source = self.path.clone();
        location
    }

    pub(crate) fn register_location(&self, location: NodeLocation) -> usize {
        let offset = self.next_virtual_offset.get();
        self.next_virtual_offset.set(offset.saturating_add(1));
        self.virtual_locations.borrow_mut().insert(offset, location);
        offset
    }
}

#[derive(Debug, Clone)]
pub struct DecodeContext<'a> {
    pub config: &'a ParseConfig,
    pub source: Option<&'a Source>,
    pub path: Option<NodePath>,
    pub root: Option<&'a KdlNode>,
    pub root_path: Option<NodePath>,
    pub allow_any_name: bool,
}

impl<'a> DecodeContext<'a> {
    pub fn new(config: &'a ParseConfig, source: Option<&'a Source>) -> Self {
        Self {
            config,
            source,
            path: None,
            root: None,
            root_path: None,
            allow_any_name: false,
        }
    }

    pub fn with_root(&self, name: impl Into<String>, index: usize) -> Self {
        let path = NodePath::root(name, index);
        Self {
            config: self.config,
            source: self.source,
            path: Some(path.clone()),
            root: self.root,
            root_path: Some(path),
            allow_any_name: self.allow_any_name,
        }
    }

    pub fn with_root_node(&self, node: &'a KdlNode, index: usize) -> Self {
        let path = NodePath::root(node.name_str(), index);
        Self {
            config: self.config,
            source: self.source,
            path: Some(path.clone()),
            root: Some(node),
            root_path: Some(path),
            allow_any_name: self.allow_any_name,
        }
    }

    pub fn with_child(&self, name: impl Into<String>, index: usize) -> Self {
        let path = match &self.path {
            Some(path) => Some(path.child(name, index)),
            None => Some(NodePath::root(name, index)),
        };
        Self {
            config: self.config,
            source: self.source,
            path,
            root: self.root,
            root_path: self.root_path.clone(),
            allow_any_name: self.allow_any_name,
        }
    }

    pub fn with_child_static(&self, name: &'static str, index: usize) -> Self {
        let path = match &self.path {
            Some(path) => Some(path.child_static(name, index)),
            None => Some(NodePath::root(name, index)),
        };
        Self {
            config: self.config,
            source: self.source,
            path,
            root: self.root,
            root_path: self.root_path.clone(),
            allow_any_name: self.allow_any_name,
        }
    }

    /// Descend to the child at `child_index`, recording the index among
    /// siblings with the same node name.
    ///
    /// KDL paths use name-local indexes (`task[1]` means the second `task`),
    /// not the child's absolute position among unrelated siblings.
    pub fn with_child_at(&self, parent: &KdlNode, child_index: usize) -> Self {
        let Some(children) = parent.children() else {
            return self.clone();
        };
        let Some(child) = children.nodes().get(child_index) else {
            return self.clone();
        };
        let name = child.name_str();
        let same_name_index = children.nodes()[..child_index]
            .iter()
            .filter(|sibling| sibling.name_str() == name)
            .count();
        self.with_child(name, same_name_index)
    }

    pub fn with_path(&self, path: NodePath) -> Self {
        Self {
            config: self.config,
            source: self.source,
            path: Some(path),
            root: self.root,
            root_path: self.root_path.clone(),
            allow_any_name: self.allow_any_name,
        }
    }

    pub fn with_any_name(&self) -> Self {
        Self {
            config: self.config,
            source: self.source,
            path: self.path.clone(),
            root: self.root,
            root_path: self.root_path.clone(),
            allow_any_name: true,
        }
    }
}

#[derive(Debug, Clone)]
pub struct UpdateContext<'a> {
    pub config: &'a ParseConfig,
}

impl<'a> UpdateContext<'a> {
    pub fn new(config: &'a ParseConfig) -> Self {
        Self { config }
    }
}
