use std::borrow::Cow;
use std::fmt;
use std::sync::Arc;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NodePath {
    tail: Option<Arc<NodePathLink>>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct NodePathLink {
    parent: Option<Arc<NodePathLink>>,
    name: Cow<'static, str>,
    index: usize,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NodePathSegment {
    pub name: String,
    pub index: usize,
}

impl NodePath {
    pub fn root(name: impl Into<String>, index: usize) -> Self {
        Self {
            tail: Some(Arc::new(NodePathLink {
                parent: None,
                name: Cow::Owned(name.into()),
                index,
            })),
        }
    }

    pub fn child(&self, name: impl Into<String>, index: usize) -> Self {
        Self {
            tail: Some(Arc::new(NodePathLink {
                parent: self.tail.clone(),
                name: Cow::Owned(name.into()),
                index,
            })),
        }
    }

    pub fn child_static(&self, name: &'static str, index: usize) -> Self {
        Self {
            tail: Some(Arc::new(NodePathLink {
                parent: self.tail.clone(),
                name: Cow::Borrowed(name),
                index,
            })),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.tail.is_none()
    }
}

impl fmt::Display for NodePath {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut segments = Vec::new();
        let mut current = self.tail.as_deref();
        while let Some(link) = current {
            segments.push((link.name.as_ref(), link.index));
            current = link.parent.as_deref();
        }
        for (name, index) in segments.into_iter().rev() {
            write!(f, "/{name}[{index}]")?;
        }
        Ok(())
    }
}
