// A repeated `children` Vec needs a partial_key on its item type. The
// auto-partial rejects an unkeyed collection rather than replacing or appending
// sibling entries.
use kdl_config::{Kdl, KdlMerge, KdlPartial};

#[derive(Clone, Default, Kdl, KdlMerge, KdlPartial)]
struct Item {
    #[kdl(attr)]
    name: String,
}

#[derive(Clone, Default, Kdl, KdlMerge, KdlPartial)]
struct Cfg {
    #[kdl(children, name = "item")]
    items: Vec<Item>,
}

fn main() {}
