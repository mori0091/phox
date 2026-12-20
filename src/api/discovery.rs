use std::collections::HashMap;

use crate::api::{load_module_src, parse};
use crate::error::Error;
use crate::module::{Path, PathComponent};
use crate::syntax::ast::{Decl, Item, ItemBody};

/// Discover and parse all child modules without compiling or evaluating them.
pub(super) fn discover_module_items(
    root: &Path,
    items: &[Item],
) -> Result<HashMap<Path, Vec<Item>>, Error> {
    let mut discovered = HashMap::new();
    discover_children(root, items, &mut discovered)?;
    Ok(discovered)
}

fn discover_children(
    parent: &Path,
    items: &[Item],
    discovered: &mut HashMap<Path, Vec<Item>>,
) -> Result<(), Error> {
    for item in items {
        let ItemBody::Decl(Decl::Mod(name, inline_items)) = &item.body else {
            continue;
        };
        let child = parent.concat(&[PathComponent::Name(name.clone())]);
        let child_items = match inline_items {
            Some(items) => items.clone(),
            None => {
                let (file, src) = load_module_src(&child)?;
                parse(&src).map_err(|e| {
                    Error::Message(format!("parse error `{}` {:?}", file.display(), e))
                })?
            }
        };
        discover_children(&child, &child_items, discovered)?;
        discovered.insert(child, child_items);
    }
    Ok(())
}
