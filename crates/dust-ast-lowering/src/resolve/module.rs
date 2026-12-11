use dust_ast::Module;
use utils::Symbol;

use crate::{LowerKrate, Namespace::ValueNS, Res, RibKind};

/// Recursively expands the modules' items into the namespace,
/// calls f,
/// cleans up the namespace afterwards.
///
/// Note: This doesn't perform lowering.
pub fn in_module_namespace<'ast, 'hir, 'gcx, F, T>(
    module: &'ast Module<'gcx, 'ast>,
    low: &mut LowerKrate<'ast, 'hir, 'gcx>,
    f: F,
) -> T
where
    F: FnOnce(&mut LowerKrate<'ast, 'hir, 'gcx>) -> T,
{
    low.with_rib(ValueNS, RibKind::Module, |low| {
        populate_namespace_with_module(Vec::new(), module, low);

        f(low)
    })
}

/// Recursively expands the modules' items into the namespace
/// without cleaning up
fn populate_namespace_with_module<'ast, 'hir, 'gcx>(
    depth: Vec<Symbol>,
    module: &'ast Module<'gcx, 'ast>,
    low: &mut LowerKrate<'ast, 'hir, 'gcx>,
) {
    // 1. Populate the namespace with function signatures
    for &item in module.items.iter() {
        if let dust_ast::ItemType::Func(func) = item.r#type {
            // add to the current rib associated with this module

            let mut depth = depth.clone();
            depth.push(func.ident.symbol);

            low.last_rib_mut(ValueNS)
                .unwrap()
                .bindings
                .insert(depth.into(), Res::Func(func.id));
        }
    }

    // 2. Populate the namespace with sub-module items
    // (which may refer back up to the function signatures of this module)
    for &item in module.items.iter() {
        if let dust_ast::ItemType::Module(module) = item.r#type {
            let mut depth = depth.clone();
            depth.push(module.ident);

            populate_namespace_with_module(depth, module, low);
        }
    }

    // 3. Populate the namespace with use aliases
    // which are valid in this module but not parsed down to sub-modules,
    // may refer to any item in this module or its' submodules.
    //TODO
}
