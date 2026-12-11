#![feature(clone_from_ref)]
#![feature(str_as_str)]

use camino::Utf8Path;
use dust_ctxt::AstCtx;
use miette::Result;
use utils::{Box, Symbol};

mod parser;
mod simplify;

pub mod visitors;

#[cfg(test)]
mod tests;

pub use parser::*;
pub use visitors::Visitor;

/// A crate at the AST level.
/// The root file is represented by a top level module,
/// All sub-modules (files or inline) exist as children
/// of this root module.
#[derive(PartialEq, serde::Serialize)]
pub struct Krate<'gcx, 'ast> {
    pub root: &'ast mut Module<'gcx, 'ast>,
}

fn read_to_string<'ast, 'gcx>(path: &Utf8Path, ctx: AstCtx<'ast, 'gcx>) -> &'gcx mut str {
    // TODO: When these nightly features land and some ergonomic work is done on the api,
    // maybe this can be both more efficient and ergonomic. For now, this works.
    let source = std::fs::read_to_string(path).unwrap().into_boxed_str();
    let source: Box<'gcx, str> = Box::clone_from_ref_in(source.as_str(), &ctx.gcx.arena);
    let source: &'gcx mut str = Box::leak(source);

    source
}

pub fn parse_root<'ast, 'gcx>(ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Krate<'gcx, 'ast>> {
    let (root_ident, root_path) = ctx.expect_root();

    let source = read_to_string(root_path, ctx);
    let root = Parser::<'gcx, 'ast>::new(source, vec![*root_ident], ctx).parse(ctx)?;

    Ok(ctx.arena.alloc(Krate { root }))
}

/// Resolve a module (`&[Symbol]`) into an AST Module
fn parse_sub_module<'ast, 'gcx>(
    path: &[Symbol],
    ctx: AstCtx<'ast, 'gcx>,
) -> Result<&'ast Module<'gcx, 'ast>> {
    let filepath = parse_sub_path(path, ctx).ok_or_else(|| {
        miette::miette!(
            "Could not resolve the module {:?} into a valid dust file",
            path
        )
    })?;

    let source: &'gcx str = read_to_string(filepath, ctx);

    Ok(Parser::<'gcx, 'ast>::new(source, Vec::from(path), ctx).parse(ctx)?)
}

/// Resolve a module (`&[Symbol]`) into its file path
fn parse_sub_path<'ast, 'gcx>(path: &[Symbol], ctx: AstCtx<'ast, 'gcx>) -> Option<&'ast Utf8Path> {
    let &(_root, root_path) = ctx.expect_root();

    let Some(last) = path.last() else {
        return Some(root_path);
    };
    let remaining = &path[0..path.len() - 1];

    let mut path = root_path.to_owned();
    path.pop();

    for x in remaining.iter().copied() {
        path.push(ctx.gcx.symbols.resolve(x).unwrap());
    }

    // Try, in order
    // 1. foo/bar/last_ident.dst
    {
        let mut path = path.clone();
        path.push(format!("{}.dst", ctx.gcx.symbols.resolve(*last).unwrap()));
        if path.is_file() {
            return Some(ctx.arena.alloc(path));
        }
    }

    // 2. foo/bar/last_ident/mod.dst
    {
        let mut path = path;
        path.push(ctx.gcx.symbols.resolve(*last).unwrap());
        path.push("mod.dst");
        if path.is_file() {
            return Some(ctx.arena.alloc(path));
        }
    }

    None
}
