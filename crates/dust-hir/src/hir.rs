use miette::SourceSpan;
use utils::{BinaryOp, Box, Ident, Lit, NodeId, UnaryOp};

/// A crate at the HIR level exists just as a collection
/// of functions: namespace resolution and module scoping
/// has been completed and discarded.
#[derive(Clone, PartialEq, serde::Serialize, Debug)]
pub struct Krate<'hir> {
    pub main: &'hir Func<'hir>,
    #[serde(with = "utils::boxed_slice_serialize_with")]
    pub funcs: Box<'hir, [&'hir Func<'hir>]>,
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct Func<'hir> {
    pub ident: Ident,
    pub block: &'hir Block<'hir>,

    #[serde(with = "utils::boxed_slice_serialize_with")]
    pub params: Box<'hir, [Ident]>,

    pub span: SourceSpan,
    pub id: NodeId,
}

impl<'hir> core::fmt::Debug for Func<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Function")
            .field("ident", &self.ident)
            .field("block", &self.block)
            .finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct Block<'hir> {
    #[serde(with = "utils::boxed_slice_serialize_with")]
    pub stmts: Box<'hir, [&'hir Stmt<'hir>]>,
    pub expr: Option<&'hir Expr<'hir>>,
    pub span: SourceSpan,
}

impl<'hir> core::fmt::Debug for Block<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Block")
            .field("expr", &self.expr)
            .field("stmts", &self.stmts)
            .finish()
    }
}

#[derive(Copy, Clone, PartialEq, serde::Serialize)]
pub enum Stmt<'hir> {
    Let(&'hir Let<'hir>),
    Expr(&'hir Expr<'hir>),
}

impl<'hir> core::fmt::Debug for Stmt<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match *self {
            Self::Let(arg0) => arg0.fmt(f),
            Self::Expr(arg0) => arg0.fmt(f),
        }
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct Let<'hir> {
    pub ident: Ident,
    pub expr: Option<&'hir Expr<'hir>>,
    pub span: SourceSpan,
}

impl<'hir> core::fmt::Debug for Let<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LetStatement")
            .field("ident", &self.ident)
            .field("expr", &self.expr)
            .finish()
    }
}

#[derive(Copy, Clone, PartialEq, serde::Serialize)]
pub enum Expr<'hir> {
    Call(&'hir Call<'hir>),
    Binary(&'hir Binary<'hir>),
    Unary(&'hir Unary<'hir>),
    Literal(&'hir Literal<'hir>),
    Assign,
    Local(Ident),
    Func(&'hir FuncExpr),
    Block(&'hir Block<'hir>),
    If(&'hir IfExpr<'hir>),
    Loop(&'hir LoopExpr<'hir>),
}

impl<'hir> core::fmt::Debug for Expr<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match *self {
            Expr::Call(arg0) => arg0.fmt(f),
            Expr::Binary(arg0) => arg0.fmt(f),
            Expr::Unary(arg0) => arg0.fmt(f),
            Expr::Literal(arg0) => arg0.fmt(f),
            Expr::Assign => todo!(),
            Expr::Local(arg0) => f.debug_tuple("Local").field(&arg0).finish(),
            Expr::Func(arg0) => f.debug_tuple("Func").field(arg0).finish(),
            Expr::Block(arg0) => arg0.fmt(f),
            Expr::If(arg0) => arg0.fmt(f),
            Expr::Loop(arg0) => arg0.fmt(f),
        }
    }
}

#[derive(Copy, Clone, PartialEq, serde::Serialize)]
pub struct FuncExpr {
    /// The span which resolved (during namespace
    /// resolution) to this function.
    pub span: SourceSpan,
    /// Node id of the function resolved to
    pub node_id: NodeId,
}

impl core::fmt::Debug for FuncExpr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("FuncExrp").field(&self.node_id).finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct Call<'hir> {
    pub expr: &'hir Expr<'hir>,
    #[serde(with = "utils::boxed_slice_serialize_with")]
    pub args: Box<'hir, [&'hir Expr<'hir>]>,
    pub span: SourceSpan,
}

impl<'ast> core::fmt::Debug for Call<'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("Call").field(&self.expr).finish()
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Literal<'hir> {
    pub lit: &'hir Lit,
    pub span: SourceSpan,
}

impl<'hir> core::fmt::Debug for Literal<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.lit.fmt(f)
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Binary<'hir> {
    pub lhs: &'hir Expr<'hir>,
    pub rhs: &'hir Expr<'hir>,
    pub op: BinaryOp,
    pub span: SourceSpan,
}

impl<'ast> core::fmt::Debug for Binary<'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Binary")
            .field("op", &self.op)
            .field("lhs", &self.lhs)
            .field("rhs", &self.rhs)
            .finish()
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Unary<'hir> {
    pub expr: &'hir Expr<'hir>,
    pub op: UnaryOp,
    pub span: SourceSpan,
}

impl<'hir> core::fmt::Debug for Unary<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Unary")
            .field("op", &self.op)
            .field("expr", self.expr)
            .finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct IfExpr<'hir> {
    pub cond: &'hir Expr<'hir>,
    pub block: &'hir Block<'hir>,
    pub span: SourceSpan,
}

impl<'hir> core::fmt::Debug for IfExpr<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("IfExpr")
            .field("cond", &self.cond)
            .field("block", &self.block)
            .finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct LoopExpr<'hir> {
    pub cond: Option<&'hir Expr<'hir>>,
    pub block: &'hir Block<'hir>,
    pub span: SourceSpan,
}

impl<'hir> core::fmt::Debug for LoopExpr<'hir> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("LoopExpr")
            .field("cond", &self.cond)
            .field("block", &self.block)
            .finish()
    }
}
