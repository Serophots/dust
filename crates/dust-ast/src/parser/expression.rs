use dust_ctxt::{AstCtx, GblCtxt, SymbolDebug};
use miette::{LabeledSpan, Result, SourceSpan};
use utils::{BinaryOp, Box, Ident, Lit, TokenKind, UnaryOp, combine_src};

use crate::{Block, Parser};

/// Expression
#[derive(Copy, Clone, PartialEq, serde::Serialize)]
pub enum Expr<'gcx, 'ast> {
    Call(&'ast Call<'gcx, 'ast>),
    Binary(&'ast Binary<'gcx, 'ast>),
    Unary(&'ast Unary<'gcx, 'ast>),
    Path(&'ast Path<'ast>),
    Literal(&'ast Literal<'ast>),
    Assign,
    Block(&'ast Block<'gcx, 'ast>),
    If(&'ast IfExpr<'gcx, 'ast>),
    Loop(&'ast LoopExpr<'gcx, 'ast>),
}

impl<'gcx, 'ast> core::fmt::Debug for Expr<'gcx, 'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match *self {
            Self::Call(arg0) => arg0.fmt(f),
            Self::Binary(arg0) => arg0.fmt(f),
            Self::Unary(arg0) => arg0.fmt(f),
            Self::Literal(arg0) => arg0.fmt(f),
            Self::Path(arg0) => arg0.fmt(f),
            Self::Block(arg0) => arg0.fmt(f),
            Self::Assign => todo!(),
            Self::If(arg0) => arg0.fmt(f),
            Self::Loop(arg0) => arg0.fmt(f),
        }
    }
}

impl<'gcx, 'ast> Expr<'gcx, 'ast> {
    pub fn span(self) -> SourceSpan {
        match self {
            Expr::Assign => todo!(),
            Expr::Call(call_expr) => call_expr.span,
            Expr::Path(path) => path.span,
            Expr::Block(block) => block.span,
            Expr::If(r#if) => r#if.span,
            Expr::Loop(r#loop) => r#loop.span,
            Expr::Binary(binary) => binary.span,
            Expr::Unary(unary) => unary.span,
            Expr::Literal(literal) => literal.span,
        }
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Literal<'ast> {
    pub lit: &'ast Lit,
    pub span: SourceSpan,
}

impl<'ast> core::fmt::Debug for Literal<'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.lit.fmt(f)
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Binary<'gcx, 'ast> {
    pub lhs: &'ast Expr<'gcx, 'ast>,
    pub rhs: &'ast Expr<'gcx, 'ast>,
    pub op: BinaryOp,
    pub span: SourceSpan,
}

impl<'gcx, 'ast> core::fmt::Debug for Binary<'gcx, 'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Binary")
            .field("op", &self.op)
            .field("lhs", self.lhs)
            .field("rhs", self.rhs)
            .finish()
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Unary<'gcx, 'ast> {
    pub expr: &'ast Expr<'gcx, 'ast>,
    pub op: UnaryOp,
    pub span: SourceSpan,
}

impl<'gcx, 'ast> core::fmt::Debug for Unary<'gcx, 'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Unary")
            .field("op", &self.op)
            .field("expr", self.expr)
            .finish()
    }
}

#[derive(PartialEq, serde::Serialize)]
pub struct Path<'ast> {
    #[serde(with = "utils::boxed_slice_serialize_with")]
    pub cmpts: Box<'ast, [Ident]>,
    pub span: SourceSpan,
}

impl<'ast> Path<'ast> {
    pub fn len(&self) -> usize {
        self.cmpts.len()
    }

    pub fn is_empty(&self) -> bool {
        self.cmpts.is_empty()
    }

    /// Try to parse the Path as a single Ident
    /// if the Path has only one component.
    pub fn try_into_ident(&self) -> Option<Ident> {
        if self.len() == 1 {
            self.cmpts.first().copied()
        } else {
            None
        }
    }
}

impl<'ast> SymbolDebug for Path<'ast> {
    fn dbg<'gcx>(&self, ctx: GblCtxt<'gcx>) -> String {
        let dbg =
            self.cmpts
                .iter()
                .map(|ident| ident.dbg(ctx))
                .fold(String::new(), |mut acc, item| {
                    if !acc.is_empty() {
                        acc.push_str("::");
                    }
                    acc.push_str(&*item);
                    acc
                });

        dbg
    }
}

impl<'ast> core::fmt::Debug for Path<'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("Path").field(&self.cmpts).finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct Call<'gcx, 'ast> {
    pub expr: &'ast Expr<'gcx, 'ast>,
    #[serde(with = "utils::boxed_slice_serialize_with")]
    pub args: Box<'ast, [Expr<'gcx, 'ast>]>,
    pub span: SourceSpan,
}

impl<'gcx, 'ast> core::fmt::Debug for Call<'gcx, 'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("Call").field(&self.expr).finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct IfExpr<'gcx, 'ast> {
    pub cond: &'ast Expr<'gcx, 'ast>,
    pub block: &'ast Block<'gcx, 'ast>,
    pub span: SourceSpan,
}

impl<'gcx, 'ast> core::fmt::Debug for IfExpr<'gcx, 'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("If")
            .field("cond", &self.cond)
            .field("block", &self.block)
            .finish()
    }
}

#[derive(Clone, PartialEq, serde::Serialize)]
pub struct LoopExpr<'gcx, 'ast> {
    pub cond: Option<&'ast Expr<'gcx, 'ast>>,
    pub block: &'ast Block<'gcx, 'ast>,
    pub span: SourceSpan,
}

impl<'gcx, 'ast> core::fmt::Debug for LoopExpr<'gcx, 'ast> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Loop")
            .field("cond", &self.cond)
            .field("block", &self.block)
            .finish()
    }
}

impl<'gcx, 'ast> Parser<'gcx, 'ast>
where
    'gcx: 'ast,
{
    pub fn expr(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        self.expr_or(ctx)
    }

    /// Parse atleast one ident, followed by zero or more further (`::` ident)
    pub fn path_expr(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Path<'ast>> {
        let first = self.expect_token_ident()?;

        let mut cmpts = Vec::new_in(ctx.arena);
        cmpts.push(first);

        while let Some(TokenKind::PathSep) = self.first_token_kind() {
            let _sep = self.expect_token(TokenKind::PathSep)?;
            let next = self.expect_token_ident()?;
            cmpts.push(next);
        }

        Ok(ctx.arena.alloc(Path {
            span: match (cmpts.first().unwrap(), cmpts.last()) {
                (first, Some(last)) => combine_src(first.span, last.span),
                (first, None) => first.span,
            },
            cmpts: cmpts.into_boxed_slice(),
        }))
    }

    fn if_expr(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let r#if = self.expect_token(TokenKind::If)?;
        let cond = self.expr(ctx)?;
        let block = self.block(ctx)?;

        Ok(ctx.arena.alloc(Expr::If(ctx.arena.alloc(IfExpr {
            cond,
            block,
            span: combine_src(r#if.span, block.span),
        }))))
    }

    fn loop_expr(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let r#loop = self.expect_token(TokenKind::Loop)?;
        let cond = match self.first_token_kind() {
            Some(TokenKind::LeftBrace) => None,
            _ => Some(self.expr(ctx)?),
        };
        let block = self.block(ctx)?;

        Ok(ctx.arena.alloc(Expr::Loop(ctx.arena.alloc(LoopExpr {
            cond,
            block,
            span: combine_src(r#loop.span, block.span),
        }))))
    }

    fn assign_expr(&mut self, _ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        todo!()
    }

    ///  logic_or       → logic_and ( "||" logic_and )* ;
    fn expr_or(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let mut lhs = self.expr_and(ctx)?;

        loop {
            enum EqualityOperator {
                Or,
            }

            // If the operator token should be an error then don't greedily gobble it up into the equality
            let Some(operator) = (match self.first_token_kind() {
                Some(TokenKind::Or) => Some(EqualityOperator::Or),
                _ => None,
            }) else {
                break;
            };

            self.lexer.next();
            let rhs = self.expr_and(ctx)?;
            let span = combine_src(lhs.span(), rhs.span());

            lhs = ctx.arena.alloc(
                Expr::Binary(ctx.arena.alloc(Binary {
                    lhs,
                    rhs,
                    op: match operator {
                        EqualityOperator::Or => BinaryOp::Or,
                    },
                    span,
                }))
                .simplify(&self.source, ctx)?,
            );
        }

        Ok(lhs)
    }

    ///  logic_and      → equality ( "&&" equality )* ;
    fn expr_and(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let mut lhs = self.expr_eq(ctx)?;

        loop {
            enum EqualityOperator {
                And,
            }

            // If the operator token should be an error then don't greedily gobble it up into the equality
            let Some(operator) = (match self.first_token_kind() {
                Some(TokenKind::And) => Some(EqualityOperator::And),
                _ => None,
            }) else {
                break;
            };

            self.lexer.next();
            let rhs = self.expr_eq(ctx)?;
            let span = combine_src(lhs.span(), rhs.span());

            lhs = ctx.arena.alloc(
                Expr::Binary(ctx.arena.alloc(Binary {
                    lhs,
                    rhs,
                    op: match operator {
                        EqualityOperator::And => BinaryOp::And,
                    },
                    span,
                }))
                .simplify(&self.source, ctx)?,
            );
        }

        Ok(lhs)
    }

    ///  equality       → comparison ( ( "!=" | "==" ) comparison )* ;
    fn expr_eq(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let mut lhs = self.expr_compar(ctx)?;

        loop {
            enum EqualityOperator {
                Equal,
                NotEqual,
            }

            // If the operator token should be an error then don't greedily gobble it up into the equality
            let Some(operator) = (match self.first_token_kind() {
                Some(TokenKind::EqualEqual) => Some(EqualityOperator::Equal),
                Some(TokenKind::BangEqual) => Some(EqualityOperator::NotEqual),
                _ => None,
            }) else {
                break;
            };

            self.lexer.next();
            let rhs = self.expr_compar(ctx)?;
            let span = combine_src(lhs.span(), rhs.span());

            lhs = ctx.arena.alloc(
                Expr::Binary(ctx.arena.alloc(Binary {
                    lhs,
                    rhs,
                    op: match operator {
                        EqualityOperator::Equal => BinaryOp::Equal,
                        EqualityOperator::NotEqual => BinaryOp::NotEqual,
                    },
                    span,
                }))
                .simplify(&self.source, ctx)?,
            );
        }

        Ok(lhs)
    }

    ///  comparison     → term ( ( ">" | ">=" | "<" | "<=" ) term )* ;
    fn expr_compar(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let mut lhs = self.expr_term(ctx)?;

        loop {
            enum ComparisonOperator {
                Greater,
                GreaterEqual,
                Lesser,
                LesserEqual,
            }

            // If the operator token should be an error then don't greedily gobble it up into the equality
            let Some(operator) = (match self.first_token_kind() {
                Some(TokenKind::Greater) => Some(ComparisonOperator::Greater),
                Some(TokenKind::GreaterEqual) => Some(ComparisonOperator::GreaterEqual),
                Some(TokenKind::Lesser) => Some(ComparisonOperator::Lesser),
                Some(TokenKind::LesserEqual) => Some(ComparisonOperator::LesserEqual),
                _ => None,
            }) else {
                break;
            };

            self.lexer.next();
            let rhs = self.expr_term(ctx)?;
            let span = combine_src(lhs.span(), rhs.span());

            lhs = ctx.arena.alloc(
                Expr::Binary(ctx.arena.alloc(Binary {
                    lhs,
                    rhs,
                    op: match operator {
                        ComparisonOperator::Greater => BinaryOp::Greater,
                        ComparisonOperator::GreaterEqual => BinaryOp::GreaterEqual,
                        ComparisonOperator::Lesser => BinaryOp::Lesser,
                        ComparisonOperator::LesserEqual => BinaryOp::LesserEqual,
                    },
                    span,
                }))
                .simplify(&self.source, ctx)?,
            );
        }

        Ok(lhs)
    }

    ///  term           → factor ( ( "-" | "+" ) factor )* ;
    fn expr_term(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let mut lhs = self.expr_factor(ctx)?;

        loop {
            enum TermOperator {
                Add,
                Sub,
            }

            // If the operator token should be an error then don't greedily gobble it up into the equality
            let Some(operator) = (match self.first_token_kind() {
                Some(TokenKind::Plus) => Some(TermOperator::Add),
                Some(TokenKind::Minus) => Some(TermOperator::Sub),
                _ => None,
            }) else {
                break;
            };

            self.lexer.next();
            let rhs = self.expr_factor(ctx)?;
            let span = combine_src(lhs.span(), rhs.span());

            lhs = ctx.arena.alloc(
                Expr::Binary(ctx.arena.alloc(Binary {
                    lhs,
                    rhs,
                    op: match operator {
                        TermOperator::Add => BinaryOp::Add,
                        TermOperator::Sub => BinaryOp::Sub,
                    },
                    span,
                }))
                .simplify(&self.source, ctx)?,
            );
        }

        Ok(lhs)
    }

    ///  factor         → unary ( ( "/" | "*" ) unary )* ;
    fn expr_factor(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let mut lhs = self.expr_unary(ctx)?;

        loop {
            enum FactorOperator {
                Mul,
                Div,
            }

            // If the operator token should be an error then don't greedily gobble it up into the equality
            let Some(operator) = (match self.first_token_kind() {
                Some(TokenKind::Star) => Some(FactorOperator::Mul),
                Some(TokenKind::Slash) => Some(FactorOperator::Div),
                _ => None,
            }) else {
                break;
            };

            self.lexer.next();
            let rhs = self.expr_unary(ctx)?;
            let span = combine_src(lhs.span(), rhs.span());

            lhs = ctx.arena.alloc(
                Expr::Binary(ctx.arena.alloc(Binary {
                    lhs,
                    rhs,
                    op: match operator {
                        FactorOperator::Mul => BinaryOp::Mul,
                        FactorOperator::Div => BinaryOp::Div,
                    },
                    span,
                }))
                .simplify(&self.source, ctx)?,
            );
        }

        Ok(lhs)
    }

    ///  unary          → ( "!" | "-" ) unary | call
    fn expr_unary(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let op = match self.first_token_kind() {
            Some(TokenKind::Bang) => UnaryOp::Not,
            Some(TokenKind::Minus) => UnaryOp::Negate,
            _ => return Ok(self.expr_call(ctx)?),
        };
        let op_span = self.next_token()?.unwrap().span;

        let expr = self.expr_unary(ctx)?;

        Ok(ctx.arena.alloc(
            Expr::Unary(ctx.arena.alloc(Unary {
                span: combine_src(op_span, expr.span()),
                expr,
                op,
            }))
            .simplify(&self.source, ctx)?,
        ))
    }

    /// parenth "()"
    fn expr_call(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        let expr = self.expr_parenth(ctx)?;

        match self.first_token_kind() {
            Some(TokenKind::LeftParen) => {
                // Call this expression
                let mut args = Vec::new_in(ctx.arena);

                let right_paren = {
                    self.expect_token(TokenKind::LeftParen)?;

                    loop {
                        if self.first_token_kind() == Some(TokenKind::RightParen) {
                            break;
                        }

                        let expr = self.expr(ctx)?;
                        args.push(*expr);

                        if self.first_token_kind() != Some(TokenKind::Comma) {
                            break;
                        } else {
                            let _comma = self.expect_token(TokenKind::Comma)?;
                        }
                    }

                    let right_paren = self.expect_token(TokenKind::RightParen)?;
                    right_paren
                };

                Ok(ctx.arena.alloc(Expr::Call(ctx.arena.alloc(Call {
                    span: combine_src(expr.span(), right_paren.span),
                    args: args.into_boxed_slice(),
                    expr,
                }))))
            }
            _ => Ok(expr),
        }
    }

    /// "(" expression ")" | primary
    fn expr_parenth(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        if let Ok(left_parenth) = self.expect_token(TokenKind::LeftParen) {
            let expr = self.expr(ctx);
            let right_parenth = self.expect_token(TokenKind::RightParen);

            match right_parenth {
                Ok(_right_parenth) => {
                    // We can't very easily grow the span to include these parenthesis
                    return Ok(expr?);
                }
                Err(_) => {
                    return Err(miette::miette!(
                        labels = vec![LabeledSpan::at(left_parenth.span, "unclosed '('")],
                        "expected ')'"
                    )
                    .with_source_code(self.source.to_owned()));
                }
            }
        }

        self.expr_primary(ctx)
    }

    /// Path, literal / ident, assign, block, if block, loop block
    fn expr_primary(&mut self, ctx: AstCtx<'ast, 'gcx>) -> Result<&'ast Expr<'gcx, 'ast>> {
        match self.first_token_kind() {
            Some(TokenKind::If) => Ok(self.if_expr(ctx)?),
            Some(TokenKind::Loop) => Ok(self.loop_expr(ctx)?),
            Some(TokenKind::LeftBrace) => {
                let block = self.block(ctx)?;
                Ok(ctx.arena.alloc(Expr::Block(block)))
            }
            Some(TokenKind::Ident(_))
                if matches!(self.second_token_kind(), Some(TokenKind::Equal)) =>
            {
                // Assignment
                Ok(self.assign_expr(ctx)?)
            }
            Some(TokenKind::Ident(_)) => {
                // Path
                let path = self.path_expr(ctx)?;

                Ok(ctx.arena.alloc(Expr::Path(path)))
            }

            _ => {
                // Literal
                let lit = self.expr_literal(ctx)?;
                Ok(ctx.arena.alloc(Expr::Literal(lit)))
            }
        }
    }
}
