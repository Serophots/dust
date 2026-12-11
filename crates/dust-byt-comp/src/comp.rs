use ahash::{HashMap, HashMapExt};
use dust_byt::{Instr, Instruction, Krate, OpABx, OpAbc};
use dust_ctxt::HirLowCtx;
use dust_hir::{Binary, Block, Call, Expr, Func, Let, Literal, Stmt};
use miette::{LabeledSpan, Result};
use utils::{Ident, Lit, Vec};

pub fn comp_krate<'hir, 'byt, 'gcx>(
    krate: &'hir dust_hir::Krate<'hir>,
    ctx: HirLowCtx<'hir, 'byt, '_>,
) -> Result<Krate<'byt>> {
    let mut funcs = Vec::with_capacity_in(krate.funcs.len(), ctx.byt_arena);

    for &func in krate.funcs.iter() {
        funcs.push(comp_func(func, krate, ctx)?);
    }

    // todo!()

    let main_symbol = ctx.gcx.symbols.get_or_intern("main");

    Ok(Krate {
        main: funcs
            .iter()
            .find(|f| f.ident.symbol == main_symbol)
            .unwrap(),
        funcs: funcs.into(),
    })

    // Ok(comp_func(krate.main)?)
    //
}

fn comp_func<'hir, 'byt>(
    func: &'hir Func<'hir>,
    krate: &'hir dust_hir::Krate<'hir>,
    ctx: HirLowCtx<'hir, 'byt, '_>,
) -> Result<&'byt dust_byt::Func<'byt>> {
    let mut comp_func = CompileFunc::<'hir, 'byt>::new(krate, ctx);

    {
        // Anticipate arguments from the top of the stack
        for &arg in func.params.iter() {
            let stack = comp_func.next_stack();
            comp_func.locals.insert(arg, stack);
        }

        // Compile the function
        let ret = comp_func.comp_block(func.block)?;

        // Move the returned value to the top of the stack so the caller may find it
        let instr = Instruction::Abc {
            operation: OpAbc::Move,
            a: 0,
            b: ret as u16,
            c: 0,
        };

        comp_func.instrs.push(instr);
    }

    let CompileFunc { instrs, consts, .. } = comp_func;

    let mut instrs_s = Vec::new_in(ctx.byt_arena);
    instrs_s.extend(instrs.into_iter().map(Instr::from));

    Ok(ctx.byt_arena.alloc(dust_byt::Func::<'byt> {
        ident: func.ident,
        id: func.id,
        instrs: instrs_s.into(),
        consts: consts.into(),
    }))
}

/// State responsible for compiling a function into a bytecode Func.
#[derive(Debug)]
pub struct CompileFunc<'hir, 'byt> {
    krate: &'hir dust_hir::Krate<'hir>,

    // Output into the final chunk
    pub instrs: Vec<'byt, Instruction>,
    // TODO: Can constants exist globally to the krate, and not duplicated into each chunk which uses them
    pub consts: Vec<'byt, Lit>,

    // Intermediaries which are not output into the final chunk
    /// Where on the stack is the value of this local?
    pub locals: HashMap<Ident, u8>,
    pub next_stack: u8,
}

impl<'hir, 'byt> CompileFunc<'hir, 'byt> {
    fn new(krate: &'hir dust_hir::Krate<'hir>, ctx: HirLowCtx<'_, 'byt, '_>) -> Self {
        CompileFunc {
            krate,
            instrs: Vec::new_in(ctx.byt_arena),
            consts: Vec::new_in(ctx.byt_arena),
            locals: HashMap::new(),
            next_stack: 0,
        }
    }

    fn next_stack(&mut self) -> u8 {
        let ret = self.next_stack;
        self.next_stack += 1;
        ret
    }

    fn next_const(&mut self, v: Lit) -> u32 {
        // TODO: Some sort of de-duplication

        let idx = self.consts.len();

        self.consts.push(v);

        idx as u32
    }

    fn comp_block(&mut self, block: &Block<'hir>) -> Result<u8> {
        for &stmt in block.stmts.iter() {
            self.comp_stmt(stmt)?;
        }

        match block.expr {
            Some(expr) => self.comp_expr(expr),
            None => {
                let a = self.next_stack();

                let instr = Instruction::ABx {
                    operation: OpABx::LoadNil,
                    a,
                    bx: 0,
                };

                self.instrs.push(instr);

                Ok(a)
            }
        }
    }

    fn comp_stmt(&mut self, stmt: &'hir Stmt<'hir>) -> Result<()> {
        match *stmt {
            Stmt::Let(r#let) => self.comp_let(r#let)?,
            Stmt::Expr(expr) => {
                let _ = self.comp_expr(expr)?;
            }
        }

        Ok(())
    }

    fn comp_let(&mut self, r#let: &'hir Let) -> Result<()> {
        let Some(expr) = r#let.expr else {
            // No bytecode necessary
            return Ok(());
        };

        let expr = self.comp_expr(&expr)?;

        self.locals.insert(r#let.ident, expr);

        Ok(())
    }

    /// An expression compiles to some instructions
    /// pertaining to a stack index, which is returned
    fn comp_expr(&mut self, expr: &Expr<'hir>) -> Result<u8> {
        Ok(match *expr {
            Expr::Call(call) => self.comp_call(call)?,
            Expr::Binary(binary) => self.comp_bin(binary)?,
            Expr::Unary(unary) => todo!(),
            Expr::Literal(literal) => self.comp_lit(literal),
            Expr::Assign => todo!(),
            Expr::Local(local) => self.comp_local(&local),
            Expr::Func(func) => {
                return Err(miette::miette!(
                    labels = vec![LabeledSpan::at(func.span, "function expression")],
                    "cannot evaluate a function expr; function expressions should be called."
                ));
            }
            Expr::Block(block) => self.comp_block(block)?,
            Expr::If(r#if) => todo!(),
            Expr::Loop(r#loop) => todo!(),
        })
    }

    fn comp_call(&mut self, call: &Call<'hir>) -> Result<u8> {
        // TODO: Allow calling arbritrary expressions
        // which may evaluate to a Function type.

        let a = self.next_stack();

        let (func_idx, &func) = match *call.expr {
            Expr::Func(func) => {
                let func = self
                    .krate
                    .funcs
                    .iter()
                    .enumerate()
                    .find(|(_, f)| f.id == func.node_id)
                    .unwrap();

                func
            }
            _ => {
                return Err(
                    miette::miette!(
                        labels = vec![LabeledSpan::at(call.span, "cannot call this")],
                        "you can only call a function expression"
                    ), // .with_source_code(self.source.to_owned())
                );
            }
        };

        // Prepare the arguments
        assert_eq!(call.args.len(), func.params.len());
        for (i, (arg, _param)) in
            Iterator::zip(call.args.iter().copied(), func.params.iter()).enumerate()
        {
            let expr = self.comp_expr(arg)?;

            let instr = Instruction::Abc {
                operation: OpAbc::Move,
                a: a + i as u8,
                b: expr as u16,
                c: 0,
            };

            self.instrs.push(instr);
        }

        let instr = Instruction::Abc {
            operation: OpAbc::Call,
            a,
            b: func_idx as u16,
            c: 0,
        };

        self.instrs.push(instr);

        Ok(a)
    }

    fn comp_local(&mut self, local: &Ident) -> u8 {
        *self.locals.get(local).unwrap()
    }

    fn comp_bin(&mut self, bin: &'hir Binary) -> Result<u8> {
        let lhs = self.comp_expr(bin.lhs)?;
        let rhs = self.comp_expr(bin.rhs)?;

        let a = self.next_stack();

        let instr = Instruction::Abc {
            operation: match bin.op {
                utils::BinaryOp::Add => OpAbc::Add,
                utils::BinaryOp::Sub => OpAbc::Sub,
                utils::BinaryOp::Mul => OpAbc::Mul,
                utils::BinaryOp::Div => OpAbc::Div,
                utils::BinaryOp::Equal => OpAbc::Eq,
                utils::BinaryOp::NotEqual => OpAbc::NEq,
                utils::BinaryOp::Greater => OpAbc::Greater,
                utils::BinaryOp::GreaterEqual => OpAbc::GreaterEqual,
                utils::BinaryOp::Lesser => OpAbc::Lesser,
                utils::BinaryOp::LesserEqual => OpAbc::LesserEqual,
                utils::BinaryOp::And => OpAbc::And,
                utils::BinaryOp::Or => OpAbc::Or,
            },
            a,
            b: lhs as u16,
            c: rhs as u16,
        };

        self.instrs.push(instr);

        Ok(a)
    }

    fn comp_lit(&mut self, lit: &'hir Literal) -> u8 {
        let a = self.next_stack();

        let instr = Instruction::ABx {
            operation: OpABx::LoadK,
            a,
            bx: self.next_const(*lit.lit),
        };

        self.instrs.push(instr);

        a
    }
}
