use std::range::RangeInclusive;

use colored::Colorize;
use dust_ctxt::GblCtxt;
use utils::Lit;

use crate::Func;

pub trait Op {
    fn op(&self) -> u8;
}

const OP_ABC: RangeInclusive<u8> = RangeInclusive::from(0..=20);
const OP_ABX: RangeInclusive<u8> = RangeInclusive::from(21..=40);
const OP_ASBX: RangeInclusive<u8> = RangeInclusive::from(41..=60);

#[derive(
    Debug, Copy, Clone, PartialEq, Eq, num_enum::IntoPrimitive, num_enum::TryFromPrimitive,
)]
#[repr(u8)]
pub enum OpAbc {
    /// R(A) := R(B)
    Move = OP_ABC.start,
    /// R(A) := RK(B) + RK(C)
    Add,
    /// R(A) := RK(B) - RK(C)
    Sub,
    /// R(A) := RK(B) * RK(C)
    Mul,
    /// R(A) := RK(B) / RK(C)
    Div,
    /// R(A) := RK(B) == RK(B)
    Eq,
    /// R(A) := RK(B) !== RK(B)
    NEq,
    /// R(A) := RK(B) > RK(B)
    Greater,
    /// R(A) := RK(B) >= RK(B)
    GreaterEqual,
    /// R(A) := RK(B) < RK(B)
    Lesser,
    /// R(A) := RK(B) <= RK(B)
    LesserEqual,
    /// R(A) := RK(B) && RK(B)
    And,
    /// R(A) := RK(B) || RK(B)
    Or,
    // TODO: Allow calling arbritary functions on the stack,
    // rather than one of the krates' compile time protos.
    /// R(A) := P(B)\[ R(A+1), R(A+2), .. \]
    Call,
}

impl Op for OpAbc {
    fn op(&self) -> u8 {
        (*self).into()
    }
}

#[derive(
    Debug, Copy, Clone, PartialEq, Eq, num_enum::IntoPrimitive, num_enum::TryFromPrimitive,
)]
#[repr(u8)]
pub enum OpABx {
    /// R(A) := K(Bx)
    LoadK = OP_ABX.start,
    /// R(A), R(A+1), .., R(A+B) := nil
    LoadNil,
}

impl Op for OpABx {
    fn op(&self) -> u8 {
        (*self).into()
    }
}

#[derive(
    Debug, Copy, Clone, PartialEq, Eq, num_enum::IntoPrimitive, num_enum::TryFromPrimitive,
)]
#[repr(u8)]
pub enum OpAsBx {
    LoadF64 = OP_ASBX.start,
}

impl Op for OpAsBx {
    fn op(&self) -> u8 {
        (*self).into()
    }
}

/// A (deserialized) bytecode instruction
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum Instruction {
    /// Arguments: A, plus two 8 bit fields B and C
    Abc {
        /// encoded into 6 bits
        operation: OpAbc,
        /// unsigned, encoded into 8 bits
        a: u8,
        /// unsigned, encoded into 9 bits
        b: u16,
        /// unsigned, encoded into 9 bits
        c: u16,
    },
    /// Arguments: A, plus one unsigned 18 bit field B
    ABx {
        /// encoded into 6 bits
        operation: OpABx,
        /// unsigned, encoded into 8 bits
        a: u8,
        /// unsigned, encoded into 18 bits
        bx: u32,
    },
    /// Arguments: A, plus one signed 18 bit field B
    AsBx {
        /// encoded into 6 bits
        operation: OpAsBx,
        /// unsigned, encoded into 8 bits
        a: u8,
        /// signed, encoded into 18 bits
        sbx: i32,
    },
}

impl Instruction {
    pub fn name(&self) -> &'static str {
        match self {
            Instruction::Abc { operation, .. } => match operation {
                OpAbc::Move => "MOVE",
                OpAbc::Add => "ADD",
                OpAbc::Sub => "SUB",
                OpAbc::Mul => "MUL",
                OpAbc::Div => "DIV",
                OpAbc::Eq => "EQUAL",
                OpAbc::NEq => "NOTEQUAL",
                OpAbc::Greater => "GREATER",
                OpAbc::GreaterEqual => "GREATEREQUAL",
                OpAbc::Lesser => "LESSER",
                OpAbc::LesserEqual => "LESSEREQUAL",
                OpAbc::And => "AND",
                OpAbc::Or => "OR",
                OpAbc::Call => "CALL",
            },
            Instruction::ABx { operation, .. } => match operation {
                OpABx::LoadK => "LOADK",
                OpABx::LoadNil => "LOADNIL",
            },
            Instruction::AsBx { operation, .. } => match operation {
                OpAsBx::LoadF64 => "LOADF64",
            },
        }
    }

    pub fn print(&self, i: usize, func: &Func, ctx: GblCtxt) {
        let i = format!("{:<4}", i + 1);

        let operands = match self {
            Instruction::Abc { a, b, c, .. } => format!("{} {} {}", a, b, c),
            Instruction::ABx { a, bx, .. } => format!("{} {}", a, bx),
            Instruction::AsBx { a, sbx, .. } => format!("{} {}", a, sbx),
        };

        let comment = match self {
            Instruction::Abc { operation, a, b, c } => match operation {
                OpAbc::Move => Some(format!("R({a}) := R({b})")),
                OpAbc::Add => Some(format!("R({a}) := R({b}) + R({c})")),
                OpAbc::Sub => Some(format!("R({a}) := R({b}) - R({c})")),
                OpAbc::Mul => Some(format!("R({a}) := R({b}) * R({c})")),
                OpAbc::Div => Some(format!("R({a}) := R({b}) / R({c})")),
                OpAbc::Eq => None,
                OpAbc::NEq => None,
                OpAbc::Greater => None,
                OpAbc::GreaterEqual => None,
                OpAbc::Lesser => None,
                OpAbc::LesserEqual => None,
                OpAbc::And => None,
                OpAbc::Or => None,
                OpAbc::Call => None,
            },
            Instruction::ABx { operation, a, bx } => match operation {
                OpABx::LoadK => {
                    let r#const = func.consts[*bx as usize];

                    Some(match r#const {
                        Lit::Number(f) => format!("R({a}) := {}", f),
                        Lit::String(symbol) => {
                            format!("R({a}) := \"{}\"", ctx.symbols.resolve(symbol).unwrap())
                        }
                        Lit::Bool(b) => match b {
                            true => format!("R({a}) := TRUE"),
                            false => format!("R({a}) := FALSE"),
                        },
                        Lit::Nil => format!("R({a}) := NIL"),
                    })
                }
                OpABx::LoadNil => Some(format!("; NIL")),
            },
            Instruction::AsBx { operation, .. } => match operation {
                OpAsBx::LoadF64 => None,
            },
        };

        let comment = comment.unwrap_or_default();

        println!(
            "{:<4} {:<12} {:<10} {}",
            i.blue(),
            self.name().yellow(),
            operands.blue(),
            comment.bright_green()
        );
    }

    pub fn op(&self) -> u8 {
        match self {
            Instruction::Abc { operation, .. } => (*operation).op(),
            Instruction::ABx { operation, .. } => (*operation).op(),
            Instruction::AsBx { operation, .. } => (*operation).op(),
        }
    }

    pub fn a(&self) -> u8 {
        match self {
            Instruction::Abc { a, .. } => *a,
            Instruction::ABx { a, .. } => *a,
            Instruction::AsBx { a, .. } => *a,
        }
    }

    pub fn encode(&self) -> Instr {
        match self {
            Instruction::Abc { operation, a, b, c } => {
                let c = ((*c as u32) << Instr::LOWEST_ONE_C) & Instr::MASK_C;
                let b = ((*b as u32) << Instr::LOWEST_ONE_B) & Instr::MASK_B;
                let a = ((*a as u32) << Instr::LOWEST_ONE_A) & Instr::MASK_A;
                let op = (operation.op() as u32) & Instr::MASK_OP;

                Instr(op | a | b | c)
            }
            Instruction::ABx { operation, a, bx } => {
                let bx = (*bx << Instr::LOWEST_ONE_BX) & Instr::MASK_BX;
                let a = ((*a as u32) << Instr::LOWEST_ONE_A) & Instr::MASK_A;
                let op = (operation.op() as u32) & Instr::MASK_OP;

                Instr(op | a | bx)
            }
            Instruction::AsBx { operation, a, sbx } => {
                let sbx = ((*sbx as u32) << Instr::LOWEST_ONE_BX) & Instr::MASK_BX;
                let a = ((*a as u32) << Instr::LOWEST_ONE_A) & Instr::MASK_A;
                let op = (operation.op() as u32) & Instr::MASK_OP;

                Instr(op | a | sbx)
            }
        }
    }
}

impl From<Instruction> for Instr {
    fn from(value: Instruction) -> Self {
        value.encode()
    }
}

impl From<Instr> for Instruction {
    fn from(value: Instr) -> Self {
        value.decode()
    }
}

/// A compact bytecode instruction, encoded in 32 bits
#[derive(Copy, Clone, PartialEq, Eq, serde::Serialize)]
pub struct Instr(u32);

impl Instr {
    const MASK_OP: u32 = 0b0000_0000_0000_0000_0000_0000_0011_1111;
    const MASK_A: u32 = 0b0000_0000_0000_0000_0011_1111_1100_0000;
    const MASK_B: u32 = 0b0000_0000_0111_1111_1100_0000_0000_0000;
    const MASK_C: u32 = 0b1111_1111_1000_0000_0000_0000_0000_0000;
    const MASK_BX: u32 = Self::MASK_B | Self::MASK_C;

    const LOWEST_ONE_A: u32 = Self::MASK_A.lowest_one().unwrap();
    const LOWEST_ONE_B: u32 = Self::MASK_B.lowest_one().unwrap();
    const LOWEST_ONE_C: u32 = Self::MASK_C.lowest_one().unwrap();
    const LOWEST_ONE_BX: u32 = Self::MASK_BX.lowest_one().unwrap();

    pub fn decode(&self) -> Instruction {
        match self.op() {
            op if OP_ABC.contains(&op) => Instruction::Abc {
                operation: OpAbc::try_from(op).unwrap(),
                a: self.a(),
                b: self.b(),
                c: self.c(),
            },
            op if OP_ABX.contains(&op) => Instruction::ABx {
                operation: OpABx::try_from(op).unwrap(),
                a: self.a(),
                bx: self.bx(),
            },
            op if OP_ASBX.contains(&op) => Instruction::AsBx {
                operation: OpAsBx::try_from(op).unwrap(),
                a: self.a(),
                sbx: self.sbx(),
            },
            _ => unreachable!("unrecognised opcode"),
        }
    }

    // First 6 bits
    #[inline(always)]
    fn op(&self) -> u8 {
        (self.0 & Self::MASK_OP) as u8
    }

    #[inline(always)]
    fn a(&self) -> u8 {
        ((self.0 & Self::MASK_A) >> Self::LOWEST_ONE_A) as u8
    }

    #[inline(always)]
    fn b(&self) -> u16 {
        ((self.0 & Self::MASK_B) >> Self::LOWEST_ONE_B) as u16
    }

    #[inline(always)]
    fn c(&self) -> u16 {
        ((self.0 & Self::MASK_C) >> Self::LOWEST_ONE_C) as u16
    }

    #[inline(always)]
    fn bx(&self) -> u32 {
        ((self.0 & Self::MASK_BX) >> Self::LOWEST_ONE_BX) as u32
    }

    #[inline(always)]
    fn sbx(&self) -> i32 {
        let raw = (((self.0 & Self::MASK_BX) >> Self::LOWEST_ONE_BX) as u32) as i32;
        ((raw << Self::LOWEST_ONE_BX) as i32) >> Self::LOWEST_ONE_BX
    }
}

impl core::fmt::Debug for Instr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.decode().fmt(f)
    }
}

#[cfg(test)]
mod tests {
    use crate::{Instruction, OpABx, OpAbc, OpAsBx};

    #[test]
    fn test_instr() {
        let abc = Instruction::Abc {
            operation: OpAbc::Div,
            a: 44,
            b: 258,
            c: 259,
        };

        assert_eq!(abc, abc.encode().decode());

        let abx = Instruction::ABx {
            operation: OpABx::LoadK,
            a: 44,
            bx: 555,
        };

        assert_eq!(abx, abx.encode().decode());

        let asbx = Instruction::AsBx {
            operation: OpAsBx::LoadF64,
            a: 44,
            sbx: -555,
        };

        assert_eq!(asbx, asbx.encode().decode());
    }
}
