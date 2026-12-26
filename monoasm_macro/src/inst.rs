extern crate proc_macro2;
extern crate quote;
extern crate syn;
pub use super::parse::*;
use proc_macro2::Group;
use proc_macro2::TokenStream;
use quote::{quote, ToTokens};
use syn::parse::{Parse, ParseStream};
use syn::Expr;
use syn::LitFloat;
use syn::{token, Error, Ident, LitInt, Token};

///----------------------------------------------------------------------
///
///  Assembly statements.
///
///----------------------------------------------------------------------
#[derive(Clone)]
pub struct Stmts {
    pub base: syn::Expr,
    pub contents: Vec<Inst>,
}

impl Parse for Stmts {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        let base: Expr = input.parse()?;
        input.parse::<Token![,]>()?;
        let mut stmts = Stmts {
            base,
            contents: vec![],
        };
        loop {
            if input.is_empty() {
                break;
            }
            let inst = input.parse::<Inst>()?;
            //println!("{:?}", &inst);
            stmts.contents.push(inst);
        }
        Ok(stmts)
    }
}

///----------------------------------------------------------------------
///
///  Assembly instructions.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub enum Inst {
    Label(Ident),

    F64(f64),
    I64(i64),

    Movq(MovOperand, MovOperand),
    Movl(RmOperand, RmiOperand),
    Movw(RmOperand, RmiOperand),
    Movb(RmOperand, RmiOperand),
    Movsxl(Register, RmOperand),
    Movzxw(Register, RmOperand),
    Movsxw(Register, RmOperand),
    Movzxb(Register, RmOperand),
    Movsxb(Register, RmOperand),
    Add(OperandSize, RmOperand, RmiOperand),
    Sub(OperandSize, RmOperand, RmiOperand),
    Adc(OperandSize, RmOperand, RmiOperand),
    Sbb(OperandSize, RmOperand, RmiOperand),
    And(OperandSize, RmOperand, RmiOperand),
    Or(OperandSize, RmOperand, RmiOperand),
    Xor(OperandSize, RmOperand, RmiOperand),
    Cmp(OperandSize, RmOperand, RmiOperand),
    Xchg(OperandSize, RmOperand, RmOperand),
    Negq(RmOperand),
    Notq(RmOperand),

    Shl(OperandSize, RmOperand, RiOperand),
    Shr(OperandSize, RmOperand, RiOperand),
    Sal(OperandSize, RmOperand, RiOperand),
    Sar(OperandSize, RmOperand, RiOperand),
    Rol(OperandSize, RmOperand, RiOperand),
    Ror(OperandSize, RmOperand, RiOperand),

    Imul(RmiOperand, RmiOperand),
    Idiv(RmOperand),
    Idivl(RmOperand),
    Div(RmOperand),
    Divl(RmOperand),

    Lea(RmOperand, RmOperand),

    Testq(RmOperand, RiOperand),
    Testb(RmOperand, RiOperand),

    Setcc(Cond, RmOperand),
    Cmovcc(OperandSize, Cond, Register, RmOperand),
    Cqo,
    Cdq,

    Movsd(XmOperand, XmOperand),
    Movups(XmOperand, XmOperand),
    Addsd(Xmm, XmOperand),
    Subsd(Xmm, XmOperand),
    Mulsd(Xmm, XmOperand),
    Divsd(Xmm, XmOperand),
    Xorps(Xmm, XmOperand),
    UComIsd(Xmm, XmOperand),
    Minsd(Xmm, XmOperand),
    Maxsd(Xmm, XmOperand),

    Andpd(Xmm, XmOperand),
    Xorpd(Xmm, XmOperand),
    Roundpd(Xmm, XmOperand, ImmOperand),
    Cvtsi2sdq(Xmm, RmOperand),
    Cvttsd2siq(Register, XmOperand),
    Sqrtpd(Xmm, XmOperand),
    Sqrtsd(Xmm, XmOperand),

    // AVX (VEX-encoded). The scalar/packed double forms take an extra
    // source register (`vaddsd dst, src1, src2/m64`), so `dst` need not
    // alias the first source. The registers of the packed instructions are
    // xmm or ymm ones: `VexOp::l` tells which, `Xmm` / `XmOperand` hold
    // the numbers.
    Vmovq(MovOperand, MovOperand),
    Vmovsd(XmOperand, XmOperand),
    /// Register-to-register or load (`Load`) / store (`Store`) of a whole
    /// vector register: vmovaps / vmovapd / vmovups / vmovupd / vmovdqa /
    /// vmovdqu.
    VexMov(VexOp, VexOp, XmOperand, XmOperand),
    VexRvm(VexOp, Xmm, Xmm, XmOperand),
    VexRvmi(VexOp, Xmm, Xmm, XmOperand, ImmOperand),
    VexRm(VexOp, Xmm, XmOperand),
    VexRmi(VexOp, Xmm, XmOperand, ImmOperand),
    /// `dst, src1, src2, src3`, the last a register: vpblendvb.
    VexRvmr(VexOp, Xmm, Xmm, XmOperand, Xmm),
    /// `dst, src, imm8` of a shift, and its opcode extension (`/digit`).
    VexShiftImm(VexOp, u8, Xmm, Xmm, ImmOperand),
    /// One bit per element of a vector register to a general register.
    VexMovmsk(VexOp, Register, Xmm),
    Vmovd(MovOperand, MovOperand),
    Vpextr(VexOp, RmOperand, Xmm, ImmOperand),
    Vpextrw(RmOperand, Xmm, ImmOperand),
    Vpinsr(VexOp, Xmm, Xmm, RmOperand, ImmOperand),
    Vextracti128(VexOp, XmOperand, Xmm, ImmOperand),
    Vcvtsi2sdq(Xmm, Xmm, RmOperand),
    Vcvttsd2siq(Register, XmOperand),
    Vzeroupper,

    Pushq(RmOperand),
    Popq(RmOperand),

    Jmp(Dest),
    Jcc(Cond, Ident),

    Call(Dest),
    Leave,
    Ret,
    Syscall,

    Lzcnt(OperandSize, Register, RmOperand),
    Tzcnt(OperandSize, Register, RmOperand),
    Popcnt(OperandSize, Register, RmOperand),

    Int3,
}

///----------------------------------------------------------------------
///
///  Encoding of a VEX (AVX) instruction other than its operands.
///
///----------------------------------------------------------------------
#[derive(Clone, Copy, Debug)]
pub struct VexOp {
    /// Implied mandatory prefix: 0 = none, 1 = 66, 2 = F3, 3 = F2.
    pub pp: u8,
    /// Opcode map: 1 = 0F, 2 = 0F 38, 3 = 0F 3A.
    pub map: u8,
    /// VEX.W.
    pub w: bool,
    /// VEX.L: xmm (128-bit) or, if true, ymm (256-bit) registers. None
    /// until a register operand has told.
    pub l: Option<bool>,
    pub op: u8,
}

impl VexOp {
    pub const fn new(pp: u8, map: u8, op: u8) -> Self {
        Self {
            pp,
            map,
            w: false,
            l: None,
            op,
        }
    }

    /// VEX.W = 1.
    const fn w1(self) -> Self {
        Self { w: true, ..self }
    }

    /// An instruction that has no 128-bit form.
    const fn ymm(self) -> Self {
        Self {
            l: Some(true),
            ..self
        }
    }
}

///----------------------------------------------------------------------
///
///  Parsers of the packed VEX instructions, one per operand form.
///
///  The registers of an instruction are all xmm or all ymm, and the first
///  one sets VEX.L. An operand written as `xmm` below is always an xmm
///  register.
///
///----------------------------------------------------------------------
impl VexOp {
    fn vreg(&mut self, input: ParseStream) -> Result<Xmm, Error> {
        let ident = input.parse::<Ident>()?;
        let name = ident.to_string();
        let ymm = name.starts_with("ymm");
        if !ymm && !name.starts_with("xmm") {
            return Err(Error::new(
                ident.span(),
                "Expected xmm or ymm register name.",
            ));
        }
        if *self.l.get_or_insert(ymm) != ymm {
            let expected = if ymm { "an xmm" } else { "a ymm" };
            return Err(Error::new(
                ident.span(),
                format!("Expected {expected} register."),
            ));
        }
        Ok(Xmm(parse_vreg(input, &name)?))
    }

    fn vreg_mem(&mut self, input: ParseStream) -> Result<XmOperand, Error> {
        if input.peek(token::Bracket) {
            Ok(XmOperand::Ind(input.parse()?))
        } else {
            Ok(XmOperand::Xmm(self.vreg(input)?.0))
        }
    }

    /// `dst, src`
    fn two_vregs(&mut self, input: ParseStream) -> Result<(Xmm, Xmm), Error> {
        let dst = self.vreg(input)?;
        input.parse::<Token![,]>()?;
        Ok((dst, self.vreg(input)?))
    }

    /// `dst, src/mem;`
    fn rm(mut self, input: ParseStream) -> Result<Inst, Error> {
        let dst = self.vreg(input)?;
        input.parse::<Token![,]>()?;
        let src = self.vreg_mem(input)?;
        input.parse::<Token![;]>()?;
        Ok(Inst::VexRm(self, dst, src))
    }

    /// `dst, src/mem, imm8;`
    fn rmi(mut self, input: ParseStream) -> Result<Inst, Error> {
        let dst = self.vreg(input)?;
        input.parse::<Token![,]>()?;
        let src = self.vreg_mem(input)?;
        Ok(Inst::VexRmi(self, dst, src, last_operand(input)?))
    }

    /// `dst, xmm/mem;`
    fn rm_xmm(mut self, input: ParseStream) -> Result<Inst, Error> {
        let dst = self.vreg(input)?;
        Ok(Inst::VexRm(self, dst, last_operand(input)?))
    }

    /// `dst, src1, src2/mem;`
    fn rvm(mut self, input: ParseStream) -> Result<Inst, Error> {
        let (dst, src1) = self.two_vregs(input)?;
        input.parse::<Token![,]>()?;
        let src2 = self.vreg_mem(input)?;
        input.parse::<Token![;]>()?;
        Ok(Inst::VexRvm(self, dst, src1, src2))
    }

    /// `dst, src1, src2/mem, imm8;`
    fn rvmi(mut self, input: ParseStream) -> Result<Inst, Error> {
        let (dst, src1) = self.two_vregs(input)?;
        input.parse::<Token![,]>()?;
        let src2 = self.vreg_mem(input)?;
        Ok(Inst::VexRvmi(self, dst, src1, src2, last_operand(input)?))
    }

    /// `dst, src1, xmm/mem, imm8;`
    fn rvmi_xmm(mut self, input: ParseStream) -> Result<Inst, Error> {
        let (dst, src1) = self.two_vregs(input)?;
        input.parse::<Token![,]>()?;
        let src2 = input.parse()?;
        Ok(Inst::VexRvmi(self, dst, src1, src2, last_operand(input)?))
    }

    /// `dst, src1, src2/mem, src3;`
    fn rvmr(mut self, input: ParseStream) -> Result<Inst, Error> {
        let (dst, src1) = self.two_vregs(input)?;
        input.parse::<Token![,]>()?;
        let src2 = self.vreg_mem(input)?;
        input.parse::<Token![,]>()?;
        let src3 = self.vreg(input)?;
        input.parse::<Token![;]>()?;
        Ok(Inst::VexRvmr(self, dst, src1, src2, src3))
    }

    /// `dst, src/mem;` with this opcode, or `mem, src;` with `store`.
    fn mov(mut self, store: u8, input: ParseStream) -> Result<Inst, Error> {
        let dst = self.vreg_mem(input)?;
        input.parse::<Token![,]>()?;
        let src = self.vreg_mem(input)?;
        input.parse::<Token![;]>()?;
        Ok(Inst::VexMov(self, Self { op: store, ..self }, dst, src))
    }

    /// `dst, src, xmm/mem;` with this opcode, or what `shift_imm` parses.
    fn shift(mut self, imm_op: u8, digit: u8, input: ParseStream) -> Result<Inst, Error> {
        let (dst, src) = self.two_vregs(input)?;
        if input.peek2(LitInt) || input.peek2(token::Paren) {
            self.op = imm_op;
            Ok(Inst::VexShiftImm(
                self,
                digit,
                dst,
                src,
                last_operand(input)?,
            ))
        } else {
            Ok(Inst::VexRvm(self, dst, src, last_operand(input)?))
        }
    }

    /// `dst, src, imm8;`
    fn shift_imm(mut self, digit: u8, input: ParseStream) -> Result<Inst, Error> {
        let (dst, src) = self.two_vregs(input)?;
        Ok(Inst::VexShiftImm(
            self,
            digit,
            dst,
            src,
            last_operand(input)?,
        ))
    }

    /// `r32, src;`
    fn movmsk(mut self, input: ParseStream) -> Result<Inst, Error> {
        let dst = input.parse()?;
        input.parse::<Token![,]>()?;
        let src = self.vreg(input)?;
        input.parse::<Token![;]>()?;
        Ok(Inst::VexMovmsk(self, dst, src))
    }

    /// `reg/mem, xmm, imm8;`
    fn extract(self, input: ParseStream) -> Result<Inst, Error> {
        let dst = input.parse()?;
        input.parse::<Token![,]>()?;
        let src = input.parse()?;
        Ok(Inst::Vpextr(self, dst, src, last_operand(input)?))
    }

    /// `xmm, xmm, reg/mem, imm8;`
    fn insert(self, input: ParseStream) -> Result<Inst, Error> {
        let dst = input.parse()?;
        input.parse::<Token![,]>()?;
        let src1 = input.parse()?;
        input.parse::<Token![,]>()?;
        let src2 = input.parse()?;
        Ok(Inst::Vpinsr(self, dst, src1, src2, last_operand(input)?))
    }
}

/// `, operand;`
fn last_operand<T: Parse>(input: ParseStream) -> Result<T, Error> {
    input.parse::<Token![,]>()?;
    let operand = input.parse()?;
    input.parse::<Token![;]>()?;
    Ok(operand)
}

///----------------------------------------------------------------------
///
///  Operand size.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug, PartialEq)]
pub enum OperandSize {
    QWORD = 8,
    DWORD = 4,
    WORD = 2,
    BYTE = 1,
}

///----------------------------------------------------------------------
///
///  Comparison kinds.
///
///----------------------------------------------------------------------
#[derive(Debug, Clone, Copy)]
pub enum Cond {
    O = 0,
    No = 1,
    B = 2,
    Ae = 3,
    Eq = 4,
    Ne = 5,
    Be = 6,
    A = 7,
    S = 8,
    Ns = 9,
    P = 10,
    Np = 11,
    Lt = 12,
    Ge = 13,
    Le = 14,
    Gt = 15,
}

impl Cond {
    pub fn from(s: &str) -> Option<Self> {
        let cond = match s {
            "o" => Cond::O,
            "no" => Cond::No,
            "b" => Cond::B,
            "c" => Cond::B,
            "nae" => Cond::B,
            "ae" => Cond::Ae,
            "nc" => Cond::Ae,
            "eq" => Cond::Eq,
            "e" => Cond::Eq,
            "z" => Cond::Eq,
            "ne" => Cond::Ne,
            "nz" => Cond::Ne,
            "be" => Cond::Be,
            "na" => Cond::Be,
            "a" => Cond::A,
            "nbe" => Cond::A,
            "s" => Cond::S,
            "ns" => Cond::Ns,
            "p" => Cond::P,
            "pe" => Cond::P,
            "np" => Cond::Np,
            "po" => Cond::Np,
            "lt" => Cond::Lt,
            "l" => Cond::Lt,
            "nge" => Cond::Lt,
            "ge" => Cond::Ge,
            "nl" => Cond::Ge,
            "le" => Cond::Le,
            "ng" => Cond::Le,
            "gt" => Cond::Gt,
            "g" => Cond::Gt,
            "nle" => Cond::Gt,
            _ => return None,
        };
        Some(cond)
    }
}

impl Parse for Inst {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        macro_rules! parse_2op_sized {
            ($inst: ident, $size: ident) => (
                {
                    let op1 = input.parse()?;
                    input.parse::<Token![,]>()?;
                    let op2 = input.parse()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::$inst(OperandSize::$size, op1, op2))
                }
            )
        }

        macro_rules! parse_3op {
            ($inst: ident) => (
                {
                    let op1 = input.parse()?;
                    input.parse::<Token![,]>()?;
                    let op2 = input.parse()?;
                    input.parse::<Token![,]>()?;
                    let op3 = input.parse()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::$inst(op1, op2, op3))
                }
            )
        }

        // Scalar: xmm registers only.
        macro_rules! parse_vex {
            ($inst: ident, $pp: expr, $map: expr, $op: expr) => {{
                let op = VexOp::new($pp, $map, $op);
                parse_vex!(@ $inst, op)
            }};
            (@ VexRvm, $op: ident) => {{
                let op1 = input.parse()?;
                input.parse::<Token![,]>()?;
                let op2 = input.parse()?;
                input.parse::<Token![,]>()?;
                let op3 = input.parse()?;
                input.parse::<Token![;]>()?;
                Ok(Inst::VexRvm($op, op1, op2, op3))
            }};
            (@ VexRvmi, $op: ident) => {{
                let op1 = input.parse()?;
                input.parse::<Token![,]>()?;
                let op2 = input.parse()?;
                input.parse::<Token![,]>()?;
                let op3 = input.parse()?;
                input.parse::<Token![,]>()?;
                let op4 = input.parse()?;
                input.parse::<Token![;]>()?;
                Ok(Inst::VexRvmi($op, op1, op2, op3, op4))
            }};
            (@ VexRm, $op: ident) => {{
                let op1 = input.parse()?;
                input.parse::<Token![,]>()?;
                let op2 = input.parse()?;
                input.parse::<Token![;]>()?;
                Ok(Inst::VexRm($op, op1, op2))
            }};
        }

        macro_rules! parse_2op {
            ($inst: ident) => (
                {
                    let op1 = input.parse()?;
                    input.parse::<Token![,]>()?;
                    let op2 = input.parse()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::$inst(op1, op2))
                }
            )
        }

        macro_rules! parse_1op {
            ($inst: ident) => (
                {
                    let op = input.parse()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::$inst(op))
                }
            )
        }

        macro_rules! parse_0op {
            ($inst: ident) => (
                {
                    input.parse::<Token![;]>()?;
                    Ok(Inst::$inst)
                }
            )
        }

        macro_rules! parse_jcc {
            ($inst: ident) => (
                {
                    let op = input.parse::<Ident>()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::Jcc(Cond::$inst, op))
                }
            )
        }

        macro_rules! parse_set {
            ($flag: ident) => (
                {
                    let op = input.parse()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::Setcc($flag, op))
                }
            )
        }

        macro_rules! parse_cmov {
            ($size: ident, $flag: ident) => (
                {
                    let op1 = input.parse()?;
                    input.parse::<Token![,]>()?;
                    let op2 = input.parse()?;
                    input.parse::<Token![;]>()?;
                    Ok(Inst::Cmovcc($size, $flag, op1, op2))
                }
            )
        }

        let ident = input.parse::<Ident>()?;
        if input.peek(Token![:]) {
            input.parse::<Token![:]>()?;
            Ok(Inst::Label(ident))
        } else {
            match ident.to_string().as_str() {
                "movq" => parse_2op!(Movq),
                "movl" => parse_2op!(Movl),
                "movw" => parse_2op!(Movw),
                "movb" => parse_2op!(Movb),
                "movsxl" => parse_2op!(Movsxl),
                "movzxw" => parse_2op!(Movzxw),
                "movsxw" => parse_2op!(Movsxw),
                "movzxb" => parse_2op!(Movzxb),
                "movsxb" => parse_2op!(Movsxb),

                "addq" => parse_2op_sized!(Add, QWORD),
                "addl" => parse_2op_sized!(Add, DWORD),
                "addw" => parse_2op_sized!(Add, WORD),
                "addb" => parse_2op_sized!(Add, BYTE),
                "orq" => parse_2op_sized!(Or, QWORD),
                "orl" => parse_2op_sized!(Or, DWORD),
                "orw" => parse_2op_sized!(Or, WORD),
                "orb" => parse_2op_sized!(Or, BYTE),
                "adcq" => parse_2op_sized!(Adc, QWORD),
                "adcl" => parse_2op_sized!(Adc, DWORD),
                "adcw" => parse_2op_sized!(Adc, WORD),
                "adcb" => parse_2op_sized!(Adc, BYTE),
                "sbbq" => parse_2op_sized!(Sbb, QWORD),
                "sbbl" => parse_2op_sized!(Sbb, DWORD),
                "sbbw" => parse_2op_sized!(Sbb, WORD),
                "sbbb" => parse_2op_sized!(Sbb, BYTE),
                "andq" => parse_2op_sized!(And, QWORD),
                "andl" => parse_2op_sized!(And, DWORD),
                "andw" => parse_2op_sized!(And, WORD),
                "andb" => parse_2op_sized!(And, BYTE),
                "subq" => parse_2op_sized!(Sub, QWORD),
                "subl" => parse_2op_sized!(Sub, DWORD),
                "subw" => parse_2op_sized!(Sub, WORD),
                "subb" => parse_2op_sized!(Sub, BYTE),
                "xorq" => parse_2op_sized!(Xor, QWORD),
                "xorl" => parse_2op_sized!(Xor, DWORD),
                "xorw" => parse_2op_sized!(Xor, WORD),
                "xorb" => parse_2op_sized!(Xor, BYTE),
                "cmpq" => parse_2op_sized!(Cmp, QWORD),
                "cmpl" => parse_2op_sized!(Cmp, DWORD),
                "cmpw" => parse_2op_sized!(Cmp, WORD),
                "cmpb" => parse_2op_sized!(Cmp, BYTE),
                "xchgq" => parse_2op_sized!(Xchg, QWORD),
                "xchgl" => parse_2op_sized!(Xchg, DWORD),
                "xchgw" => parse_2op_sized!(Xchg, WORD),
                "xchgb" => parse_2op_sized!(Xchg, BYTE),

                "negq" => parse_1op!(Negq),
                "notq" => parse_1op!(Notq),
                "imul" => parse_2op!(Imul),
                "idiv" => parse_1op!(Idiv),
                "idivq" => parse_1op!(Idiv),
                "idivl" => parse_1op!(Idivl),
                "div" => parse_1op!(Div),
                "divq" => parse_1op!(Div),
                "divl" => parse_1op!(Divl),

                "testq" => parse_2op!(Testq),
                "testb" => parse_2op!(Testb),
                "lea" => parse_2op!(Lea),

                "cqo" => parse_0op!(Cqo),
                "cdq" => parse_0op!(Cdq),
                "int3" => parse_0op!(Int3),

                "shlq" => parse_2op_sized!(Shl, QWORD),
                "shrq" => parse_2op_sized!(Shr, QWORD),
                "salq" => parse_2op_sized!(Sal, QWORD),
                "sarq" => parse_2op_sized!(Sar, QWORD),
                "rolq" => parse_2op_sized!(Rol, QWORD),
                "rorq" => parse_2op_sized!(Ror, QWORD),

                "shll" => parse_2op_sized!(Sal, DWORD),
                "shrl" => parse_2op_sized!(Shr, DWORD),
                "sall" => parse_2op_sized!(Sal, DWORD),
                "sarl" => parse_2op_sized!(Sar, DWORD),
                "roll" => parse_2op_sized!(Rol, DWORD),
                "rorl" => parse_2op_sized!(Ror, DWORD),

                "movsd" => parse_2op!(Movsd),
                "movups" => parse_2op!(Movups),
                "addsd" => parse_2op!(Addsd),
                "subsd" => parse_2op!(Subsd),
                "mulsd" => parse_2op!(Mulsd),
                "divsd" => parse_2op!(Divsd),
                "minsd" => parse_2op!(Minsd),
                "maxsd" => parse_2op!(Maxsd),
                "xorps" => parse_2op!(Xorps),
                "ucomisd" => parse_2op!(UComIsd),

                "andpd" => parse_2op!(Andpd),
                "xorpd" => parse_2op!(Xorpd),
                "roundpd" => parse_3op!(Roundpd),
                "cvtsi2sdq" => parse_2op!(Cvtsi2sdq),
                "cvttsd2siq" => parse_2op!(Cvttsd2siq),
                "sqrtpd" => parse_2op!(Sqrtpd),
                "sqrtsd" => parse_2op!(Sqrtsd),

                "vmovq" => parse_2op!(Vmovq),
                "vmovsd" => parse_2op!(Vmovsd),
                // load form, store form
                "vmovaps" => VexOp::new(0, 1, 0x28).mov(0x29, input),
                "vmovapd" => VexOp::new(1, 1, 0x28).mov(0x29, input),
                "vmovups" => VexOp::new(0, 1, 0x10).mov(0x11, input),
                "vmovupd" => VexOp::new(1, 1, 0x10).mov(0x11, input),

                "vaddsd" => parse_vex!(VexRvm, 3, 1, 0x58),
                "vsubsd" => parse_vex!(VexRvm, 3, 1, 0x5c),
                "vmulsd" => parse_vex!(VexRvm, 3, 1, 0x59),
                "vdivsd" => parse_vex!(VexRvm, 3, 1, 0x5e),
                "vminsd" => parse_vex!(VexRvm, 3, 1, 0x5d),
                "vmaxsd" => parse_vex!(VexRvm, 3, 1, 0x5f),
                "vsqrtsd" => parse_vex!(VexRvm, 3, 1, 0x51),
                "vaddpd" => VexOp::new(1, 1, 0x58).rvm(input),
                "vsubpd" => VexOp::new(1, 1, 0x5c).rvm(input),
                "vmulpd" => VexOp::new(1, 1, 0x59).rvm(input),
                "vdivpd" => VexOp::new(1, 1, 0x5e).rvm(input),
                "vandpd" => VexOp::new(1, 1, 0x54).rvm(input),
                "vandnpd" => VexOp::new(1, 1, 0x55).rvm(input),
                "vorpd" => VexOp::new(1, 1, 0x56).rvm(input),
                "vxorpd" => VexOp::new(1, 1, 0x57).rvm(input),
                "vandps" => VexOp::new(0, 1, 0x54).rvm(input),
                "vorps" => VexOp::new(0, 1, 0x56).rvm(input),
                "vxorps" => VexOp::new(0, 1, 0x57).rvm(input),
                "vroundsd" => parse_vex!(VexRvmi, 1, 3, 0x0b),
                "vucomisd" => parse_vex!(VexRm, 1, 1, 0x2e),
                "vcomisd" => parse_vex!(VexRm, 1, 1, 0x2f),
                "vsqrtpd" => VexOp::new(1, 1, 0x51).rm(input),
                "vroundpd" => VexOp::new(1, 3, 0x09).rmi(input),
                "vmovmskps" => VexOp::new(0, 1, 0x50).movmsk(input),
                "vmovmskpd" => VexOp::new(1, 1, 0x50).movmsk(input),
                "vcvtsi2sdq" => parse_3op!(Vcvtsi2sdq),
                "vcvttsd2siq" => parse_2op!(Vcvttsd2siq),
                "vzeroupper" => parse_0op!(Vzeroupper),

                // Packed integer: moves, and to / from a general register.
                "vmovdqa" => VexOp::new(1, 1, 0x6f).mov(0x7f, input),
                "vmovdqu" => VexOp::new(2, 1, 0x6f).mov(0x7f, input),
                "vmovd" => parse_2op!(Vmovd),
                "vpmovmskb" => VexOp::new(1, 1, 0xd7).movmsk(input),
                "vpextrb" => VexOp::new(1, 3, 0x14).extract(input),
                "vpextrw" => parse_3op!(Vpextrw),
                "vpextrd" => VexOp::new(1, 3, 0x16).extract(input),
                "vpextrq" => VexOp::new(1, 3, 0x16).w1().extract(input),
                "vpinsrb" => VexOp::new(1, 3, 0x20).insert(input),
                "vpinsrw" => VexOp::new(1, 1, 0xc4).insert(input),
                "vpinsrd" => VexOp::new(1, 3, 0x22).insert(input),
                "vpinsrq" => VexOp::new(1, 3, 0x22).w1().insert(input),

                // logic, comparison
                "vpand" => VexOp::new(1, 1, 0xdb).rvm(input),
                "vpandn" => VexOp::new(1, 1, 0xdf).rvm(input),
                "vpor" => VexOp::new(1, 1, 0xeb).rvm(input),
                "vpxor" => VexOp::new(1, 1, 0xef).rvm(input),
                "vptest" => VexOp::new(1, 2, 0x17).rm(input),
                "vpcmpeqb" => VexOp::new(1, 1, 0x74).rvm(input),
                "vpcmpeqw" => VexOp::new(1, 1, 0x75).rvm(input),
                "vpcmpeqd" => VexOp::new(1, 1, 0x76).rvm(input),
                "vpcmpeqq" => VexOp::new(1, 2, 0x29).rvm(input),
                "vpcmpgtb" => VexOp::new(1, 1, 0x64).rvm(input),
                "vpcmpgtw" => VexOp::new(1, 1, 0x65).rvm(input),
                "vpcmpgtd" => VexOp::new(1, 1, 0x66).rvm(input),
                "vpcmpgtq" => VexOp::new(1, 2, 0x37).rvm(input),

                // arithmetic
                "vpaddb" => VexOp::new(1, 1, 0xfc).rvm(input),
                "vpaddw" => VexOp::new(1, 1, 0xfd).rvm(input),
                "vpaddd" => VexOp::new(1, 1, 0xfe).rvm(input),
                "vpaddq" => VexOp::new(1, 1, 0xd4).rvm(input),
                "vpaddsb" => VexOp::new(1, 1, 0xec).rvm(input),
                "vpaddsw" => VexOp::new(1, 1, 0xed).rvm(input),
                "vpaddusb" => VexOp::new(1, 1, 0xdc).rvm(input),
                "vpaddusw" => VexOp::new(1, 1, 0xdd).rvm(input),
                "vpsubb" => VexOp::new(1, 1, 0xf8).rvm(input),
                "vpsubw" => VexOp::new(1, 1, 0xf9).rvm(input),
                "vpsubd" => VexOp::new(1, 1, 0xfa).rvm(input),
                "vpsubq" => VexOp::new(1, 1, 0xfb).rvm(input),
                "vpsubsb" => VexOp::new(1, 1, 0xe8).rvm(input),
                "vpsubsw" => VexOp::new(1, 1, 0xe9).rvm(input),
                "vpsubusb" => VexOp::new(1, 1, 0xd8).rvm(input),
                "vpsubusw" => VexOp::new(1, 1, 0xd9).rvm(input),
                "vpminub" => VexOp::new(1, 1, 0xda).rvm(input),
                "vpminuw" => VexOp::new(1, 2, 0x3a).rvm(input),
                "vpminud" => VexOp::new(1, 2, 0x3b).rvm(input),
                "vpminsb" => VexOp::new(1, 2, 0x38).rvm(input),
                "vpminsw" => VexOp::new(1, 1, 0xea).rvm(input),
                "vpminsd" => VexOp::new(1, 2, 0x39).rvm(input),
                "vpmaxub" => VexOp::new(1, 1, 0xde).rvm(input),
                "vpmaxuw" => VexOp::new(1, 2, 0x3e).rvm(input),
                "vpmaxud" => VexOp::new(1, 2, 0x3f).rvm(input),
                "vpmaxsb" => VexOp::new(1, 2, 0x3c).rvm(input),
                "vpmaxsw" => VexOp::new(1, 1, 0xee).rvm(input),
                "vpmaxsd" => VexOp::new(1, 2, 0x3d).rvm(input),
                "vpavgb" => VexOp::new(1, 1, 0xe0).rvm(input),
                "vpavgw" => VexOp::new(1, 1, 0xe3).rvm(input),
                "vpabsb" => VexOp::new(1, 2, 0x1c).rm(input),
                "vpabsw" => VexOp::new(1, 2, 0x1d).rm(input),
                "vpabsd" => VexOp::new(1, 2, 0x1e).rm(input),
                "vpmullw" => VexOp::new(1, 1, 0xd5).rvm(input),
                "vpmulld" => VexOp::new(1, 2, 0x40).rvm(input),
                "vpmulhw" => VexOp::new(1, 1, 0xe5).rvm(input),
                "vpmulhuw" => VexOp::new(1, 1, 0xe4).rvm(input),
                "vpmuludq" => VexOp::new(1, 1, 0xf4).rvm(input),
                "vpmaddwd" => VexOp::new(1, 1, 0xf5).rvm(input),
                "vpmaddubsw" => VexOp::new(1, 2, 0x04).rvm(input),
                "vpsadbw" => VexOp::new(1, 1, 0xf6).rvm(input),

                // shifts
                "vpsllw" => VexOp::new(1, 1, 0xf1).shift(0x71, 6, input),
                "vpslld" => VexOp::new(1, 1, 0xf2).shift(0x72, 6, input),
                "vpsllq" => VexOp::new(1, 1, 0xf3).shift(0x73, 6, input),
                "vpsrlw" => VexOp::new(1, 1, 0xd1).shift(0x71, 2, input),
                "vpsrld" => VexOp::new(1, 1, 0xd2).shift(0x72, 2, input),
                "vpsrlq" => VexOp::new(1, 1, 0xd3).shift(0x73, 2, input),
                "vpsraw" => VexOp::new(1, 1, 0xe1).shift(0x71, 4, input),
                "vpsrad" => VexOp::new(1, 1, 0xe2).shift(0x72, 4, input),
                "vpslldq" => VexOp::new(1, 1, 0x73).shift_imm(7, input),
                "vpsrldq" => VexOp::new(1, 1, 0x73).shift_imm(3, input),
                "vpsllvd" => VexOp::new(1, 2, 0x47).rvm(input),
                "vpsllvq" => VexOp::new(1, 2, 0x47).w1().rvm(input),
                "vpsrlvd" => VexOp::new(1, 2, 0x45).rvm(input),
                "vpsrlvq" => VexOp::new(1, 2, 0x45).w1().rvm(input),
                "vpsravd" => VexOp::new(1, 2, 0x46).rvm(input),

                // shuffle, blend, pack
                "vpshufb" => VexOp::new(1, 2, 0x00).rvm(input),
                "vpshufd" => VexOp::new(1, 1, 0x70).rmi(input),
                "vpshufhw" => VexOp::new(2, 1, 0x70).rmi(input),
                "vpshuflw" => VexOp::new(3, 1, 0x70).rmi(input),
                "vpalignr" => VexOp::new(1, 3, 0x0f).rvmi(input),
                "vpblendw" => VexOp::new(1, 3, 0x0e).rvmi(input),
                "vpblendd" => VexOp::new(1, 3, 0x02).rvmi(input),
                "vpblendvb" => VexOp::new(1, 3, 0x4c).rvmr(input),
                "vpunpcklbw" => VexOp::new(1, 1, 0x60).rvm(input),
                "vpunpcklwd" => VexOp::new(1, 1, 0x61).rvm(input),
                "vpunpckldq" => VexOp::new(1, 1, 0x62).rvm(input),
                "vpunpcklqdq" => VexOp::new(1, 1, 0x6c).rvm(input),
                "vpunpckhbw" => VexOp::new(1, 1, 0x68).rvm(input),
                "vpunpckhwd" => VexOp::new(1, 1, 0x69).rvm(input),
                "vpunpckhdq" => VexOp::new(1, 1, 0x6a).rvm(input),
                "vpunpckhqdq" => VexOp::new(1, 1, 0x6d).rvm(input),
                "vpacksswb" => VexOp::new(1, 1, 0x63).rvm(input),
                "vpackssdw" => VexOp::new(1, 1, 0x6b).rvm(input),
                "vpackuswb" => VexOp::new(1, 1, 0x67).rvm(input),
                "vpackusdw" => VexOp::new(1, 2, 0x2b).rvm(input),

                // widening moves and broadcasts of an xmm register or memory
                "vpmovsxbw" => VexOp::new(1, 2, 0x20).rm_xmm(input),
                "vpmovsxbd" => VexOp::new(1, 2, 0x21).rm_xmm(input),
                "vpmovsxbq" => VexOp::new(1, 2, 0x22).rm_xmm(input),
                "vpmovsxwd" => VexOp::new(1, 2, 0x23).rm_xmm(input),
                "vpmovsxwq" => VexOp::new(1, 2, 0x24).rm_xmm(input),
                "vpmovsxdq" => VexOp::new(1, 2, 0x25).rm_xmm(input),
                "vpmovzxbw" => VexOp::new(1, 2, 0x30).rm_xmm(input),
                "vpmovzxbd" => VexOp::new(1, 2, 0x31).rm_xmm(input),
                "vpmovzxbq" => VexOp::new(1, 2, 0x32).rm_xmm(input),
                "vpmovzxwd" => VexOp::new(1, 2, 0x33).rm_xmm(input),
                "vpmovzxwq" => VexOp::new(1, 2, 0x34).rm_xmm(input),
                "vpmovzxdq" => VexOp::new(1, 2, 0x35).rm_xmm(input),
                "vpbroadcastb" => VexOp::new(1, 2, 0x78).rm_xmm(input),
                "vpbroadcastw" => VexOp::new(1, 2, 0x79).rm_xmm(input),
                "vpbroadcastd" => VexOp::new(1, 2, 0x58).rm_xmm(input),
                "vpbroadcastq" => VexOp::new(1, 2, 0x59).rm_xmm(input),

                // across the 128-bit lanes: ymm only
                "vpermd" => VexOp::new(1, 2, 0x36).ymm().rvm(input),
                "vpermq" => VexOp::new(1, 3, 0x00).w1().ymm().rmi(input),
                "vperm2i128" => VexOp::new(1, 3, 0x46).ymm().rvmi(input),
                "vinserti128" => VexOp::new(1, 3, 0x38).ymm().rvmi_xmm(input),
                "vextracti128" => {
                    let op1 = input.parse()?;
                    input.parse::<Token![,]>()?;
                    let mut op = VexOp::new(1, 3, 0x39).ymm();
                    let op2 = op.vreg(input)?;
                    Ok(Inst::Vextracti128(op, op1, op2, last_operand(input)?))
                }
                "vbroadcasti128" => {
                    let mut op = VexOp::new(1, 2, 0x5a).ymm();
                    let op1 = op.vreg(input)?;
                    Ok(Inst::VexRm(op, op1, XmOperand::Ind(last_operand(input)?)))
                }

                "pushq" => parse_1op!(Pushq),
                "popq" => parse_1op!(Popq),
                "call" => parse_1op!(Call),
                "ret" => parse_0op!(Ret),
                "jmp" => parse_1op!(Jmp),

                "jo" => parse_jcc!(O),
                "jno" => parse_jcc!(No),
                "jb" => parse_jcc!(B),
                "jc" => parse_jcc!(B),
                "jnae" => parse_jcc!(B),
                "jae" => parse_jcc!(Ae),
                "jnc" => parse_jcc!(Ae),
                "jeq" => parse_jcc!(Eq),
                "je" => parse_jcc!(Eq),
                "jz" => parse_jcc!(Eq),
                "jne" => parse_jcc!(Ne),
                "jnz" => parse_jcc!(Ne),
                "jbe" => parse_jcc!(Be),
                "jna" => parse_jcc!(Be),
                "ja" => parse_jcc!(A),
                "jnbe" => parse_jcc!(A),
                "js" => parse_jcc!(S),
                "jns" => parse_jcc!(Ns),
                "jp" => parse_jcc!(P),
                "jpe" => parse_jcc!(P),
                "jnp" => parse_jcc!(Np),
                "jpo" => parse_jcc!(Np),
                "jlt" => parse_jcc!(Lt),
                "jnge" => parse_jcc!(Lt),
                "jge" => parse_jcc!(Ge),
                "jnl" => parse_jcc!(Ge),
                "jle" => parse_jcc!(Le),
                "jng" => parse_jcc!(Le),
                "jgt" => parse_jcc!(Gt),
                "jnle" => parse_jcc!(Gt),

                "syscall" => parse_0op!(Syscall),
                "leave" => parse_0op!(Leave),

                "lzcntq" => parse_2op_sized!(Lzcnt, QWORD),
                "tzcntq" => parse_2op_sized!(Tzcnt, QWORD),
                "popcntq" => parse_2op_sized!(Popcnt, QWORD),
                "lzcntl" => parse_2op_sized!(Lzcnt, DWORD),
                "tzcntl" => parse_2op_sized!(Tzcnt, DWORD),
                "popcntl" => parse_2op_sized!(Popcnt, DWORD),

                "dq" => {
                    if input.peek(LitFloat) {
                        let f = input.parse::<LitFloat>()?.base10_parse()?;
                        input.parse::<Token![;]>()?;
                        Ok(Inst::F64(f))
                    } else if input.peek(LitInt) {
                        let i = input.parse::<LitInt>()?.base10_parse()?;
                        input.parse::<Token![;]>()?;
                        Ok(Inst::I64(i))
                    } else {
                        Err(input.error("unimplemented literal."))
                    }
                }

                s if s.starts_with("cmov") => {
                    let width = match s.as_bytes()[s.len() - 1] {
                        b'q' => OperandSize::QWORD,
                        b'l' => OperandSize::DWORD,
                        b'w' => OperandSize::WORD,
                        _ => {
                            return Err(Error::new(
                                ident.span(),
                                "illegal cmov operand size suffix.",
                            ))
                        }
                    };
                    if 5 >= s.len() {
                        return Err(Error::new(ident.span(), "illegal cmov condition."));
                    }
                    let cond = match Cond::from(&s[4..s.len() - 1]) {
                        Some(cond) => cond,
                        None => return Err(Error::new(ident.span(), "illegal cmov condition.")),
                    };
                    parse_cmov!(width, cond)
                }

                s if s.starts_with("set") => {
                    if 3 >= s.len() {
                        return Err(Error::new(ident.span(), "illegal setcc condition."));
                    }
                    let cond = match Cond::from(&s[3..]) {
                        Some(cond) => cond,
                        None => return Err(Error::new(ident.span(), "illegal setcc condition.")),
                    };
                    parse_set!(cond)
                }

                _ => Err(Error::new(ident.span(), "unimplemented instruction.")),
            }
        }
    }
}

///----------------------------------------------------------------------
///
///  General register / memory reference.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub enum RmOperand {
    Reg(Register),
    Ind(IndAddr),
}

impl Parse for RmOperand {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        if input.peek(Ident) {
            // e.g. "rax"
            let reg = input.parse::<Register>()?;
            Ok(Self::reg(reg))
        } else if input.peek(token::Bracket) {
            // e.g. "[rax + 4]", "[rax - (4)]"
            Ok(Self::Ind(input.parse::<IndAddr>()?))
        } else {
            Err(input.error("Expected register name or memory reference."))
        }
    }
}

impl std::fmt::Display for RmOperand {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Reg(reg) => write!(f, "{}", reg),
            Self::Ind(ind) => write!(f, "{}", ind),
        }
    }
}

impl ToTokens for RmOperand {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let ts = match self {
            Self::Reg(ts) => quote!(Rm::reg(#ts)),
            Self::Ind(ind) => quote!(#ind),
        };
        tokens.extend(ts);
    }
}

impl RmOperand {
    pub fn reg(reg: Register) -> Self {
        Self::Reg(reg)
    }
}

///----------------------------------------------------------------------
///
///  General register / memory reference / immediate Operands.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub enum RmiOperand {
    Imm(TokenStream),
    Reg(Register),
    Ind(IndAddr),
}

impl Parse for RmiOperand {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        if input.peek(Ident) {
            let ident = input.parse::<Ident>()?;
            // e.g. "rax"
            let reg = Register::parse_register(input, ident.to_string())?;
            Ok(RmiOperand::reg(reg))
        } else if input.peek(LitInt) && is_single(input) {
            // e.g. "42"
            let imm = input.parse::<LitInt>()?;
            Ok(RmiOperand::Imm(imm.to_token_stream()))
        } else if input.peek(token::Bracket) {
            // e.g. "[rax + 4]", "[rax - (4)]"
            Ok(RmiOperand::Ind(input.parse::<IndAddr>()?))
        } else if input.peek(token::Paren) {
            // e.g. "(42)"
            let gr = input.parse::<Group>()?;
            Ok(RmiOperand::Imm(gr.stream()))
        } else {
            Err(input.error("Expected register name, integer literal, memory reference, or Rust expression with parenthesis."))
        }
    }
}

impl std::fmt::Display for RmiOperand {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RmiOperand::Imm(i) => write!(f, "{}", i),
            RmiOperand::Reg(reg) => write!(f, "{}", reg),
            RmiOperand::Ind(ind) => write!(f, "{}", ind),
        }
    }
}

impl ToTokens for RmiOperand {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let ts = match self {
            RmiOperand::Imm(..) => unreachable!("immediate"),
            RmiOperand::Reg(ts) => quote!(Rm::reg(#ts)),
            RmiOperand::Ind(ind) => quote!(#ind),
        };
        tokens.extend(ts);
    }
}

impl RmiOperand {
    pub fn reg(reg: Register) -> Self {
        Self::Reg(reg)
    }
}

///----------------------------------------------------------------------
///
///  General register / immediate Operands.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub enum RiOperand {
    Imm(TokenStream),
    Reg(Register),
}

impl Parse for RiOperand {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        if input.peek(Ident) {
            // e.g. "rax"
            let reg = input.parse::<Register>()?;
            Ok(RiOperand::reg(reg))
        } else if input.peek(LitInt) && is_single(input) {
            // e.g. "42"
            let imm = input.parse::<LitInt>()?;
            Ok(RiOperand::imm(imm))
        } else if input.peek(token::Paren) {
            // e.g. "(42)"
            let gr = input.parse::<Group>()?;
            Ok(RiOperand::Imm(gr.stream()))
        } else {
            Err(input.error("Expected register name, integer literal, memory reference, or Rust expression with parenthesis."))
        }
    }
}

impl std::fmt::Display for RiOperand {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RiOperand::Imm(i) => write!(f, "{}", i),
            RiOperand::Reg(reg) => write!(f, "{}", reg),
        }
    }
}

impl ToTokens for RiOperand {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let ts = match self {
            RiOperand::Imm(_) => unreachable!("immediate"),
            RiOperand::Reg(ts) => quote!(Rm::reg(#ts)),
        };
        tokens.extend(ts);
    }
}

impl RiOperand {
    pub fn reg(reg: Register) -> Self {
        Self::Reg(reg)
    }

    pub fn imm(imm: impl ToTokens) -> Self {
        Self::Imm(quote! { #imm })
    }
}

///----------------------------------------------------------------------
///
///  Immediate Operands.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub struct ImmOperand(pub TokenStream);

impl Parse for ImmOperand {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        if input.peek(LitInt) && is_single(input) {
            // e.g. "42"
            let imm = input.parse::<LitInt>()?;
            Ok(ImmOperand::new(imm))
        } else if input.peek(token::Paren) {
            // e.g. "(42)"
            let gr = input.parse::<Group>()?;
            Ok(ImmOperand(gr.stream()))
        } else {
            Err(input.error("Expected integer literal or Rust expression with parenthesis."))
        }
    }
}

impl std::fmt::Display for ImmOperand {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ImmOperand(i) => write!(f, "{}", i),
        }
    }
}

impl ImmOperand {
    pub fn new(imm: impl ToTokens) -> Self {
        Self(quote! { #imm })
    }
}

///----------------------------------------------------------------------
///
///  Floating pointer register(xmm) / memory reference Operands.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub enum XmOperand {
    Xmm(TokenStream),
    Ind(IndAddr),
}

impl Parse for XmOperand {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        if input.peek(Ident) {
            let reg = input.parse::<Ident>()?.to_string();
            if reg.starts_with("xmm") {
                Ok(Self::Xmm(parse_vreg(input, &reg)?))
            } else {
                Err(input.error("Expected xmm register name or memory reference."))
            }
        } else if input.peek(token::Bracket) {
            Ok(Self::Ind(input.parse::<IndAddr>()?))
        } else {
            Err(input.error("Expected xmm register name or memory reference."))
        }
    }
}

impl std::fmt::Display for XmOperand {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Xmm(reg) => write!(f, "xmm({})", reg),
            Self::Ind(ind) => write!(f, "{}", ind),
        }
    }
}

impl ToTokens for XmOperand {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let ts = match self {
            Self::Xmm(ts) => quote!(Rm::reg(Reg::from(#ts))),
            Self::Ind(ind) => quote!(#ind),
        };
        tokens.extend(ts);
    }
}

///----------------------------------------------------------------------
///
///  General register / Xmm register / memory reference / immediate Operands.
///
///----------------------------------------------------------------------
#[derive(Clone, Debug)]
pub enum MovOperand {
    Imm(TokenStream, Option<OperandSize>),
    Reg(Register),
    Xmm(TokenStream),
    Ind(IndAddr),
}

impl Parse for MovOperand {
    fn parse(input: ParseStream) -> Result<Self, Error> {
        if input.peek(Ident) {
            let ident = input.parse::<Ident>()?.to_string();
            if ident == "qword" {
                let imm = input.parse::<Immediate>()?;
                Ok(Self::Imm(imm.0, Some(OperandSize::QWORD)))
            } else if ident.starts_with("xmm") {
                Ok(Self::Xmm(parse_vreg(input, &ident)?))
            } else {
                Ok(Self::reg(Register::parse_register(input, ident)?))
            }
        } else if input.peek(LitInt) && is_single(input) {
            // e.g. "42"
            let imm = input.parse::<LitInt>()?;
            Ok(Self::Imm(imm.to_token_stream(), None))
        } else if input.peek(token::Bracket) {
            // e.g. "[rax + 4]", "[rax - (4)]"
            Ok(Self::Ind(input.parse::<IndAddr>()?))
        } else if input.peek(token::Paren) {
            // e.g. "(42)"
            let gr = input.parse::<Group>()?;
            Ok(Self::Imm(gr.stream(), None))
        } else {
            Err(input.error("Expected register name, integer literal, memory reference, or Rust expression with parenthesis."))
        }
    }
}

impl std::fmt::Display for MovOperand {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Imm(i, size) => match size {
                Some(size) => write!(f, "{}:{:?}", i, size),
                None => write!(f, "{}", i),
            },
            Self::Reg(reg) => write!(f, "{}", reg),
            Self::Xmm(reg) => write!(f, "xmm({})", reg),
            Self::Ind(ind) => write!(f, "{}", ind),
        }
    }
}

impl ToTokens for MovOperand {
    fn to_tokens(&self, tokens: &mut TokenStream) {
        let ts = match self {
            Self::Imm(..) => unreachable!("immediate"),
            Self::Reg(r) => quote!(Rm::reg(#r)),
            Self::Xmm(ts) => quote!(Rm::reg(Reg::from(#ts))),
            Self::Ind(ind) => quote!(#ind),
        };
        tokens.extend(ts);
    }
}

impl MovOperand {
    pub fn reg(reg: Register) -> Self {
        Self::Reg(reg)
    }
}

#[cfg(test)]
mod tests {
    use super::Inst;

    fn error(stmt: &str) -> String {
        syn::parse_str::<Inst>(stmt).unwrap_err().to_string()
    }

    /// The registers of a packed instruction are all xmm or all ymm, but
    /// for the operands that are xmm registers in either form.
    #[test]
    fn vector_register_widths() {
        for stmt in [
            "vpand xmm0, xmm1, xmm2;",
            "vpand ymm0, ymm1, ymm(n + 2);",
            "vpand ymm0, ymm1, [rax];",
            "vmovdqu [rax], ymm0;",
            "vpsllw ymm0, ymm1, xmm2;",
            "vpsllw ymm0, ymm1, 3;",
            "vpbroadcastb ymm0, xmm1;",
            "vpmovmskb rax, ymm1;",
            "vextracti128 xmm0, ymm1, 1;",
        ] {
            assert!(syn::parse_str::<Inst>(stmt).is_ok(), "{stmt}");
        }

        let (xmm, ymm) = ("Expected an xmm register.", "Expected a ymm register.");
        assert_eq!(ymm, error("vpand ymm0, xmm1, ymm2;"));
        assert_eq!(ymm, error("vpand ymm0, ymm1, xmm2;"));
        assert_eq!(xmm, error("vpand xmm0, xmm1, ymm2;"));
        assert_eq!(xmm, error("vmovdqu xmm0, ymm1;"));
        assert_eq!(xmm, error("vpblendvb xmm0, xmm1, [rax], ymm2;"));
        // There is no 128-bit form.
        assert_eq!(ymm, error("vpermq xmm0, xmm1, 0;"));
        assert_eq!(ymm, error("vextracti128 xmm0, xmm1, 1;"));
        // An xmm register in either form, a scalar and a legacy instruction.
        for stmt in [
            "vpsllw ymm0, ymm1, ymm2;",
            "vpbroadcastb ymm0, ymm1;",
            "vaddsd ymm0, ymm1, ymm2;",
            "addsd ymm0, ymm1;",
        ] {
            let err = error(stmt);
            assert!(
                err.starts_with("Expected xmm register name"),
                "{stmt} {err}"
            );
        }
    }
}
