use monoasm::*;
use monoasm_macro::monoasm;

// `vex_cases!`: every AVX statement with the bytes GNU as assembles it to.
include!("vex_cases.rs");

/// Each AVX statement encodes to exactly the bytes GNU as emits: the two-
/// and three-byte VEX forms, every register (with and without the inverted
/// R / X / B / vvvv extension bits), and every addressing mode (SIB for
/// rsp / r12, a forced disp8 for rbp / r13, scaled index, disp32).
#[test]
fn vex_encodings_match_gnu_as() {
    let mut jit: JitMemory = JitMemory::new();
    let mut cases = vec![];
    macro_rules! check {
        ({$($inst:tt)*}, [$($b:expr),*]) => {{
            let begin = jit.label();
            let end = jit.label();
            monoasm!(&mut jit,
                begin:
                    $($inst)*;
                end:
            );
            cases.push((stringify!($($inst)*), begin, end, vec![$($b as u8),*]));
        }};
    }
    vex_cases!(check);
    jit.finalize();
    let mut failed = 0;
    for (name, begin, end, expected) in &cases {
        let begin = jit.get_label_address(begin);
        let end = jit.get_label_address(end);
        let len = (end - begin) as usize;
        // SAFETY: `begin..end` is the finalized code of this one statement.
        let actual = unsafe { std::slice::from_raw_parts(begin.as_ptr(), len) };
        if actual != expected.as_slice() {
            eprintln!("{name}: expected {expected:02x?}, got {actual:02x?}");
            failed += 1;
        }
    }
    assert_eq!(0, failed, "{failed} of {} encodings differ", cases.len());
}

/// The three-operand forms compute `dst = src1 op src2` without touching
/// either source, from registers and from memory.
#[test]
fn vex_scalar_double_arithmetic() {
    let mut jit: JitMemory = JitMemory::new();
    let add = jit.label();
    let sub = jit.label();
    let mul = jit.label();
    let div = jit.label();
    let mem = jit.label();
    let data = jit.data(16);
    monoasm!(&mut jit,
    add:
        vaddsd xmm2, xmm0, xmm1;
        vmovaps xmm0, xmm2;
        ret;
    sub:
        // xmm0 - xmm1, through a high register as the destination.
        vsubsd xmm12, xmm0, xmm1;
        vmovq xmm0, xmm12;
        ret;
    mul:
        vmulsd xmm0, xmm0, xmm1;
        ret;
    div:
        vmovapd xmm9, xmm1;
        vdivsd xmm0, xmm0, xmm9;
        ret;
    mem:
        // (xmm0 + [data]) where [data] = xmm1, via a rip-relative operand.
        lea rax, [rip + data];
        vmovsd [rax + 8], xmm1;
        vmovq xmm3, [rax + 8];
        vmovq [rip + data], xmm3;
        vaddsd xmm0, xmm0, [rip + data];
        ret;
    );
    jit.finalize();
    let mut f = |l| jit.get_label_addr2::<f64, f64, f64>(&l);
    assert_eq!(3.5, f(add)(1.25, 2.25));
    assert_eq!(-1.0, f(sub)(1.25, 2.25));
    assert_eq!(2.8125, f(mul)(1.25, 2.25));
    assert_eq!(0.5, f(div)(1.25, 2.5));
    assert_eq!(3.5, f(mem)(1.25, 2.25));
}

/// Conversions, comparison flags, sqrt / round and the GPR <-> xmm moves.
#[test]
fn vex_conversions_and_compare() {
    let mut jit: JitMemory = JitMemory::new();
    let i2f = jit.label();
    let f2i = jit.label();
    let below = jit.label();
    let sqrt = jit.label();
    let floor = jit.label();
    let neg = jit.label();
    let sign = jit.data(16);
    monoasm!(&mut jit,
    i2f:
        // rdi -> f64, with a source register other than the destination.
        vxorps xmm7, xmm7, xmm7;
        vcvtsi2sdq xmm0, xmm7, rdi;
        ret;
    f2i:
        vmovq r10, xmm0;
        vmovq xmm11, r10;
        vcvttsd2siq rax, xmm11;
        ret;
    below:
        // 1 if xmm0 < xmm1 (and neither is NaN), else 0.
        xorl rax, rax;
        vucomisd xmm1, xmm0;
        seta rax;
        ret;
    sqrt:
        vsqrtsd xmm0, xmm0, xmm0;
        ret;
    floor:
        vroundsd xmm0, xmm0, xmm0, 9;
        ret;
    neg:
        movq rax, (0x8000_0000_0000_0000u64);
        movq [rip + sign], rax;
        vxorpd xmm0, xmm0, [rip + sign];
        ret;
    );
    jit.finalize();
    let i2f = jit.get_label_addr::<i64, f64>(&i2f);
    let f2i = jit.get_label_addr::<f64, i64>(&f2i);
    let below = jit.get_label_addr2::<f64, f64, u64>(&below);
    let sqrt = jit.get_label_addr::<f64, f64>(&sqrt);
    let floor = jit.get_label_addr::<f64, f64>(&floor);
    let neg = jit.get_label_addr::<f64, f64>(&neg);
    assert_eq!(-42.0, i2f(-42));
    assert_eq!(-7, f2i(-7.9));
    assert_eq!(1, below(1.0, 2.0));
    assert_eq!(0, below(2.0, 1.0));
    assert_eq!(0, below(f64::NAN, 1.0));
    assert_eq!(1.5, sqrt(2.25));
    assert_eq!(-3.0, floor(-2.5));
    assert_eq!(-2.5, neg(2.5));
}
