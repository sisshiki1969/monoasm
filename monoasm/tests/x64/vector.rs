//! Packed instructions run on the CPU. `vex.rs` checks their encodings
//! against GNU as.

use monoasm::*;
use monoasm_macro::monoasm;
use std::arch::x86_64::*;

type Bytes = [u8; 32];

/// ymm0 after `code`, which finds `a` in ymm1 and `b` in ymm2.
fn run(code: impl FnOnce(&mut JitMemory), a: Bytes, b: Bytes) -> Bytes {
    let mut jit: JitMemory = JitMemory::new();
    let begin = jit.label();
    monoasm!(&mut jit,
    begin:
        vmovdqu ymm1, [rdi];
        vmovdqu ymm2, [rdi + 32];
    );
    code(&mut jit);
    monoasm!(&mut jit,
        vmovdqu [rsi], ymm0;
        vzeroupper;
        ret;
    );
    jit.finalize();
    let f = jit.get_label_addr2::<*const [Bytes; 2], *mut Bytes, ()>(&begin);
    let mut res = [0; 32];
    f(&[a, b], &mut res);
    res
}

/// Bytes with no pattern that a wrong operand order or lane would keep.
fn bytes(seed: u32) -> Bytes {
    let mut x = seed;
    std::array::from_fn(|_| {
        x = x.wrapping_mul(1664525).wrapping_add(1013904223);
        (x >> 24) as u8
    })
}

/// Operands are in Intel's order: each instruction does what its intrinsic
/// does, for the instructions where another order gives another result.
#[test]
fn operand_order() {
    #[target_feature(enable = "avx2")]
    fn check() {
        let (a, b) = (bytes(1), bytes(2));
        // SAFETY: the types have the same size and no invalid values.
        let (va, vb): (__m256i, __m256i) = unsafe { std::mem::transmute((a, b)) };
        let (xa, xb) = (_mm256_castsi256_si128(va), _mm256_castsi256_si128(vb));
        macro_rules! check {
            ({$($inst:tt)*}, $expected:expr) => {{
                let res = run(|jit| monoasm!(jit, $($inst)*;), a, b);
                // SAFETY: as above.
                let expected: Bytes = unsafe { std::mem::transmute($expected) };
                assert_eq!(expected, res, stringify!($($inst)*));
            }};
        }
        check!({vpandn ymm0, ymm1, ymm2}, _mm256_andnot_si256(va, vb));
        check!({vpsubb ymm0, ymm1, ymm2}, _mm256_sub_epi8(va, vb));
        check!({vpsubusw ymm0, ymm1, ymm2}, _mm256_subs_epu16(va, vb));
        check!({vpcmpgtb ymm0, ymm1, ymm2}, _mm256_cmpgt_epi8(va, vb));
        check!({vpcmpgtq ymm0, ymm1, ymm2}, _mm256_cmpgt_epi64(va, vb));
        check!({vpmaddubsw ymm0, ymm1, ymm2}, _mm256_maddubs_epi16(va, vb));
        check!({vpshufb ymm0, ymm1, ymm2}, _mm256_shuffle_epi8(va, vb));
        check!({vpalignr ymm0, ymm1, ymm2, 5}, _mm256_alignr_epi8::<5>(va, vb));
        check!({vpunpcklbw ymm0, ymm1, ymm2}, _mm256_unpacklo_epi8(va, vb));
        check!({vpunpckhqdq ymm0, ymm1, ymm2}, _mm256_unpackhi_epi64(va, vb));
        check!({vpackuswb ymm0, ymm1, ymm2}, _mm256_packus_epi16(va, vb));
        check!({vpblendw ymm0, ymm1, ymm2, 0xaa}, _mm256_blend_epi16::<0xaa>(va, vb));
        check!({vpblendd ymm0, ymm1, ymm2, 5}, _mm256_blend_epi32::<5>(va, vb));
        check!({vpblendvb ymm0, ymm1, ymm2, ymm1}, _mm256_blendv_epi8(va, vb, va));
        check!({vpsrlvd ymm0, ymm1, ymm2}, _mm256_srlv_epi32(va, vb));
        check!({vpshufd ymm0, ymm1, 0xe1}, _mm256_shuffle_epi32::<0xe1>(va));
        check!({vpermq ymm0, ymm1, 0xd8}, _mm256_permute4x64_epi64::<0xd8>(va));
        check!({vpermd ymm0, ymm1, ymm2}, _mm256_permutevar8x32_epi32(vb, va));
        check!({vperm2i128 ymm0, ymm1, ymm2, 0x21}, _mm256_permute2x128_si256::<0x21>(va, vb));
        check!({vinserti128 ymm0, ymm1, xmm2, 1}, _mm256_inserti128_si256::<1>(va, xb));
        check!({vpmovzxbw ymm0, xmm1}, _mm256_cvtepu8_epi16(xa));
        check!({vpbroadcastb ymm0, xmm1}, _mm256_broadcastb_epi8(xa));
        check!({vpslldq ymm0, ymm1, 3}, _mm256_slli_si256::<3>(va));
        check!({vpsraw ymm0, ymm1, 3}, _mm256_srai_epi16::<3>(va));
        // A 128-bit instruction zeroes the upper half of its destination.
        check!({vpsubb xmm0, xmm1, xmm2}, _mm256_zextsi128_si256(_mm_sub_epi8(xa, xb)));
    }
    if is_x86_feature_detected!("avx2") {
        // SAFETY: the CPU has AVX2.
        unsafe { check() }
    }
}

/// Register numbers and immediates as Rust expressions, and a shift by the
/// count in an xmm register.
#[test]
fn expressions_in_operands() {
    if !is_x86_feature_detected!("avx2") {
        return;
    }
    let a = bytes(3);
    let words = |f: fn(u16) -> u16| -> Bytes {
        let mut res = a;
        for w in res.as_chunks_mut().0 {
            *w = f(u16::from_le_bytes(*w)).to_le_bytes();
        }
        res
    };
    let (r, n) = (9, 5);
    let by_imm = |jit: &mut JitMemory| {
        monoasm!(jit,
            vpsrlw ymm(r), ymm(r - 8), (n);
            vmovdqa ymm0, ymm(r);
        )
    };
    let by_xmm = |jit: &mut JitMemory| {
        monoasm!(jit,
            movl rax, (n);
            vmovd xmm(r), rax;
            vpsllw ymm0, ymm1, xmm(r);
        )
    };
    assert_eq!(words(|w| w >> 5), run(by_imm, a, a));
    assert_eq!(words(|w| w << 5), run(by_xmm, a, a));
}

#[test]
#[should_panic(expected = "The immediate 256 does not fit in 8 bits.")]
fn too_large_immediate() {
    let mut jit: JitMemory = JitMemory::new();
    let n = 256;
    monoasm!(&mut jit, vpsrlw xmm0, xmm1, (n););
}

/// A rip-relative operand is addressed from the end of the instruction,
/// which is behind the immediate (or the register `vpblendvb` keeps there).
#[test]
fn rip_relative_operand_before_an_immediate() {
    let mut jit: JitMemory = JitMemory::new();
    let begin = jit.label();
    let data = jit.data(16);
    monoasm!(&mut jit,
    begin:
        vpshufd xmm0, [rip + data], 0x1b;
        vpcmpeqb xmm1, xmm1, xmm1;
        vpblendvb xmm1, xmm0, [rip + data], xmm1;
        vmovdqu [rdi], xmm0;
        vmovdqu [rdi + 16], xmm1;
        ret;
    );
    jit.finalize();
    let src = [1u32, 2, 3, 4];
    // SAFETY: `data` is 16 writable bytes.
    unsafe { (jit.get_label_address(&data).as_ptr() as *mut [u32; 4]).write(src) };
    let mut res = [[0u32; 4]; 2];
    jit.get_label_addr::<*mut [[u32; 4]; 2], ()>(&begin)(&mut res);
    assert_eq!([[4, 3, 2, 1], src], res);
}

/// Between vector and general registers, and the flags of `vptest`.
#[test]
fn general_registers_and_flags() {
    let mut jit: JitMemory = JitMemory::new();
    let begin = jit.label();
    let zero = jit.label();
    monoasm!(&mut jit,
    begin:
        // rdi: the value, rsi: *mut u64
        vmovd xmm1, rdi;
        vpinsrd xmm1, xmm1, rdi, 1;
        vpinsrq xmm1, xmm1, [rsi], 1;
        vpextrq [rsi], xmm1, 0;
        vpextrb rax, xmm1, 8;
        movq [rsi + 8], rax;
        vpextrw rax, xmm1, 5;
        movq [rsi + 16], rax;
        movq rax, (-1);
        vpmovmskb rax, xmm1;
        movq [rsi + 24], rax;
        xorl rax, rax;
        vpxor xmm2, xmm2, xmm2;
        vptest xmm2, xmm2;
        jz  zero;
        ret;
    zero:
        vptest xmm1, xmm1;
        setne rax;
        ret;
    );
    jit.finalize();
    let f = jit.get_label_addr2::<u64, *mut [u64; 4], u64>(&begin);
    let mut mem = [0x8877_6655_c433_2211, 0, 0, 0];
    assert_eq!(1, f(0xffff_ffff_8000_0001, &mut mem));
    assert_eq!(
        [0x8000_0001_8000_0001, 0x11, 0xc433, 0b1000_1000_1000_1000],
        mem
    );
}

#[test]
fn packed_double_in_ymm_registers() {
    let mut jit: JitMemory = JitMemory::new();
    let begin = jit.label();
    monoasm!(&mut jit,
    begin:
        // rdi: *mut [f64; 4], rsi: *const [f64; 4]
        vmovupd ymm8, [rdi];
        vsubpd ymm0, ymm8, [rsi];
        vmulpd ymm0, ymm0, ymm0;
        vsqrtpd ymm0, ymm0;
        vmovups [rdi], ymm0;
        vzeroupper;
        ret;
    );
    jit.finalize();
    let mut a = [1.0, 2.5, -3.0, 4.0];
    let b = [2.0, 0.5, -3.0, -4.0];
    jit.get_label_addr2::<*mut [f64; 4], *const [f64; 4], ()>(&begin)(&mut a, &b);
    assert_eq!([1.0, 2.0, 0.0, 8.0], a);
}

/// The length of the leading run of `[A-Za-z0-9_]`, 16 or 32 bytes at a
/// time: a byte is in the class if the entries that its two nibbles select
/// in a pair of 16-byte tables have a bit in common.
#[test]
fn run_of_a_character_class() {
    let member = |c: u8| c.is_ascii_alphanumeric() || c == b'_';
    let mut low = [0u8; 16];
    for c in (0..128u8).filter(|&c| member(c)) {
        low[c as usize & 15] |= 1 << (c >> 4);
    }
    let high = std::array::from_fn(|n| if n < 8 { 1 << n } else { 0 });
    let tables: [[u8; 16]; 3] = [low, high, [0x0f; 16]];

    let mut jit: JitMemory = JitMemory::new();
    let data = jit.data(48);
    let (xmm, xmm_loop, xmm_end) = (jit.label(), jit.label(), jit.label());
    let (ymm, ymm_loop, ymm_end) = (jit.label(), jit.label(), jit.label());
    // rdi: the text, which ends in a byte outside the class and is followed
    // by at least 31 more.
    monoasm!(&mut jit,
    xmm:
        vmovdqa xmm4, [rip + data];
        lea  rax, [rip + data];
        vmovdqa xmm5, [rax + 16];
        vmovdqa xmm6, [rax + 32];
        vpxor xmm7, xmm7, xmm7;
        xorl rax, rax;
    xmm_loop:
        vmovdqu xmm0, [rdi + rax];
        vpsrlw xmm1, xmm0, 4;
        vpand xmm1, xmm1, xmm6;
        vpshufb xmm0, xmm4, xmm0;
        vpshufb xmm1, xmm5, xmm1;
        vpand xmm0, xmm0, xmm1;
        vpcmpeqb xmm0, xmm0, xmm7;
        vpmovmskb rcx, xmm0;
        testq rcx, rcx;
        jnz  xmm_end;
        addq rax, 16;
        jmp  xmm_loop;
    xmm_end:
        tzcntl rcx, rcx;
        addq rax, rcx;
        ret;
    ymm:
        lea  rax, [rip + data];
        vbroadcasti128 ymm4, [rax];
        vbroadcasti128 ymm5, [rax + 16];
        vbroadcasti128 ymm6, [rax + 32];
        vpxor xmm7, xmm7, xmm7;
        xorl rax, rax;
    ymm_loop:
        vmovdqu ymm0, [rdi + rax];
        vpsrlw ymm1, ymm0, 4;
        vpand ymm1, ymm1, ymm6;
        vpshufb ymm0, ymm4, ymm0;
        vpshufb ymm1, ymm5, ymm1;
        vpand ymm0, ymm0, ymm1;
        vpcmpeqb ymm0, ymm0, ymm7;
        vpmovmskb rcx, ymm0;
        testq rcx, rcx;
        jnz  ymm_end;
        addq rax, 32;
        jmp  ymm_loop;
    ymm_end:
        tzcntl rcx, rcx;
        addq rax, rcx;
        vzeroupper;
        ret;
    );
    jit.finalize();
    // SAFETY: `data` is 48 writable bytes.
    unsafe { (jit.get_label_address(&data).as_ptr() as *mut [[u8; 16]; 3]).write(tables) };
    let mut fs = vec![jit.get_label_addr::<*const u8, usize>(&xmm)];
    if is_x86_feature_detected!("avx2") {
        fs.push(jit.get_label_addr(&ymm));
    }
    let class: Vec<u8> = (0..128u8).filter(|&c| member(c)).collect();
    for len in 0..100 {
        for end in (0..=255u8).filter(|&c| !member(c)) {
            let mut text: Vec<u8> = (0..len)
                .map(|i| class[(i * 7 + len) % class.len()])
                .collect();
            text.push(end);
            text.resize(len + 32, b'a');
            for f in &fs {
                assert_eq!(len, f(text.as_ptr()), "{len} characters, then {end:#x}");
            }
        }
    }
}
