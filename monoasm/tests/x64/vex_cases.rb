#
# Regenerates vex_cases.rs, the table that vex.rs checks monoasm against:
# every statement below, and the bytes that GNU as assembles it to.
#
#   ruby monoasm/tests/x64/vex_cases.rb
#
# Needs `as` and `objcopy` of binutils for x86-64.
#

require "tmpdir"

# Every addressing mode, and the one for cases that are about something else.
MEMORY = [
  "[rax + 8]", "[r12]", "[r13]", "[rbp - 16]", "[rsp + 8]", "[rcx + rdx * 8 + 4]",
  "[r9 + r10 * 2 - 4]", "[rbx + r11 * 8]", "[r8 + 4096]"
]
MEM = MEMORY[6]

# General registers and their 32-bit names.
GPR = {
  "rax" => "eax", "rdi" => "edi", "r8" => "r8d", "r15" => "r15d", "rsp" => "esp", "r13" => "r13d"
}

# Vector registers and the size of a whole one in memory.
VECTOR = { "xmm" => "xmmword", "ymm" => "ymmword" }
YMM = VECTOR.slice("ymm")

# Register numbers with and without the bit that goes to the VEX prefix.
REGS2 = [[0, 1], [8, 1], [1, 8], [15, 9]]
REGS3 = [[0, 0, 0], [1, 2, 3], [8, 0, 0], [0, 8, 0], [0, 0, 8], [15, 14, 13], [3, 9, 12]]

# Mnemonics that GNU as spells differently.
GAS_MNEMONIC = { "vcvtsi2sdq" => "vcvtsi2sd", "vcvttsd2siq" => "vcvttsd2si" }

# An operand that GNU as spells differently.
Operand = Struct.new(:monoasm, :gas) do
  def to_s = monoasm
end

# In monoasm the mnemonic alone tells the size of a memory operand.
def mem(size, address) = Operand.new(address, "#{size} ptr #{address}")

# monoasm writes the register of a 32-bit instruction by its 64-bit name.
def r32(register) = Operand.new(register, GPR.fetch(register))

CASES = [] # [statement for monoasm, statement for GNU as]

def add(op, *operands)
  gas = operands.map { |operand| operand.is_a?(Operand) ? operand.gas : operand }
  CASES << [
    "#{op} #{operands.join(", ")}".rstrip,
    "#{GAS_MNEMONIC.fetch(op, op)} #{gas.join(", ")}"
  ]
end

# A move, in both directions.
def both_ways(op, a, b)
  add op, a, b
  add op, b, a
end

# `dst, src/mem`, and an immediate if there is one.
def rm(op, *imm, on: VECTOR)
  on.each do |v, size|
    add op, "#{v}1", "#{v}2", *imm
    add op, "#{v}9", mem(size, MEM), *imm
  end
end

# `dst, src1, src2/mem`, and an immediate if there is one.
def rvm(op, *imm, on: VECTOR)
  on.each do |v, size|
    add op, "#{v}1", "#{v}2", "#{v}3", *imm
    add op, "#{v}9", "#{v}2", mem(size, MEM), *imm
  end
end

# `dst, xmm/mem`, where `dst` is a `v` register.
def rm_xmm(op, v, size)
  add op, "#{v}1", "xmm2"
  add op, "#{v}9", "xmm10"
  add op, "#{v}9", mem(size, MEM)
end

#
# Floating point on xmm registers
#

%w[vaddsd vsubsd vmulsd vdivsd vminsd vmaxsd vsqrtsd
   vandpd vandnpd vorpd vxorpd vxorps vandps vorps vaddpd vsubpd vmulpd vdivpd].each do |op|
  REGS3.each { |a, b, c| add op, "xmm#{a}", "xmm#{b}", "xmm#{c}" }
  size = op.end_with?("sd") ? "qword" : "xmmword"
  [[0, 1], [9, 2], [4, 12]].product(MEMORY) do |(a, b), m|
    add op, "xmm#{a}", "xmm#{b}", mem(size, m)
  end
end
{ "vucomisd" => "qword", "vcomisd" => "qword", "vsqrtpd" => "xmmword" }.each do |op, size|
  [[0, 1], [8, 1], [1, 8], [15, 15]].each { |a, b| add op, "xmm#{a}", "xmm#{b}" }
  MEMORY.each { |m| add op, "xmm9", mem(size, m) }
end
[0, 3, 9].each do |imm|
  add "vroundsd", "xmm1", "xmm2", "xmm11", imm
  add "vroundpd", "xmm10", "xmm3", imm
  add "vroundsd", "xmm1", "xmm9", mem("qword", "[r12 + 8]"), imm
  add "vroundpd", "xmm1", mem("xmmword", "[rcx + r9 * 4]"), imm
end
%w[xmm0 xmm9].product(%w[xmm1 xmm10]) do |a, b|
  GPR.each_key { |r| add "vcvtsi2sdq", a, b, r }
  MEMORY.first(5).each { |m| add "vcvtsi2sdq", a, b, mem("qword", m) }
end
GPR.each_key do |r|
  add "vcvttsd2siq", r, "xmm0"
  add "vcvttsd2siq", r, "xmm9"
  add "vcvttsd2siq", r, mem("qword", "[r13 + 8]")
end

# moves
MOVES = %w[vmovaps vmovapd vmovups vmovupd]
REGS2.each do |a, b|
  ["vmovq", *MOVES].each { |op| add op, "xmm#{a}", "xmm#{b}" }
end
%w[xmm0 xmm9].each do |a|
  GPR.each_key { |r| both_ways "vmovq", a, r }
  MEMORY.each do |m|
    %w[vmovq vmovsd].each { |op| both_ways op, a, mem("qword", m) }
    MOVES.each { |op| both_ways op, a, mem("xmmword", m) }
  end
end
add "vzeroupper"

#
# Packed instructions, on xmm or ymm registers
#

# every register and addressing mode, in each opcode map
[["vpand"], ["vpshufb"], ["vpalignr", 5]].each do |op, *imm|
  VECTOR.each do |v, size|
    REGS3.each { |a, b, c| add op, "#{v}#{a}", "#{v}#{b}", "#{v}#{c}", *imm }
    MEMORY.each { |m| add op, "#{v}9", "#{v}2", mem(size, m), *imm }
  end
end

# moves
%w[vmovdqa vmovdqu].product(VECTOR.keys, REGS2) do |op, v, (a, b)|
  add op, "#{v}#{a}", "#{v}#{b}"
end
[%w[vmovdqu xmm], %w[vmovdqu ymm], %w[vmovdqa ymm], %w[vmovups ymm]].each do |op, v|
  [0, 9].product(MEMORY) { |a, m| both_ways op, "#{v}#{a}", mem(VECTOR[v], m) }
end
MOVES.product(REGS2) { |op, (a, b)| add op, "ymm#{a}", "ymm#{b}" }

# floating point on ymm registers
%w[vaddpd vsubpd vmulpd vdivpd vandpd vandnpd vorpd vxorpd vandps vorps vxorps].each do |op|
  rvm op, on: YMM
end
rm "vsqrtpd", on: YMM
rm "vroundpd", 9, on: YMM

# integer
%w[vpandn vpor vpxor
   vpcmpeqb vpcmpeqw vpcmpeqd vpcmpeqq vpcmpgtb vpcmpgtw vpcmpgtd vpcmpgtq
   vpaddb vpaddw vpaddd vpaddq vpaddsb vpaddsw vpaddusb vpaddusw
   vpsubb vpsubw vpsubd vpsubq vpsubsb vpsubsw vpsubusb vpsubusw
   vpminub vpminuw vpminud vpminsb vpminsw vpminsd
   vpmaxub vpmaxuw vpmaxud vpmaxsb vpmaxsw vpmaxsd
   vpavgb vpavgw vpmullw vpmulld vpmulhw vpmulhuw vpmuludq vpmaddwd vpmaddubsw vpsadbw
   vpsllvd vpsllvq vpsrlvd vpsrlvq vpsravd
   vpunpcklbw vpunpcklwd vpunpckldq vpunpcklqdq vpunpckhbw vpunpckhwd vpunpckhdq vpunpckhqdq
   vpacksswb vpackssdw vpackuswb vpackusdw].each { |op| rvm op }
%w[vptest vpabsb vpabsw vpabsd].each { |op| rm op }
%w[vpshufd vpshufhw vpshuflw].product([27, 228]) { |op, imm| rm op, imm }
rvm "vpblendw", 170
rvm "vpblendd", 5
VECTOR.each do |v, size|
  [[1, 2, 3, 4], [9, 10, 11, 12], [0, 8, 1, 15]].each do |regs|
    add "vpblendvb", *regs.map { |n| "#{v}#{n}" }
  end
  MEMORY.drop(5).each { |m| add "vpblendvb", "#{v}1", "#{v}2", mem(size, m), "#{v}11" }
end

# shifts, whose count is an immediate or always in an xmm register
%w[vpsllw vpslld vpsllq vpsrlw vpsrld vpsrlq vpsraw vpsrad].product(VECTOR.keys) do |op, v|
  add op, "#{v}1", "#{v}2", 4
  add op, "#{v}9", "#{v}10", 1
  add op, "#{v}1", "#{v}2", "xmm3"
  add op, "#{v}9", "#{v}10", "xmm11"
  add op, "#{v}9", "#{v}2", mem("xmmword", MEM)
end
%w[vpslldq vpsrldq].product(VECTOR.keys) do |op, v|
  add op, "#{v}1", "#{v}2", 4
  add op, "#{v}9", "#{v}10", 15
end

# an xmm register or memory to an xmm or ymm register
ELEMENT = { "b" => "byte", "w" => "word", "d" => "dword", "q" => "qword" }
ELEMENT.each do |e, size|
  VECTOR.each_key { |v| rm_xmm "vpbroadcast#{e}", v, size }
end
%w[vpmovsx vpmovzx].each do |op|
  # the size of the source for an xmm and for a ymm register
  {
    "bw" => %w[qword xmmword], "bd" => %w[dword qword], "bq" => %w[word dword],
    "wd" => %w[qword xmmword], "wq" => %w[dword qword], "dq" => %w[qword xmmword]
  }.each do |elements, sizes|
    VECTOR.keys.zip(sizes) { |v, size| rm_xmm "#{op}#{elements}", v, size }
  end
end

# ymm only
rvm "vpermd", on: YMM
rvm "vperm2i128", 32, on: YMM
rm "vpermq", 216, on: YMM
[[1, 2, 3], [9, 10, 11]].each do |a, b, c|
  add "vinserti128", "ymm#{a}", "ymm#{b}", "xmm#{c}", 1
  add "vextracti128", "xmm#{a}", "ymm#{b}", 1
end
["[r13]", MEM].each do |m|
  add "vinserti128", "ymm9", "ymm2", mem("xmmword", m), 1
  add "vbroadcasti128", "ymm9", mem("xmmword", m)
  add "vextracti128", mem("xmmword", m), "ymm9", 1
end

# to and from general registers
GPR.keys.product([0, 9]) do |r, n|
  both_ways "vmovd", "xmm#{n}", r32(r)
  %w[vpmovmskb vmovmskps vmovmskpd].product(VECTOR.keys) { |op, v| add op, r32(r), "#{v}#{n}" }
end
%w[xmm0 xmm9].product(MEMORY) { |a, m| both_ways "vmovd", a, mem("dword", m) }
ELEMENT.each do |e, size|
  %w[rax r8 rdi].product(%w[xmm0 xmm9]) do |r, a|
    r = r32(r) unless e == "q"
    add "vpextr#{e}", r, a, 1
    add "vpinsr#{e}", a, "xmm10", r, 1
  end
  ["[r13]", MEM].each do |m|
    add "vpextr#{e}", mem(size, m), "xmm9", 1
    add "vpinsr#{e}", "xmm9", "xmm2", mem(size, m), 1
  end
end

# The bytes that GNU as assembles each statement to. A byte in front of each
# instruction holds its length.
def assemble(statements)
  Dir.mktmpdir do |dir|
    source, object, code = %w[s o bin].map { |ext| "#{dir}/cases.#{ext}" }
    File.write(source, <<~ASM)
      .intel_syntax noprefix
      #{statements.map { |statement| ".byte 2f - 1f\n1: #{statement}\n2:" }.join("\n")}
    ASM
    system("as", "-o", object, source, exception: true)
    system("objcopy", "-O", "binary", "-j", ".text", object, code, exception: true)
    bytes = File.binread(code).bytes
    statements.map { bytes.shift(bytes.shift) }
  end
end

monoasm, gas = CASES.transpose
checks = monoasm.zip(assemble(gas)).map do |statement, bytes|
  "$check!({#{statement}}, [#{bytes.map { |byte| "0x%02x" % byte }.join(", ")}]);"
end
File.write("#{__dir__}/vex_cases.rs", <<~RUST)
  // Generated by checking every case against GNU as (`.intel_syntax noprefix`).
  // Each entry: the monoasm statement and the bytes GNU as emits for it.
  macro_rules! vex_cases {
      ($check:ident) => {
          #{checks.join("\n        ")}
      };
  }
RUST
puts "#{checks.size} cases"
