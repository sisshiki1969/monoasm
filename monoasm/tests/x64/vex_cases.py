#!/usr/bin/env python3
# Regenerates vex_cases.rs: assembles every case with GNU as and records
# the bytes. Run from this directory: python3 vex_cases.py
import os, subprocess
HERE=os.path.dirname(os.path.abspath(__file__))
X=[0,3,8,15]
MEMS=[("[rax + 8]","[rax + 8]"),("[r12]","[r12]"),("[r13]","[r13]"),("[rbp - 16]","[rbp - 16]"),
      ("[rsp + 8]","[rsp + 8]"),("[rcx + rdx * 8 + 4]","[rcx + rdx * 8 + 4]"),
      ("[r9 + r10 * 2 - 4]","[r9 + r10 * 2 - 4]"),("[rbx + r11 * 8]","[rbx + r11 * 8]"),
      ("[r8 + 0x1000]","[r8 + 4096]")]
GPR=["rax","rdi","r8","r15","rsp","r13"]
insts=[]  # (gas, monoasm)
def x(n): return f"xmm{n}"
def add(g,m=None): insts.append((g,m or g))
for op in ["vaddsd","vsubsd","vmulsd","vdivsd","vminsd","vmaxsd","vsqrtsd","vandpd","vandnpd","vorpd","vxorpd","vxorps","vandps","vorps","vaddpd","vsubpd","vmulpd","vdivpd"]:
    for a,b,c in [(0,0,0),(1,2,3),(8,0,0),(0,8,0),(0,0,8),(15,14,13),(3,9,12)]:
        add(f"{op} {x(a)}, {x(b)}, {x(c)}")
    for a,b in [(0,1),(9,2),(4,12)]:
        for g,m in MEMS:
            sz = "qword ptr " if op.endswith("sd") else "xmmword ptr "
            add(f"{op} {x(a)}, {x(b)}, {sz}{g}", f"{op} {x(a)}, {x(b)}, {m}")
for op,sz in [("vucomisd","qword"),("vcomisd","qword"),("vsqrtpd","xmmword")]:
    for a,b in [(0,1),(8,1),(1,8),(15,15)]:
        add(f"{op} {x(a)}, {x(b)}")
    for g,m in MEMS:
        add(f"{op} xmm9, {sz} ptr {g}", f"{op} xmm9, {m}")
for imm in [0,3,9]:
    add(f"vroundsd xmm1, xmm2, xmm11, {imm}"); add(f"vroundpd xmm10, xmm3, {imm}")
    add(f"vroundsd xmm1, xmm9, qword ptr [r12 + 8], {imm}","vroundsd xmm1, xmm9, [r12 + 8], "+str(imm))
    add(f"vroundpd xmm1, xmmword ptr [rcx + r9 * 4], {imm}","vroundpd xmm1, [rcx + r9 * 4], "+str(imm))
for a in [0,9]:
    for b in [1,10]:
        for r in GPR:
            add(f"vcvtsi2sd {x(a)}, {x(b)}, {r}", f"vcvtsi2sdq {x(a)}, {x(b)}, {r}")
        for g,m in MEMS[:5]:
            add(f"vcvtsi2sd {x(a)}, {x(b)}, qword ptr {g}", f"vcvtsi2sdq {x(a)}, {x(b)}, {m}")
for r in GPR:
    for a in [0,9]:
        add(f"vcvttsd2si {r}, {x(a)}", f"vcvttsd2siq {r}, {x(a)}")
    add(f"vcvttsd2si {r}, qword ptr [r13 + 8]", f"vcvttsd2siq {r}, [r13 + 8]")
# moves
for a,b in [(0,1),(8,1),(1,8),(15,9)]:
    add(f"vmovq {x(a)}, {x(b)}")
    add(f"vmovaps {x(a)}, {x(b)}"); add(f"vmovapd {x(a)}, {x(b)}"); add(f"vmovups {x(a)}, {x(b)}"); add(f"vmovupd {x(a)}, {x(b)}")
for a in [0,9]:
    for r in GPR:
        add(f"vmovq {x(a)}, {r}"); add(f"vmovq {r}, {x(a)}")
    for g,m in MEMS:
        add(f"vmovq {x(a)}, qword ptr {g}", f"vmovq {x(a)}, {m}")
        add(f"vmovq qword ptr {g}, {x(a)}", f"vmovq {m}, {x(a)}")
        add(f"vmovsd {x(a)}, qword ptr {g}", f"vmovsd {x(a)}, {m}")
        add(f"vmovsd qword ptr {g}, {x(a)}", f"vmovsd {m}, {x(a)}")
        for op in ["vmovaps","vmovapd","vmovups","vmovupd"]:
            add(f"{op} {x(a)}, xmmword ptr {g}", f"{op} {x(a)}, {m}")
            add(f"{op} xmmword ptr {g}, {x(a)}", f"{op} {m}, {x(a)}")
add("vzeroupper")

# Packed instructions, whose registers are xmm or ymm ones.
VREG=[("xmm","xmmword"),("ymm","ymmword")]
R32={"rax":"eax","rdi":"edi","r8":"r8d","r15":"r15d","rsp":"esp","r13":"r13d"}
def v(kind, op, *regs, mem=None, size=None, imm=None):
    """One statement: registers (numbers of `kind`, or names), then a memory
    operand (an index into MEMS) of `size`, then an immediate."""
    regs=[f"{kind}{r}" if isinstance(r,int) else r for r in regs]
    g,m=list(regs),list(regs)
    if mem is not None:
        g.append(f"{size} ptr {MEMS[mem][0]}"); m.append(MEMS[mem][1])
    if imm is not None:
        g.append(str(imm)); m.append(str(imm))
    add(f"{op} "+", ".join(g), f"{op} "+", ".join(m))
def rvm(op, imm=None, kinds=VREG):
    for kind,size in kinds:
        v(kind,op,1,2,3,imm=imm); v(kind,op,9,2,mem=6,size=size,imm=imm)
def rm(op, imm=None, kinds=VREG):
    for kind,size in kinds:
        v(kind,op,1,2,imm=imm); v(kind,op,9,mem=6,size=size,imm=imm)

# every register and addressing mode, in each opcode map
for op,imm in [("vpand",None),("vpshufb",None),("vpalignr",5)]:
    for kind,size in VREG:
        for regs in [(0,0,0),(1,2,3),(8,0,0),(0,8,0),(0,0,8),(15,14,13),(3,9,12)]:
            v(kind,op,*regs,imm=imm)
        for mem in range(len(MEMS)):
            v(kind,op,9,2,mem=mem,size=size,imm=imm)
# moves
for op in ["vmovdqa","vmovdqu"]:
    for kind,size in VREG:
        for a,b in [(0,1),(8,1),(1,8),(15,9)]:
            v(kind,op,a,b)
for op,kind,size in [("vmovdqu",*VREG[0]),("vmovdqu",*VREG[1]),("vmovdqa",*VREG[1]),("vmovups",*VREG[1])]:
    for a in [0,9]:
        for g,m in MEMS:
            add(f"{op} {kind}{a}, {size} ptr {g}", f"{op} {kind}{a}, {m}")
            add(f"{op} {size} ptr {g}, {kind}{a}", f"{op} {m}, {kind}{a}")
for op in ["vmovaps","vmovapd","vmovups","vmovupd"]:
    for a,b in [(0,1),(8,1),(1,8),(15,9)]:
        v("ymm",op,a,b)
# packed floating point on ymm registers
for op in ["vaddpd","vsubpd","vmulpd","vdivpd","vandpd","vandnpd","vorpd","vxorpd","vandps","vorps","vxorps"]:
    rvm(op,kinds=VREG[1:])
rm("vsqrtpd",kinds=VREG[1:]); rm("vroundpd",9,kinds=VREG[1:])
# packed integer
for op in ["vpandn","vpor","vpxor","vpcmpeqb","vpcmpeqw","vpcmpeqd","vpcmpeqq","vpcmpgtb","vpcmpgtw","vpcmpgtd","vpcmpgtq",
           "vpaddb","vpaddw","vpaddd","vpaddq","vpaddsb","vpaddsw","vpaddusb","vpaddusw",
           "vpsubb","vpsubw","vpsubd","vpsubq","vpsubsb","vpsubsw","vpsubusb","vpsubusw",
           "vpminub","vpminuw","vpminud","vpminsb","vpminsw","vpminsd","vpmaxub","vpmaxuw","vpmaxud","vpmaxsb","vpmaxsw","vpmaxsd",
           "vpavgb","vpavgw","vpmullw","vpmulld","vpmulhw","vpmulhuw","vpmuludq","vpmaddwd","vpmaddubsw","vpsadbw",
           "vpsllvd","vpsllvq","vpsrlvd","vpsrlvq","vpsravd",
           "vpunpcklbw","vpunpcklwd","vpunpckldq","vpunpcklqdq","vpunpckhbw","vpunpckhwd","vpunpckhdq","vpunpckhqdq",
           "vpacksswb","vpackssdw","vpackuswb","vpackusdw"]:
    rvm(op)
for op in ["vptest","vpabsb","vpabsw","vpabsd"]:
    rm(op)
for op in ["vpshufd","vpshufhw","vpshuflw"]:
    rm(op,27); rm(op,228)
rvm("vpblendw",170); rvm("vpblendd",5)
for kind,size in VREG:
    for a,b,c,d in [(1,2,3,4),(9,10,11,12),(0,8,1,15)]:
        v(kind,"vpblendvb",a,b,c,d)
    for g,m in MEMS[5:]:
        add(f"vpblendvb {kind}1, {kind}2, {size} ptr {g}, {kind}11", f"vpblendvb {kind}1, {kind}2, {m}, {kind}11")
# shifts, whose count is an immediate or always in an xmm register
for op in ["vpsllw","vpslld","vpsllq","vpsrlw","vpsrld","vpsrlq","vpsraw","vpsrad"]:
    for kind,_ in VREG:
        v(kind,op,1,2,imm=4); v(kind,op,9,10,imm=1)
        v(kind,op,1,2,"xmm3"); v(kind,op,9,10,"xmm11"); v(kind,op,9,2,mem=6,size="xmmword")
for op in ["vpslldq","vpsrldq"]:
    for kind,_ in VREG:
        v(kind,op,1,2,imm=4); v(kind,op,9,10,imm=15)
# an xmm register or memory to an xmm / ymm register
SIZE=["byte","word","dword","qword","xmmword"]
for op,size in [("vpbroadcastb",0),("vpbroadcastw",1),("vpbroadcastd",2),("vpbroadcastq",3)]:
    for kind,_ in VREG:
        v(kind,op,1,"xmm2"); v(kind,op,9,"xmm10"); v(kind,op,9,mem=6,size=SIZE[size])
for ext in ["sx","zx"]:
    for to,size in [("bw",3),("bd",2),("bq",1),("wd",3),("wq",2),("dq",3)]:
        for wide,(kind,_) in enumerate(VREG):
            v(kind,f"vpmov{ext}{to}",1,"xmm2"); v(kind,f"vpmov{ext}{to}",9,"xmm10")
            v(kind,f"vpmov{ext}{to}",9,mem=6,size=SIZE[size+wide])
# ymm only
rvm("vpermd",kinds=VREG[1:]); rvm("vperm2i128",32,kinds=VREG[1:]); rm("vpermq",216,kinds=VREG[1:])
for a,b,c in [(1,2,3),(9,10,11)]:
    v("ymm","vinserti128",a,b,f"xmm{c}",imm=1); v("ymm","vextracti128",f"xmm{a}",b,imm=1)
for mem in [2,6]:
    g,m=MEMS[mem]
    v("ymm","vinserti128",9,2,mem=mem,size="xmmword",imm=1)
    v("ymm","vbroadcasti128",9,mem=mem,size="xmmword")
    add(f"vextracti128 xmmword ptr {g}, ymm9, 1", f"vextracti128 {m}, ymm9, 1")
# to and from general registers (monoasm names them by their 64-bit names)
for r in GPR:
    for a in [0,9]:
        add(f"vmovd {x(a)}, {R32[r]}", f"vmovd {x(a)}, {r}"); add(f"vmovd {R32[r]}, {x(a)}", f"vmovd {r}, {x(a)}")
        for op in ["vpmovmskb","vmovmskps","vmovmskpd"]:
            for kind,_ in VREG:
                add(f"{op} {R32[r]}, {kind}{a}", f"{op} {r}, {kind}{a}")
for a in [0,9]:
    for g,m in MEMS:
        add(f"vmovd {x(a)}, dword ptr {g}", f"vmovd {x(a)}, {m}"); add(f"vmovd dword ptr {g}, {x(a)}", f"vmovd {m}, {x(a)}")
for s,size in [("b","byte"),("w","word"),("d","dword"),("q","qword")]:
    for r in ["rax","r8","rdi"]:
        g=r if s=="q" else R32[r]
        for a in [0,9]:
            add(f"vpextr{s} {g}, {x(a)}, 1", f"vpextr{s} {r}, {x(a)}, 1")
            add(f"vpinsr{s} {x(a)}, xmm10, {g}, 1", f"vpinsr{s} {x(a)}, xmm10, {r}, 1")
    for g,m in [MEMS[2],MEMS[6]]:
        add(f"vpextr{s} {size} ptr {g}, xmm9, 1", f"vpextr{s} {m}, xmm9, 1")
        add(f"vpinsr{s} xmm9, xmm2, {size} ptr {g}, 1", f"vpinsr{s} xmm9, xmm2, {m}, 1")

import os, tempfile
os.chdir(tempfile.mkdtemp())
src=".intel_syntax noprefix\n"+"\n".join(g for g,_ in insts)+"\n"
open("t.s","w").write(src)
subprocess.check_call(["as","-o","t.o","t.s"])
subprocess.check_call(["objcopy","-O","binary","-j",".text","t.o","t.bin"])
data=open("t.bin","rb").read()
# per-instruction lengths via objdump
out=subprocess.check_output(["objdump","-d","-M","intel","--no-show-raw-insn","t.o"]).decode()
addrs=[]
for line in out.splitlines():
    line=line.strip()
    if ":" in line and line.split(":")[0].strip().isalnum() and "\t" in line:
        try: addrs.append(int(line.split(":")[0],16))
        except: pass
assert len(addrs)==len(insts),(len(addrs),len(insts))
addrs.append(len(data))
cases=[]
for i,(g,m) in enumerate(insts):
    cases.append((m,data[addrs[i]:addrs[i+1]]))
# emit rust
lines=[]
lines.append("// Generated by checking every case against GNU as (`.intel_syntax noprefix`).")
lines.append("// Each entry: the monoasm statement and the bytes GNU as emits for it.")
lines.append("macro_rules! vex_cases {")
lines.append("    ($check:ident) => {")
for m,b in cases:
    bs=", ".join(f"0x{c:02x}" for c in b)
    lines.append(f"        $check!({m}; [{bs}]);")
lines.append("    };")
lines.append("}")
import re
out="\n".join(lines)+"\n"
out=re.sub(r"\$check!\((.*?); \[", lambda m: "$check!({"+m.group(1)+"}, [", out)
open(os.path.join(HERE,"vex_cases.rs"),"w").write(out)
print(len(cases))
