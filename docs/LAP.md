# LAP: The Lisp Assembly Program

LAP is the x86-64 assembler, disassembler, COFF writer and linker that already
exists as a Lisp library in `D:\repositories\lap` (ASDF system `lap`,
package `LAP`). In this system **LAP is the assembler** that the compiler's
code generator and `SYS-RAW` code target (OS.md 1.1, SYS-RAW.md 11): what the
earlier documents call `SYS-ASM` is LAP. This document

1. describes LAP as implemented (sections 3-10), so that the other documents
   can rely on it;
2. fixes how the compiler and `SYS-RAW` use it (section 11);
3. lists the extensions the OS project needs on top of it (section 12).

Sections 3-10 describe the **existing** behaviour of the library
(source: `lap-grammar.md` and the `.lisp` files named in section 1). Sections 11-12
are design requirements for this project.

Cross-references use the form `FILE.md N.M`.

---

## 1. What Exists

| File | Contents |
|------|----------|
| `package.lisp` | package `LAP`; exports `ASSEMBLE`, `ASSEMBLE-TO-FILE`, `ASSEMBLE-TO-OBJECT`, `ASSEMBLE-PE-EXECUTABLE`, `READ-LAP-PROGRAM`, `BUILD-IMPORT-SECTION`, `DISASSEMBLE`, `EMIT-COFF-OBJECT`, `READ-COFF-OBJECT`, `LINK-OBJECTS`, `DUMP-COFF-FILE`, `PROGRAM-COFF-SYMBOLS`, `PEEPHOLE`, `ASSEMBLY-ERROR` |
| `lap.lisp` | register tables, widths (`register?`, `register-width`, `register-for`, `width-bytes`) |
| `lap-grammar.md` | the normative grammar and size-resolution rules |
| `lap-disassembler*.lisp` | the decoder: base, system, legacy, EVEX, extra (x87, BMI, AMX, ...) |
| `lap-assembler-core.lisp` | operand classification, template structure and indexes shared with the target |
| `lap-assembler-table.lisp` | instruction templates **derived from the disassembler** |
| `lap-assembler.lisp` | two-pass assembler with relaxation and fixup records |
| `lap-peephole.lisp` | peephole optimizer |
| `lap-coff.lisp` | COFF (AMD64) object writer |
| `lap-pe-imports.lisp`, `lap-pe.lisp` | PE32+ import tables, reader for `.lap` text, PE writer |
| `lap-linker.lisp` | COFF-object to PE32+ linker |
| `lap-dump.lisp` | `dumpbin`/`objdump`-style dumper |
| `*-tests.lisp`, `lap-test.lisp` | FiveAM test suite (system `lap-test`) |
| `hello.lap`, `hello.exe` | a complete example program |

Dependencies: `alexandria`, `fold`, `function`, `named-let`, `series`. LAP is
MIT-licensed. It is portable Common Lisp and runs on a host Lisp; there is no
target-specific code, so it can run as part of the cross-compiler
(OS.md 1.2) and, once compiled, on the target itself.

---

## 2. Design Principles

1. **Programs are Lisp data.** A program is a list of items (lists and
   keywords). Anything that can build a list can generate code; there is no
   separate macro language.
2. **The disassembler is the specification.** Encoding templates are derived
   from the disassembler, so every instruction the disassembler produces
   re-assembles to the same bytes, and every instruction the assembler emits
   disassembles to the same form (round-trip exact; the tests verify this
   against `iced-x86`).
3. **Explicit sizes, no guessing.** An operand size that cannot be inferred is
   an error, never a default (section 4).
4. **Shortest encoding.** Branches and displacements use the shortest form that
   fits; layout iterates to a fixed point (section 5).
5. **Position independent by default.** Bare label memory references are
   RIP-relative; absolute label addresses must be asked for (section 5.3).

---

## 3. The Source Language

### 3.1 Lexical conventions
Programs are read by the ordinary Lisp reader in package `LAP`
(`read-lap-program` additionally accepts C-style string escapes `\0 \n \r \t \\ \" \xHH`).
Registers, sizes, labels and directives are **keywords**; opcodes are
symbols; names are case-insensitive as read. Integers are Lisp integers
(`#x` hex allowed).

### 3.2 Program items
A program is a list of **items**:

| Item | Meaning |
|------|---------|
| `:name` or `(:label :name)` | define a label at the current address |
| `(opcode operand...)` | an instruction |
| `(:align n [fill])` | pad to a multiple of `n` (power of two); fill byte defaults to `#x90` |
| `(:data size value...)` | raw data; `size` is `:byte :word :dword :qword`; values are integers, labels, `(:offset :label)`, or strings (for `:byte`) |
| `(:data :ascii [:label] "string"...)`, `(:data :asciz [:label] "string"...)` | string conveniences; an optional label is defined before the bytes; `:asciz` appends a zero byte |
| `(:global :label)` | mark a label external (visible to the linker); emits no bytes |

Anything else is an `assembly-error`.

### 3.3 Registers

| Class | Keywords |
|-------|----------|
| 64-bit | `:rax :rcx :rdx :rbx :rsp :rbp :rsi :rdi :r8`-`:r15`, `:rip` |
| 32-bit | `:eax :ecx :edx :ebx :esp :ebp :esi :edi :r8d`-`:r15d` |
| 16-bit | `:ax :cx :dx :bx :sp :bp :si :di :r8w`-`:r15w` |
| 8-bit | `:al :cl :dl :bl :spl :bpl :sil :dil :r8b`-`:r15b`; `:ah :ch :dh :bh` (only encodable without REX) |
| vector | `:xmm0`-`:xmm31`, `:ymm0`-`:ymm31`, `:zmm0`-`:zmm31` (16-31 need EVEX) |
| mask | `:k0`-`:k7` |
| MMX / x87 | `:mm0`-`:mm7`, `:st0`-`:st7` |
| control / debug / tile | `:cr0`-`:cr15`, `:dr0`-`:dr15`, `:tmm0`-`:tmm7` |
| segment | `:es :cs :ss :ds :fs :gs` |

Every register keyword has an intrinsic width (`:byte :word :dword :qword
:xmmword :ymmword :zmmword :mask :mmword :x87 :tile`), obtained with
`(register-width r)`; `(register-for width index)` maps a hardware number to a
register keyword.

### 3.4 Memory operands: the `@` form
A memory reference is `(@ [segment] address)`:

```lisp
(@ :rax)                         ; [rax]
(@ (+ :rsp 8))                   ; [rsp+8]
(@ (- :rsp 16))                  ; [rsp-16]
(@ (+ :rbp (* :rax 8) 32))       ; [rbp+rax*8+32]
(@ (+ :rip :table))              ; rip-relative reference to a label
(@ :table)                       ; absolute displacement (see 5.3)
(@ :gs (+ 0 #x18))               ; gs:[0x18]
(@ (+ :rax (* :zmm3 4)))         ; VSIB: vector index register
```
The address expression is canonicalized to base + index*scale + displacement:
at most one 64-bit base (or `:rip`), at most one index (not `:rsp`; or a vector
register for gathers/scatters), scale in {1,2,4,8} (default 1), and a
displacement formed from the sum of constants and label offsets. `(@ (+ :rip
16))` is a raw rip displacement; `(@ (+ :rip :label))` is rip-relative to the label.

### 3.5 Operands
An operand is a register, a memory reference, an immediate integer,
`(:offset :label)` (absolute address of a label as an immediate), or a bare
label keyword (branch target, relative).

### 3.6 Instruction forms

```lisp
(opcode [size] operand ...)
```
- **Nullary:** `(ret)`, `(nop)`, `(hlt)`, `(iretq)`, `(cli)`, `(sti)`, ...
- **Unary/binary:** `(mov :rax :rbx)`, `(add :ecx 1)`, `(mov :qword (@ :rsp) 0)`.
- **Ternary `imul`:** `(imul :eax :ecx 5)`.
- **Extensions:** `(movzx :rax :byte (@ (+ :rsi 1)))`, `(movsx :rax :eax)`,
  `(movsxd ...)`; the source size is given **only** when the source is memory.
- **String instructions:** `(movs :qword)`, wrapped by `(rep (movs :qword))`,
  `(repe (cmps :byte))`, `(repne (scas :byte))`.
- **Prefix wrappers:** `(lock (cmpxchg ...))`, `(bnd (call ...))`,
  `(addr32 (movs :dword))`; `lock` is accepted only on lockable opcodes
  with a memory destination.
- **Vector (SSE/AVX/AVX2/FMA):** operands in Intel order, no size specifier:
  `(addsd :xmm0 (@ :rax))`, `(vaddps :ymm0 :ymm1 :ymm2)`,
  `(cvtsi2sd :xmm0 :dword (@ :rax))` (the one exception).
- **EVEX (AVX-512):** a trailing decoration list
  `(:evex :mask :k1 :zero t :broadcast :dword :rounding :rn :sae t)`.
- **Gather/scatter:** `(vpgatherdd :xmm1 (@ (+ :rax (* :xmm3 4))) :xmm2)`.
- **System:** `(lgdt (@ :rax))`, `(lidt (@ :rax))`, `(ltr :ax)`, `(mov :rax :cr0)`,
  `(rdmsr)`, `(wrmsr)`, `(invlpg (@ :rax))`, `(swapgs)`, `(iretq)`, `(sysretq)`,
  `(xsave (@ :rax))`, `(fxsave64 (@ :rax))`, `(wbinvd)`, `(in :al 1)`, `(out :dx :eax)`.
- **x87:** `(fld :tword (@ :rax))`, `(fadd :st0 :st3)`, `(fnstsw :ax)`.
- **BMI/ADX/CRC32/MOVBE, AMX, 4FMAPS, PadLock:** supported as in `lap-grammar.md` 5.

Branches use the mnemonics the disassembler emits (`jmp je jne jb jbe ja jae jl
jle jg jge js jns jo jno jp jnp jrcxz loop ...`). **Aliases (`jz`, `jnz`, ...) are
not accepted.** `call` and `jmp` accept a label, a register, or a memory operand
(`(call (@ (+ :rip :__iat_exitprocess)))`).

---

## 4. Size Resolution (Normative)

1. **Explicit size** (`:byte :word :dword :qword`) fixes the operation width;
   any register of a different width is a **static type mismatch** error.
2. **Omitted size**: inferred from register operands; all general registers must
   agree. With **no register operand** (memory + immediate, unary memory) the
   size is **ambiguous** and an error: write `(mov :dword (@ :rax) 1)`.
3. **Shifts and rotates** (`rol ror rcl rcr shl shr sal sar`): the count
   (`:cl` or an immediate) is always 8 bits and ignored for width inference; a
   memory destination requires an explicit size.
4. **Extensions** (`movzx movsx movsxd`): destination width from the register;
   a register source determines its own width; a memory source **requires**
   the source size; destination must be strictly wider.
5. **Vector, string and 3-operand `imul`:** widths come from the opcode (vector,
   string) or the destination register (imul); see 3.6.
6. **Disassembler invariant:** emits a size only when the operands do not imply
   it, so printed output is always re-assemblable.

---

## 5. The Assembler

### 5.1 API
```lisp
(assemble program &key (origin 0) (enforce-pic *pic-mode*) externs relocatable)
  => code-bytes label-alist [relocations]
(assemble-to-file program pathname &key origin if-exists enforce-pic)
  => pathname label-alist
(assemble-to-object program pathname &key (code-align 16))
  => pathname label-alist                       ; COFF object, section 6
```
- `code-bytes` is an `(unsigned-byte 8)` vector.
- `label-alist` is a list of `(label . address)` sorted by address; addresses
  are `origin` plus offset.
- `externs` is an alist `(label . address)` for labels defined outside the
  program (for example import-address-table slots or the fixed addresses of
  static-space objects).
- Errors are `assembly-error` (reader `get-message`).

### 5.2 Algorithm
**Two passes with relaxation.**
1. *Layout*: encode every item against the label addresses of the *previous*
   round, recording a per-item size floor. Branch and displacement sizes can
   only **grow**, so the iteration terminates (limit 200 rounds, otherwise
   `"Layout did not converge"`).
2. *Emit*: with the final label table, produce the bytes and the fixup list.

The encoder picks the shortest matching template: `jmp`/`jcc` use `rel8` when
the target is in range and `rel32` otherwise; displacements use `disp8` when
they fit; immediates use the sign-extended short form when they fit.

### 5.3 Labels, PIC mode and absolute references

| Source form | Meaning | Relocation kind when `relocatable` |
|-------------|---------|------------------------------------|
| `:x` as a branch/call target | relative displacement | `:rel32` |
| `(@ (+ :rip :x))` | rip-relative memory | `:rel32` |
| `(@ :x)` (bare label) | PIC mode (default): becomes rip-relative; non-PIC: absolute 32-bit displacement | `:rel32` or `:addr32` (`:abs-disp`) |
| `(:offset :x)` as an immediate | absolute address; 32-bit sign-extended or 64-bit depending on the operand size | `:addr32` / `:addr64` (`:abs-imm`) |
| `(:data :dword :x)` / `(:data :qword :x)` | absolute address data | `:addr32` / `:addr64` |

`*pic-mode*` (default true) rejects constructs that embed an absolute label
address; pass `:enforce-pic nil` for non-PIC programs (this is how the runtime
core, which lives at fixed static addresses below 2 GiB, is assembled:
OS.md 2.1).

### 5.4 Relocatable output
With `:relocatable t`, references to labels the program does not define (and
absolute references to its own labels) are **not** resolved. The code holds the
**addend**, and a third value lists the relocations as `(offset label kind)`
with `kind` one of `:rel32`, `:addr32`, `:addr64`. This is the interface to
the COFF writer and the linker.

### 5.5 Diagnostics
Typical `assembly-error`s: undefined label, label defined twice, label that is
also an extern, bad directive, bad alignment, ambiguous operand size, static
type mismatch, immediate out of range, unencodable operand combination.

---

## 6. COFF Output

`assemble-to-object` and `emit-coff-object` write a **relocatable AMD64 COFF
object**:

- machine `#x8664`; one **`.text`** section (characteristics `#x60500020`,
  alignment from `:code-align`, default 16, up to 8192) holding the code
  **and any `(:data ...)` items** (they are part of the instruction stream); an
  optional **`.data`** section (`#xC0300040`) when `:data-bytes` is supplied to
  `emit-coff-object` directly.
- **Symbols** (18 bytes each, long names in the string table): every label is a
  symbol, **external** (class 2) when named by `(:global ...)`, otherwise
  **static** (class 3); labels referenced but not defined become **undefined
  externals** (section 0). `program-coff-symbols` computes the specs.
- **Relocations** (10 bytes): `:rel32` -> `IMAGE_REL_AMD64_REL32` (4),
  `:addr64` -> `ADDR64` (1), `:addr32` -> `ADDR32` (2); the addend stays in the
  code bytes (`patch-addends`).
- `read-coff-object` parses such files (and objects from other toolchains) into
  `coff-object`/`coff-section`/`coff-symbol` structures.

LAP's output is the **base layer** of the system's COFF; the unified Lisp symbol
table, auxiliary records and Lisp sections of COFF.md are added on top
(section 12.1).

---

## 7. The Linker and PE Writer

### 7.1 `link-objects`
```lisp
(link-objects objects pathname &key imports (entry :main)
                                    (image-base #x140000000) (subsystem :gui))
  => pathname alist-of-(external-symbol . rva)
```
- `objects`: pathnames or `coff-object`s.
- Executable sections (`CNT_CODE`, #x20000000) are concatenated into the
  image `.text` at RVA `#x1000`; all other loaded sections into `.data`; each
  input section keeps its own alignment. Discardable and info sections
  (`#x00000800`, `#x02000000`) are dropped.
- External symbols are resolved across objects (`defined more than once` is an
  error); the remaining undefined symbols are looked up in the IAT symbols of
  `imports`, which become the image's `.idata`.
- Relocation types applied: `ADDR64`, `ADDR32` (error if the address does not fit
  in 32 bits), `ADDR32NB`, `REL32` through `REL32_5`. The image has a **fixed
  base** (no base relocations).
- Entry point is the external symbol `entry`.

### 7.2 `assemble-pe-executable`
Single-step path for one program: assembles at origin `#x1000` with the import
slots as `externs`, lays out `.idata`, and writes the PE32+ file (header sizes:
section alignment `#x1000`, file alignment `#x200`).

### 7.3 Imports
`(build-import-section imports base-rva)` where
```lisp
imports = ((:dll "USER32.DLL" :functions (("MessageBoxA" :__iat_messageboxa) ...)) ...)
```
returns the `.idata` bytes, the alist of IAT symbols, and the data-directory
plist. Programs call `(call (@ (+ :rip :__iat_messageboxa)))`.

### 7.4 Example (`hello.lap`)
```lisp
(:data :ascii :title "LAP Assembly\0")
(:data :ascii :message "Hello from LAP, Boss! Pure Lisp-generated machine code.\0")
(:label :main)
  (sub :rsp 40)
  (xor :ecx :ecx)
  (lea :rdx (@ (+ :rip :message)))
  (lea :r8  (@ (+ :rip :title)))
  (xor :r9d :r9d)
  (call (@ (+ :rip :__iat_messageboxa)))
  (xor :ecx :ecx)
  (call (@ (+ :rip :__iat_exitprocess)))
  (add :rsp 40)
  (ret)
```

---

## 8. Peephole Optimizer

`(peephole program)` returns an equivalent, smaller-or-equal list; idempotent
(iterates to a fixed point).

- **Window rules:** delete `nop`, self `mov` (non-dword), shifts/rotates by 0,
  `push r; pop r`, a jump to the immediately following label, the second of
  `mov a,b; mov b,a`; drop a `mov` overwritten by the next; `mov r64,imm` ->
  32-bit form when the value fits unsigned; `cmp r,0` -> `test r,r`.
- **Flag-changing rules** (`mov r,0` -> `xor`; `add/sub r,±1` -> `inc/dec`;
  `add/or/xor r,0`; `and r,-1`) fire only when flags are **provably dead**
  (the next flag writer is reached before any reader).
- **Whole-program passes:** jump threading through `jmp` chains; removal of
  unreachable instructions after `jmp`/`ret` up to the next label.
- **Limits:** no analysis across labels (flags assumed live at labels,
  branches and end of program); wrapped instructions (`lock`, `rep`, ...)
  are never touched; 32-bit operations are never identities (they
  zero-extend).

The compiler runs `peephole` on each component's instruction list after
register allocation (COMPILER.md 7) unless the function is naked
(SYS-RAW.md 10) or the instruction list is marked `(:no-peephole)`.

---

## 9. The Disassembler

```lisp
(disassemble bytes &optional (offset 0) (end (length bytes))) => list of LAP items
```
- Produces exactly the forms of section 3, with branch targets as labels
  `:L-<hex offset>` inserted where they land on an instruction boundary inside
  the range; bytes that cannot be decoded become `(:data :byte n)`.
- Coverage: the full integer ISA, x87, MMX, SSE through SSE4.2, AVX, AVX2,
  FMA, AVX-512 (EVEX, masking, broadcast, rounding), BMI1/2, ADX, SHA, AES,
  CET shadow-stack, AMX, system and virtualization instructions.
- **Policy**: redundant or meaningless prefixes are emitted as data so
  re-assembly stays byte-exact; 67-prefixed implicit-address instructions
  appear as `(addr32 ...)`.
- `(map-instructions function bytes &optional offset end)` calls *function* on
  each instruction, its start, its end and its branch target (or nil), for
  callers that need addresses; `disassemble` and the dumper are built on it.
- Used by DISASSEMBLE on the target (D184), the dumper (section 10), the monitor (OS.md 14), the golden tests of
  SYS-RAW.md 15, and the crash backtrace code that prints instructions around
  a faulting pc.

---

## 10. The Dumper

`(dump-coff-file pathname &key stream disassemble hex-limit)` prints headers,
section table, relocations, symbols (COFF objects) and data directories, imports and
exports (PE images). Executable sections of AMD64 files are disassembled with
relocations and branch targets annotated; other sections are hex dumped up to
`hex-limit` bytes. Returns `:object` or `:image`. Used to inspect FASLs
(FASL.md 2) and saved cores (SAVE-RESTORE.md 2) as COFF/PE files.

---

## 11. Use by the Compiler and SYS-RAW

### 11.1 Syntax correspondence
Earlier documents sketched assembly in an informal Intel style. The
**authoritative syntax is LAP's**:

| Informal (earlier docs) | LAP |
|-------------------------|-----|
| `mov rax, [rbx+8]` | `(mov :rax (@ (+ :rbx 8)))` |
| `lea tmp,[A]; shr tmp,9; mov byte [r12+tmp],0` | `(lea :tmp (@ A)) (shr :tmp 9) (mov :byte (@ (+ :r12 :tmp)) 0)` |
| `or qword [r13+0x30],1` | `(or :qword (@ (+ :r13 #x30)) 1)` |
| `mov rax, gs:[0x18]` | `(mov :rax (@ :gs (+ 0 #x18)))` |
| `lock cmpxchg [r13+0x30], rcx` | `(lock (cmpxchg (@ (+ :r13 #x30)) :rcx))` |
| `call [fdefn+off]` | `(call (@ (+ :rax off)))` |
| `jmp [r8+40]` | `(jmp (@ (+ :r8 40)))` |
| `int3; .byte 0` | `(int3) (:data :byte 0)` |
| `ud2; .byte code` | `(ud2) (:data :byte code)` |
| `lea rax,[rip+Knf]` | `(lea :rax (@ (+ :rip :knf)))` |
| `rep movsq` | `(rep (movs :qword))` |
| `.align 16`, `.quad x` | `(:align 16)`, `(:data :qword x)` |

The compiler's `SYS-ASM` forms in the VOP definitions (COMPILER.md 5.2) and
the `define-naked` / `sys:asm` bodies of SYS-RAW.md 10 are written directly in
this syntax; there is no translation layer.

### 11.2 Registers in TNs
The compiler maps hardware register numbers to keywords with
`(register-for :qword n)` and uses `register-width` to validate that a
VOP's operand classes agree with the instruction (REGISTERS.md 1).

### 11.3 Labels
Compiler-generated labels are keywords produced by `(intern (format nil
"~A.~D" prefix n) "KEYWORD")`, unique within a component. Labels that are
**entry points** (simple-fun XEPs, KREC stubs of COMPILER.md 9.5, trampolines)
are `(:global ...)` in objects so that the symbol table (COFF.md 3) records
them; local labels stay static.

### 11.4 Assembly modes
The current CLC path (D126) uses LAP's default PIC policy, `:relocatable t`
for single-section COFF units and resolved assembly for the kernel PE.
The following modes concern the planned immobile layout.

- **Compiled Lisp code** (non-naked): assembled with `:relocatable t`,
  `:enforce-pic nil`, because references to immobile fdefns/symbols and static
  space use 32-bit absolute operands (OS.md 2.1) and rip-relative operands to
  the code header's constants; code never moves (GC.md 6.9).
- **Boot stub and naked code** (SYS-RAW.md 10): same, with `(:align 16)`
  between functions.
- **Host tools and tests**: `assemble` with `:origin` set to the final
  address and no relocations.

### 11.5 Peephole
Applied per component (section 8); fixed-offset code such as the
pseudo-atomic exit sequence (COMPILER.md 5.3) must be emitted inside a
`(:no-peephole ... )` region, because the trap code expects the exact
instruction bytes.

---

## 12. Extensions Required for the OS

LAP today targets Windows-style PE programs. The following changes make it the
system assembler. Each is additive and leaves existing programs unchanged.

### 12.1 Sections
- **Directive `(:section :name [:flags ...])`**: selects the current section;
  items go to the named section. Default is `.text`. Names are at most 8
  characters (COFF.md 4). Standard names: `.text`, `.data`, `.rodata`,
  `.bss`, plus the Lisp sections of COFF.md 4 and FASL.md 3.
- Labels belong to the section in which they are defined; the symbol's section
  number is set accordingly (today it is always `.text`/`.data`).
- `(:bss size)` reserves zero-fill space without bytes in the file.
- Relocations are attached to the section containing the fixup.

### 12.2 Symbol binding and kinds
- `(:global :x)` (exists), plus `(:weak :x)` and `(:local :x)`.
- `(:type :x :function|:object)` sets the COFF symbol type (functions
  have type `0x20`, as `dumpbin` shows them).
- `(:size :x n)` records the extent (used by the debugger).

### 12.3 More relocation kinds
Needed in addition to `:rel32`, `:addr32`, `:addr64`:

| Kind | COFF type | Use |
|------|-----------|-----|
| `:addr32nb` | 3 | image-relative addresses in tables |
| `:rel32-1`...`:rel32-5` | 5-9 | rip-relative with trailing immediate bytes (the linker already applies them; the assembler should emit them instead of adjusting the addend) |
| `:secrel32` / `:section` | 11 / 10 | offsets within a section (code-object constants, debug info) |
| Lisp-specific | `0x8000+` | layout-id, fdefn, static-symbol, TLS-index and `abi` fixups from FASL.md 6 / COFF.md 9 (carried as ordinary COFF relocations with symbol references; resolved by the Lisp loader, not by LAP's PE linker) |

### 12.4 Data directives
`(:data :qword (:offset :x))` already yields an `ADDR64`; add
`(:data :dword (:rel :x))`, `(:data :dword (:diff :a :b))` (label difference,
for jump tables and pc-to-source maps), and `(:data :zero n)`.

### 12.5 Symbolic constants
Allow `(:equ :name expr)` with Lisp-evaluated expression, or (preferred) rely
on Lisp itself: constants such as `+thread-pa-offset+` come from
`define-raw-struct` (SYS-RAW.md 8.3) and are spliced into forms with backquote.
No assembler-level macro facility is needed.

### 12.6 Local label scope
Compiler-generated labels are globally unique keywords, so no local-label
mechanism is needed; hand-written naked code uses `(:scope name items...)`
which prefixes label names inside with `name.` to avoid clashes.

### 12.7 Alternate loader instead of PE
`link-objects` writes a PE32+ image with a fixed base. The Lisp system needs
two other consumers of LAP's COFF objects: the **Lisp linking loader**
(FASL.md 7) that places code in immobile space and applies relocations, and the
**core writer** (SAVE-RESTORE.md 2). Both read LAP COFF objects directly
(`read-coff-object`); `link-objects` remains for the **boot image**
(BOOT.md 2) and host test programs.

### 12.8 Instruction coverage and aliases
- Accept the common aliases `jz jnz jc jnc jna jnae ja ... setz ...
  cmovz ... sal` and `ret`/`retn` as synonyms mapping to the canonical
  mnemonics, to make hand-written code more readable.
- Verified coverage of every instruction the intrinsics of SYS-RAW.md 6 use
  (`lgdt lidt ltr invlpg rdmsr wrmsr cli sti hlt pause cpuid rdtsc rdtscp xgetbv
  xsetbv swapgs iretq in out lock xadd/cmpxchg/cmpxchg16b bts/btr mfence
  lfence sfence popcnt lzcnt tzcnt bsr bsf bswap rep movs/stos`); each gets a
  golden-bytes test.

### 12.9 Debug information
LAP records, per instruction, the source form index and byte range so that the
compiler can build pc-to-source maps (COMPILER.md 7): a fourth return value of
`assemble` (an alist `(item-index start end)`), without changing the
other results.

### 12.10 No-peephole regions
`(:no-peephole item ...)` marks a region the assembler must emit exactly as
written: no instruction substitution, branch relaxation across the region
boundary, or alignment changes inside it. It is required for trap sequences
whose bytes the runtime decodes (REGISTERS.md 8) and for naked functions
(SYS-RAW.md 10); sections 8 and 11.5 rely on it. Labels inside the region
remain visible outside it.

### 12.11 Dependencies
The full host system needs the libraries in section 1. For self-hosting (D126),
`clc-selfhost.lisp` takes `lap.lisp`, `lap-assembler-core.lisp` and
`lap-assembler.lisp` from the ASDF system alongside the generated encoding
tables. DJOS compiles that source in a CL-only `LAP` package. `lap-target.lisp`
supplies the table loader in place of the host's disassembler probes. The five
`lap-disassembler*.lisp` files follow (D184), for DISASSEMBLE and the
debugger's `:dis` on the target.

---

## 13. Testing

- The existing suite (`lap-test`) covers: assembler/disassembler round trips
  over every encoding family, size-resolution errors, relaxation,
  peephole rules, COFF read/write, PE import generation, linker
  relocation types, and the dumper.
- Added by this project: golden-byte tests for every intrinsic expansion
  (SYS-RAW.md 15), a test for each new directive of section 12, and a
  **bootstrap fixpoint** test: assembling the runtime core on the host and
  on the target gives identical COFF objects.

---

## 14. Conventions

LAP follows the project's Lisp naming conventions: predicates end in `?`
(`register?`), error-message readers are `get-`prefixed (`get-message`),
internal state is in special variables with earmuffs, and public data structures
(`coff-symbol`, `coff-section`, `coff-object`, `pe-section`) have read-only
slots. New code in LAP (section 12) follows the same rules.

---

## 15. Cross-References

- OS.md 1.1, 1.2, 2.1, 14: dialect, bootstrapping, runtime vector, monitor.
- SYS-RAW.md 6, 8.3, 10, 11, 15: intrinsics, raw structs, naked functions, assembler syntax (now defined here), tests.
- COMPILER.md 5.2, 5.3, 7, 9.5: VOP generators, pseudo-atomic, assembly, KREC stubs.
- COFF.md 3, 4, 5, 9 and FASL.md 3, 6, 7, 10, 13: symbols, sections, relocations, loader, compiler output.
- REGISTERS.md 1: register numbering and roles.
- BOOT.md 2 and SAVE-RESTORE.md 2: PE/COFF boot image and core files.
