# The LLVM IR code generator

The third pgen target. It translates the Pascal-P6 intermediate (`.p6`) to
textual LLVM IR (`.ll`), which clang compiles and links:

    source.pas -> pcom -> source.p6 -> pgen_llvm -> source.ll -> clang -> executable

It consumes the same intermediate as the AMD64 generator, the `amd64_sysv`
calling convention deck, and reproduces each routine's frame as pcom laid it
out for that convention, so every frame offset in the deck is honored as is.
LLVM does the rest: instruction selection, register allocation, the platform
calling convention, and optimization.

## Using it

    pc <program> -llvm          build through the LLVM target
    regress --llvm              the regression in llvm mode
    testprog --llvm <program>   one test program

`-llvm` is the executable (pgen) mode with the LLVM code generator and clang
in place of pgen and gcc. It is the default: the instruction file
(`bin/pc.ins`) selects it with the `llvm` instruction, and `-pgen` on the
command line selects the native generator instead. The tools for the mode
are set under the `llvm` tag:

    llvm
    ...
    begin llvm
       cc "clang"
       codegen "pgen_llvm"
       modulepath "../libs/llvm"
       exclude "../libs/llvm"
    end

Manual invocation:

    pcom program.pas program.p6 -amd64_sysv
    pgen_llvm program.p6 program.ll -amd64_sysv+
    clang -g -o program libs/llvm/main.o program.ll libs/psystem.a -lm -lpthread

A program's Pascal units must all come from one generator: an object built by
pgen and one built here do not interoperate (the frame layout and the call
protocol differ). pc checks the origin of each object it would reuse (the
generator leaves its `.ll` or `.s` beside it) and rebuilds one from the other
generator. The Pascal library modules therefore exist per generator: `strings.o`
and `parse.o` for this target are in `libs/llvm`, built by `bin/build`
(`llvmlib`). The C archives (`psystem.a`, `services.a`, `terminal.a`, ...) are
shared; their wrappers are called with the plain Pascal signature.

## Files

    pgen.pas          the generator (overrides the shared module's hooks)
    registers.pas     the register module: no registers, LLVM allocates them
    mpb.pas           machine parameter block (as amd64)
    endian.pas        endian mode (as amd64)
    pgen.ins          module path for the build

The runtime pieces the target needs in C are shared with the amd64 target on
linux and live in `source/pgen`: `main.c` (the program entry), `psystem_exc.c`
(the exception frames), `psystem_goto.c` (non-local goto) and
`psystem_mods.c` (the module chain), all in `psystem.a` except the entry,
which builds to `libs/main.o` and `libs/llvm/main.o` (Makefile `main`). The
generator builds to `bin/pgen_llvm` (`bin/build`).

## How it differs from the AMD64 generator

**Frames.** One `alloca` per routine holds the frame pcom laid out: the
display, the integer and real register pads, the function result slot,
locals, temporaries. Overflow parameters (beyond the six integer and six
real registers) are plain arguments spilled into the frame at the offsets
pcom assigned above the mark. The frame is zeroed at entry (file variables
must start closed).

**Scalar variables.** The frame's address escapes (into the display, and to
every callee), so LLVM can promote nothing in it to a register. Each frame
offset the routine's code accesses is therefore a named slot, `%lvN` for
offset -N, defined in the prologue as either an `alloca` of its own, which
mem2reg promotes, or the address of the frame bytes. The prologue is written
when the routine is complete, after its nested routines, so the choice is
made with everything known. A slot stays in the frame when a nested routine
reaches it through the display, when it lies in a structure (array, record,
set, file, container), when it is accessed in more than one way, when its
address is taken and no scalar symbol names it, or when the routine has a try
block or is the target of a non-local goto (a longjmp back into the routine
must find its variables in memory). Scalar locals, value and reference
parameters, the two words of a container parameter, the function result and
the for-loop and with temporaries are what leaves the frame. A scalar whose
address is taken (passed by reference) keeps its own alloca, which LLVM
treats conservatively.

**Addresses.** An address is an `i64` in the expression trees. The pointer
it was made from is remembered, and address arithmetic (`ixa`, `inc`, `cxs`)
is done on that pointer with `getelementptr`, so that LLVM knows which object
a store lands in; an `inttoptr` would let it touch any variable.

**Static links and structured results.** Every Pascal routine takes a
leading `ptr nest` parameter, the static link: the frame base of its caller,
which LLVM passes in the static chain register (r10 on x86-64). The prologue
rebuilds the x86 ENTER display from it, copying the entries of the outer
levels. r10 carries no argument and is caller-saved, so the C thunks of the
library modules, which the deck cannot tell apart from Pascal externals, are
called the same way and ignore it. C code that enters a Pascal procedure
(`pacall` in `libs/source/support.c`, the event callbacks) loads r10 with the
display of the procedure value.

Set and structure function results live in the caller's result frame, an
`alloca`. The caller leaves its address at offset `sfoslot` of the frame the
static link names, just before the call, and the callee's prologue fetches it
from there; it then maps the positive frame offsets pcom uses for the result
onto it. Only a routine whose result frame is accessed fetches it, so the
program block, entered from the module entry with no static link, does not
follow a null one. Nothing on the call path is shared between threads.

**Values.** Expression trees become SSA values, one per node result (two for
fat pointers), all `i64` or `double`. Duplicated call nodes (`duptre`) share
one call result.

**Control.** Labels are basic blocks; case tables become `switch`. Exceptions
are setjmp/longjmp frames through the shared shim (`psystem_exc.c`): `bge`
reserves a frame in the routine, links it as the innermost of the thread and
sets its jump buffer with `psystem_setjmp`, `thw` longjmps to the innermost
frame with the vector, `mse` rethrows to the enclosing one. The pointer to
the innermost frame is thread-local in the shim; the generated code never
touches it. Non-local goto: a routine that is the target of one keeps a table
of (label, jump buffer) in its frame, and the goto finds it through the
target's display entry (`psystem_llvm_ipj`), dropping the exception frames
it leaves. Checks use the
`llvm.*.with.overflow` intrinsics and branch to `psystem_errore`, declared
`noreturn`: the check then costs a compare and a branch, and does not make
LLVM reload every global after it.

**Module chain.** An object cannot fall through into the next one. Each module
registers its entry in the `psystem_llvm_mods` section; the linker
concatenates the entries in link order, which is the initialization order pc
established, and `psystem_llvm_nextmod` walks them. The walker is
`source/pgen/psystem_mods.c`, in `psystem.a`: the amd64 target chains its
modules the same way on linux. Module initializer strips
(`cal` between routines) are spliced into their owning routine with a local
return dispatch.

**Constants and globals.** Strings, sets, templates and constant tables are
private globals. A module's scalar globals (integer, real, boolean, char,
enumeration, subrange, pointer) are each a global of their own under the
exported name `module.symbol`, so LLVM can tell them apart from each other
and from the arrays. The rest live in one zero-initialized byte array at the
offsets pcom assigned, each symbol an alias at its offset.

## Cross machines

The IR carries no machine assumptions beyond the machine parameter block
the generator was built with, so the same generator serves other machines:
clang targets them, and the runtime is C. `pc -arm -bit64`, `pc -riscv
-bit64`, `pc -x86 -bit32`, `pc -arm -bit32` and `pc -riscv -bit32` select
them (`-x86 -bit64` is the host); the machine blocks of `bin/pc.ins` set
`clang --target=...` with a static link against the machine's cross glibc
(the `gcc-<triple>` and `libc6-dev-<arch>-cross` packages; riscv32 has
none, so it uses a prebuilt riscv32-ilp32d glibc toolchain from
toolchains.bootlin.com installed as `/opt/riscv32-linux-gnu`), and take the
runtime from the llvm directory of the machine's hosts tree leaf, which
`make llvmrt` builds. The register save and restore behind the exception
frames and the non-local goto is `psystem_jmp.c`, one assembly body per
machine.

The model follows the machine's word: integers and pointers are 4 bytes on
a 32 bit machine, reals 8 on both. The 32 bit machines compile with
`pcom32` and generate with `pgen_llvm32`, the same sources built with the
32 bit machine parameter block (`-mp=source/mpb32`; `bin/build` makes
them), and link the `WRDSIZ32` runtime. In the generator the integer type is
`i64` in every template and `os` substitutes `i32` in the 32 bit build; the
frame pads are sized from the block (the result slot and the real saves are
real wide, so the two pads differ there), and the mixed value overflow
parameters of the 64 bit model (a real passed in an integer slot) do not
arise, a real not fitting a word.

`regress_qemu` builds the ISO 7185 conformance test for every machine and
runs it under `qemu-user`; it passes on all six. The test prints maxint and
the integer bit length, which the 32 bit machines report as 2147483647 and
31 against the 64 bit golden file; the script checks those two lines for
the 32 bit values and sets them aside in the comparison.

## Windows

On a Windows host the target is the default, as on linux, and `-pgen`
selects the native generator. It builds with the MSYS2 MINGW64 clang
(`mingw-w64-x86_64-clang`, which configure looks for), which compiles the IR
and drives the GNU linker of the mingw toolchain. A Windows target built on
another host (the cross build of the Windows tools on linux) stays with the
native generator.

The deck is the `amd64_sysv` one, as everywhere. What is particular to
Windows:

- **The generator is told the machine.** pc passes `-win64+` to `pgen_llvm`,
  which for this generator names the machine and not the deck. It decides
  one thing: where the dead word ahead of a fat pointer goes in a parameter
  list. Under System V it follows five integer words; under the Windows x64
  convention, where every parameter takes the next of four positions
  whatever its type, it follows three parameters of any kind. That is the
  rule the AMD64 generator follows for win64, so the library wrappers of the
  Windows cell (`services.a`, `terminal.a`, ...) are called as they are.
- **The runtime is a build of its own.** The win64 `psystem.a` has the
  assembly exception and entry code of the AMD64 generator, which still
  uses the older mechanisms on Windows. The target's runtime, `psystem.a`
  with the C shim and the C entry `main.o`, is built by `make win64` into
  `hosts/windows/x86/bit64/libs/llvm`, where the Windows block of pc's
  `begin llvm` finds it ahead of the cell's own libraries. `strings.o` and
  `parse.o` built through the target go there too (`bin/build`).
- **The shim.** A `long` is the machine word in the shim, and Windows has a
  4 byte `long`, so `psystem_exc.h` makes it `long long` there, as
  `psystem.c` does. `psystem_jmp.c` has a body for the Windows x64
  convention, which adds rdi, rsi and xmm6 to xmm15 to the preserved set.
- **The module chain** needs nothing: the GNU linker provides the section
  bounds for a COFF link as well. lld does not, so the link must not use it.
- **Objects.** pc compiles the IR with `-fno-addrsig`; the GNU linker does
  not know clang's address significance section.

An object built here and one built by the AMD64 generator do not
interoperate on Windows (the five protocols of `unified_native_abi.md`
still differ there), which pc already enforces per object.

## Mac

On a Mac host (Apple arm64) the target is the one way to an executable: the
AMD64 and arm64 generators do not write Mach-O objects. pc takes it as the
default there and passes `-arm64_mac+` to `pgen_llvm`, which, like `-win64+`
on Windows, names the machine and not the deck. It builds with the clang of
the Xcode command line tools. What is particular to the Mac:

- **The static link.** The Apple arm64 convention has no static chain
  register: clang passes a `nest` parameter as an ordinary first one, which
  would put every parameter of a C library wrapper one place on. The static
  link is the `swiftself` parameter there instead, which travels in x20, a
  callee saved register that a C routine leaves alone. `pacall` in
  `libs/source/support.c` loads x20 on a Mac.
- **No dead word.** The dead word ahead of a fat pointer belongs to the
  register counts of the x86 conventions. The library wrappers of the Mac
  take the convention of the machine as it is, so none is passed.
- **The module chain.** A Mach-O section is named by segment and section, so
  the entries go to `__DATA,__p6_mods`, and `psystem_mods.c` takes the bounds
  from the linker's `section$start` and `section$end` names.
- **The shim.** `psystem_jmp.c` gives its arm64 body the leading underscore
  of a Mach-O C symbol, and no `.type`.
- **The runtime and the libraries** are built by `make mac` into `libs`,
  where pc finds them as on linux. The runtime is on the Ami stdio, as on
  linux. services, network, terminal and windowc are the linux models of Ami,
  which the Mac shares; sound (CoreMIDI and AudioToolbox, with no synthesizer
  plugins) and graphics (Cocoa) are the Mac's own. Their wrapper files are
  name translations, a jump each: services has an arm64 file, and the
  makefile turns the x86 files of the others into arm64 Mach-O ones
  (`MACWRAP`). network links the OpenSSL of Homebrew, which
  `tools/openssllink.sh` finds.
- **No register pad.** The widget wrappers that take a string after five
  integer words declare the dead word as a parameter; not on a Mac.
- **Callbacks.** The thunks of `support.c` are in `MAP_JIT` memory, made
  writable for the thread while one is written.
- **Constructors.** A Mach-O link runs the constructors of different objects
  in link order, not by priority, so a library that another's constructor
  calls sets itself up at the first call (the event handler of Ami).
- **Undefined checking** (`-chkundef`) is there: `psystem_chk.a`.

The regression passes on a Mac in the pint, pmach, cmach, package and llvm
models, the screen tests included: the character ones in a tmux session, the
picture ones on the desktop against the C tests' own Mac standards
(`bin/testscreenprog`). There is no pgen model. Not there yet: an Intel Mac.

## Status

Passes the regression in llvm mode: the sample programs, the ISO 7185
compliance test, Pascal-P2 and P4, the PRT rejection tests, Pascaline, and
the strings, services and network library tests.

Limits, as of this writing:

- amd64_sysv deck only; linux, and windows with the mingw toolchain (the
  section bounds `__start_`/`__stop_` are GNU ld's; a `-static` link works
  as for gcc).
- No debug metadata yet: `emitline` writes line comments, not `!DILocation`.
- `ctb` is not implemented.
- The IR carries no target triple; pc passes `-Wno-override-module`.
  Built and tested against clang 18 (Ubuntu 20.04) and clang 21 (Ubuntu 26.04).
- The IR uses opaque pointers, so clang 15 or later is needed; an older
  clang rejects every module ("expected type"). configure checks the
  default clang and offers to upgrade one that is too old.
