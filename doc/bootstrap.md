# Bootstrapping the toolchain from stale host executables

Pascal-P6 is written in Pascaline and compiles itself, so building it needs a
working `pc`, `pcom` and `pgen` for the host first. Normally `configure`
restores those from the host's cell in the hosts tree. This document describes
what to do when the executables in that cell are too old to build the current
sources, or do not run at all, and no other host is at hand to cross build a
fresh set.

The method was worked out on a Windows 10 host (MSYS2 mingw64, gcc 15.2) in
December 2026, when the Windows cell held executables from July 2026 and the
tree was at the v0.5 release. The examples are from that case. Nothing in the
method is particular to Windows.

## When it is needed

The cell's executables are stale when the tree has moved on in a way they
cannot follow. The signs seen in practice:

- `pc` rejects `bin/pc.ins` ("No such instruction", `"end" without conditional
  block`). The instruction file syntax changed after the executable was
  built: here, `windows begin` had become `begin windows`.
- The executables do not load. See "Repairing executables that do not load"
  below.
- Programs compile but do not link, because a library has gained a dependency
  the old `pc` does not put on its link line.

If the cell's `pc` reads the current `pc.ins` and links a hello program, none
of this is needed: run `bin/build`.

## The principle

The old compiler does not have to understand the current *build*. It only has
to compile the current *sources* of three programs. So:

1. Give the old executables the environment they were built for, which is
   the `pc.ins` of their own commit.
2. With that, compile the current `pgen`, `pcom` and `pc`. The result is the
   current toolchain, as compiled by the old one.
3. Rebuild the three with themselves, and again, until the output stops
   changing.
4. Install them in `bin` and run the normal build.

Each generation is kept in a directory of its own, so that a failed step
never leaves `bin` without a working compiler.

## Before starting

**A path without spaces, for the old toolchain.** The current `pc` quotes the
file names it passes to `pcom`, `pgen` and the C compiler, and the tools take
a quoted name whole. Executables from before that change (the end of December
2026) do not: under a path with a space, `pcom` fails with `File open fail`.
So the stages that run old executables must be run from a path without
spaces. On Windows the short (8.3) form of the path serves, if the volume has
short names:

    C:\Users\SCOTTF~1\projects\PASCAL~1

but note that MSYS2's bash expands a short current directory back to the long
form for the programs it starts, while Git for Windows' bash leaves it alone.

Make takes a space as the end of a file name whatever the toolchain, and
fails with `overriding recipe for target`. `setpath.bat` gives the makefile
the short form of a project path that has spaces; on a host with no short
form the project has to be in a path without spaces.

**The C side.** Initialise the submodules and build the runtime libraries
with make, which needs no Pascal compiler:

    git submodule update --init
    . ./setpath
    make

On Windows that builds `libs/win64` and copies it to
`hosts/windows/x86/bit64/libs`.

**The C compiler found first.** On Windows, a second mingw on the path ahead
of MSYS2's (Git for Windows carries one) makes `gcc` fail without any message,
because its compiler proper loads the wrong DLLs. Put `/c/msys64/mingw64/bin`
first.

## Repairing executables that do not load

The Windows executables committed in July 2026 were rejected by Windows as
"not a valid Win32 application", which bash reports as `cannot execute binary
file: Exec format error`. They carried a `.debug_line_str` section at an
address outside the image:

    $ objdump -h pc.exe | grep debug_line_str
      0 .debug_line_str 00000055  0000000100000000  ...

They had been linked by a cross linker (ld 2.34) against a `main.o` assembled
on Windows by a newer assembler (2.46), which emits that section; the old
linker did not know where to place it. The section holds debug strings only,
so removing it gives a working program:

    objcopy -R .debug_line_str pc.exe pc_fixed.exe

A sound executable shows the section at an address inside the image, after
the other debug sections.

## Stage 0: the old toolchain in its own environment

Find the commit the cell's executables came from, and take the instruction
file of that commit:

    git log -1 --format=%h -- hosts/windows/x86/bit64/bin/pc.exe
    mkdir stage0
    cp bin/pc.exe bin/pcom.exe bin/pgen.exe stage0
    git show <commit>:bin/pc.ins > stage0/pc.ins

`pc` reads `pc.ins` from its own directory and finds the libraries by the
relative paths in it (`../libs`, `../hosts/...`), so the stage directory must
be one level below the project root.

Put it first on the path and prove it on a small program:

    export PATH="$PWD/stage0:$PATH"
    pc hello -r
    ./hello

If this fails, the old toolchain cannot be used and the bootstrap has to go
through the interpreters instead (see the end of this document).

## Stage 1: the current sources through the old toolchain

Build the library modules the tools use, and put them where the build script
does:

    pc libs/source/strings -r
    pc libs/source/parse -r
    cp libs/source/strings.o libs/source/parse.o libs
    cp libs/source/strings.o libs/source/parse.o hosts/windows/x86/bit64/libs

Then the three programs:

    pc source/pgen/amd64/pgen -r
    pc source/pcom -r
    pc pc/pc -r

Two things can go wrong here, and they are different in kind.

**The old compiler rejects the current source.** This is the case the method
cannot get round: the sources use a language feature the old `pcom` does not
have. It did not happen across July to December 2026. If it does, go back
through the history to a commit the old compiler accepts, bootstrap to that,
and repeat from there.

**The compile succeeds and the link fails.** The old `pc` composes the link
line, so it lacks whatever the libraries have come to need since. Here the
services library had started to use Winsock, and every link ended in
undefined references to `WSAStartup` and its neighbours. Have `pc` list its
actions, take the link command it prints, and run it with the missing
library added:

    pc source/pgen/amd64/pgen -r -a > pgen.log 2>&1
    grep "gcc .* -o " pgen.log | grep -v " -c " | tail -1

    <that command, with backslashes turned to slashes> -lws2_32

A gap found this way is usually a fault in the current `pc` as well, since
nothing has exercised it on this host. This one was: `pc` named `ws2_32` only
for networked programs. Fix it in `pc/pc.pas` before the next stage, or
stage 2 fails the same way.

Collect the results:

    mkdir stage1
    cp pc/pc.exe source/pcom.exe stage1
    cp source/pgen/amd64/pgen.exe stage1/pgen.exe
    cp bin/pc.ins stage1

The instruction file is now the current one. Put `stage1` first on the path
in place of `stage0` and compile the hello program again.

## Stages 2 and 3: the fixed point

Stage 1 is the current toolchain compiled by an old compiler. Rebuild it with
itself, keep the assembly, and rebuild once more:

    pc source/pgen/amd64/pgen -r
    pc source/pcom -r
    pc pc/pc -r

    mkdir stage2 ref
    cp pc/pc.exe source/pcom.exe stage2
    cp source/pgen/amd64/pgen.exe stage2/pgen.exe
    cp bin/pc.ins stage2
    cp pc/pc.s source/pcom.s source/pgen/amd64/pgen.s ref

    <put stage2 first on the path, and run the three builds again>

    cmp pc/pc.s ref/pc.s
    cmp source/pcom.s ref/pcom.s
    cmp source/pgen/amd64/pgen.s ref/pgen.s

Stage 2 is the current compiler's code, but generated by the old code
generator's output. Stage 3 is the current compiler compiled by the current
compiler. When the assembly of stage 3 is identical to that of stage 2, the
toolchain reproduces itself and nothing of the old one is left in it. If they
differ, build another generation; if they never settle, there is a code
generation fault to find.

Compare the assembly and not the executables: the assembly is what the
compiler and code generator produced, while an executable can carry a link
time stamp and so differ between two identical builds.

## Installing and building

    cp pc/pc.exe bin/pc.exe
    cp source/pcom.exe bin/pcom.exe
    cp source/pgen/amd64/pgen.exe bin/pgen.exe
    cp source/pgen/amd64/pgen.exe bin/pgen_amd64.exe

Then run the normal build, which rebuilds everything with the new tools,
these three included:

    build -B -r

Check the result before trusting it: each executable loads, a program
compiles and runs natively, and the same program runs as a deck under `pint`:

    pc hello -r && ./hello
    pc hello -pint -r && pint hello.p6 hello.out

Then run the regression, and only then update the hosts tree. Remove the
stage directories when done.

## Updating the hosts tree

On Linux, `make hostinstall` snapshots `bin` and `libs` into the cell. On
Windows, as of December 2026, it must not be used as it stands: it copies the
libraries from the working `libs` directory, which holds what `configure`
restored and not what was just built (the Windows build puts its libraries in
`libs/win64` and the cell directly), so it would put the old libraries back.
It also names files a Windows build does not make. Copy the built programs
from `bin` to the cell's `bin` instead, and leave the cell's `libs` as the
build left them.

Before committing, check every executable in the cell for the misplaced
section described above, and look at the size of the cell: the programs are
linked with full debug information.

## What the 2026 Windows bootstrap found

For the record, the faults that surfaced, apart from the stale cell itself:

- `pc` did not link `ws2_32` for programs that are not networked, though the
  services library needs it. Fixed in `pc/pc.pas`.
- `bin/build` stopped at the screen test programs (`graphics_test`,
  `terminal_test` and the window and widget tests): the capture and event
  modules they use, and the `windowc` library, were built only by the Linux
  part of the makefile. Fixed: the `win64` target builds them, and
  `bin/testscreenprog` runs the tests on Windows.
- The wrapper batch files and `configure.bat` passed their script path to
  bash unquoted. Fixed.
- `setpath.bat` set `PASCALP6` with backslashes, which the shell make hands
  its commands to removes. It now sets forward slashes, and the short form of
  a path with spaces.

The stages took about two and a half minutes each on that machine, and the
full build twenty.

## A host with no executables: the seed from another host

A host that has never been built has no stage 0, and the tree carries no
deck of the compiler to interpret. The LLVM target gets round that, because
what it generates is not tied to the machine that generated it: on a host
that works, compile the tools through the target and keep the IR, then
compile and link that IR on the new host. The Mac (Apple arm64) cell was
made this way from a linux host in December 2026.

On the working host, with the option that names the new machine given to the
code generator (`-arm64_mac+` for the Mac; pc gives it by itself only on a
Mac, so there the generator is run again by hand on the decks pc left):

    pc libs/source/strings -llvm -bp=<dir> -r -a
    pc libs/source/parse -llvm -bp=<dir> -r -a
    pc source/pgen/llvm/pgen -llvm -bp=<dir> -r -a
    pc source/pcom -llvm -bp=<dir> -r -a
    pc pc/pc -llvm -bp=<dir> -r -a

    <each "pgen_llvm <deck> <ll> ..." line pc listed, with -arm64_mac+ added>

On the new host, build the runtime and services with make (`make mac`),
compile each `.ll` with clang as pc does (`clang -g3 -O2
-Wno-override-module -c`), and link each program in the order pc listed:
`main.o`, the objects leaves first and the program last, `services.a`,
`psystem.a`, `-lm -lpthread`. That is stage 1. Put it in a stage directory
with `bin/pc.ins` and go on from "Stages 2 and 3" above, comparing the `.ll`
files in place of the assembly. On the Mac stage 2 and stage 3 were
identical, and identical to the IR from linux but for the source path.

## If the old toolchain cannot be used at all

When no native `pc` or `pgen` works but `pcom` does, the code generator can
be run as an interpreted deck under `pint`, which is far slower (tens of
minutes for one large module) but needs nothing else. That route is described
under "Bootstrap technique used" in `WIN64_BRINGUP_FINDINGS.md`.
