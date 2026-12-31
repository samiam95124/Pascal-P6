# Adding undefined checking to pgen and llvm binaries

The method used in the interpreters (pint, pmach, cmach) is to keep a large
bitmap with a single bit covering each location in memory. This covers all
globals, locals, stack space and heap space.

To enable this in a pgen or llvm binary the following would be needed:

1. A bitmap of the global space occupied by the program.
2. A bitmap of the stack space.
3. A bitmap of the heap space.

1 is relatively simple to add, but the exact extent of it would not be known
until after linking is done. This could be accomplished by dynamically
allocating that bitmap.

2 presumes we know where the stack space is and what its extent is. The location
is determined at runtime, and again could be dynamically allocated. The size
of it could be a user option.

3 is harder. We need to find out if the operating system allocates that linearly
and where it occurs. Again this could be a user option for size.

If the exact area of the heap cannot be determined, the next option is to handle
heap allocation entirely on our own, using the same plan as the interpreter
(the single word arena header plan).

Since we don't know in advance in which allocation variables lie, we would have
determine at runtime which allocation contains the reference. This could be
reduced if we can determine if the allocations are contiguous. For example,
the heap could begin just after the globals space. The stack could be at a
location after the heap allocation, much like the plan the interpreter uses.
This would be worth wasting a few bits on unallocated locations, just as the
interpreter has bits for all of the space between the heap and the stack.

## What the missing check costs today

With every model compared against the same rejection test standard
(`standard_tests/iso7185prt.cmp`), the pgen and llvm binaries miscompare on
eleven tests. Nine of them come from the lack of undefined checking, and one
from the lack of our own heap management:

| Test | Checks | Expected | Native binary |
|---|---|---|---|
| 1702c | access to an undefined variant component | Undefined location access | no error |
| 1727 | undefined unpacked array accessed | Undefined location access | no error |
| 1730 | undefined packed array accessed | Undefined location access | no error |
| 1743 | undefined variable in an expression | Undefined location access | no error, prints 0 |
| 1811 | loop index undefined after `for` | Undefined location access | no error, prints 10 |
| 1851 | undefined variant after the tag changes | Undefined location access | no error |
| 1918 | function result never assigned | Undefined location access | no error, prints 0 |
| 1704 | undefined pointer dereferenced | Undefined location access | nil pointer dereference |
| 1724 | undefined pointer disposed | Undefined location access | Dispose of nil pointer |
| 1800 | pointer used after dispose | Pointer used after dispose | no error |

In 1704 and 1724 the undefined pointer happens to hold zero, so it is caught as
nil. The eleventh, 1703, is a difference in message text only, in the llvm
runtime ("Nil pointer dereference" for "Dereference of nil pointer").

## How Linux lays out a binary

Measured on amd64 Linux (kernel 7.0, 4 KiB pages) with a small C program, built
position dependent, position independent and static, with address randomization
on and off.

### The program and its globals

The Pascal-P6 native binaries are position independent executables, so the
program is loaded at a different address each run. The layout within it is
fixed. C's globals are merged with the Pascal globals into the same data and
bss, so one extent covers both, and the linker provides its start and end.

### The heap

- By design the heap (the "program break") starts at the end of the program's
  bss, rounded up to the next page, and grows upward. With randomization off
  this is exactly what happens.
- With randomization on, which is the default, the kernel places a random gap
  between the program and the heap. Two runs of the same binary put the heap
  about 417 MB and 621 MB past the end of the program.
- It is not one region. The C library takes small requests from the break area
  but gets large ones (over about 128 KiB by default) from separate mappings
  far away, next to the shared libraries.
- It grows in chunks. The first small request extended the break by 132 KiB.

So the C library's heap is not contiguous with the program, is not a single
region, and cannot be bounded in advance.

### The stack

- It lies near the top of the user address space and grows downward. With
  randomization on the top moves by many megabytes from run to run.
- The mapping starts small (136 KiB) and the kernel extends it downward a page
  at a time as it is touched, up to the stack limit. The limit is 8 MB by
  default and is a per user setting (`ulimit -s`).
- The top can be read at startup and the limit gives the maximum extent, so
  the whole possible range is known at startup even though its address is not
  known in advance.

## The plan for Linux

Nothing can be assumed about where Linux puts the three regions, nor that they
are adjacent. The plan is:

1. **Three bitmaps**, one each for the globals, the stack and the heap. They
   are obtained from the operating system directly (`mmap`), not from the
   heap, which is one of the things tracked. Such memory starts out zero, and
   is backed by real memory only where it is touched, so a bitmap for the
   whole 8 MB stack limit (1 MB at a bit per byte) costs nearly nothing until
   the stack grows.
2. **Logic to find the bitmap** for an address: a compare against the three
   extents, which are fixed after startup. Testing the stack first, then the
   globals, then the heap, keeps the common case to one compare.
3. **Our own heap management.** A single region is reserved at startup, its
   size a user option, and `new` and `dispose` allocate from it on the
   interpreter's plan in place of calling the C library. This gives the heap
   one known extent under one bitmap, and it also gives detection of a pointer
   used after dispose (test 1800), as it does in the interpreter.

### The heap manager

The heap keeps the block layout of the interpreters: a single word header
holding the length, negative for an allocated block, with the blocks end to
end so the heap can be passed over from the bottom. How a free block is found
differs, because the interpreters' search for the first free block that fits
proved far too slow for a native program (the compiler compiling pint took 25
to 45 seconds on it, against 1.4 on the C library's heap):

- A free block of up to 1 KB is kept on a list of the free blocks of exactly
  its size, the link in the space of the block. A Pascal program allocates the
  same few sizes over and again, those of its record types, so allocating and
  disposing are a few operations each with no search. These blocks are not
  split or joined.
- A longer block is rare, and is found by the search, split and joined as in
  the interpreters.

With this the compiler runs at the speed it does on the C library's heap. The
cost is that space freed in one size is not used for another.

## Managing the bitmap

The interpreter is the reference. In `source/pint.pas` the map is read by
`getdef`, written by `putdef` and checked by `chkdef`, all under the `dochkdef`
option. It follows five rules, and the native code must follow the same ones:

1. **Stores set the bit.** Each typed store (`putint`, `putrel`, `putbol`,
   `putchr`, `putadr` and the rest) marks the bytes it writes as defined.
2. **Loads check it.** The matching `get` routines call `chkdef`, which raises
   Undefined location access.
3. **Block copies carry the bits with them.** A move or structured assignment
   sets each destination bit from its source bit, and checks nothing. Copying
   a partly defined record is valid, and the undefined parts stay undefined.
   Checking on a copy would raise false errors.
4. **Allocation clears.** Stack space is marked undefined as it is allocated,
   since the same memory was used by earlier calls, and so is each block
   allocated from the heap.
5. **System and external calls mark what they return.**
   - The runtime's own routines, such as the reads, write into a Pascal
     variable, which already lies under one of the three bitmaps. The runtime
     marks it defined after the write, as `callsp` does in the interpreter.
   - A library external with a `var` parameter (the Ami bindings, for one)
     need not find it defined on entry, and what comes back counts as defined.
     The interpreter does this in its external call layer
     (`source/common/execcommon.pas`). A native binary calls the C routine
     directly, so the generator emits the marking after the call. It knows the
     size of each parameter at the call.

C code never checks the map, so the bits over C's own globals do not matter.

## As implemented

### Turning it on

The check is the `chkundef` option, which is off by default for the native
generators:

    pc prog -chkundef

`pc` passes the option to the compiler, which records it in the intermediate,
and links the checking runtime, `libs/psystem_chk.a`, in place of
`libs/psystem.a`. That library is `psystem.c` compiled with `-DCHKDEF` plus
the entry stubs of `source/pgen/amd64/psystem_def.asm`; the makefile builds it
with the rest on a Linux AMD64 host. On a Mac (Apple arm64, the LLVM
generator) it is `psystem.c` with `-DCHKDEF` alone: a Mach-O program has no
linker symbols for its data, so the runtime finds the globals in the data
segment of the program's header (the zero filled sections last), and the
stack top from the thread. Both the AMD64 generator and the LLVM
generator implement the option. A program compiled without it is the same
code as before.

With `chkreuse` or `breakheap` as well, disposed blocks are not reused, and a
pointer to one is reported as used after dispose.

The rejection tests (`bin/testprt`) are run with the option for the native
models. The rest of the regression runs without it.

### What the generators emit

| Intermediate | Action |
|---|---|
| `lod`, `ldo`, `ind` loads | check the locations loaded |
| `str`, `sro`, `sto` stores, `stom`, `sfs`, `suv`, `sev` | set the locations stored |
| `mov`, `aps`, `ccs` block copies | copy the defined state |
| `mst`, routine entry | set the frame undefined, then the parameters defined |
| `ret` of a function | check the result |
| `inv` | set the location undefined |
| `ivt` | the runtime sets the variant undefined if it changes |
| `chka` | with disposed blocks kept, check the pointer |

The AMD64 generator makes its calls through stubs that take their parameters
on the stack and keep every register and the flags, so a call can go in the
middle of an expression. A check or set of up to 8 locations, which is nearly
all of them, is done in the stub on the bitmap itself. The LLVM generator
calls the runtime direct, and keeps every variable in its frame, since a
variable held in a register has no address to key the bitmap.

An error is reported at the module and line of the access:

    *** Runtime error: prog:6:Undefined location access

### Code that does not keep the defined state

A C routine, or a Pascaline module compiled without the option (the library
modules as shipped), stores without marking what it stores. A call site does
not know what the routine was given to store to. So:

- A module compiled with the option defines a marker symbol,
  `<module>.chkundef$`.
- After a call to a routine of another module, the caller tests that module's
  marker by a weak reference. If there is none, everything that exists is
  set defined: the globals, the heap in use, and the stack above the caller.

This gives no false errors, at the cost of checks missed after such a call.
The runtime keeps the range set undefined since the last time, so that
setting all defined costs only what has changed.

### Cost

`pcom` compiling `pint.pas`:

| Build | Time |
|---|---|
| no checking | 1.4 s |
| AMD64 generator, `chkundef` | 47 s |
| LLVM generator, `chkundef` | 29 s |

### Limits

- Linux AMD64, and a Mac host through the LLVM generator, only. The other
  hosts and the cross machines do not have the checking runtime.
- A call through a procedure parameter or a virtual vector does not test for
  an unchecked module. If such a call reaches one that stores through a
  `var` parameter, a false error can follow.
- Temporaries of the LLVM generator (set and structure function results) are
  taken as defined.
- The heap size (1 GiB of address space) is fixed when `psystem.c` is
  compiled.
