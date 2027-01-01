# Plan to implement extended math

## cardinal types

The cardinal types appear in pcom, but are declared as identical to integer.
To implement them properly, we need a new set of unsigned operators in the back
end. For example, adi becomes adc for "add cardinal".

Extended range types are covered in doc/pascaline.odt 6.31 extended range types.
Special attention must be paid to the combination of cardinals and integers.
This is covered in the table there. A cardinal that is assigned or passed as
and integer must be range checked for integer before the assignment. In 
practice this means checking for 0..maxint since cardinals cannot contain
negative. For any operator that combines integer and cardinal, this means the
cardinal is converted (range checked) to integer before the operation.

## linteger and lcardinal

linteger or long integers are double precision types, meaning 128 bits. This
means there must be a set of double precision operators. For example, adi 
becomes adl, etc.

For promotion, each single precision operand must be promoted to double
precision. An assignment from single to double must be extended, zero extend
(cardinal) or sign extend (integer). For a binary operator like add, the
single precision operand must be promoted to double before the operation.

## implementation

The catalog of p-machine operators must stay within 256 to not change the way
it works. If there is not room, there are measures we can do to cut the number
of needed p-machine codes.

The binary generation, pgen or llvm, should be done first. The reason for this
is the interpreters will need to be able to perform the base math to implement
the new operators.

The output routines that convert binary to ascii will need to be extended. For
this the method is that they will be changd to take lcardinal, the largest 
unsigned type. Then any integer or cardinal can simply be extended to lcardinal.
For linteger, the sign must be separated into another parameter then removed
from the operand to make it lcardinal and then passed.
## cardinal as implemented

Cardinal is now its own type, 0..maxcrd, with maxcrd the all ones machine word
(18446744073709551615 for 64 bits). The long types are covered further on.

### the operators

The cardinal operators are named with a 'u' (unsigned), not the 'c' the plan
above gave, since that would collide with the character forms (chkc, grtc,
lesc and so on) and with mpc and mdc. Where the integer instruction is typed by
a letter, the cardinal one is the same with the type 'u'.

| Instruction | pint/pmach/cmach | pgen | Meaning |
|---|---|---|---|
| chku lo hi | 173 | 261 | bounds check, bounds compared as cardinals |
| adu | 181 | 256 | add, overflow is a carry |
| sbu | 182 | 257 | subtract, overflow is a borrow |
| mpu | 183 | 258 | multiply |
| dvu | 184 | 259 | divide |
| mdu | 185 | 260 | modulo |
| fltu | 186 | 262 | cardinal to real, top of stack |
| flou | 228 | 263 | cardinal to real, second on stack |
| grtu | 229 | 264 | greater |
| gequ | 230 | 265 | greater or equal |
| lesu | 231 | 266 | less |
| lequ | 232 | 267 | less or equal |
| andu | 233 | 268 | and, without the negative check of and |
| ioru | 234 | 269 | or |
| xoru | 250 | 270 | xor |

The interpreters take these from the free codes, and 255 remains free. pgen has
no 256 code limit, and its own pseudo instructions already use some of those
codes, so there they are numbered above 255.

Everything else uses the integer instructions, as a cardinal is held as the
integer of the same bit pattern: load, store, indirect, constants (ldci with
the pattern, which appears negative above maxint), return, equ/neq, odd, and
the case and jump instructions. There is no square, increment or decrement for
cardinal: sqr is done as a multiply through a temporary, and succ, pred and
the for loop step as ldci 1 and adu/sbu. not is ldci -1 and xoru.

### integer and cardinal together

The compiler follows the table of 6.31: integer with cardinal gives integer.
The cardinal operand is converted by chki 0 maxint, ahead of the operator. The
same conversion is done where a cardinal is assigned or passed to an integer.
An integer assigned or passed to a cardinal is checked by chki 0 maxint as
well, which finds the negatives.

The exception is an integer operand the compiler can see is not negative: a
constant, or a variable of a subrange that starts at 0 or above (a byte, for
example). That joins the cardinal as a cardinal, with no check, and the result
is cardinal. Without this, c+1 for c above maxint would be an error.

An integer constant above maxint is typed cardinal. A subrange is of cardinal
if its upper bound is above maxint, and of integer otherwise. A cardinal, or a
subrange of one, cannot index an array, be the base of a set, or be a variant
tag. A case selector can be cardinal, with its value treated as the integer.

### input and output

There are four new system routines, each taking the radix as the last
parameter, in place of one routine per radix:

| Routine | Parameters | Meaning |
|---|---|---|
| wru | file, value, width, radix | write cardinal |
| wuz | file, value, width, radix | write cardinal with leading zeros |
| rdu | file, variable, radix | read cardinal |
| rduf | file, variable, field, radix | read cardinal with field |

A read into a subrange of cardinal is not checked against the subrange.

### type digest

A cardinal is 'u' in the type digest, and so in the linkage name of a routine
with a cardinal parameter, where it used to be x(0,maxint)i. The modules in
other languages that name such routines change with it: that is
network_wrapper.asm, and the tables from tools/extgen/network.syms.

## linteger and lcardinal as implemented

linteger and lcardinal are two machine words, 128 bits for a 64 bit word, held
low word first. maxlint is 170141183460469231731687303715884105727 and maxlcrd
is 340282366920938463463374607431768211455. An integer constant above maxcrd
is typed lcardinal.

### how a long is held

A long does not fit the expression stack as a value, so it is treated as a set
is: the stack holds its address. The result of an operator goes to a temporary
of the routine, whose address is the last operand of the instruction and is
left as the result. A long is assigned by mov, passed as a value parameter by
its address and copied by the routine called, and returned as a function
result the way a set or record is.

In pcom it is a structure form of its own (longs), not a scalar. So a long is
not an ordinal: it cannot be a for loop control, a case selector, an array
index or the base of a set, and there are no subranges of long (a subrange
whose bounds go above maxcrd is an error). A fixed cannot be a long. A
constant can be a long literal, another long constant, or the negative of one,
but long constant expressions are not folded.

### the operators

All operands are addresses of longs, except where an integer (i), cardinal (u)
or word (lo, hi) is marked.

| Instruction | Stack | Result | pint/pmach/cmach | Was | pgen | Meaning |
|---|---|---|---|---|---|---|
| adl | a b d | d | 14 | retp | 271 | add long integers |
| sbl | a b d | d | 93 | incb | 272 | subtract |
| mpl | a b d | d | 94 | incc | 273 | multiply |
| dvl | a b d | d | 98 | chkb | 274 | divide |
| mdl | a b d | d | 99 | chkc | 275 | modulo |
| adk | a b d | d | 103 | decb | 276 | add long cardinals |
| sbk | a b d | d | 104 | decc | 277 | subtract |
| mpk | a b d | d | 128 | reti | 278 | multiply |
| dvk | a b d | d | 129 | retr | 279 | divide |
| mdk | a b d | d | 134 | ordb | 280 | modulo |
| anl | a b d | d | 136 | ordc | 281 | and |
| orl | a b d | d | 139 | equb | 282 | or |
| xrl | a b d | d | 141 | equc | 283 | xor |
| ngl | a d | d | 145 | neqb | 284 | negate long integer |
| abl | a d | d | 147 | neqc | 285 | absolute value of long integer |
| eql | a b | boolean | 151 | geqb | 286 | equal |
| gtl | a b | boolean | 153 | geqc | 287 | greater, long integers |
| gtk | a b | boolean | 157 | grtb | 288 | greater, long cardinals |
| sxl | i d | d | 159 | grtc | 289 | integer to long, sign extended |
| zxl | u d | d | 163 | leqb | 290 | cardinal to long, zero extended |
| lti | a | integer | 165 | leqc | 291 | long integer to integer, checked |
| ltu | a | cardinal | 169 | lesb | 292 | long integer to cardinal, checked |
| kti | a | integer | 171 | lesc | 293 | long cardinal to integer, checked |
| ktu | a | cardinal | 199 | chkx | 294 | long cardinal to cardinal, checked |
| ltk | a | a | 200 | ordx | 295 | check the long is in both long types |
| fll | a | real | 201 | incx | 296 | long integer to real |
| flk | a | real | 202 | decx | 297 | long cardinal to real |
| mkl | lo hi d | d | 204 | retx | 298 | make long from low and high words |

Less, less or equal, greater or equal and not equal are made from these with
a swap of the operands and notb. succ and pred add and subtract a constant 1,
sqr multiplies the operand by itself, odd is an and with 1, and not is an xor
with all ones (maxlint for a linteger, which must not be negative).

The interpreters have no free codes for these. They take codes whose action
was the same as that of another code: the typed forms of ret, inc, dec, chk,
ord and the comparisons, each of which does exactly what its integer or
address form does. The intermediate keeps all of the old mnemonics. pint, as
the assembler, now stores the code of the form that remains (retp, reti, retr
and retx as reta, incb as inci, and so on), and the freed code executes the
long instruction. The "Was" column gives the mnemonic that used to have the
code. ordi is kept as the one ord code, which still does nothing, so that the
addresses of the generated code do not move. 255 remains free.

pgen and the LLVM generator do not expand the long instructions inline. Each
becomes a call of a routine in psystem.c of the same name (psystem_adl and so
on), through the same path as a system routine call.

Overflow of a long operator is IntegerValueOverflow, a zero divisor
ZeroDivide, and the divisor of mod must be above zero as for integer. The
checked conversions give ValueOutOfRange.

### mixing the types

The compiler follows the table of 6.31. When either operand is long, the
other is extended to long (sxl or zxl), and the result is lcardinal if both
operands are unsigned and linteger otherwise. Unsigned here means cardinal,
lcardinal, or an integer or linteger the compiler can see is not negative (a
constant, or a subrange variable that starts at 0 or above), as for cardinal.
Where an lcardinal meets a signed operand it is converted to linteger, with
the ltk check that it is not above maxlint, and the same check is made where
one long type is assigned or passed to the other. A long with a real is
converted to real.

A long assigned or passed to an integer or cardinal is narrowed with a range
check (lti, ltu, kti, ktu). ord and chr of a long narrow it to integer first,
and T(x) converts between the types in either direction.

### input and output

| Routine | Parameters | Meaning |
|---|---|---|
| wrl | file, address, width, radix | write long integer |
| wlz | file, address, width, radix | write long integer with leading zeros |
| wrk | file, address, width, radix | write long cardinal |
| wkz | file, address, width, radix | write long cardinal with leading zeros |
| rdl | file, address, radix | read long integer |
| rdlf | file, address, field, radix | read long integer with field |
| rdk | file, address, radix | read long cardinal |
| rdkf | file, address, field, radix | read long cardinal with field |

These are system routines 116 to 123 in the interpreters.

### type digest

linteger is 'l' and lcardinal is 'k' in the type digest and in linkage names.
The network library declares its addresses as lcardinal, so its linkage names
changed from 'u' to 'k', and those parameters are now passed by address as
two words. The C wrappers take the network address from the low word, ignore
the high word of a value, and clear it in a result. The interpreter external
call tables (tools/extgen) pass them the same way.

### not done

- pint and pmach treat the most negative linteger (-maxlint-1) as an
  overflow in some operators where cmach and the native code allow it.
- A runtime error in a long operator of native code reports from psystem, not
  with the line of the program.
- The pint debugger does not print long variables as longs.
- source/parser.pas (the language server front end) still has the old types.
- The arm64 generator has the same changes as amd64 but has not been run.


## sreal and lreal as implemented

The plan for these was given apart from the above: see the Pascaline
specification, 6.32. sreal is the single precision real, and lreal the long
one. Neither processor in use has a real longer than 64 bits in hardware, so
lreal is the same 64 bit real as real in every back end. It is still a type
of its own to the compiler, with its own instructions, and a back end with a
longer real need only implement them.

### how an sreal is held

An sreal is four bytes in store, aligned to four (srealsize and srealal in
the machine parameter block). It is never four bytes anywhere else. Loading
it widens it to real, and it is a real on the stack and in a register. So
there is no stack form, parameter form or result form for sreal apart from
that of real:

- An sreal value parameter is passed as a real. The routine that gets it
  rounds it to sreal in place in its parameter, in its prologue, by a load as
  real and a store as sreal to the same address.
- An sreal function result is held in the result as a real, and returned as
  one.
- A var parameter, and an array, record, pointer or file of sreal, have the
  four byte form.

### the operators

The instructions are the real instruction with s added for sreal and l added
for lreal. The forms of the plan, ads and adl, were taken: adl is the add of
linteger, and the type letter s is the set (lods, rets). So adr gives adrs
and adrl.

| Real | sreal | lreal | sreal form is |
|---|---|---|---|
| lodr ldor indr | lodrs ldors indrs | lodrl ldorl indrl | load four bytes, widen |
| strr sror stor | strrs srors stors | strrl srorl storl | round, store four bytes |
| ldcr | ldcrs | ldcrl | the constant rounded |
| ltcr | ltcrs | ltcrl | load four bytes of a fixed, widen |
| adr sbr mpr dvr sqr | adrs sbrs mprs dvrs sqrs | adrl sbrl mprl dvrl sqrl | the real one, result rounded |
| ngr abr | ngrs abrs | ngrl abrl | the real one |
| equr neqr geqr grtr leqr lesr | equrs ... | equrl ... | the real one |
| flt flo | flts flos | fltl flol | integer to sreal, widened |
| trc rnd | trcs rnds | trcl rndl | the real one |
| retr | retrs | retrl | the real one |

The result of an sreal operator is rounded to what an sreal holds, so that
the arithmetic of sreal is that of the single precision real, and gives the
same result in every back end.

The conversions between the kinds are:

| Instruction | Meaning |
|---|---|
| wdrs | widen the sreal on top of the stack to real |
| wdos | widen the sreal second on the stack to real |
| wdrl | widen the real on top of the stack to lreal |
| wdol | widen the real second on the stack to lreal |
| nrrs | narrow the real on top of the stack to sreal, rounding it |
| nrrl | narrow the lreal on top of the stack to real |

Only nrrs does anything. The others are there to mark the place where a back
end whose kinds differ on the stack would convert.

In the interpreters only the instructions that differ have a code: lodrs,
ldors, strrs, srors, indrs, stors, adrs, sbrs, mprs, dvrs, sqrs, flts, flos
and nrrs. These took the free code 255 and the codes of instructions that are
the same to the interpreter as another: equa and neqa (as equi and neqi),
lodc, ldoc, indc and sroc (as lodx, ldox, indx and srox), ckvx, ckvb and ckvc
(as ckvi), ivtb and ivtc (as ivtx) and cvbb and cvbc (as cvbx). Every other
sreal and lreal instruction is assembled as the real one, ldcrs is assembled
as ldcr of the rounded constant, ltcrs as ldors, and the conversions that do
nothing as no instruction. The interpreter instruction catalog did not grow.

The generators take the same view. rlname in pgen/independent.pas gives the
instruction to generate for each form, and only the load, store, flts, flos
and nrrs of sreal have code of their own (cvtss2sd and cvtsd2ss on amd64,
fcvt on arm64, fpext and fptrunc in LLVM).

### mixing the types

The compiler follows the table of 6.32: the result of two kinds is the longer
of them. The shorter operand is widened (wdrs, wdos, wdrl, wdol), and a real
assigned or passed to a shorter kind is narrowed (nrrs, nrrl). All three are
assignment compatible with each other, and T(x) converts between them.

An integer with an sreal is converted to sreal (flts, flos), and the result
is sreal. A cardinal, linteger or lcardinal with an sreal is converted to
real, and the result is real. A real constant is of type real, so s*0.1 is a
real, and is rounded if it is assigned to an sreal. The standard functions
sin, cos, exp, ln, sqrt and arctan take and give a real.

Constant expressions of the real kinds are done as real.

### input and output

An sreal is written by the real routines, with a default field of 14, which
gives the 8 digits that carry an sreal. It is read by:

| Routine | Parameters | Meaning |
|---|---|---|
| rsr | file, address | read sreal |
| rsrf | file, address, field | read sreal with field |

These are system routines 124 and 125 in the interpreters. They read a real
and round it.

A fixed sreal is the constant class h in the intermediate (c h).

### type digest

sreal is 'h' and lreal is 'g' in the type digest and in linkage names. real
remains 'n'.

### not done

- lreal is the same as real. A back end with a longer real would implement
  the l instructions and the wdrl, wdol and nrrl conversions.
- A cardinal, linteger or lcardinal with an sreal gives a real, not an sreal.
- The standard functions of real give a real for an sreal argument.
- Constant expressions of sreal are done in real precision.
- source/parser.pas (the language server front end) still has sreal and
  lreal as real.
- The arm64 generator has the same changes as amd64 but has not been run.

## saturated operators as implemented

See the Pascaline specification, 6.36. The operators are:

| Operator | Meaning | Level |
|---|---|---|
| /+ | saturated add | as + |
| /- | saturated subtract | as - |
| /* | saturated multiply | as * |

The scanner takes each as one symbol, and only outside of ISO 7185 mode. In
Pascal a / is never followed by a sign or a *, so nothing that compiled
before reads differently.

A saturated operator does not overflow. A result past the end of the type is
left at the end it passed. As 6.36 says, there is no standard value for the
two ends, and the test is

    a >= maxint
    a <= -maxint

Here the ends are those of the machine word, which is what a processor with
saturated instructions gives:

| Type | Upper | Lower |
|---|---|---|
| integer | maxint | -maxint-1 |
| cardinal | maxcrd | 0 |

### the operators

| Instruction | Meaning |
|---|---|
| adsi | add integers saturated |
| sbsi | subtract integers saturated |
| mpsi | multiply integers saturated |
| adsu | add cardinals saturated |
| sbsu | subtract cardinals saturated |
| mpsu | multiply cardinals saturated |

The operands are integer or cardinal, and integer with cardinal is reconciled
as for the plain operators. The operators are also done in constant
expressions.

In the interpreters these took the codes of instructions that are the same
as another: strc and stoc (as strx and stox), retb (as retc), and lodb, ldob
and indb (as lodx, ldox and indx). The instruction catalog did not grow.

In the generators:

- amd64 has saturated add and subtract only for packed bytes and 16 bit
  words, so the operators are done by the overflow and carry flags of the
  plain instruction.
- arm64 has sqadd, uqadd, sqsub and uqsub for 64 bits, but only on the
  vector registers, and no 64 bit saturated multiply. For a single word it
  is as short to use the flags, and that is what is generated.
- LLVM has intrinsics for the saturated add and subtract (llvm.sadd.sat and
  so on), which are used, so the target's own instructions are taken where
  it has them. The multiply is done by the multiply with overflow.

### operator overloads

/+, /- and /* can be overloaded as any other operator:

    operator /+(a, b: color): color;

In the link name of the overload they are $sadd, $ssub and $smul.

### not done

- The vector and matrix forms of 6.36. They need the matrix mathematics of
  6.35, which is not implemented.
- linteger and lcardinal operands.
