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
(18446744073709551615 for 64 bits). lcardinal and maxlcrd are still the same as
cardinal and maxcrd, and linteger as integer, until the long types are done.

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
