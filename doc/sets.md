# Sets of any size

A set in Pascal-P6 was a fixed 256 members, 0..255, held in 32 bytes. A set is
now of the size its base type needs, so that `set of 0..65535` is a set of 8192
bytes. There is no limit on the size of a set other than the memory for it.

```pascal
type big = set of 0..65535;
     sml = set of 0..100;

var b: big; s: sml; i: 0..65535; k: integer;

begin

   b := [1000, 40000..40010];
   i := 50000; b := b+[i];
   k := 60000; b := b+[k];
   s := b*s;
   if s <= b then writeln('included')

end.
```

## The form of a set

- A set is a string of bits in memory, from member 0 up. Member n is bit n mod
  8 of byte n div 8. This is the form the 32 byte set had.
- The size of a set type is found from the highest value of its base type. It
  is a whole number of base sets of 32 bytes, each of 256 members. A base type
  up to 255 gives the 32 byte set as before, so `set of char`, the sets of the
  compiler and the sets passed to the libraries are unchanged.
- The lowest member is 0. A base type with a negative value is error 169, as
  before. So is `set of integer`, which has no size that can be held.
- A set is moved as a structure, by its address and size. That was true before
  this change.

## Sets of different sizes

Sets of compatible base types are used together whatever their sizes. The size
of each set is known when the program is compiled, and is given to each
operation.

- **Operators.** The result of `+`, `*` and `-` is a temporary of the size of
  the larger operand. The shorter operand is read as empty past its size.
- **Comparisons.** `=`, `<>`, `<=` and `>=` compare over the larger of the two,
  the shorter being empty past its size.
- **in.** A value outside the set is not a member. It is not an error.
- **Assignment.** `a := b+c` leaves a set of the size of `a`. A shorter result
  is extended with no members. A longer result is cut to the size of `a`, and
  with checks on it is an error if it has a member outside the base type of
  `a`. This is the set check there has always been, now made over the size of
  the set assigned.
- **Value parameters** are treated as assignments to the parameter. A set
  passed by `var` must be of the type of the parameter.

## Set constructors

The size of a constructor is the size its largest member needs.

| Member | Size |
|---|---|
| A constant | What the constant needs. `[1000]` is a set of 128 bytes. |
| A variable or expression of a subrange, character, boolean or enumerated type | What the highest value of the type needs. |
| An integer or cardinal expression | The size of the set the expression is destined for. |

An integer has no bound that can be used. The set the expression is destined
for is the variable assigned, or the parameter passed to. So in

```pascal
var b: set of 0..65535; k: integer;

b := [k, k+1]
```

the constructor is a set of the size of `b`. A value outside that set is a
run time error, "Set element out of range".

Where there is no such set, as in `[k] <= b`, an integer member gives a base
set, as it did before, and a value above 255 is the same run time error. See
"Not done" below.

Note that arithmetic on a subrange gives an integer, so `[i+1]` with `i` of
`0..255` is an integer member.

## How it is compiled

The compiler gives each set instruction the sizes it works on. These are the
instructions that changed:

| Instruction | Parameters | |
|---|---|---|
| `sgs n` | size of set | Singleton set |
| `rgs n` | size of set | Range set |
| `uni l r d` | sizes of left, right, result | Union |
| `int l r d` | sizes of left, right, result | Intersection |
| `dif l r d` | sizes of left, right, result | Difference |
| `inn n` | size of set | Membership |
| `equs l r`, `neqs l r`, `geqs l r`, `leqs l r` | sizes of left, right | Comparisons |
| `chks lo hi n` | bounds, size of set | Set bounds check |

No instruction was added. A set is extended to a longer size by its union
with the empty set, into a temporary of that size: `uni n 32 d`.

The loads, stores and moves of a set (`lao`, `lda`, `mov` and so on) take
their sizes from the type, and did not change.

### Set constants

A set constant is of the size its members need, in the `ldcs` instruction and
in the value of a `fixed` set (`c p`). The compiler holds it as a list of base
sets. In the intermediate:

- A base set is the list of its members, as before: `ldcs (   3   7)`.
- A longer set has its size in bytes before the list. A run of members is
  written as `l..h`, and the list is continued on the following lines after
  eight items, to the closing `)`:

```
ldcs    640 ( 250..260 5000)
ldcs    8192 ( 1 300 302 304 306..309 311 313 315
         317 319 321 400..402 1000 2000 3000 4000
         65535)
c p 128 ( 2 500 999)
```

The constant members of a constructor all go to the constant, and the other
members are placed at run time with `sgs` or `rgs` and joined to it.

The value of a `fixed` set is written at the size of its type. A member past
that size is error 303.

pint stores the constant in its constant area at that size, and pmach and
cmach load what pint assembled. The generators hold the constant as a list of
base sets and write it out as bytes.

### Back ends

- **pint, pmach.** A set is worked on a base set at a time, with the set
  operations of the host.
- **cmach.** A set is worked on a byte at a time.
- **amd64, arm64, LLVM.** The operations are calls to the runtime routines
  `psystem_nsetsgl`, `psystem_nsetrgs`, `psystem_nsetuni`, `psystem_nsetint`,
  `psystem_nsetdif`, `psystem_nsetsin`, `psystem_nsetequ`, `psystem_nsetinc`
  and `psystem_nchksetbnd`, which take the sizes. On amd64 the three
  operators take their sizes as a list on the stack (`psystem_nsetunil` and
  so on), since the Windows convention has four register parameters.
- The runtime routines for the 32 byte set are kept, for code generated
  before this change.

### Building

A generator reads the intermediate of a compiler from before this change,
which has no sizes, as base sets. A generator from before this change ignores
the sizes. So the compiler and the generators can be built in either order.
The interpreters cannot run intermediate from the other side of the change.

## Not done

See issue #717.

- **A constructor with an integer member and no destination**, as in
  `[k] <= b`, is a base set. To hold any value it needs a temporary whose size
  is found at run time.
- **Negative members.** The lowest member of a set is 0.
- **The debugger** of pint shows the first 256 members of a set.
- **arm64** is generated but was not run.

## A note on ranges

In a constructor `[a..b]` with `a` greater than `b`, ISO 7185 gives the empty
set. Every back end of Pascal-P6 gives the set from `b` to `a`, when the
bounds are not both constants. This is as it was before sets of any size, and
was left as it was. See issue #716.
