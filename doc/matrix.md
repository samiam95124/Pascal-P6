# Matrix and vector math implementation

Read 6.35 Matrix mathematics in the Pascaline specification (pascaline.odt).

This is a complex upgrade and can be broken down into parts:

1. Operations on vectors.
2. Operations on matricies.
3. Operations combining a single value and a vector.
4. Operations combining a single value and a matrix.
5. Assignments on vectors.
6. Assignments on matricies.

## What qualifies

A vector is a one dimensional array of integers or reals with an integer
starting index of 1. A matrix is a two dimensional array of integers or reals
with both starting indexes 1 and equal major and minor dimensions.

The element can be integer, a subrange of integer, or real. Because Pascal-P6
allows byte forms, this means vectors and matrices of integer, of byte integer,
and of real. It can also apply to the extended types (cardinal, linteger,
lcardinal, sreal, lreal).

## Operators

| Operator | Function | Operands |
|---|---|---|
| +a | affirmation | vector or matrix |
| -a | negation | vector or matrix |
| a+b | addition | a or b vector, matrix, integer or real |
| a-b | subtraction | a or b vector, matrix, integer or real |
| a*b | multiplication | a or b vector, matrix, integer or real |

Vector with vector and matrix with matrix are in the chart for all three binary
operators, multiplication included.

The meaning of each is that of the equivalent loop over the elements:

    ai1 := ai1+ai2

is

    for i := 1 to 10 do ai1[i] := ai1[i]+ai2[i]

and the same with a nested loop for a matrix.

The saturated operators of 6.36 (/+, /- and /*) take the same operands and
follow the same rules.

## Types

Two vector or matrix operands must be of the same type, or aliases of that
type, or one or both must be a container that is compatible with the other.
The result is of the type of the operands.

We go with the manual on this point. Vectors and matrices are unique in that
they have an exact type, and are not just ordinals. So:

- The element types of the two operands are the same. There are no mixed
  operations, such as a vector of byte with a vector of integer, or with a
  vector of an extended type, and so no conversion of elements.
- A vector is not combined with a matrix.

This simplifies the implementation: an operation is a single loop of one kind
of fetch, one operator and one kind of store.

## A single value with a vector or matrix

One operand of +, - or * can be a single integer or real when the other is a
vector or matrix. The operation is done on each element with the single value,
and the result is of the type of the vector or matrix.

A single real is not used with an integer vector or matrix, since that would be
a conversion of real to integer.

## Assignment

A single value can be assigned to a vector or matrix as a whole:

    ai1 := 1

assigns the value to each element. It is valid when an element is assignment
compatible with the expression.

## Errors in the examples of 6.35

To be corrected in the specification:

- The second matrix equivalent assigns 1 where it should add 1.
- The nested "for x" lines lack "do".
- The type declarations use ":" where "=" is needed.
- Two of the matrix examples declare a one dimensional "array of integer" with
  two dimensions.

## Vectors and matrices as implemented

All six parts of the list above are done: operations on vectors and matrices,
a single value with a vector or matrix, and assignment to a vector or matrix.

### How it is done

The compiler front end (pcom) does the assignment as the equivalent loop of
6.35. For

    a := b + c*2

it generates

    for i := 1 to n do a[i] := b[i] + c[i]*2

with i a hidden temporary. In the expression, each whole vector of the type
assigned is taken as its element at i. Everything else in the expression is as
in any other expression, and is evaluated for each element.

A matrix is the same with a pair of loops and two hidden indexes:

    for i := 1 to n do for j := 1 to m do a[i, j] := b[i, j] + c[i, j]*2

so matrix with matrix, as vector with vector, is element by element for all of
the operators, * included.

There is one loop for the whole statement, and not one for each operator, and
so no temporary vectors. Since each element is found only from elements of the
same index, the vector assigned can also be an operand:

    a := a + a*a

The loop is made only of instructions that were there already, so there are no
changes to the interpreters or the code generators, and each element operator
has the checks and the types it has alone: overflow, the range of a byte on
store, real, cardinal, the long types, and the saturated operators of 6.36.
With LLVM the loop is open to its vectorizer.

### What qualifies

- A vector is a fixed array with an integer index that starts at 1
  (array [1..n] or array n), or a container (array of) of one dimension.
- A matrix is a fixed array of two dimensions, both with an integer index that
  starts at 1 and of equal length, or a container of two dimensions. The two
  lengths of a container are not known until run time, so with checks on a
  container assigned as a matrix that is not square is a runtime error.
- A fixed array of two dimensions of unequal length is not a matrix. It is
  still copied whole, and each of its rows is a vector.
- Elements of integer, cardinal, linteger, lcardinal, a subrange of those, or
  real, sreal, lreal.

### Rules

- A vector or matrix operand is of the type of that assigned, as 6.35 says.
  Two fixed vectors, or matrices, are the same type. A container is compatible
  with a fixed one, or another container, of the same dimensions and element.
  A vector is not an operand to a matrix, nor a matrix to a vector.
- A row of a matrix is a vector, of the type of the row.
- Only +, -, *, /+, /- and /*, and unary + and -, take a vector. A vector under
  any other operator is error 134.
- A single value operand follows the rules of the element. A real with an
  integer vector is error 129.
- An index expression, and the parameters of a function, are not part of the
  vector expression. A whole vector there is just that: a[b[1]] is an
  element, and f(b) passes b.
- With checks on, a container operand of a length, in either dimension, other
  than that assigned is a runtime error, as for the assignment of containers.

### What is left as it was

- A plain copy written "a := b;" is still the array copy.
- "a := f(x)" with f a function that returns a vector is still the assignment
  of the function result.

### Not done

- A vector or matrix expression anywhere but the right side of an assignment: as a
  parameter, in a function result, or in a comparison.
- The result of a function as an operand with others: "a := f(x) + b".
- A vector named with a module qualifier as the first operand.
- A user operator overload on a vector type is not seen in a vector
  assignment, since the operands are then the elements.
