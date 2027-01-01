# Properties

See the Pascaline specification, 6.37. A property is a declared object that
appears as a variable, but has its read and its write defined by the program:

    var sum: integer;

    property myval: integer;
    begin { read definition }
       myval := sum
    end;
    begin { write definition }
       sum := sum+myval
    end;

## Properties as implemented

The whole of the implementation is in pcom. There are no new intermediate
instructions, and no change to the code generators or the interpreters.

A property is compiled as a pair of routines:

- The read block is a function of the type of the property, with no
  parameters.
- The write block is a procedure with one value parameter of the type of the
  property, that is the value written. It is not entered into the symbol
  table. It is reached from the entry of the read function.

In the read block the name of the property is a local variable. Its content at
the end of the block is returned as the result. In the write block the name of
the property is the value parameter. In both it is an ordinary variable, that
can be read and written.

Outside of its blocks:

- `p := e` is a call of the write procedure with `e` as its parameter. The
  value is converted and checked as a value parameter is.
- `p` in an expression is a call of the read function.

### What is implemented

- A property of any type that can be the result of a function: integer,
  cardinal and the other scalars, subranges, reals, pointers, sets, arrays and
  records. A file, or a type that contains one, is error 121.
- Declarations in each of the read and write blocks, that are local to the
  block.
- `forward`. Both blocks are forwarded together.
- A property at any level, including in the block of a procedure and in a
  block of another property.
- A property of a used or joined module (`m.p := 1`).
- `virtual` and `override`, with `inherited p` as a read and `inherited p := e`
  as a write, in the blocks of the overriding property. The read and the write
  each have their own vector.
- `static` is accepted. `overload` is error 307. A parameter list is error
  308.

### Limits

- A field or an index is not applied to a property (`p.a`, `p[2]`). This is
  the same as for the result of a function. Assign the property to a variable
  first.
- A property is not a variable reference. It is not passed as a var, out or
  view parameter, it is not read into with `read`, and it is not the index of
  a `for`.
- A property is always read with the read block and written with the write
  block as a whole. There is no write of a part of a structured property.
- The read block does not check that the property was assigned.
- Monitors, channels and streams, which use properties, are not a part of
  this.

### The specification

The example of an override in 6.39.5 has `inherited sum`, where sum is a
variable. The text gives the inherited word-symbol in front of the property,
which is `inherited v`, and that is what is implemented. The example also
lacks the `uses m` it needs.
