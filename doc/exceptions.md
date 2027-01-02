# The exception frame of a module

See the Pascaline specification, 6.29. A module handles exceptions in its
destructor:

    module m(output);

    var FaultException: exception;

    procedure doit;
    begin
       throw(FaultException)
    end;

    begin { constructor }
    end;
    begin { destructor }
       on FaultException except writeln('*** module fault occurred')
    end.

The constructor of the module behaves as if it performed a try statement at
its end, and the destructor finishes that try statement. The handlers are
first in the block of the destructor, right after its begin.

## As implemented

The constructor and the destructor of a module are separate procedures, each
with its own frame, and an exception frame is of the frame of the procedure
that begins it. So the exception frame is not begun in the one and ended in
the other. Instead the destructor holds the exception frame, and the rest of
the module chain, which is the modules that follow and then the program, is
called from inside of it:

    module start:
       call constructor
       call destructor
       return

    destructor:
       begin exception frame
       call the rest of the module chain
       handlers, that are first in the block
       end exception frame
       the statements of the destructor

The result is as the specification gives. The frame begins when the
constructor has ended, it covers all that runs after that, and it is finished
by the handlers at the start of the destructor.

- If an exception reaches the frame of the module, and a handler matches it,
  the handler is executed, and then the statements of the destructor. The
  program has ended by then. The destructors of the modules that were
  initialized before this one follow as normal.
- If no handler matches, the exception goes on to the frame of the module
  before it, and at last to the system, which ends the program with an
  error.
- If there is no exception, the handlers are skipped, and an else clause, if
  there is one, is executed.
- If the block of the destructor does not start with a handler, or there is
  no destructor, there is no exception frame. The rest of the module chain
  is just called.

The handlers are those of the try statement: any number of `on` with a list
of exceptions, then an unconditional `except`, then `else`. A `;` can
follow, and then the statements of the destructor.

The change is in pcom. The only change to a code generator is in the LLVM
generator, which took the call of the rest of the module chain only from the
start code of a module, and now takes it from the destructor. The
interpreters and the amd64 and arm64 generators are not changed.

## Handlers in general

An exception named in a handler is only compared, so the rules of a for index
that were applied to it are removed:

- An exception can be named by any number of handlers. Before, the second
  handler to name an exception was error 195.
- A handler can name an exception of an outer block. Before, a handler in a
  procedure that named a global exception was error 183.

Without this a program could not handle the exception of a module that the
module also handles.

## A fix found along the way

The temps that pcom allocates in the block of a module stayed allocated after
the block. The next procedure, which for a used module is of the module that
uses it, took them as allocated in its own frame, which had no space for
them. A temp then lay over what was pushed after the frame, such as an
exception frame. The temps are now freed at the end of each block of a
module.

## Building

The compiler and the LLVM generator change together. A compiler from before
the change with the new LLVM generator is good. The new compiler with an LLVM
generator from before the change is not: that generator does not take the
call of the rest of the module chain from a destructor. So build the LLVM
generator first, then the compiler.

## Not done

- `throw` without an exception, for the general exception, is not accepted.
  Use an exception that no handler names.
- arm64 was not run.
