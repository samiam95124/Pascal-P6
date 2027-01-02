{*******************************************************************************
*                                                                              *
*                      TEST FOR MODULE EXCEPTION FRAMES                        *
*                                                                              *
* Tests the exception frame of a module, Pascaline 6.29. The constructor of a  *
* module behaves as if it performed a try statement at its end, and the        *
* destructor finishes it with the handlers that are first in its block.        *
*                                                                              *
* An exception that reaches the frame of a module ends the program, so this is *
* the last thing the test does, and it is apart from the main Pascaline test.  *
*                                                                              *
*******************************************************************************}

program exception_test(output);

uses exception_test1, exception_test2;

var local_exception: exception;

{ a handler in a procedure, for an exception of the outer block }

procedure inproc;

begin

   try

      throw(local_exception)

   on local_exception except writeln('exception taken in procedure')

end;

begin

   writeln('exception test');
   hello;

   { the program handles the exception of the module, which does not reach
     the module }
   write('ext1: ');
   try fault
   on fault_exception except writeln('taken in program')
   else writeln('not taken');
   writeln('s/b taken in program');

   { the same exception named by a second handler }
   write('ext2: ');
   try fault
   on other_exception except writeln('wrong handler')
   on fault_exception except writeln('taken in program')
   else writeln('not taken');
   writeln('s/b taken in program');

   { two exceptions on one handler }
   write('ext3: ');
   try other
   on fault_exception, other_exception except writeln('taken in program')
   else writeln('not taken');
   writeln('s/b taken in program');

   { a handler in a procedure }
   write('ext4: ');
   inproc;
   writeln('s/b exception taken in procedure');

   { an exception that no named handler matches is taken by the
     unconditional handler }
   write('ext5: ');
   try other
   on local_exception except writeln('wrong handler')
   except begin writeln('passed on'); writeln('s/b passed on') end;

   { the exception of the module, not handled by the program. This ends the
     program, and the destructor of the module takes it. }
   writeln('ext6:');
   fault;
   writeln('!!! Bad !!! exception did not take effect')

end.
