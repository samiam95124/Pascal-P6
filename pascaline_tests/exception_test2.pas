{*******************************************************************************
*                                                                              *
*                 TEST USED MODULE FOR MODULE EXCEPTION FRAMES                 *
*                                                                              *
* A module with a destructor that has no handler, and so does not take part in *
* the exceptions of other modules, Pascaline 6.29.                             *
*                                                                              *
*******************************************************************************}

module exception_test2(output);

procedure hello;

begin

   writeln('exception_test2: hello')

end;

begin { constructor }

   writeln('exception_test2: constructor')

end;

begin { destructor }

   writeln('exception_test2: destructor')

end.
