{*******************************************************************************
*                                                                              *
*                 TEST USED MODULE FOR MODULE EXCEPTION FRAMES                 *
*                                                                              *
* A module that handles its own exceptions in its destructor, Pascaline 6.29.  *
*                                                                              *
*******************************************************************************}

module exception_test1(output);

var fault_exception: exception; { handled by name in the destructor }
    other_exception: exception; { handled by name in the destructor }

procedure fault;

begin

   throw(fault_exception)

end;

procedure other;

begin

   throw(other_exception)

end;

begin { constructor }

   writeln('exception_test1: constructor')

end;

begin { destructor }

   on fault_exception except writeln('exception_test1: fault exception taken')
   on other_exception except writeln('exception_test1: other exception taken')
   else writeln('exception_test1: no exception');
   writeln('exception_test1: destructor')

end.
