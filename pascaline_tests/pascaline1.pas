{$list-}
{*******************************************************************************
*                                                                              *
*                        TEST USED MODULE FOR PASCALINE                        *
*                                                                              *
*            Copyright (C) 2008 S. A. Moore - All rights reserved              *
*                                                                              *
* Gives a sample module to be "used" in the Pascaline main test.               *
*                                                                              *
*******************************************************************************}

module pascaline1(output);

var mod1_i: integer;

fixed mod1_f_i: integer = 754;

procedure mod1_p;

begin

   writeln('This is the used module: ', mod1_i:1)

end;

virtual procedure abstract;

begin

   writeln('This is the abstract procedure')

end;

{ overloads }

procedure zork;

begin

   writeln('This is zork')

end;

overload procedure zork(i: integer);

begin

   writeln('zork: the integer is: ', i:1)

end;

overload procedure zork(s: string);

begin

   writeln('zork: the string is: ', s)

end;

overload function zork: integer;

begin

   zork := 42

end;

{ properties }

var prp_sum: integer;

property prp_m: integer; forward;

virtual property prp_v: integer;

begin

   prp_v := prp_sum

end;

begin

   prp_sum := prp_sum+prp_v

end;

property prp_m: integer;

begin

   prp_m := prp_sum*100

end;

begin

   prp_sum := prp_m

end;

begin

    mod1_i := 42;
    prp_sum := 0

end.
