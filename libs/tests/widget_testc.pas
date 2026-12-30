{******************************************************************************
*                                                                             *
*                   WIDGET TEST PROGRAM, CHARACTER MODE                       *
*                                                                             *
*                    Copyright (C) 2005 Scott A. Franco                       *
*                                                                             *
* Tests the character mode widgets and dialogs. It is the Pascaline           *
* equivalent of the Ami widget_testc.c reference test, and is a frame for     *
* frame translation of it: the widgets are laid on the root window, the       *
* terminal surface, through the windowc character window manager.             *
*                                                                             *
* widget_testc [auto [<capture>]] [<start> [<end>]]                           *
*                                                                             *
* "auto" runs every screen with no input, for the regression; it ends when    *
* the screens do. A name after it is the file the screens are captured to.    *
* Numbers select the frames to run, from the first to the second or to the    *
* last.                                                                       *
*                                                                             *
* The terminate event (etterm) is handled by polling in the wait routines and *
* event loops, which perform a non-local goto to the terminate label (99),    *
* in place of the longjmp of the C original.                                  *
*                                                                             *
******************************************************************************}

program widget_testc(input, output, command);

uses windowc,
     strings,
     tcapture;

label 99; { terminate }

const

   second   = 10000; { one second timer }
   autosetl = 3000;  { settle time before a capture, 100us units }
   autoskip = 100;   { the events a skipped frame's wait lets through }
   autotim  = 9;     { timer the settle runs on }
   labelw   = 12;    { the frame label's field }
   wrdmax   = 250;   { maximum length of a command line word }

type

   wrdstr = packed array [1..wrdmax] of char; { command line word }

var

   framenum:        integer; { current frame number }
   { The frames selected: widget_testc <start> [<end>] runs the frames from
     start to end, or to the last. Before the range every wait answers itself
     and nothing is captured; past it the run ends. 0 for no limit. }
   tstlo:           integer; { first frame in the selected range }
   tsthi:           integer; { last frame, 0 for no limit }
   autorun:         boolean; { walk every screen with no input }
   er:              evtrec;  { event record }
   chk, chk2, chk3: integer; { checkbox/radio states (C int booleans) }
   s:               packed array [1..100] of char; { widget text buffer }
   ss, rs:          packed array [1..100] of char; { search/replace }
   prog:            integer; { progress bar position }
   sp, lp:          strptr;  { string list pointers }
   x, y:            integer;
   r, g, b:         integer;
   optf:            qfnopts;  { find query options }
   optfr:           qfropts;  { find/replace query options }
   fc:              integer;  { font code }
   fs:              integer;  { font size }
   fr, fg, fb:      integer;  { foreground color }
   br, bg, bb:      integer;  { background color }
   fe:              qfteffects; { font effects }
   cx, cy:          integer;
   ox, oy:          integer;

{ ************************************************************************

   Helper routines

   ************************************************************************ }

{ "widget_testc auto" walks every screen with no input at all, capturing
  each, and exits at the end: this is how the regression runs it, as it
  runs window_testc. Widgets are windows of their own and paint from events,
  so an automatic run pumps events for a moment to let the screen settle
  before capturing it, then answers the wait with a return. }

procedure settle(t: integer);

var er:   evtrec;
    done: boolean;

begin

   timer(output, autotim, t, false);
   done := false;
   repeat

      event(input, er);
      if er.etype = etterm then goto 99;
      { the timer's number is in the timer variant only: test the type first }
      if er.etype = ettim then done := er.timnum = autotim

   until done

end;

{ Mark the page with its frame number, as terminal_test marks its pages: on
  the top line at the right, five columns in from the edge, the cursor put
  back where it was and the colors left alone, so the label prints in the
  frame's own. The root window has no title bar to carry the number, as the
  child window had. }

procedure frmmark;

var cx, cy: integer; { cursor save }
    d:      integer; { digits in the frame number }
    n:      integer;

begin

   d := 1; { find the width of the frame number }
   n := framenum;
   while n >= 10 do begin n := n div 10; d := d+1 end;
   cx := curx(output);
   cy := cury(output);
   cursor(output, maxx(output)-5-labelw+1, 1);
   { right in its field }
   write(' ':labelw-6-d, 'frame ', framenum:1);
   cursor(output, cx, cy)

end;

{ Every wait for the user comes through here. Before the selected range the
  wait answers itself, after the port has had its events for a moment. An
  automatic run lets the screen settle, captures it, and answers with the
  return the screen was waiting for, from the window the test is on. }

procedure nextevt(var er: evtrec);

begin

   if framenum < tstlo then begin { before the range }

      settle(autoskip);
      er.etype := etenter;
      er.winid := 1

   end else if autorun then begin

      settle(autosetl);
      frmmark;
      capture(output);
      er.etype := etenter;
      er.winid := 1

   end else event(input, er)

end;

{ set the window title with the chapter frame number, as graphics_test does;
  called at the start of each chapter so every screen is numbered, including
  the interactive ones that wait on their own event loop instead of waitnext }

procedure setframe;

var ts: pstring; { title string }

begin

   framenum := framenum+1;
   if (tsthi <> 0) and (framenum > tsthi) then goto 99; { past the range }
   openstring;
   ts := cat('widget_test: frame ', ints(framenum));
   title(output, ts^);
   closestring

end;

{ wait return to be pressed, or handle terminate }

procedure waitnext;

var er: evtrec; { event record }

begin

   repeat nextevt(er) until (er.etype = etenter) or (er.etype = etterm);
   if er.etype = etterm then goto 99

end;

{ get the next word of the command line. Returns it blank padded, with its
  length, 0 if there are no more. A word with a blank in it (a file name in a
  path with one) is given in quotes, which group it and are not part of it. }

procedure getword(var w: wrdstr; var l: integer);

var c:    char;
    done: boolean;
    q:    boolean; { within quotes }

begin

   clears(w);
   l := 0;
   if not eof(command) then begin

      done := false;
      q := false;
      repeat

         if eoln(command) then done := true
         else begin

            read(command, c);
            if c = '"' then q := not q
            else if (c = ' ') and not q then begin

               if l > 0 then done := true { space after the word ends it }

            end else if l < wrdmax then begin l := l+1; w[l] := c end

         end

      until done

   end

end;

{ process the command line:

  widget_testc [auto [<capture>]] [<start> [<end>]] }

procedure getargs;

var w:  wrdstr;  { command line word }
    l:  integer; { its length }
    fn: pstring; { capture filename }

begin

   getword(w, l);
   while l > 0 do begin

      if (l = 4) and (w[1] = 'a') and (w[2] = 'u') and (w[3] = 't') and
         (w[4] = 'o') then begin

         autorun := true;
         autohold(false)

      end else if (w[1] >= '0') and (w[1] <= '9') then begin

         if tstlo = 0 then tstlo := intv(w)
         else tsthi := intv(w)

      end else if autorun then begin

         openstring;
         fn := extract(w, 1, l);
         capturename(fn^);
         closestring

      end;
      getword(w, l)

   end

end;

{ ************************************************************************

   Main program

   ************************************************************************ }

begin

   framenum := 0;
   tstlo := 0;
   tsthi := 0;
   autorun := false;
   getargs;

   { The widgets are laid on the root window, as widget_test lays them on
     its window: the terminal is the surface under test. The test runs on
     the window's second screen, as terminal_test does, so the first, the
     one it was started from, is as it was when it ends. }
   select(output, 2, 2);
   curvis(output, false);
   { auto stays on, as in widget_test: the events a test prints scroll up
     at the bottom rather than overwriting the last row, and a line longer
     than the screen wraps rather than being cut }
   writeln('Widget test vs. 0.1');
   writeln;
   writeln('Hit return in any window to continue for each test');
   waitnext;

   { ********** Character Button test ********** }

   setframe;

   page;
   writeln('Character buttons test');
   writeln;
   buttonsiz(output, 'Hello, there', x, y);
   button(output, 10, 7, 10+x-1, 7+y-1, 'Hello, there', 1);
   buttonsiz(output, 'Bark!', x, y);
   button(output, 10, 10, 10+x-1, 10+y-1, 'Bark!', 2);
   buttonsiz(output, 'Sniff', x, y);
   button(output, 10, 13, 10+x-1, 13+y-1, 'Sniff', 3);
   writeln('Hit the buttons, or return to continue');
   writeln;
   repeat

      nextevt(er);
      if er.etype = etbutton then begin

         if er.butid = 1 then writeln('Hello to you, too')
         else if er.butid = 2 then writeln('Bark bark')
         else if er.butid = 3 then writeln('Sniff sniff')
         else writeln('!!! No button with id: ', er.butid:1, ' !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   enablewidget(output, 2, 0);
   writeln('Now the middle button is disabled, and should not be able to');
   writeln('be pressed.');
   writeln('Hit the buttons, or return to continue');
   writeln;
   repeat

      nextevt(er);
      if er.etype = etbutton then begin

         if er.butid = 1 then writeln('Hello to you, too')
         else if er.butid = 2 then writeln('Bark bark')
         else if er.butid = 3 then writeln('Sniff sniff')
         else writeln('!!! No button with id: ', er.butid:1, ' !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);

   { ********** Character Checkbox test ********** }

   setframe;

   page;
   writeln('Character checkbox test');
   writeln;
   chk := 0;
   chk2 := 0;
   chk3 := 0;
   checkboxsiz(output, 'Pick me', x, y);
   checkbox(output, 10, 7, 10+x-1, 7+y-1, 'Pick me', 1);
   checkboxsiz(output, 'Or me', x, y);
   checkbox(output, 10, 10, 10+x-1, 10+y-1, 'Or me', 2);
   checkboxsiz(output, 'No, me', x, y);
   checkbox(output, 10, 13, 10+x-1, 13+y-1, 'No, me', 3);
   writeln('Hit the checkbox, or return to continue');
   writeln;
   repeat

      nextevt(er);
      if er.etype = etchkbox then begin

         if er.ckbxid = 1 then begin

            writeln('You selected the top checkbox');
            chk := 1-chk;
            selectwidget(output, 1, chk)

         end else if er.ckbxid = 2 then begin

            writeln('You selected the middle checkbox');
            chk2 := 1-chk2;
            selectwidget(output, 2, chk2)

         end else if er.ckbxid = 3 then begin

            writeln('You selected the bottom checkbox');
            chk3 := 1-chk3;
            selectwidget(output, 3, chk3)

         end else writeln('!!! No button with id: ', er.ckbxid:1, ' !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   enablewidget(output, 2, 0);
   writeln('Now the middle checkbox is disabled, and should not be able to');
   writeln('be pressed.');
   writeln('Hit the checkbox, or return to continue');
   writeln;
   repeat

      nextevt(er);
      if er.etype = etchkbox then begin

         if er.ckbxid = 1 then begin

            writeln('You selected the top checkbox');
            chk := 1-chk;
            selectwidget(output, 1, chk)

         end else if er.ckbxid = 2 then begin

            writeln('You selected the middle checkbox');
            chk2 := 1-chk2;
            selectwidget(output, 2, chk2)

         end else if er.ckbxid = 3 then begin

            writeln('You selected the bottom checkbox');
            chk3 := 1-chk3;
            selectwidget(output, 3, chk3)

         end else writeln('!!! No button with id: ', er.ckbxid:1, ' !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);

   { ********** Character radio button test ********** }

   setframe;

   page;
   writeln('Character radio button test');
   writeln;
   chk := 0;
   chk2 := 0;
   chk3 := 0;
   radiobuttonsiz(output, 'Station 1', x, y);
   radiobutton(output, 10, 7, 10+x-1, 7+y-1, 'Station 1', 1);
   radiobuttonsiz(output, 'Station 2', x, y);
   radiobutton(output, 10, 10, 10+x-1, 10+y-1, 'Station 2', 2);
   radiobuttonsiz(output, 'Station 3', x, y);
   radiobutton(output, 10, 13, 10+x-1, 13+y-1, 'Station 3', 3);
   writeln('Hit the radio button, or return to continue');
   writeln;
   repeat

      nextevt(er);
      if er.etype = etradbut then begin

         if er.radbid = 1 then begin

            writeln('You selected the top checkbox');
            chk := 1-chk;
            selectwidget(output, 1, chk)

         end else if er.radbid = 2 then begin

            writeln('You selected the middle checkbox');
            chk2 := 1-chk2;
            selectwidget(output, 2, chk2)

         end else if er.radbid = 3 then begin

            writeln('You selected the bottom checkbox');
            chk3 := 1-chk3;
            selectwidget(output, 3, chk3)

         end else write('!!! No button with id: ', er.radbid:1, ' !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   enablewidget(output, 2, 0);
   writeln('Now the middle radio button is disabled, and should not be able');
   writeln('to be pressed.');
   writeln('Hit the radio button, or return to continue');
   writeln;
   repeat

      nextevt(er);
      if er.etype = etradbut then begin

         if er.radbid = 1 then begin

            writeln('You selected the top checkbox');
            chk := 1-chk;
            selectwidget(output, 1, chk)

         end else if er.radbid = 2 then begin

            writeln('You selected the middle checkbox');
            chk2 := 1-chk2;
            selectwidget(output, 2, chk2)

         end else if er.radbid = 3 then begin

            writeln('You selected the bottom checkbox');
            chk3 := 1-chk3;
            selectwidget(output, 3, chk3)

         end else writeln('!!! No button with id: ', er.radbid:1, ' !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);

   { ********** Character Group box test ********** }

   setframe;

   page;
   writeln('Character group box test');
   writeln;
   groupsiz(output, 'Hello there', 0, 0, x, y, ox, oy);
   group(output, 10, 10, 10+x, 10+y, 'Hello there', 1);
   writeln('This is a group box with a null client area');
   writeln('Hit return to continue');
   waitnext;
   killwidget(output, 1);
   groupsiz(output, 'Hello there', 20, 10, x, y, ox, oy);
   group(output, 10, 10, 10+x, 10+y, 'Hello there', 1);
   writeln('This is a group box with a 20,10 client area');
   writeln('Hit return to continue');
   waitnext;
   killwidget(output, 1);
   groupsiz(output, 'Hello there', 20, 10, x, y, ox, oy);
   group(output, 10, 10, 10+x, 10+y, 'Hello there', 1);
   button(output, 10+ox, 10+oy, 10+ox+20-1, 10+oy+10-1, 'Bark, bark!', 2);
   writeln('This is a group box with a 20,10 layered button');
   writeln('Hit return to continue');
   waitnext;
   killwidget(output, 1);
   killwidget(output, 2);

   { ********** Character background test ********** }

   setframe;

   page;
   writeln('Character background test');
   writeln;
   background(output, 10, 10, 40, 20, 1);
   writeln('Hit return to continue');
   waitnext;
   button(output, 11, 11, 39, 19, 'Bark, bark!', 2);
   writeln('This is a background with a layered button');
   writeln('Hit return to continue');
   waitnext;
   killwidget(output, 1);
   killwidget(output, 2);

   { ********** Character scroll bar test ********** }

   setframe;

   page;
   writeln('Character scroll bar test');
   writeln;
   scrollvertsiz(output, x, y);
   scrollvert(output, 10, 10, 10+x-1, 20, 1);
   scrollhorizsiz(output, x, y);
   scrollhoriz(output, 15, 10, 35, 10+y-1, 2);
   repeat

      nextevt(er);
      if er.etype = etsclull then
         writeln('Scrollbar: ', er.sclulid:1, ' up/left line');
      if er.etype = etscldrl then
         writeln('Scrollbar: ', er.scldrid:1, ' down/right line');
      if er.etype = etsclulp then
         writeln('Scrollbar: ', er.sclupid:1, ' up/left page');
      if er.etype = etscldrp then
         writeln('Scrollbar: ', er.scldpid:1, ' down/right page');
      if er.etype = etsclpos then begin

         scrollpos(output, er.sclpid, er.sclpos); { set new position for scrollbar }
         writeln('Scrollbar: ', er.sclpid:1, ' position set: ', er.sclpos:1)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);

   { ********** Character scroll bar sizing test ********** }

   setframe;

   page;
   writeln('Character scroll bar sizing test');
   writeln;
   scrollvert(output, 10, 10, 12, 20, 1);
   scrollsiz(output, 1, (maxint div 4)*3);
   scrollvert(output, 10+5, 10, 12+5, 20, 2);
   scrollsiz(output, 2, maxint div 2);
   scrollvert(output, 10+10, 10, 12+10, 20, 3);
   scrollsiz(output, 3, maxint div 4);
   scrollvert(output, 10+15, 10, 12+15, 20, 4);
   scrollsiz(output, 4, maxint div 8);
   writeln('Now should be four scrollbars, decending in size to the right.');
   writeln('All of the scrollbars can be manipulated.');
   repeat

      nextevt(er);
      if er.etype = etsclull then
         writeln('Scrollbar: ', er.sclulid:1, ' up/left line');
      if er.etype = etscldrl then
         writeln('Scrollbar: ', er.scldrid:1, ' down/right line');
      if er.etype = etsclulp then
         writeln('Scrollbar: ', er.sclupid:1, ' up/left page');
      if er.etype = etscldrp then
         writeln('Scrollbar: ', er.scldpid:1, ' down/right page');
      if er.etype = etsclpos then begin

         scrollpos(output, er.sclpid, er.sclpos); { set new position for scrollbar }
         writeln('Scrollbar: ', er.sclpid:1, ' position set: ', er.sclpos:1)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);
   killwidget(output, 4);

   { ********** Character scroll bar minimums test ********** }

   setframe;

   page;
   writeln('Character scroll bar minimums test');
   writeln;
   scrollvertsiz(output, x, y);
   scrollvert(output, 10, 10, 10+x-1, 10+y-1, 1);
   scrollhorizsiz(output, x, y);
   scrollhoriz(output, 15, 10, 15+x-1, 10+y-1, 2);
   repeat

      nextevt(er);
      if er.etype = etsclull then
         writeln('Scrollbar: ', er.sclulid:1, ' up/left line');
      if er.etype = etscldrl then
         writeln('Scrollbar: ', er.scldrid:1, ' down/right line');
      if er.etype = etsclulp then
         writeln('Scrollbar: ', er.sclupid:1, ' up/left page');
      if er.etype = etscldrp then
         writeln('Scrollbar: ', er.scldpid:1, ' down/right page');
      if er.etype = etsclpos then begin

         scrollpos(output, er.sclpid, er.sclpos); { set new position for scrollbar }
         writeln('Scrollbar: ', er.sclpid:1, ' position set: ', er.sclpos:1)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);

   { ********** Character scroll bar fat and skinny bars test ********** }

   setframe;

   page;
   writeln('Character scroll bar fat and skinny bars test');
   writeln;
   scrollvertsiz(output, x, y);
   scrollvert(output, 10, 10, 10, 10+10, 1);
   scrollvert(output, 12, 10, 20, 10+10, 3);
   scrollhorizsiz(output, x, y);
   scrollhoriz(output, 30, 10, 30+20, 10, 2);
   scrollhoriz(output, 30, 12, 30+20, 20, 4);
   repeat

      nextevt(er);
      if er.etype = etsclull then
         writeln('Scrollbar: ', er.sclulid:1, ' up/left line');
      if er.etype = etscldrl then
         writeln('Scrollbar: ', er.scldrid:1, ' down/right line');
      if er.etype = etsclulp then
         writeln('Scrollbar: ', er.sclupid:1, ' up/left page');
      if er.etype = etscldrp then
         writeln('Scrollbar: ', er.scldpid:1, ' down/right page');
      if er.etype = etsclpos then begin

         scrollpos(output, er.sclpid, er.sclpos); { set new position for scrollbar }
         writeln('Scrollbar: ', er.sclpid:1, ' position set: ', er.sclpos:1)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);
   killwidget(output, 4);

   { ********** Character number select box test ********** }

   setframe;

   page;
   writeln('Character number select box test');
   writeln;
   numselboxsiz(output, 1, 10, x, y);
   numselbox(output, 10, 10, 10+x-1, 10+y-1, 1, 10, 1);
   repeat

      nextevt(er);
      if er.etype = etnumbox then writeln('You selected: ', er.numbsl:1);
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);

   { ********** Character edit box test ********** }

   setframe;

   page;
   writeln('Character edit box test');
   writeln;
   editboxsiz(output, 'Hi there, george', x, y);
   editbox(output, 10, 10, 10+x-1, 10+y-1, 1);
   putwidgettext(output, 1, 'Hi there, george');
   repeat

      nextevt(er);
      if er.etype = etedtbox then begin

         getwidgettext(output, 1, s);
         writeln('You entered: ', s:*)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);

   { ********** Character progress bar test ********** }

   setframe;

   page;
   writeln('Character progress bar test');
   writeln;
   progbarsiz(output, x, y);
   progbar(output, 10, 10, 10+x-1, 10+y-1, 1);
   timer(output, 1, second, true);
   prog := 1;
   repeat

      nextevt(er);
      if er.etype = ettim then begin

         if prog < 20 then begin

            progbarpos(output, 1, maxint-((20-prog)*(maxint div 20)));
            prog := prog+1 { next progress value }

         end else if prog = 20 then begin

            progbarpos(output, 1, maxint);
            writeln('Done !');
            prog := 11;
            killtimer(output, 1)

         end

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);

   { ********** Character list box test ********** }

   setframe;

   page;
   writeln('Character list box test');
   writeln;
   writeln('Note that it is normal for this box to not fill to exact');
   writeln('character cells.');
   writeln;
   new(lp);
   lp^.str := copy('Blue');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Red');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Green');
   sp^.next := lp;
   lp := sp;
   listboxsiz(output, lp, x, y);
   listbox(output, 10, 10, 10+x-1, 10+y-1, lp, 1);
   repeat

      nextevt(er);
      if er.etype = etlstbox then begin

         if er.lstbsl = 1 then writeln('You selected pa_green')
         else if er.lstbsl = 2 then writeln('You selected pa_red')
         else if er.lstbsl = 3 then writeln('You selected pa_blue')
         else writeln('!!! Bad select number !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);

   { ********** Character dropdown box test ********** }

   setframe;

   page;
   writeln('Character dropdown box test');
   writeln;
   writeln('Note that it is normal for this box to not fill to exact');
   writeln('character cells.');
   writeln;
   new(lp);
   lp^.str := copy('dog');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('cat');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('bird');
   sp^.next := lp;
   lp := sp;
   dropboxsiz(output, lp, cx, cy, ox, oy);
   dropbox(output, 10, 10, 10+ox-1, 10+oy-1, lp, 1);
   repeat

      nextevt(er);
      if er.etype = etdrpbox then begin

         if er.drpbsl = 1 then writeln('You selected Bird')
         else if er.drpbsl = 2 then writeln('You selected Cat')
         else if er.drpbsl = 3 then writeln('You selected Dog')
         else writeln('!!! Bad select number !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);

   { ********** Character dropdown edit box test ********** }

   setframe;

   page;
   writeln('Character dropdown edit box test');
   writeln;
   writeln('Note that it is normal for this box to not fill to exact');
   writeln('character cells.');
   writeln;
   new(lp);
   lp^.str := copy('corn');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('flower');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Tortillas');
   sp^.next := lp;
   lp := sp;
   dropeditboxsiz(output, lp, cx, cy, ox, oy);
   dropeditbox(output, 10, 10, 10+ox-1, 10+oy-1, lp, 1);
   repeat

      nextevt(er);
      if er.etype = etdrebox then begin

         getwidgettext(output, 1, s);
         writeln('You selected: ', s:*)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);

   { ********** Character slider test ********** }

   setframe;

   page;
   writeln('Character slider test');
   slidehorizsiz(output, x, y);
   x := 20;
   slidehoriz(output, 10, 10, 10+x-1, 10+y-1, 10, 1);
   slidehoriz(output, 10, 20, 10+x-1, 20+y-1, 0, 2);
   slidevertsiz(output, x, y);
   y := 10;
   slidevert(output, 40, 10, 40+x-1, 10+y-1, 10, 3);
   slidevert(output, 50, 10, 50+x-1, 10+y-1, 0, 4);
   writeln('Bottom and right sliders should not have tick marks');
   repeat

      nextevt(er);
      if er.etype = etsldpos then
         writeln('Slider id: ', er.sldpid:1, ' position: ', er.sldpos:1);
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);
   killwidget(output, 4);

   { ********** Character tab bar test ********** }

   setframe;

   page;
   writeln('Character tab bar test');
   writeln;

   new(lp);
   lp^.str := copy('Right');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Left');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, totop, 20, 2, x, y, ox, oy);
   tabbar(output, 15, 3, 15+x-1, 3+y-1, lp, totop, 1);

   new(lp);
   lp^.str := copy('Bottom');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Top');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, toright, 4, 12, x, y, ox, oy);
   tabbar(output, 37, 7, 37+x-1, 7+y-1, lp, toright, 2);

   new(lp);
   lp^.str := copy('Right');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Left');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, tobottom, 20, 2, x, y, ox, oy);
   tabbar(output, 15, 19, 15+x-1, 19+y-1, lp, tobottom, 3);

   new(lp);
   lp^.str := copy('Bottom');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Top');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, toleft, 4, 12, x, y, ox, oy);
   tabbar(output, 5, 7, 5+x-1, 7+y-1, lp, toleft, 4);

   repeat

      nextevt(er);
      if er.etype = ettabbar then begin

         if er.tabid = 1 then begin

            if er.tabsel = 1 then writeln('Top bar: You selected Left')
            else if er.tabsel = 2 then writeln('Top bar: You selected Center')
            else if er.tabsel = 3 then writeln('Top bar: You selected Right')
            else writeln('!!! Bad select number !!!')

         end else if er.tabid = 2 then begin

            if er.tabsel = 1 then writeln('Right bar: You selected Top')
            else if er.tabsel = 2 then writeln('Right bar: You selected Center')
            else if er.tabsel = 3 then writeln('Right bar: You selected Bottom')
            else writeln('!!! Bad select number !!!')

         end else if er.tabid = 3 then begin

            if er.tabsel = 1 then writeln('Bottom bar: You selected Left')
            else if er.tabsel = 2 then writeln('Bottom bar: You selected Center')
            else if er.tabsel = 3 then writeln('Bottom bar: You selected right')
            else writeln('!!! Bad select number !!!')

         end else if er.tabid = 4 then begin

            if er.tabsel = 1 then writeln('Left bar: You selected Top')
            else if er.tabsel = 2 then writeln('Left bar: You selected Center')
            else if er.tabsel = 3 then writeln('Left bar: You selected Bottom')
            else writeln('!!! Bad select number !!!')

         end else writeln('!!! Bad tab id !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);
   killwidget(output, 4);

   { ********** Character overlaid tab bar test ********** }

   setframe;

   page;
   writeln('Character overlaid tab bar test');
   writeln;

   new(lp);
   lp^.str := copy('Right');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Left');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, totop, 30, 12, x, y, ox, oy);
   tabbar(output, 20-ox, 7-oy, 20+x-ox-1, 7+y-oy-1, lp, totop, 1);

   new(lp);
   lp^.str := copy('Bottom');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Top');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, toright, 30, 12, x, y, ox, oy);
   tabbar(output, 20-ox, 7-oy, 20+x-ox-1, 7+y-oy-1, lp, toright, 2);

   new(lp);
   lp^.str := copy('Right');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Left');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, tobottom, 30, 12, x, y, ox, oy);
   tabbar(output, 20-ox, 7-oy, 20+x-ox-1, 7+y-oy-1, lp, tobottom, 3);

   new(lp);
   lp^.str := copy('Bottom');
   lp^.next := nil;
   new(sp);
   sp^.str := copy('Center');
   sp^.next := lp;
   lp := sp;
   new(sp);
   sp^.str := copy('Top');
   sp^.next := lp;
   lp := sp;
   tabbarsiz(output, lp, toleft, 30, 12, x, y, ox, oy);
   tabbar(output, 20-ox, 7-oy, 20+x-ox-1, 7+y-oy-1, lp, toleft, 4);

   repeat

      nextevt(er);
      if er.etype = ettabbar then begin

         if er.tabid = 1 then begin

            if er.tabsel = 1 then writeln('Top bar: You selected Left')
            else if er.tabsel = 2 then writeln('Top bar: You selected Center')
            else if er.tabsel = 3 then writeln('Top bar: You selected Right')
            else writeln('!!! Bad select number !!!')

         end else if er.tabid = 2 then begin

            if er.tabsel = 1 then writeln('Right bar: You selected Top')
            else if er.tabsel = 2 then writeln('Right bar: You selected Center')
            else if er.tabsel = 3 then writeln('Right bar: You selected Bottom')
            else writeln('!!! Bad select number !!!')

         end else if er.tabid = 3 then begin

            if er.tabsel = 1 then writeln('Bottom bar: You selected Left')
            else if er.tabsel = 2 then writeln('Bottom bar: You selected Center')
            else if er.tabsel = 3 then writeln('Bottom bar: You selected right')
            else writeln('!!! Bad select number !!!')

         end else if er.tabid = 4 then begin

            if er.tabsel = 1 then writeln('Left bar: You selected Top')
            else if er.tabsel = 2 then writeln('Left bar: You selected Center')
            else if er.tabsel = 3 then writeln('Left bar: You selected Bottom')
            else writeln('!!! Bad select number !!!')

         end else writeln('!!! Bad tab id !!!')

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   killwidget(output, 1);
   killwidget(output, 2);
   killwidget(output, 3);
   killwidget(output, 4);

   { ********** Alert test ********** }

   setframe;

   page;
   writeln('Alert test');
   writeln;
   writeln('There should be an pa_alert dialog');
   writeln('Both the dialog and this window should be fully reactive');
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then
      alert('This is an important message', 'There has been an event !');
   writeln;
   writeln('Alert dialog should have completed now');
   waitnext;

   { ********** Color query test ********** }

   setframe;

   page;
   writeln('Color query test');
   writeln;
   writeln('There should be an color query dialog');
   writeln('Both the dialog and this window should be fully reactive');
   writeln('The color pa_white should be the default selection');
   r := maxint;
   g := maxint;
   b := maxint;
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then querycolor(r, g, b);
   writeln;
   writeln('Dialog should have completed now');
   writeln('Colors are: red: ', r:1, ' green: ', g:1, ' blue: ', b:1);
   waitnext;

   { ********** Open file query test ********** }

   setframe;

   page;
   writeln('Open file query test');
   writeln;
   writeln('There should be an open file query dialog');
   writeln('Both the dialog and this window should be fully reactive');
   writeln('The dialog should have "myfile.txt" as the default filename');
   copy(s, 'myfile.txt');
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then queryopen(s);
   writeln;
   writeln('Dialog should have completed now');
   writeln('Filename is: ', s:*);
   waitnext;

   { ********** Save file query test ********** }

   setframe;

   page;
   writeln('Save file query test');
   writeln;
   writeln('There should be an save file query dialog');
   writeln('Both the dialog and this window should be fully reactive');
   writeln('The dialog should have "myfile.txt" as the default filename');
   copy(s, 'myfile.txt');
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then querysave(s);
   writeln;
   writeln('Dialog should have completed now');
   writeln('Filename is: ', s:*);
   waitnext;

   { ********** Find query test ********** }

   setframe;

   page;
   writeln('Find query test');
   writeln;
   writeln('There should be a find query dialog');
   writeln('Both the dialog and this window should be fully reactive');
   writeln('The dialog should have "mystuff" as the default search string');
   copy(s, 'mystuff');
   optf := [];
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then queryfind(s, optf);
   writeln;
   writeln('Dialog should have completed now');
   writeln('Search string is: "', s:*, '"');
   if qfncase in optf then writeln('Case sensitive is on')
   else writeln('Case sensitive is off');
   if qfnup in optf then writeln('Search up')
   else writeln('Search down');
   if qfnre in optf then writeln('Use regular expression')
   else writeln('Use literal expression');
   waitnext;

   { ********** Find/replace query test ********** }

   setframe;

   page;
   writeln('Find/replace query test');
   writeln;
   writeln('There should be a find/replace query dialog');
   writeln('Both the dialog and this window should be fully reactive');
   writeln('The dialog should have "bark" as the default search string');
   writeln('and should have "sniff" as the default replacement string');
   copy(ss, 'bark');
   copy(rs, 'sniff');
   optfr := [];
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then queryfindrep(ss, rs, optfr);
   writeln;
   writeln('Dialog should have completed now');
   writeln('Search string is: "', ss:*, '"');
   writeln('Replace string is: "', rs:*, '"');
   if qfrcase in optfr then writeln('Case sensitive is on')
   else writeln('Case sensitive is off');
   if qfrup in optfr then writeln('Search/replace up')
   else writeln('Search/replace down');
   if qfrre in optfr then writeln('Regular expressions are on')
   else writeln('Regular expressions are off');
   if qfrfind in optfr then writeln('Mode is find')
   else writeln('Mode is find/replace');
   if qfrallfil in optfr then writeln('Mode is find/replace all in file')
   else writeln('Mode is find/replace first in file');
   if qfralllin in optfr then writeln('Mode is find/replace all on line(s)')
   else writeln('Mode is find/replace first on line(s)');
   waitnext;

   { ********** Font query test ********** }

   setframe;

   page;
   writeln('Font query test');
   writeln;
   writeln('There should be a font query dialog');
   writeln('Both the dialog and this window should be fully reactive');
   { A character terminal has one font at one size, so the dialog offers
     the colors and the effects it can present; the font and size come
     back as they went in. }
   fc := 1;
   fs := 1;
   fr := 0; { set foreground to black }
   fg := 0;
   fb := 0;
   br := maxint; { set background to white }
   bg := maxint;
   bb := maxint;
   fe := [];
   { modal: it waits for a person to answer }
   if not autorun and (framenum >= tstlo) then
      queryfont(output, fc, fs, fr, fg, fb, br, bg, bb, fe);
   writeln;
   writeln('Dialog should have completed now');
   writeln('Font code: ', fc:1);
   writeln('Font size: ', fs:1);
   writeln('Foreground color: Red: ', fr:1, ' Green: ', fg:1,
           ' Blue: ', fb:1);
   writeln('Background color: Red: ', br:1, ' Green: ', bg:1,
           ' Blue: ', bb:1);
   if qfteblink in fe then writeln('Blink');
   if qftereverse in fe then writeln('Reverse');
   if qfteunderline in fe then writeln('Underline');
   if qftesuperscript in fe then writeln('Superscript');
   if qftesubscript in fe then writeln('Subscript');
   if qfteitalic in fe then writeln('Italic');
   if qftebold in fe then writeln('Bold');
   if qftestrikeout in fe then writeln('Strikeout');
   if qftestandout in fe then writeln('Standout');
   if qftecondensed in fe then writeln('Condensed');
   if qfteextended in fe then writeln('Extended');
   if qftexlight in fe then writeln('Xlight');
   if qftelight in fe then writeln('Light');
   if qftexbold in fe then writeln('Xbold');
   if qftehollow in fe then writeln('Hollow');
   if qfteraised in fe then writeln('Raised');
   waitnext;

   99: { terminate }

   { back to the first screen, as it was, with the cursor the test turned
     off }
   select(output, 1, 1);
   curvis(output, true);
   writeln;
   writeln('Test complete')

end.
