{******************************************************************************
*                                                                             *
*                           SCREEN TEST PROGRAM                               *
*                                                                             *
*                    Copyright (C) 2024 Scott A. Franco                       *
*                                                                             *
* This program performs a reasonably complete test of common features in the  *
* terminal level standard. It is the Pascaline equivalent of the Ami          *
* terminal_test.c reference test, frame for frame.                            *
*                                                                             *
* Usage:                                                                      *
*                                                                             *
*     terminal_test [auto [file]] [fixed] [events] [first [last]]             *
*                                                                             *
*     auto   Walk every screen with no input at all, and exit at the end:     *
*            this is how the regression runs it. Each screen is captured      *
*            at its wait; a following file names where the captures land.     *
*            The waits for input that are not a return -- the typed lines,    *
*            the focus, joystick and mouse watches, the resize -- pass        *
*            with their opening screen alone.                                 *
*     fixed  The figures that are of the run, the times and the speeds,       *
*            print as stars.                                                  *
*     events Read the event file in an interactive run as well.               *
*     first  The first frame to stop on. The patterns before it pass          *
*            without a stop or capture, and the timed patterns (the           *
*            timer measurements, the animation pauses) skip, so a late        *
*            frame arrives in seconds.                                        *
*     last   The last frame; the run ends after it. Left off, the run         *
*            goes from the first frame to the end of the test.                *
*                                                                             *
* Each screen stamps "frame N" on its top line at its wait, so a frame can    *
* be called out by number and revisited alone.                                *
*                                                                             *
* Frames:                                                                     *
*                                                                             *
* 1.  Banner            2.  Title set          3.  Screen parameters          *
* 4.  Timers            5-8. Cursor visible    9.  Text entry                 *
* 10. Entry with offset 11. Last line          12-13. Cursor movements        *
* 14. Scroll cursor     15. Row id             16. Column id                  *
* 17. Fill              18. Sidewinder         19. Bouncing ball              *
* 20. Attributes/colors 21. RGB colors         22-29. Scrolling               *
* 30. Tab               31. Offscreen write    32. Offscreen scroll           *
* 33. Buffer switching (steps) and writethrough                               *
* 34-35. Buffer follow  36. Focus and hover    37. (threading: not here)      *
* 38. Joystick          39. Mouse              40. Event vector               *
* 41. Character speed   42. Scrolling speed    43. Buffer flip speed          *
*                                                                             *
* Differences from the C original:                                            *
*                                                                             *
* The threading test, frame 37 of the C test, is left out: Pascaline has its  *
* own threading standard, and the terminal binding carries no thread, lock    *
* or signal calls. Its frame number is skipped, not reused, so every other    *
* frame carries the number it has in C and the pages of the two line up.      *
*                                                                             *
* The terminate event (etterm) is handled by polling in the wait routines,    *
* which perform a non-local goto to the terminate label, where C overrides    *
* the event's vector and takes a long jump from it.                           *
*                                                                             *
* The C test gives the master event vector back to its former holder after    *
* the event vector test (ami_eventsover(oeh2, &oeh1)). The Pascaline binding  *
* returns the old vector as an integer that cannot be passed back as a        *
* procedure, so the test's master handler stays in place; it passes every     *
* event but the frame event on.                                               *
*                                                                             *
******************************************************************************}

program terminal_test(input, output, command);

uses terminal,
     services,
     tcapture,
     tevent;

label 99; { terminate }

const

   second   = 10000;    { one second in 100 microsecond ticks }
   labelw   = 12;       { the frame label's field: "frame 18.192" }
   autotim  = 3;        { the timer an automatic pause runs on }
   autopaus = 5000;     { an automatic pause, in place of a return (second/2) }
   argmax   = 250;      { maximum length of a command line argument }
   linmax   = 250;      { maximum length of a typed line }

type

   bench = (bncharw, bnscroll, bnbuffer); { benchmark types }
   benchrec = record iter, time: integer end;
   argstr = packed array [1..argmax] of char;

var

   x, y, lx, ly, tx, ty, dx, dy: integer;
   mxx, mxy:                     integer; { screen size, for the speed test }
   winx, winy:                   integer; { last known window size, from
                                            resize events }
   c:                            char;
   top, bottom, lside, rside:    integer; { borders }
   direction:                    (dup, ddown, dleft, dright); { writing direction }
   count, t1, t2, minlen:        integer;
   er:                           evtrec; { event record }
   i, j, b, tc, cnt:             integer;
   clk:                          integer;
   tf:                           text; { test file }
   tfopen:                       boolean; { test file is open }
   eventflag1, eventflag2:       boolean;
   framenum:                     integer; { the frame number }
   stepnum:                      integer; { the step within the frame being
                                            drawn }
   tstlo:                        integer; { first frame in the selected range }
   tsthi:                        integer; { last frame, 0 for no limit }
   autorun:                      boolean; { walk every screen with no input }
   fixfig:                       boolean; { figures of the run are not printed
                                            (C: fixed, a reserved word here) }
   curupd:                       integer; { the update buffer selected, as the
                                            test knows it }
   curdsp:                       integer; { the display buffer selected }
   oeh1, oeh2:                   integer; { old event handlers }
   line:                         packed array [1..linmax] of char;
   linlen:                       integer; { length of the typed line }
   done:                         boolean;
   bi:                           bench;
   benchtab:                     array [bench] of benchrec;

fixed

   { color table, packed 24 bit RGB values }
   colormap: array [1..117] of integer = array
      $330000, $331900, $333300, $193300, $003300, $003319, $003333, $001933,
      $000033, $190033, $330033, $330019, $000000, $660000, $663300, $666600,
      $336600, $006600, $006633, $006666, $003366, $000066, $330066, $660066,
      $660033, $202020, $990000, $994c00, $999900, $4c9900, $009900, $00994c,
      $009999, $004c99, $000099, $4c0099, $990099, $99004c, $404040, $cc0000,
      $cc6600, $cccc00, $66cc00, $00cc00, $00cc66, $00cccc, $0066cc, $0000cc,
      $6600cc, $cc00cc, $cc0066, $606060, $ff0000, $ff8000, $ffff00, $80ff00,
      $00ff00, $00ff80, $00ffff, $0080ff, $0000ff, $7f00ff, $ff00ff, $ff007f,
      $808080, $ff3333, $ff9933, $ffff33, $99ff33, $33ff33, $33ff99, $33ffff,
      $3399ff, $3333ff, $9933ff, $ff33ff, $ff3399, $a0a0a0, $ff6666, $ffb266,
      $ffff66, $b2ff66, $66ff66, $66ffb2, $66ffff, $66b2ff, $6666ff, $b266ff,
      $ff66ff, $ff66b2, $c0c0c0, $ff9999, $ffcc99, $ffff99, $ccff99, $99ff99,
      $99ffcc, $99ffff, $99ccff, $9999ff, $cc99ff, $ff99ff, $ff99cc, $e0e0e0,
      $ffcccc, $ffe5cc, $ffffcc, $e5ffcc, $ccffcc, $ccffe5, $ccffff, $cce5ff,
      $ccccff, $e5ccff, $ffccff, $ffcce5, $ffffff
   end;
{ draw box }

procedure box(sx, sy, ex, ey: integer; c: char);

var x, y: integer;

begin

   cursor(output, sx, sy); { top }
   for x := sx to ex do write(c);
   cursor(output, sx, ey); { bottom }
   for x := sx to ex do write(c);
   for y := sy to ey do begin cursor(output, sx, y); write(c) end; { left }
   for y := sy to ey do begin cursor(output, ex, y); write(c) end  { right }

end;

{ An automatic run's stand-in for a return: a moment on a timer of its own,
  pumping events, so what the screen waits to see has time to arrive before
  the run moves on. }

procedure autopause;

var er:   evtrec; { event record }
    done: boolean;

begin

   timer(output, autotim, autopaus, false);
   done := false;
   repeat

      event(input, er);
      if er.etype = etterm then goto 99;
      if er.etype = ettim then done := er.timnum = autotim

   until done

end;

{ Go on to the next frame. Each pattern is a frame, and the frame number is
  advanced at the start of the pattern, so the steps of an animation within
  it and the capture at its end carry the same number. Past the selected
  range the test is over. }

procedure frmnext;

begin

   framenum := framenum+1;
   stepnum := 0; { the frame's steps count from one }
   if tsthi <> 0 then if framenum > tsthi then goto 99;
   autoeventframe(framenum, 0)

end;

{ Stamp the frame label on the top line at the right, five columns in from
  the edge, right justified in a field wide enough to cover a step's label:
  "frame N", or "frame N.S" for a step. The cursor goes back where it was,
  and colors and attributes are left alone, so the label prints in the
  pattern's own. }

procedure frmlabel(withstep: boolean);

var n, v, i: integer;
    cx, cy:  integer;

begin

   { find the length of the label }
   n := 6;
   v := framenum;
   repeat n := n+1; v := v div 10 until v = 0;
   if withstep then begin

      n := n+1;
      v := stepnum;
      repeat n := n+1; v := v div 10 until v = 0

   end;
   cx := curx(output);
   cy := cury(output);
   cursor(output, maxx(output)-5-labelw+1, 1);
   for i := 1 to labelw-n do write(' '); { right in its field }
   write('frame ', framenum:1);
   if withstep then write('.', stepnum:1);
   cursor(output, cx, cy)

end;

{ A step of an animation, in an automatic run: stamped as the frame mark is,
  with the number of the frame being drawn and the step within it as a
  fraction, frame 18.1, 18.2 and so on, so the frame count itself and the
  frame range a run selects are untouched. The frame's own mark ends the run
  of steps. Outside the selected range nothing is captured. }

procedure frmstep;

begin

   if framenum >= tstlo then begin { in range }

      stepnum := stepnum+1;
      { the stamp goes to the buffer on display: the buffer switching test
        updates one while it shows another, and a stamp in the update buffer
        is not seen on the page captured }
      if curdsp <> curupd then select(output, curdsp, curdsp);
      frmlabel(true);
      if curdsp <> curupd then select(output, curupd, curdsp);
      capture;
      autoeventframe(framenum, stepnum)

   end

end;

{ Mark and capture the pattern just drawn: the frame number stamped on the
  top line, and the capture. Before the selected range nothing is
  captured. }

procedure frmmark;

begin

   if framenum >= tstlo then begin { in range }

      frmlabel(false);
      capture

   end

end;

{ The timed pause of an animation, in 100 microseconds. A return ends the
  wait early and is reported, so an animation that offers it can stop on a
  return; the timer is taken down so its tick does not land in a later
  wait. }

function waittime(n, t: integer): boolean;

var er:   evtrec; { event record }
    r:    boolean;
    done: boolean;

begin

   r := false;
   if framenum >= tstlo then begin { pauses skip outside the range }

      timer(output, n, t, false);
      done := false;
      repeat

         event(input, er);
         if er.etype = etterm then goto 99;
         if er.etype = etenter then begin

            killtimer(output, n);
            r := true;
            done := true

         end else if er.etype = ettim then done := true

      until done;
      { an automatic run captures the step: the animated patterns, the
        sidewinder, the scrolls and the screen switches, are judged on
        every step and not on their last screen alone }
      if not r then if autorun then frmstep

   end;
   waittime := r

end;

{ wait return to be pressed, or handle terminate }

procedure waitnext;

var er: evtrec; { event record }

begin

   frmmark; { label and capture the pattern }
   { before the range, and in an automatic run, pass at once }
   if framenum >= tstlo then if not autorun then begin

      repeat

         event(input, er);
         { the window can be resized while we wait; track the size reported
           so later tests can match the buffer to the window }
         if er.etype = etresize then begin winx := er.rszx; winy := er.rszy end

      until (er.etype = etenter) or (er.etype = etterm);
      if er.etype = etterm then goto 99

   end;
   frmnext { on to the next pattern }

end;

{ fill screen with row order data (one digit per row) }

procedure fillrow;

var x, y: integer; c: char;

begin

   c := '1';
   for y := 1 to maxy(output) do begin

      cursor(output, 1, y); { index start of line }
      for x := 1 to maxx(output) do write(c); { output characters }
      if c <> '9' then c := succ(c) { next character }
      else c := '0' { start over }

   end

end;

{ fill screen with column order data (digits increment along each row) }

procedure fillcol;

var x, y: integer; c: char;

begin

   for y := 1 to maxy(output) do begin

      cursor(output, 1, y); { index start of line }
      c := '1';
      for x := 1 to maxx(output) do begin

         write(c); { output characters }
         if c <> '9' then c := succ(c) { next character }
         else c := '0' { start over }

      end

   end

end;

{ Print a figure that is of the run: a time measured, a speed. In a fixed
  run it prints as a star. The listing of a terminal run has such figures
  masked when it is compared; a run judged on pictures has nothing to mask
  them with, and asks for them not to be printed. There is a routine for
  each of the formats the C test prints with: a time in 100 microsecond
  counts printed as microseconds ("%.0f00"), a whole figure ("%.0f"), and
  a real one ("%f"). }

procedure prtfigt(v: integer);

begin

   if fixfig then write('*') else write(v:1, '00')

end;

procedure prtfigi(v: integer);

begin

   if fixfig then write('*') else write(v:1)

end;

procedure prtfigr(v: real);

begin

   if fixfig then write('*') else write(v:1:6)

end;

{ timer resolution test }

procedure timetest;

label 1; { a return ends the test }

var i, t, et, total, max, min: integer;
    er: evtrec;

begin

   if framenum < tstlo then goto 1; { the timed runs skip outside the range }
   writeln('Timer test, measuring minimum timer resolution, 100 samples');
   writeln;
   max := 0;
   min := maxint;
   total := 0;
   for i := 1 to 100 do begin

      t := clock;
      timer(output, 1, 1, false);
      repeat

         { a star an event: their count is of the run too }
         if not fixfig then write('*');
         event(input, er);
         if er.etype = etterm then goto 99;
         if er.etype = etenter then begin killtimer(output, 1); goto 1 end

      until er.etype = ettim;
      et := elapsed(t);
      total := total+elapsed(t);
      if et > max then max := et;
      if et < min then min := et

   end;
   writeln;
   writeln;
   write('Average time was: '); prtfigt(total div 100);
   writeln(' Microseconds');
   write('Minimum time was: '); prtfigt(min);
   writeln(' Microseconds');
   write('Maximum time was: '); prtfigt(max);
   writeln(' Microseconds');
   write('This timer supports frame rates up to ');
   prtfigi(10000 div (total div 100));
   writeln(' frames per second');
   t := clock;
   timer(output, 1, 10000, false);
   repeat

      event(input, er);
      if er.etype = etterm then goto 99;
      if er.etype = etenter then begin killtimer(output, 1); goto 1 end

   until er.etype = ettim;
   write('1 second time, was: '); prtfigt(elapsed(t));
   writeln(' Microseconds');
   writeln;
   writeln('30 seconds of 1 second ticks:');
   writeln;
   for i := 1 to 30 do begin

      timer(output, 1, 10000, false);
      repeat

         event(input, er);
         if er.etype = etterm then goto 99;
         if er.etype = etenter then begin killtimer(output, 1); goto 1 end

      until er.etype = ettim;
      write('.')

   end;
   1:

end;

{ framing timer test }

procedure frametest;

var i, t, et, total, max, min: integer;
    er: evtrec;

begin

   if framenum >= tstlo then begin { the timed runs skip outside the range }

      writeln('Framing timer test, measuring 10 occurances of the framing timer');
      writeln;
      frametimer(output, true);
      max := 0;
      min := maxint;
      total := 0;
      for i := 1 to 10 do begin

         t := clock;
         repeat

            if not fixfig then write('.');
            event(input, er);
            if er.etype = etterm then goto 99

         until er.etype = etframe;
         et := elapsed(t);
         total := total+elapsed(t);
         if et > max then max := et;
         if et < min then min := et

      end;
      frametimer(output, false);
      writeln;
      writeln;
      write('Average time was: '); prtfigt(total div 10);
      writeln(' Microseconds');
      write('Minimum time was: '); prtfigt(min);
      writeln(' Microseconds');
      write('Maximum time was: '); prtfigt(max);
      writeln(' Microseconds')

   end

end;

{ plot joystick on screen. The axis is a ratio of maxint, which is the C
  library's AMI_LONG_MAX: both are 64 bit. }

procedure plotjoy(line, joy: integer);

var i, x: integer;
    r:    real;

begin

   cursor(output, 1, line);
   for i := 1 to maxx(output) do write(' '); { clear line }
   if joy < 0 then begin { plot left }

      r := joy;
      r := -r;
      x := maxx(output) div 2-trunc(r*(maxx(output) div 2)/maxint+0.5);
      { a full deflection left is the whole half width, which lands a
        column before the first: hold it on the screen }
      if x < 1 then x := 1;
      cursor(output, x, line);
      while x <= maxx(output) div 2 do begin write('*'); x := x+1 end

   end else begin { plot right }

      r := joy;
      x := trunc(r*(maxx(output) div 2)/maxint+maxx(output) div 2+0.5);
      i := maxx(output) div 2;
      cursor(output, i, line);
      while i <= x do begin write('*'); i := i+1 end

   end

end;

{ print centered string }

procedure prtcen(y: integer; view s: string);

begin

   cursor(output, (maxx(output) div 2)-(max(s) div 2), y);
   write(s)

end;

{ print center banner string }

procedure prtban(view s: string);

var i: integer;

begin

   cursor(output, (maxx(output) div 2)-(max(s) div 2)-1, maxy(output) div 2-1);
   for i := 1 to max(s)+2 do write(' ');
   cursor(output, (maxx(output) div 2)-(max(s) div 2)-1, maxy(output) div 2);
   write(' ');
   prtcen(maxy(output) div 2, s);
   write(' ');
   cursor(output, (maxx(output) div 2)-(max(s) div 2)-1, maxy(output) div 2+1);
   for i := 1 to max(s)+2 do write(' ')

end;

{ set foreground color from a packed 24 bit RGB value. The primaries are
  unpacked to full scale: divide by 255 so $ff gives exactly maxint. }

procedure fcolorp(c: integer);

begin

   fcolorc(output, maxint div 255 * (c div 65536 mod 256),
                   maxint div 255 * (c div 256 mod 256),
                   maxint div 255 * (c mod 256))

end;

{ set background color from a packed 24 bit RGB value }

procedure bcolorp(c: integer);

begin

   bcolorc(output, maxint div 255 * (c div 65536 mod 256),
                   maxint div 255 * (c div 256 mod 256),
                   maxint div 255 * (c mod 256))

end;

{ event handler vector 1, installed via eventover }

procedure event_vector_1(var er: evtrec);

begin

   if er.etype <> etframe then er.handled := false;
   eventflag1 := true

end;

{ event handler vector 2, installed via eventsover }

procedure event_vector_2(var er: evtrec);

begin

   if er.etype <> etframe then er.handled := false;
   eventflag2 := true

end;

{ "terminal_test auto" walks every screen with no input, for the regression;
  it ends when the screens do. A following name is the file the screens are
  captured to. "fixed" has the figures that are of the run, the times and
  the speeds, print as stars, for a run judged on pictures. "events" reads
  the event file in an interactive run. "terminal_test [first [last]]" runs
  the numbered frames alone: the patterns before the first pass without a
  stop, and the run ends after the last. With no last it runs from the first
  frame to the end of the test. }

procedure getargs;

var w:    argstr;  { argument }
    l:    integer; { length of argument }
    i, v: integer;
    p:    pstring;
    done: boolean;

{ get the next blank delimited argument from the command line. An argument
  with a blank in it (a file name in a path with one) is given in quotes,
  which group it and are not part of it. }

procedure getarg;

var c: char;
    q: boolean; { within quotes }

begin

   l := 0;
   done := false;
   q := false;
   if not eof(command) then repeat

      if eoln(command) then done := true
      else begin

         read(command, c);
         if c = '"' then q := not q
         else if (c = ' ') and not q then begin

            if l > 0 then done := true { space after the word ends it }

         end else if l < argmax then begin l := l+1; w[l] := c end

      end

   until done

end;

{ the argument is the word given }

function argis(view s: string): boolean;

var i: integer;
    r: boolean;

begin

   r := l = max(s);
   if r then for i := 1 to l do if w[i] <> s[i] then r := false;
   argis := r

end;

begin

   repeat

      getarg;
      if l > 0 then begin

         if argis('auto') then begin

            autorun := true;
            autohold(false);
            autoeventname('tests/event/terminal_test.evt')

         end else if argis('fixed') then fixfig := true
         else if argis('events') then
            { the file in an interactive run }
            autoeventname('tests/event/terminal_test.evt')
         else if (w[1] >= '0') and (w[1] <= '9') then begin

            { C atoi: the leading digits }
            v := 0;
            i := 1;
            done := false;
            while (i <= l) and not done do begin

               if (w[i] >= '0') and (w[i] <= '9') then begin

                  v := v*10+ord(w[i])-ord('0');
                  i := i+1

               end else done := true

            end;
            if tstlo = 0 then tstlo := v else tsthi := v

         end else if autorun then begin

            { the capture file, and the event file beside it }
            new(p, l);
            for i := 1 to l do p^[i] := w[i];
            capturename(p^);
            autoeventbeside(p^, 'terminal_test.evt');
            dispose(p)

         end

      end

   until l = 0;
   if tstlo < 1 then tstlo := 1

end;

begin

   framenum := 0;
   stepnum := 0;
   tstlo := 0;
   tsthi := 0;
   autorun := false;
   fixfig := false;
   curupd := 1;
   curdsp := 1;
   tfopen := false;
   linlen := 0;
   { clear the benchmark table: a terminate can reach the report before
     any benchmark has run }
   for bi := bncharw to bnbuffer do begin

      benchtab[bi].iter := 0;
      benchtab[bi].time := 0

   end;

   getargs;
   frmnext; { the first frame }

   select(output, 2, 2); { move off the display buffer }
   curupd := 2; curdsp := 2;
   { the window and the buffer start out the same size; resize events seen
     while waiting keep this current }
   winx := maxx(output);
   winy := maxy(output);
   { set black on white text }
   fcolor(output, black);
   bcolor(output, white);
   page;
   curvis(output, false);
   prtban('Terminal mode screen test vs. 1.0');
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { *********************** Title set test ********************* }

   page;
   title(output, 'Terminal test');
   writeln('Terminal window title set test.');
   writeln;
   writeln('See of the title of the terminal window above has changed.');
   writeln;
   writeln('Note that this will do nothing if the terminal is not windowed.');
   writeln('Note also that changing the terminal title may not be');
   writeln('implemented.');
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { *********************** Display screen parameters ********************* }

   { the device counts are the event file's where it sets them }
   page; { clear screen }
   writeln('Screen size: x -> ', maxx(output):1, ' y -> ', maxy(output):1);
   writeln;
   writeln('Number of joysticks: ', autojoystick(output):1);
   for i := 1 to autojoystick(output) do begin

      writeln;
      writeln('Number of axes on joystick: ', i:1, ' is: ',
              autojoyaxis(output, i):1);
      writeln('Number of buttons on joystick: ', i:1, ' is: ',
              autojoybutton(output, i):1)

   end;
   writeln;
   writeln('Number of mice: ', automouse(output):1);
   for i := 1 to automouse(output) do begin

      writeln;
      writeln('Number of buttons on mouse: ', i:1, ' is: ',
              automousebutton(output, i):1)

   end;
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { ***************************** Timers test **************************** }

   page;
   timetest;
   writeln;
   frametest;
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { ********************* Cursor visible/invisible test ****************** }

   page;
   curvis(output, true);
   write('Cursor should be [on ], press return ->');
   waitnext;
   curvis(output, false);
   write('\crCursor should be [off], press return ->');
   waitnext;
   curvis(output, true);
   write('\crCursor should be [on ], press return ->');
   waitnext;
   write('\cr                                       ');
   curvis(output, false);
   writeln;
   writeln;
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { *********************** Console standard text entry ****************** }

   page;
   curvis(output, true);
   writeln('Standard input line enter test');
   writeln;
   writeln('Enter text below. The line editor may have common line edit features');
   writeln('installed, such as back up cursor, delete backwards/forwards, start');
   writeln('and end of line, etc. Read the local system manual and try them.');
   writeln;
   linlen := 0;
   if autorun then
      { the automatic run types a line of its own }
      write('the quick brown fox jumps over the lazy dog')
   else if framenum >= tstlo then begin { before the range: nothing is typed }

      while not eoln do begin

         read(c);
         if linlen < linmax then begin linlen := linlen+1; line[linlen] := c end

      end;
      readln

   end;
   writeln;
   writeln('You typed:');
   writeln;
   if autorun then write('the quick brown fox jumps over the lazy dog')
   else for j := 1 to linlen do write(line[j]);
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { **************** Console standard text entry with offset ************* }

   page;
   curvis(output, true);
   writeln('Standard input line enter with offset test');
   writeln;
   writeln('Enter text below. The line editor may have common line edit features');
   writeln('installed, such as back up cursor, delete backwards/forwards, start');
   writeln('and end of line, etc. Read the local system manual and try them.');
   writeln;
   write('===========>');
   linlen := 0;
   if autorun then
      { the automatic run types a line of its own }
      write('the quick brown fox jumps over the lazy dog')
   else if framenum >= tstlo then begin { before the range: nothing is typed }

      while not eoln do begin

         read(c);
         if linlen < linmax then begin linlen := linlen+1; line[linlen] := c end

      end;
      readln

   end;
   writeln;
   writeln('You typed:');
   writeln;
   if autorun then write('the quick brown fox jumps over the lazy dog')
   else for j := 1 to linlen do write(line[j]);
   prtcen(maxy(output), 'Press return to continue');
   waitnext;

   { ************************* Test last line problem ************************ }

   page;
   curvis(output, false); { remove cursor }
   auto(output, false); { turn off auto scroll }
   prtcen(1, 'Last line blank out test');
   cursor(output, 1, 3);
   writeln('If this terminal is not capable of showing the last character on');
   writeln('the last line, the "*" character pointed to by the arrow below');
   writeln('will not appear (probally blank). This should be noted for each');
   writeln('of the following test patterns.');
   cursor(output, 1, maxy(output));
   for i := 1 to maxx(output)-2 do write('-');
   write('>*');
   waitnext;

   { ************************** Cursor movements test ************************ }

   { First, do it with automatic scrolling on. The pattern will rely on scroll
     up, down, left wrap and right wrap working correctly. }

   page;
   auto(output, true); { set auto on }
   curvis(output, false); { remove cursor }
   { top of left lower }
   cursor(output, 1, maxy(output));
   write('\\/');
   { top of right lower, bottom of left lower, and move it all up }
   cursor(output, maxx(output)-1, maxy(output));
   write('\\//\\');
   { finish right lower }
   up(output); left(output); left(output); left(output); left(output);
   down(output); down(output);
   write('/\\');
   { now move it back down }
   home(output);
   left(output);
   { upper left hand cross }
   cursor(output, 1, 1);
   write('\\/');
   cursor(output, maxx(output), 1);
   right(output);
   write('/\\');
   { upper right hand cross }
   cursor(output, maxx(output)-1, 2);
   write('/\\');
   cursor(output, 1, 2);
   left(output); left(output);
   write('\\/');
   { test delete works }
   prtcen(1, 'BARK!');
   del(output); del(output); del(output); del(output); del(output);
   prtcen(maxy(output) div 2-1, 'Cursor movements test, automatic scroll ON');
   prtcen(maxy(output) div 2+1, 'Should be a double line X in each corner');
   waitnext;

   { Now do it with automatic scrolling off. The pattern will rely on the
     ability of the cursor to go into "negative" space. }

   page;
   auto(output, false); { disable automatic screen scroll/wrap }
   { upper left }
   home(output);
   write('\\/');
   up(output); left(output); left(output); left(output); left(output);
   down(output); down(output); right(output); right(output);
   write('/\\');
   { upper right }
   cursor(output, maxx(output)-1, 1);
   write('\\/');
   down(output); del(output); del(output);
   write('/\\');
   { lower left }
   cursor(output, 1, maxy(output));
   write('/\\');
   down(output); left(output); left(output); left(output);
   up(output); up(output); right(output);
   write('\\/');
   { lower right }
   cursor(output, maxx(output), maxy(output)-1);
   write('/');
   left(output); left(output);
   write('\\');
   down(output); del(output);
   write('/\\');
   prtcen(maxy(output) div 2-1, 'Cursor movements test, automatic scroll OFF');
   prtcen(maxy(output) div 2+1, 'Should be a double line X in each corner');
   waitnext;

   { **************************** Scroll cursor test ************************* }

   page;
   curvis(output, true);
   prtcen(maxy(output) div 2, 'Scroll cursor test, cursor should be here ->');
   up(output);
   scroll(output, 0, 1);
   waitnext;
   curvis(output, false);
   { ******************************* Row ID test ***************************** }

   page;
   fillrow; { perform row id test }
   prtban('Row ID test, all rows should be numbered');
   waitnext;

   { *************************** Column ID test ***************************** }

   page;
   fillcol;
   prtban('Column ID test, all columns should be numbered');
   waitnext;

   { ****************************** Fill test ******************************** }

   page;
   c := chr(0); { initalize character value }
   for y := 1 to maxy(output) do begin

      cursor(output, 1, y); { index start of line }
      for x := 1 to maxx(output) do begin

         if (c >= ' ') and (c <> chr($7f)) then write(c)
         else write('\\');
         if c <> chr($7f) then c := succ(c) { next character }
         else c := chr(0) { start over }

      end

   end;
   prtban('Fill test, all printable characters should appear');
   waitnext;

   { **************************** Sidewinder test **************************** }

   page;
   { perform sidewinder }
   x := 1; { set origin }
   y := 1;
   top := 1; { set borders }
   bottom := maxy(output);
   lside := 2;
   rside := maxx(output);
   direction := ddown; { start down }
   t1 := maxx(output);
   t2 := maxy(output);
   tc := 0;
   for count := 1 to t1*t2 do begin { for all screen characters }

      cursor(output, x, y); { place character }
      write('*');
      tc := tc+1;
      if tc >= 10 then begin

         done := waittime(1, 50); { 5 milliseconds }
         tc := 0

      end;
      case direction of

         ddown:  begin
                    y := y+1; { next }
                    if y = bottom then begin { change }

                       direction := dright;
                       bottom := bottom-1

                    end
                 end;
         dright: begin
                    x := x+1; { next }
                    if x = rside then begin direction := dup; rside := rside-1 end
                 end;
         dup:    begin
                    y := y-1;
                    if y = top then begin direction := dleft; top := top+1 end
                 end;
         dleft:  begin
                    x := x-1;
                    if x = lside then begin direction := ddown; lside := lside+1 end
                 end

      end

   end;
   prtcen(maxy(output)-1, '                 ');
   prtcen(maxy(output), ' Sidewinder test ');
   waitnext;

   { *************************** Bouncing ball test ************************** }

   page;
   x := 10; { set origin }
   y := 20;
   lx := 10; { set last }
   ly := 20;
   dx := -1; { set initial directions }
   dy := -1;
   count := 1;
   done := false;
   while (count <= 1000) and not done do begin

      cursor(output, x, y); { place character }
      write('*');
      { wait for display; a return ends the show }
      if waittime(1, 100) then done := true
      else begin

         cursor(output, lx, ly); { place character }
         write(' ');
         lx := x; { set last }
         ly := y;
         x := x+dx; { find next x }
         y := y+dy; { find next y }
         tx := x;
         ty := y;
         if (x = 1) or (tx = maxx(output)) then dx := -dx; { find new dir x }
         if (y = 1) or (ty = maxy(output)) then dy := -dy; { find new dir y }
         { slow this down }
         if waittime(1, 100) then done := true

      end;
      count := count+1

   end;
   prtcen(maxy(output)-1, '                    ');
   prtcen(maxy(output), ' Bouncing ball test ');
   waitnext;

   { ************************ Attributes and colors test ******************** }

   page;
   if maxy(output) < 20 then write('Not enough lines for attributes test')
   else begin

      blink(output, true);      writeln('Blinking text');     blink(output, false);
      reverse(output, true);    writeln('Reversed text');     reverse(output, false);
      underline(output, true);  writeln('Underlined text');   underline(output, false);
      write('Superscript '); superscript(output, true); writeln('text');
      superscript(output, false);
      write('Subscript ');   subscript(output, true);   writeln('text');
      subscript(output, false);
      italic(output, true);     writeln('Italic text');      italic(output, false);
      bold(output, true);       writeln('Bold text');        bold(output, false);
      strikeout(output, true);  writeln('Strikeout text');   strikeout(output, false);
      standout(output, true);   writeln('Standout text');    standout(output, false);
      fcolor(output, red);     writeln('Red text');
      fcolor(output, green);   writeln('Green text');
      fcolor(output, blue);    writeln('Blue text');
      fcolor(output, cyan);    writeln('Cyan text');
      fcolor(output, yellow);  writeln('Yellow text');
      fcolor(output, magenta); writeln('Magenta text');
      fcolor(output, black);
      bcolor(output, red);     writeln('Red background text');
      bcolor(output, green);   writeln('Green background text');
      bcolor(output, blue);    writeln('Blue background text');
      bcolor(output, cyan);    writeln('Cyan background text');
      bcolor(output, yellow);  writeln('Yellow background text');
      bcolor(output, magenta); writeln('Magenta background text');
      bcolor(output, black); fcolor(output, white);
      writeln('White on black text');
      bcolor(output, white); fcolor(output, black);
      writeln('Black on white text');
      bcolor(output, white); fcolor(output, black);
      prtcen(maxy(output), 'Attributes and colors test')

   end;
   waitnext;

   { **************************** RGB colors test ************************* }

   page;
   auto(output, true);
   prtcen(maxy(output), 'RGB colors test');
   home(output);
   writeln('The terminal may not implement 24 bit RGB colors for characters.');
   writeln;
   writeln('In this case the colors will be the nearest primaries to the RGB');
   writeln('Colors.');
   writeln;
   writeln('Foreground      Background');
   j := 0;
   for i := 1 to 117 do begin

      bcolor(output, white);
      fcolorp(colormap[i]);
      write('*');
      j := j+1;
      if j >= 13 then begin

         write('   ');
         j := 0;
         while j < 13 do begin

            fcolor(output, white);
            bcolorp(colormap[i-13+j+1]);
            write('*');
            j := j+1

         end;
         j := 0;
         writeln

      end

   end;
   waitnext;
   bcolor(output, white);
   fcolor(output, black);
   { ***************************** Scrolling test **************************** }

   page;
   fillrow; { fill screen with row order data }
   for y := 1 to maxy(output) do begin

      done := waittime(1, 200);
      scroll(output, 0, 1)

   end;
   prtcen(maxy(output), 'Scroll up');
   waitnext;
   page;
   fillrow; { fill screen with row order data }
   for y := 1 to maxy(output) do begin

      done := waittime(1, 200);
      scroll(output, 0, -1)

   end;
   prtcen(maxy(output), 'Scroll down');
   waitnext;
   page;
   fillcol; { fill screen with collumn order data }
   for x := 1 to maxx(output) do begin

      done := waittime(1, 200);
      scroll(output, 1, 0)

   end;
   prtcen(maxy(output), 'Scroll left');
   waitnext;
   page;
   fillcol; { fill screen with collumn order data }
   for x := 1 to maxx(output) do begin

      done := waittime(1, 200);
      scroll(output, -1, 0)

   end;
   { find minimum direction, x or y. The C test takes this from its loop
     variables as the loops above leave them, each one past its limit: the
     diagonal scrolls below so run one more than the lesser dimension. }
   if maxx(output)+1 < maxy(output)+1 then minlen := maxx(output)+1
   else minlen := maxy(output)+1;
   prtcen(maxy(output), 'Scroll right');
   waitnext;
   page;
   fillcol; { fill screen with uni data }
   for i := 1 to minlen do begin

      done := waittime(1, 200);
      scroll(output, 1, 1)

   end;
   prtcen(maxy(output), 'Scroll up/left');
   waitnext;
   page;
   fillcol; { fill screen with uni data }
   for i := 1 to minlen do begin

      done := waittime(1, 200);
      scroll(output, 1, -1)

   end;
   prtcen(maxy(output), 'Scroll down/left');
   waitnext;
   page;
   fillcol; { fill screen with uni data }
   for i := 1 to minlen do begin

      done := waittime(1, 200);
      scroll(output, -1, 1)

   end;
   prtcen(maxy(output), 'Scroll up/right');
   waitnext;
   page;
   fillcol; { fill screen with uni data }
   for i := 1 to minlen do begin

      done := waittime(1, 200);
      scroll(output, -1, -1)

   end;
   prtcen(maxy(output), 'Scroll down/right');
   waitnext;

   { ******************************** Tab test ******************************* }

   { Note tab test, besides testing tabbing, also tests offscreen draws
     (clipping). }

   page;
   auto(output, false); { turn off auto }
   { fill top with column order data }
   c := '1';
   for x := 1 to maxx(output) do begin

      write(c); { output characters }
      if c <> '9' then c := succ(c) { next character }
      else c := '0' { start over }

   end;
   { run tabbing }
   for y := 1 to maxy(output) do begin

      for i := 1 to y-1 do write('\ht');
      writeln('>Tab ', y-1:3)

   end;
   prtcen(maxy(output), 'Tabbing test');
   waitnext;

   { ************************** Offscreen write test ************************* }

   page;
   auto(output, false);
   x := maxx(output) div 2; { find center screen }
   y := maxy(output) div 2;
   { right }
   for i := 0 to maxx(output) div 2+200-1 do begin

      cursor(output, x+i, y);
      write('*')

   end;
   { down }
   for i := 0 to maxy(output) div 2+200-1 do begin

      cursor(output, x, y+i);
      write('*')

   end;
   { left }
   for i := 0 to maxx(output) div 2+200-1 do begin

      cursor(output, x-i, y);
      write('*')

   end;
   { up }
   for i := 0 to maxy(output) div 2+200-1 do begin

      cursor(output, x, y-i);
      write('*')

   end;
   home(output);
   writeln('Offscreen write test');
   writeln;
   writeln('There should be a cross centered onscreen.');
   writeln('The display should not scroll.');
   waitnext;

   { ************************** Offscreen scroll test ********************* }

   page;
   auto(output, false);
   writeln('Offscreen scroll test');
   writeln;
   writeln('The line numbers will count screen lines.');
   writeln('The display should not scroll.');
   writeln;
   for y := 6 to maxy(output)+200-1 do writeln('Line ', y:1);
   waitnext;

   { ************************** Buffer switching test ************************ }

   page;
   curvis(output, false);
   for b := 2 to 10 do begin { prepare buffers }

      select(output, b, 2); { select buffer }
      curupd := b; curdsp := 2;
      { write a shinking box pattern }
      box(b-1, b-1, maxx(output)-(b-2), maxy(output)-(b-2), '*');
      prtcen(maxy(output), 'Buffer switching test')

   end;
   for i := 1 to 30 do { flip buffers }
      for b := 2 to 10 do begin

         done := waittime(1, 300);
         select(output, 2, b);
         curupd := 2; curdsp := b

      end;
   select(output, 2, 2); { restore buffer select }
   curupd := 2; curdsp := 2;

   { **************************** Writethrough test ************************** }

   page;
   prtcen(maxy(output), 'File writethrough test');
   home(output);
   assign(tf, 'testfile');
   rewrite(tf);
   tfopen := true;
   writeln(tf, 'This is a test file');
   close(tf);
   tfopen := false;
   assign(tf, 'testfile');
   reset(tf);
   tfopen := true;
   while not eoln(tf) do begin

      read(tf, c);
      write(c)

   end;
   writeln;
   writeln;
   writeln('s/b');
   writeln;
   writeln('This is a test file');
   waitnext;

   { **************************** buffer follow test ************************* }

   page;
   auto(output, false);
   curvis(output, false);
   { start with the frame matching the window, so the hold at original
     size below is visible against a known starting state }
   sizbuf(output, winx, winy);
   box(1, 1, maxx(output), maxy(output), '*');
   prtcen(maxy(output), ' Buffer follow test ');
   cursor(output, 3, 3);
   writeln('Resize the window, the frame should stay at the original size');
   waitnext;
   page;
   { the window may have been resized above while the buffer held its
     size; start with the frame matching the window }
   sizbuf(output, winx, winy);
   box(1, 1, maxx(output), maxy(output), '*');
   prtcen(maxy(output), ' Buffer follow test ');
   cursor(output, 3, 3);
   writeln('Resize the window, the frame should follow the window');
   x := maxx(output);
   y := maxy(output);
   if framenum >= tstlo then if not autorun then begin

      repeat

         event(input, er);
         if er.etype = etresize then begin

            winx := er.rszx;
            winy := er.rszy;
            box(1, 1, x, y, ' ');
            sizbuf(output, er.rszx, er.rszy);
            box(1, 1, maxx(output), maxy(output), '*');
            x := maxx(output);
            y := maxy(output);
            prtcen(maxy(output), ' Buffer follow test ');
            cursor(output, 3, 3);
            writeln('Resize the window, the frame should follow the window')

         end

      until (er.etype = etenter) or (er.etype = etterm);
      if er.etype = etterm then goto 99

   end;
   frmmark; { capture the frame as followed }
   frmnext;
   auto(output, true);
   curvis(output, false);

   { **************************** Focus and hover test *********************** }

   page;
   curvis(output, false);
   prtcen(maxy(output), 'Focus and hover test');
   home(output);
   writeln('Click the window, then other windows and watch the focus box.');
   writeln;
   writeln('Roll over the window, then outside the window, and watch the hover box.');
   writeln;
   write('If focus is not supported, it is always on');
   writeln;
   writeln('Note with simulated hover, assert is immedate, but deassert is');
   writeln('after about 5 seconds.');
   box(10, 10, 30, 14, '#');
   cursor(output, 17, 12);
   write('Focus');
   box(40, 10, 60, 14, '#');
   cursor(output, 47, 12);
   write('hover');
   if framenum >= tstlo then if not autorun then begin

      repeat

         event(input, er);
         if er.etype = etfocus then box(10, 10, 30, 14, '#')
         else if er.etype = etnofocus then box(10, 10, 30, 14, '*');
         if er.etype = ethover then box(40, 10, 60, 14, '#')
         else if er.etype = etnohover then box(40, 10, 60, 14, '*')

      until (er.etype = etenter) or (er.etype = etterm);
      if er.etype = etterm then goto 99

   end;
   frmmark; { capture the focus and hover as left }
   frmnext;
   curvis(output, true);

   { ******************************* Threading test ************************** }

   { The C test runs its threading test here, as frame 37: two figures
     drawn on different threads. It is left out of this port: Pascaline has
     its own threading standard, and the terminal binding has no thread,
     lock or signal calls. The frame's number is passed over, not reused,
     so the frames that follow carry the numbers they have in C (which the
     event file's sync lines name), and a run that ends on frame 37 ends
     here. The test leaves automatic scroll and the cursor on. }

   frmnext;
   auto(output, true);
   curvis(output, true);

   { ****************************** Joystick test **************************** }

   { the joystick count is the event file's where it sets one }
   if autojoystick(output) > 0 then begin { joystick test }

      page;
      curvis(output, false);
      prtcen(2, 'Move the joystick(s) X, Y and Z, and hit buttons');
      prtcen(maxy(output), 'Joystick test');
      { the user works the joystick, or the event file does: an automatic
        run goes through the loop only while the file has events for it,
        and captures a step for each }
      done := false;
      if autorun then done := autoeventready = 0;
      if framenum < tstlo then done := true;
      if not done then repeat

         { we do up to 4 joysticks }
         autoevent(input, er);
         if er.etype = etterm then goto 99;
         if er.etype = etjoymov then begin { joystick movement }

            cursor(output, 1, 3);
            writeln('joystick: ', er.mjoyn:3, ' x: ', er.joypx:11, ' y: ',
                    er.joypy:11, ' z: ', er.joypz:11);
            writeln('              4: ', er.joyp4:11, ' 5: ', er.joyp5:11,
                    ' 6: ', er.joyp6:11);
            plotjoy(5, er.joypx);
            plotjoy(6, er.joypy);
            plotjoy(7, er.joypz);
            plotjoy(8, er.joyp4);
            plotjoy(9, er.joyp5);
            plotjoy(10, er.joyp6)

         end else if er.etype = etjoyba then begin { joystick button assert }

            { joysticks 1 to 4 report on lines 18 to 21 }
            if (er.ajoyn >= 1) and (er.ajoyn <= 4) then begin

               cursor(output, 1, 17+er.ajoyn);
               write('joystick: ', er.ajoyn:1, ' button assert:   ',
                     er.ajoybn:2)

            end

         end else if er.etype = etjoybd then begin { joystick button deassert }

            if (er.djoyn >= 1) and (er.djoyn <= 4) then begin

               cursor(output, 1, 17+er.djoyn);
               write('joystick: ', er.djoyn:1, ' button deassert: ',
                     er.djoybn:2)

            end

         end;
         if autorun then if autoeventstep <> 0 then frmstep; { the report }
         done := er.etype = etenter;
         if not done then if autorun then done := autoeventready = 0

      until done;
      frmmark; { capture the joystick as reported }
      frmnext;
      curvis(output, true)

   end;

   { **************************** Mouse test ********************************* }

   if automouse(output) > 0 then begin { mouse test }

      x := 1;
      y := 1;
      page;
      auto(output, false);
      curvis(output, false);
      prtcen(2, 'Move the mouse, and hit buttons');
      prtcen(maxy(output), 'Mouse test');
      { the user works the mouse, or the event file does: an automatic run
        goes through the loop only while the file has events for it, and
        captures a step for each }
      done := false;
      if autorun then done := autoeventready = 0;
      if framenum < tstlo then done := true;
      if not done then repeat

         { we only one mouse, all mice equate to that (multiple controls) }
         autoevent(input, er);
         if er.etype = etterm then goto 99;
         if er.etype = etmoumov then begin

            cursor(output, x, y);
            writeln('          ');
            cursor(output, er.moupx, er.moupy);
            x := curx(output);
            y := cury(output);
            writeln('<- Mouse ', er.mmoun:1);
            prtcen(2, 'Move the mouse, and hit buttons');
            prtcen(maxy(output), 'Mouse test')

         end;
         { blank out button status line }
         cursor(output, 1, maxy(output)-2);
         for i := 1 to maxx(output) do write(' ');
         if er.etype = etmouba then begin { mouse button assert }

            cursor(output, 1, maxy(output)-2);
            writeln('Mouse button assert, mouse: ', er.amoun:1,
                    ' button: ', er.amoubn:1);
            prtcen(2, 'Move the mouse, and hit buttons');
            prtcen(maxy(output), 'Mouse test')

         end;
         if er.etype = etmoubd then begin { mouse button deassert }

            cursor(output, 1, maxy(output)-2);
            writeln('Mouse button deassert, mouse: ', er.dmoun:1,
                    ' button: ', er.dmoubn:1);
            prtcen(2, 'Move the mouse, and hit buttons');
            prtcen(maxy(output), 'Mouse test')

         end;
         if autorun then if autoeventstep <> 0 then frmstep; { the report }
         done := er.etype = etenter;
         if not done then if autorun then done := autoeventready = 0

      until done;
      frmmark; { capture what the mouse did }
      frmnext;
      home(output);
      auto(output, true);
      curvis(output, true)

   end;

   { ************************* Event vector test  **************************** }

   page;
   prtcen(maxy(output), 'Event vector test');
   home(output);
   { since there is no facility to remove vectors, these tests have to be done
     in order. }

   eventflag1 := false;
   eventover(etframe, event_vector_1, oeh1);
   frametimer(output, true);
   writeln('Waiting for frame event, hit return to continue');
   if autorun then begin autopause; er.etype := etenter end
   else begin

      repeat event(input, er)
      until (er.etype = etframe) or (er.etype = etenter) or
            (er.etype = etterm);
      if er.etype = etterm then goto 99

   end;
   if er.etype = etframe then writeln('*** Event bled through! ***');
   if eventflag1 then writeln('Fanout event passes')
   else writeln('*** Fanout event fails! ***');
   eventflag2 := false;
   eventsover(event_vector_2, oeh2);
   writeln('Waiting for frame event, hit return to continue');
   if autorun then begin autopause; er.etype := etenter end
   else begin

      repeat event(input, er)
      until (er.etype = etframe) or (er.etype = etenter) or
            (er.etype = etterm);
      if er.etype = etterm then goto 99

   end;
   if er.etype = etframe then writeln('*** Event bled through! ***');
   if eventflag2 then writeln('Master event passes')
   else writeln('*** Master event fails! ***');
   { The C test gives the master vector back to who had it here. The
     binding returns the old vector as an integer, which cannot be passed
     back as a handler, so the test's handler stays: it passes on every
     event but the frame event. }

   frametimer(output, false);
   waitnext;

   { ********************** Character write speed test *********************** }

   page;
   curvis(output, false);
   clk := clock; { get reference time }
   c := chr(0); { initalize character value }
   cnt := 0; { clear character count }
   mxx := maxx(output);
   mxy := maxy(output);
   for y := 1 to mxy do begin

      cursor(output, 1, y); { index start of line }
      for x := 1 to mxx do begin

         if (c >= ' ') and (c <> chr($7f)) then write(c) else write('\\');
         if c <> chr($7f) then c := succ(c) { next character }
         else c := chr(0); { start over }
         cnt := cnt+1 { count characters }

      end

   end;
   clk := elapsed(clk); { find elapsed time }
   benchtab[bncharw].iter := cnt;
   benchtab[bncharw].time := clk;
   page;
   write('Character write speed '); prtfigr(clk*0.0001);
   write(' seconds, per character '); prtfigr(clk/cnt*0.0001);
   writeln;
   waitnext;

   { ************************** Scrolling speed test ************************* }

   page;
   fillrow; { fill screen so we aren't moving blanks (could be optimized) }
   prtban('Scrolling speed test');
   clk := clock; { get reference time }
   cnt := 0; { clear count }
   for i := 1 to 100 do begin { scroll various directions }

      scroll(output, 0, -1); { up }
      scroll(output, -1, 0); { left }
      scroll(output, 0, 1); { down }
      scroll(output, 0, 1); { down }
      scroll(output, 1, 0); { right }
      scroll(output, 1, 0); { right }
      scroll(output, 0, -1); { up }
      scroll(output, 0, -1); { up }
      scroll(output, -1, 0); { left }
      scroll(output, 0, 1); { down }
      scroll(output, -1, -1); { up/left }
      scroll(output, 1, 1); { down/right }
      scroll(output, 1, 1); { down/right }
      scroll(output, -1, -1); { up/left }
      scroll(output, 1, -1); { up/right }
      scroll(output, -1, 1); { down/left }
      scroll(output, -1, 1); { down/left }
      scroll(output, 1, -1); { up/right }
      cnt := cnt+19 { count all scrolls }

   end;
   clk := elapsed(clk); { find elapsed time }
   benchtab[bnscroll].iter := cnt;
   benchtab[bnscroll].time := clk;
   page;
   write('Scrolling speed: '); prtfigr(clk*0.0001);
   write(' seconds, per scroll '); prtfigr(clk/cnt*0.0001);
   writeln;
   waitnext;

   { ************************** Buffer flip speed test ************************* }

   page;
   cnt := 0; { clear count }
   for b := 2 to 10 do begin { prepare buffers }

      select(output, b, 2); { select buffer }
      curupd := b; curdsp := 2;
      { write a shinking box pattern }
      box(b-1, b-1, maxx(output)-b+2, maxy(output)-b+2, '*')

   end;
   clk := clock; { get reference time }
   for i := 1 to 100 do { flip buffers }
      for b := 2 to 10 do begin

         select(output, 2, b);
         curupd := 2; curdsp := b;
         cnt := cnt+1

      end;
   clk := elapsed(clk); { find elapsed time }
   benchtab[bnbuffer].iter := cnt;
   benchtab[bnbuffer].time := clk;
   select(output, 2, 2); { restore buffer select }
   curupd := 2; curdsp := 2;
   page;
   write('Buffer switch speed: '); prtfigr(clk*0.0001);
   write(' average seconds per switch '); prtfigr(clk/cnt*0.0001);
   writeln;
   waitnext;

   99: ; { terminate }

   { test complete }
   select(output, 1, 1); { back to display buffer }
   curupd := 1; curdsp := 1;
   curvis(output, true); { restore cursor }
   auto(output, true); { enable automatic screen wrap }
   if tfopen then close(tf);
   writeln;
   writeln('Test complete');
   writeln;

   { output table }

   writeln;
   writeln('Benchmark table');
   writeln;
   writeln('Type                   Seconds  Per fig');
   writeln('--------------------------------------------');
   for bi := bncharw to bnbuffer do begin

      case bi of { benchmark type }

         bncharw:  write('character write speed ');
         bnscroll: write('Scroll speed          ');
         bnbuffer: write('Buffer flip speed     ')

      end;
      write(benchtab[bi].time*0.0001:6:2);
      write('    ');
      { a benchmark that did not run has no iterations to divide by: C
        prints the not a number that gives it }
      if benchtab[bi].iter > 0 then
         write(benchtab[bi].time*0.0001/benchtab[bi].iter:1:6)
      else write('nan');
      writeln

   end;
   writeln

end.
