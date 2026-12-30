{******************************************************************************
*                                                                             *
*                     WINDOW MANAGEMENT TEST PROGRAM                          *
*                                                                             *
*                    Copyright (C) 2005 Scott A. Moore                        *
*                                                                             *
* Tests text and graphical windows management calls. Every test applies to    *
* the window under test, tw: normally the program window itself, riding a     *
* desktop that can move and size it.                                          *
*                                                                             *
* With the -r (rooted) option the program window is instead treated as a      *
* desktop: the frame buffer backend's program window is the root surface,     *
* which cannot move, size or change Z order -- there is nothing behind it.    *
* The root then only carries a banner, tw is a child window on it, and        *
* tests that create child windows make them children of the test window, a    *
* child of a child.                                                           *
*                                                                             *
* It is the Pascaline equivalent of the Ami window_test.c reference test.     *
*                                                                             *
* Usage:                                                                      *
*                                                                             *
*     window_test [auto [file]] [events] [-r] [first [last]]                  *
*                                                                             *
*     auto   Walks every screen with no input and exits after them: the       *
*            regression mode. A following non-numeric argument names the      *
*            file the screens are captured to.                                *
*     events Reads the event file in an interactive run.                      *
*     -r     The rooted form: the program window serves as the desktop        *
*            (the frame buffer backend's root, which cannot move or           *
*            size), and every test applies to a child window on it.           *
*     first  The first frame to stop on. The frames before it pass            *
*            without a stop or capture.                                       *
*     last   The last frame; the run ends after it. Left off, the run         *
*            goes from the first frame to the end of the test.                *
*                                                                             *
* Each frame stamps its number into the test window's title bar, so a         *
* frame can be called out by number and revisited alone.                      *
*                                                                             *
* The terminate event (etterm) is handled by polling in the wait routines,    *
* which perform a non-local goto to the terminate label (99).                 *
*                                                                             *
* The C original holds the window under test in a FILE*, tw, which is either  *
* stdout or a child window opened on it. A Pascaline file variable cannot     *
* alias another, so here the body of the test is a procedure that takes the   *
* window under test as a parameter, and the program passes it the standard    *
* output or the child window.                                                 *
*                                                                             *
* The C original also calls two routines only the frame buffer display has    *
* (wg_hold, the composition hold, and grx_glassdiff, the display diagnostic), *
* through weak references that are null on the other displays. The binding    *
* does not carry them, and they are left out.                                 *
*                                                                             *
******************************************************************************}

program window_test(input, output, command);

uses graphics,
     services,
     strings,
     gcapture,
     gevent;

label 99; { terminate }

const

   { font codes (from amitk/include/graphics.h: AMI_FONT_TERM..AMI_FONT_TECH) }
   ftterm = 1; { terminal (fixed space) font }
   ftsign = 3; { san-serif font }

   { standard menu ids (from amitk/include/graphics.h: AMI_SMNEW..AMI_SMMAX) }
   smnew       = 1;     { new file }
   smopen      = 2;     { open file }
   smclose     = 3;     { close file }
   smsave      = 4;     { save file }
   smsaveas    = 5;     { save file as name }
   smpageset   = 6;     { page setup }
   smprint     = 7;     { print }
   smexit      = 8;     { exit program }
   smundo      = 9;     { undo edit }
   smcut       = 10;    { cut selection }
   smpaste     = 11;    { paste selection }
   smdelete    = 12;    { delete selection }
   smfind      = 13;    { find text }
   smfindnext  = 14;    { find next }
   smreplace   = 15;    { replace text }
   smgoto      = 16;    { goto line }
   smselectall = 17;    { select all text }
   smnewwindow = 18;    { new window }
   smtilehoriz = 19;    { tile child windows horizontally }
   smtilevert  = 20;    { tile child windows vertically }
   smcascade   = 21;    { cascade windows }
   smcloseall  = 22;    { close all windows }
   smhelptopic = 23;    { help topics }
   smabout     = 24;    { about this program }
   { program defined menu entries after the standard set }
   smone       = 25;    { smmax+1 }
   smtwo       = 26;    { smmax+2 }
   smthree     = 27;    { smmax+3 }

   woff = 0;
   won  = 1;

   { Window-size round-trip tolerance. Wayland/XWayland compositors do not
     honor exact-pixel window sizes -- Mutter adjusts a client's size by a
     pixel or two for frame/geometry reasons -- so a setsiz/getsiz round trip
     can differ slightly from what was requested. Allow a small delta instead
     of demanding exact equality (native X11 WMs granted exact sizes and
     still pass). }
   siztolc = 1; { character-cell tolerance }
   siztolg = 2; { pixel tolerance }

   { "window_test auto" walks every screen with no input at all, capturing
     each, and exits at the end: this is how the regression runs it. Child
     windows and menus are windows of their own and paint from events, so an
     automatic run pumps events for a moment to let the screen settle before
     capturing it, then answers the wait with a return. }
   autosetl = 3000; { settle time before a capture, 100us units }
   autotim  = 9;    { timer the settle runs on }

   argmax = 250; { maximum length of a command line argument }

type

   argstr = packed array [1..argmax] of char;

var

   twin:             text;    { the window under test, in the rooted form }
   rooted:           boolean; { the program window is a desktop }
   mainwid:          integer; { the test window's id }
   wid2, wid3, wid4: integer; { the ids of the windows it opens }
   win2:             text;
   win3:             text;
   win4:             text;
   nilwin:           text;    { never opened, stands in for C NULL parent }
   framenum:         integer;
   stepnum:          integer; { the step within the frame being drawn }
   tstlo:            integer; { first frame in the selected range }
   tsthi:            integer; { last frame, 0 for no limit }
   autorun:          boolean; { walk every screen with no input }

{ ************************************************************************

   Helper routines that do not address the window under test

   ************************************************************************ }

{ the two sizes are off by more than the tolerance (C SIZOFF) }

function sizoff(a, b, tol: integer): boolean;

begin

   sizoff := abs(a-b) > tol

end;

{ find bit mask value for given bit number (C BIT macro, 1 << b) }

function bitm(b: integer): integer;

var i, r: integer;

begin

   r := 1;
   for i := 1 to b do r := r*2;
   bitm := r

end;

{ append a new menu entry to the given list }

procedure appendmenu(var list: menuptr; m: menuptr);

var lp: menuptr;

begin

   { clear these links for insurance }
   m^.next := nil; { clear next }
   m^.branch := nil; { clear branch }
   if list = nil then list := m { list empty, set as first entry }
   else begin { list non-empty }

      { find last entry in list }
      lp := list; { index 1st on list }
      while lp^.next <> nil do lp := lp^.next;
      lp^.next := m { append at end }

   end

end;

{ create menu entry }

procedure newmenu(var mp: menuptr; onoff, oneof, bar: boolean;
                  id: integer; view face: string);

begin

   new(mp);
   mp^.onoff := onoff;
   mp^.oneof := oneof;
   mp^.bar := bar;
   mp^.id := id;
   mp^.face := copy(face)

end;

{ Paint the front/back sign in a window: the last state in white, over
  itself, then the new state in black, both centered. }

procedure fbsign(var w: text; front: boolean);

var y: integer;

begin

   y := maxyg(w) div 2-chrsizy(w) div 2;
   fcolor(w, white);
   if front then begin

      cursorg(w, maxxg(w) div 2-strsiz(w, 'Back') div 2, y);
      write(w, 'Back')

   end else begin

      cursorg(w, maxxg(w) div 2-strsiz(w, 'Front') div 2, y);
      write(w, 'Front')

   end;
   fcolor(w, black);
   if front then begin

      cursorg(w, maxxg(w) div 2-strsiz(w, 'Front') div 2, y);
      write(w, 'Front')

   end else begin

      cursorg(w, maxxg(w) div 2-strsiz(w, 'Back') div 2, y);
      write(w, 'Back')

   end

end;

{ set window and client size

  given a window size, sets the window to that size, then sets the buffer size
  to be the net resulting client size. A buffer the size of the window is
  larger than the client the frame leaves, and what is written past the
  client's edge is not seen: a line typed into a child window ran on out of
  sight before it wrapped. In characters the overhead is rounded up to whole
  cells, so the buffer never exceeds the client. }

procedure setsize(var f: text; x, y: integer);

var ox, oy: integer;

begin

   setsiz(f, x, y); { set window size }
   { find the decoration overhead: the window a client of this size needs,
     less the client }
   winclient(f, x, y, ox, oy, [wmframe, wmsize, wmsysbar]);
   ox := ox-x;
   oy := oy-y;
   x := x-ox; { the client that remains }
   y := y-oy;
   { A window shrunk below its decorations has no client. The buffer still
     needs a cell. }
   if x < 1 then x := 1;
   if y < 1 then y := 1;
   sizbuf(f, x, y) { the buffer is the client }

end;

{ the same in pixels }

procedure setsizeg(var f: text; x, y: integer);

var ox, oy: integer;

begin

   setsizg(f, x, y); { set window size }
   winclientg(f, x, y, ox, oy, [wmframe, wmsize, wmsysbar]);
   ox := ox-x;
   oy := oy-y;
   x := x-ox; { the client that remains }
   y := y-oy;
   if x < 1 then x := 1;
   if y < 1 then y := 1;
   sizbufg(f, x, y) { the buffer is the client }

end;

function nextcolor(c: color): color;

begin

   if c = magenta then nextcolor := red
   else nextcolor := succ(c)

end;

{ print the ten rows of the (20, 10) client surface check to window 2, and
  rule its box and diagonals }

procedure surface;

begin

   page(win2);
   fcolor(win2, black);
   writeln(win2, '12345678901234567890');
   writeln(win2, '2');
   writeln(win2, '3');
   writeln(win2, '4');
   writeln(win2, '5');
   writeln(win2, '6');
   writeln(win2, '7');
   writeln(win2, '8');
   writeln(win2, '9');
   writeln(win2, '0');
   fcolor(win2, cyan);
   rect(win2, 1, 1, 20*chrsizx(win2), 10*chrsizy(win2));
   line(win2, 1, 1, 20*chrsizx(win2), 10*chrsizy(win2));
   line(win2, 1, 10*chrsizy(win2), 20*chrsizx(win2), 1);
   curvis(win2, false)

end;

{ Take the arguments from the command line. "window_test auto" runs every
  screen with no input, for the regression; it ends when the screens do. A
  following name is the file the screens are captured to, so runs beside each
  other do not write over one another. "-r" runs the rooted form: the program
  window serves as the desktop and every test applies to a child window on
  it. "events" reads the event file in an interactive run.
  "window_test [first [last]]" runs the numbered frames alone: the frames
  before the first pass without a stop, and the run ends after the last. With
  no last it runs from the first frame to the end of the test. }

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

         if argis('-r') then rooted := true
         else if argis('auto') then begin

            autorun := true;
            autohold(false);
            autoeventname('tests/event/window_test.evt')

         end else if argis('events') then
            { the file in an interactive run }
            autoeventname('tests/event/window_test.evt')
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
            autoeventbeside(p^, 'window_test.evt');
            dispose(p)

         end

      end

   until l = 0;
   if tstlo < 1 then tstlo := 1

end;

{ ************************************************************************

   The test, on the window given

   ************************************************************************ }

procedure test(var tw: text);

var x, x2, y, y2: integer;
    ox, oy:       integer; { original size of window }
    fb:           boolean; { front/back flipper }
    er:           evtrec;
    mp:           menuptr; { menu pointer }
    ml:           menuptr; { menu list }
    sm:           menuptr; { submenu list }
    sred:         integer; { state variables }
    sgreen:       integer;
    sblue:        integer;
    mincnt:       integer; { minimize counter }
    maxcnt:       integer; { maximize counter }
    nrmcnt:       integer; { normalize counter }
    i:            integer;
    xs, ys:       integer;
    xw:           integer; { a child window wider than square }
    mxs, mys:     integer; { maximum window size the WM will grant }
    cs:           integer;
    t, et:        integer;
    c1, c2, c3:   color;
    xr:           integer;
    cx, cy:       integer; { the cover window's size }
    done:         boolean;

{ let the screen settle: pump events until the settle timer matures }

procedure autosettle;

var er:   evtrec;
    done: boolean;

begin

   timer(tw, autotim, autosetl, false);
   done := false;
   repeat

      event(input, er);
      if er.etype = etterm then goto 99;
      if er.etype = ettim then done := er.timnum = autotim

   until done

end;

{ Every wait for the user comes through here. An automatic run lets the
  screen settle and answers with the return the screen was waiting for;
  the capture is taken by waitnextt, which stamps the frame. }

procedure nextevt(var er: evtrec);

begin

   if framenum < tstlo then begin

      { Before the selected range every wait answers at once. The gate is
        the frame count itself: the interactive loops that run between one
        mark and the next belong to the frame being approached, and they too
        pass -- only the arrival frame's own wait is real. }
      er.etype := etenter;
      er.winid := mainwid

   end else if autorun then begin

      { the event file's events, while it has them for this frame }
      if autoeventready <> 0 then autoevent(input, er)
      else begin

         autosettle;
         { the return the screen waits for, from the main window: a wait
           that takes only its own window's return must see one }
         er.etype := etenter;
         er.winid := mainwid

      end

   end else autoevent(input, er) { the user's, or the file's where it has them }

end;

{ Go on to the next frame. Each pattern is a frame, and the frame number is
  advanced at the start of the pattern, so the title while it draws, the
  steps of an animation within it and the capture at its end all carry the
  same number. Past the selected range the test is over. }

procedure frmnext;

begin

   framenum := framenum+1;
   stepnum := 0; { the frame's steps count from one }
   if tsthi <> 0 then if framenum > tsthi then goto 99;
   autoeventframe(framenum, 0)

end;

{ Stamp the number of the frame, "frame N", or of the step, "frame N.S":
  into the title bar of the window under test, with the program's name
  before it, or as the label of the next picture. }

procedure stamp(withstep, totitle: boolean);

var ts: pstring;

begin

   openstring;
   if totitle then ts := cat('window_test: frame ', ints(framenum))
   else ts := cat('frame ', ints(framenum));
   if withstep then begin

      ts := cat(ts, '.');
      ts := cat(ts, ints(stepnum))

   end;
   if totitle then title(tw, ts^) else capturelabel(ts^);
   closestring

end;

{ Mark and capture the pattern just drawn: the frame number stamped into
  the title bar, unless the caller is testing title itself (keeptitle
  preserves the title under test), the label as the picture's title, and
  the capture. Before the selected range nothing is captured. }

procedure frmmark(keeptitle: boolean);

begin

   if framenum >= tstlo then begin { in range }

      if not keeptitle then stamp(false, true);
      if autorun then autosettle; { let the screen finish before it is taken }
      stamp(false, false);
      capture

   end

end;

{ Mark and capture one step of a pattern driven by events, in an automatic
  run: stamped as the frame mark is, with the step as a fraction, frame 17.1,
  17.2 and so on, so the frame count itself and the frame range a run
  selects are untouched. Outside the selected range nothing is captured. }

procedure frmstep;

begin

   if framenum >= tstlo then begin { in range }

      stepnum := stepnum+1;
      stamp(true, true);
      autosettle;
      stamp(true, false);
      capture;
      autoeventframe(framenum, stepnum)

   end

end;

{ wait return to be pressed, or handle terminate }

procedure waitnextt(keeptitle: boolean);

var er: evtrec; { event record }

begin

   frmmark(keeptitle); { label and capture the pattern }
   repeat nextevt(er)
   until (er.etype = etenter) or (er.etype = etterm);
   if er.etype = etterm then goto 99;
   frmnext { on to the next pattern }

end;

{ wait return to be pressed, or handle terminate (stamps the frame number) }

procedure waitnext;

begin

   waitnextt(false)

end;

{ wait return to be pressed, or handle terminate, while printing characters }

procedure waitnextprint;

var er: evtrec; { event record }

begin

   repeat

      nextevt(er);
      if er.etype = etchar then
         writeln(tw, 'Window: ', er.winid:1, ' char: ', er.echar)

   until (er.etype = etenter) or (er.etype = etterm);
   if er.etype = etterm then goto 99

end;

{ print centered string }

procedure prtcen(y: integer; view s: string);

begin

   cursor(tw, (maxx(tw) div 2)-(max(s) div 2), y);
   write(tw, s)

end;

{ print centered string graphical }

procedure prtceng(y: integer; view s: string);

begin

   cursorg(tw, (maxxg(tw) div 2)-(strsiz(tw, s) div 2), y);
   write(tw, s)

end;

{ wait time in 100 microseconds }

procedure waittime(t: integer);

var er: evtrec;

begin

   if framenum >= tstlo then begin { pauses skip outside the range }

      timer(tw, 1, t, false);
      repeat event(input, er)
      until (er.etype = ettim) or (er.etype = etterm);
      if er.etype = etterm then goto 99

   end

end;

{ draw a character grid }

procedure chrgrid;

var x, y: integer;

begin

   fcolor(tw, yellow);
   y := 1;
   while y < maxyg(tw) do begin

      line(tw, 1, y, maxxg(tw), y);
      y := y+chrsizy(tw)

   end;
   x := 1;
   while x < maxxg(tw) do begin

      line(tw, x, 1, x, maxyg(tw));
      x := x+chrsizx(tw)

   end;
   fcolor(tw, black)

end;

{ display frame test }

procedure frameinside(view s: string; x, y: integer);

begin

   page(tw);
   fcolor(tw, cyan);
   rect(tw, 1, 1, x, y);
   line(tw, 1, 1, x, y);
   line(tw, 1, y, x, 1);
   fcolor(tw, black);
   binvis(tw);
   writeln(tw, s);
   bover(tw)

end;

procedure frametest(view s: string);

var er:   evtrec;
    x, y: integer;

begin

   x := maxxg(tw); { set size }
   y := maxyg(tw);
   frameinside(s, x, y);
   frmmark(false); { a frame of its own, as the buffered patterns have }
   repeat

      nextevt(er); { get next event }
      if er.etype = etredraw then frameinside(s, x, y);
      if er.etype = etresize then begin

         { Save the new dimensions, even if not required. This way we must
           get a resize notification for this test to work. }
         x := maxxg(tw);
         y := maxyg(tw)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   frmnext { on to the next pattern }

end;

{ Finds the largest square that fits into the screen, then applies a ratio to
  that. Used to determine a relative size that fits the screen. }

procedure sqrrat(var xs, ys: integer; rat: real);

begin

   { ratio by screen smallest x-y, then square it up }
   getsizg(tw, xs, ys);
   if xs > ys then begin ys := trunc(ys/rat); xs := ys end { square }
   else begin xs := trunc(xs/rat); ys := xs end

end;

{ rule the window's box and diagonals in cyan }

procedure crossbox;

begin

   fcolor(tw, cyan);
   rect(tw, 1, 1, maxxg(tw), maxyg(tw));
   line(tw, 1, 1, maxxg(tw), maxyg(tw));
   line(tw, 1, maxyg(tw), maxxg(tw), 1);
   fcolor(tw, black)

end;

{ rule the box and diagonals of the (xr, xr) client surface check in
  window 2 }

procedure surfaceg;

begin

   rect(win2, 1, 1, xr, xr);
   line(win2, 1, 1, xr, xr);
   line(win2, 1, xr, xr, 1)

end;

begin { test }

   frmnext; { the first frame }

   if rooted then begin

      { the window under test, a standard 80x25 terminal surface }
      winclient(tw, 80, 25, x, y, [wmframe, wmsize, wmsysbar]);
      setsiz(tw, x, y);
      setpos(tw, 2, 2);
      sizbuf(tw, 80, 25)

   end;

   auto(tw, false);
   curvis(tw, false);
   writeln(tw, 'Managed screen test vs. 0.1');
   writeln(tw);
   scnsiz(tw, x, y);
   writeln(tw, 'Screen size character: x: ', x:1, ' y: ', y:1);
   scnsizg(tw, x, y);
   writeln(tw, 'Screen size pixel: x: ', x:1, ' y: ', y:1);
   writeln(tw);
   getsiz(tw, x, y);
   writeln(tw, 'Window size character: x: ', x:1, ' y: ', y:1);
   getsizg(tw, ox, oy);
   writeln(tw, 'Window size graphical: x: ', ox:1, ' y: ', oy:1);
   writeln(tw);
   writeln(tw, 'Client size character: x: ', maxx(tw):1, ' y: ', maxy(tw):1);
   writeln(tw, 'Client size graphical: x: ', maxxg(tw):1, ' y: ', maxyg(tw):1);
   writeln(tw);
   writeln(tw, 'Hit return in any window to continue for each test');
   waitnext;

   { ************************** Window titling test ************************** }

   title(tw, 'This is a mangement test window');
   writeln(tw, 'The title bar of this window should read: This is a mangement test window');
   prtceng(maxyg(tw)-chrsizy(tw), 'Window title test');
   waitnextt(true); { keep the title we just set -- this frame IS the title test }

   { ************************** Multiple windows ************************** }

   page(tw);
   curvis(tw, true);
   prtceng(maxyg(tw)-chrsizy(tw), 'Multiple window test');
   home(tw);
   auto(tw, true);
   write(tw, 'This is the main window');
   writeln(tw);
   writeln(tw, 'Select back and forth between each window, and make sure the');
   writeln(tw, 'cursor follows');
   writeln(tw);
   write(tw, 'Here is the cursor->');
   openwin(input, win2, nilwin, wid2);
   if rooted then begin

      { a standard 80x25 terminal like the test window, offset on the
        desktop so both stay reachable }
      winclient(win2, 80, 25, x, y, [wmframe, wmsize, wmsysbar]);
      setsiz(win2, x, y);
      setpos(win2, 6, 6);
      sizbuf(win2, 80, 25)

   end;
   writeln(win2, 'This is the second window');
   writeln(win2);
   write(win2, 'Here is the cursor->');
   waitnext;
   writeln(tw);
   writeln(tw, 'Now enter characters to each window, then end with return');
   waitnextprint;
   { The cursor goes off before the second window closes: whether the
     focus, and with it the drawn cursor, comes back to this window when
     the other goes is the desktop's choice, and the frame after must not
     depend on it. }
   curvis(tw, false);
   close(win2);
   page(tw);
   writeln(tw, 'Second window now closed');
   waitnext;
   auto(tw, false);

   { ********************* Resize buffer window character ******************** }

   ox := maxx(tw);
   oy := maxy(tw);
   bcolor(tw, white);
   sizbuf(tw, 50, 50);
   bcolor(tw, cyan);
   page(tw);
   for x := 1 to maxx(tw) do write(tw, '*');
   cursor(tw, 1, maxy(tw));
   for x := 1 to maxx(tw) do write(tw, '*');
   for y := 1 to maxy(tw) do begin cursor(tw, 1, y); write(tw, '*') end;
   for y := 1 to maxy(tw) do begin cursor(tw, maxx(tw), y); write(tw, '*') end;
   home(tw);
   writeln(tw, 'Buffer should now be 50 by 50 characters, and');
   writeln(tw, 'painted blue');
   writeln(tw, 'maxx: ', maxx(tw):1, ' maxy: ', maxy(tw):1);
   writeln(tw, 'Open up window to verify this');
   { the C string carries a newline, which counts in the centering and is
     written after the text: 29 characters }
   cursor(tw, (maxx(tw) div 2)-(29 div 2), maxy(tw));
   writeln(tw, 'Buffer resize character test');
   bcolor(tw, white);
   waitnext;
   sizbuf(tw, ox, oy);

   { *********************** Resize buffer window pixel ********************** }

   ox := maxxg(tw);
   oy := maxyg(tw);
   sqrrat(xs, ys, 1.3); { find square ratio }
   bcolor(tw, white);
   sizbufg(tw, xs, ys);
   bcolor(tw, cyan);
   page(tw);
   linewidth(tw, 20);
   line(tw, 1, 1, maxxg(tw), 1);
   line(tw, 1, 1, 1, maxyg(tw));
   line(tw, 1, maxyg(tw), maxxg(tw), maxyg(tw));
   line(tw, maxxg(tw), 1, maxxg(tw), maxyg(tw));
   writeln(tw, 'Buffer should now be ', xs:1, ' by ', ys:1, ' pixels, and');
   writeln(tw, 'painted blue');
   writeln(tw, 'maxxg: ', maxxg(tw):1, ' maxyg: ', maxyg(tw):1);
   writeln(tw, 'Open up window to verify this');
   prtcen(maxy(tw), 'Buffer resize graphical test');
   bcolor(tw, white);
   waitnext;
   linewidth(tw, 1); { back to single lines: the width outlives the buffer }
   sizbufg(tw, ox, oy);

   { ****************** Resize screen with buffer on character *************** }

   ox := maxxg(tw);
   oy := maxyg(tw);
   for x := 20 to 80 do begin

      setsize(tw, x, 25); { the buffer follows the client }
      getsiz(tw, x2, y2);
      if sizoff(x2, x, siztolc) or sizoff(y2, 25, siztolc) then begin

         setsiz(tw, 80, 25);
         page(tw);
         writeln(tw, '*** Getsiz does not match setsiz, x: ', x2:1, ' y: ',
                 y2:1, ' vs. x: ', x:1, ' y: ', 25:1);
         waitnext;
         goto 99

      end;
      page(tw);
      writeln(tw, 'Resize screen buffered character');
      writeln(tw, '*** DON''T MOVE THE WINDOW ***');
      writeln(tw);
      writeln(tw, 'Moving in x');
      waittime(1000)

   end;
   writeln(tw);
   write(tw, 'Complete');
   waitnext;
   for y := 10 to 50 do begin

      setsize(tw, 80, y);
      getsiz(tw, x2, y2);
      if sizoff(x2, 80, siztolc) or sizoff(y2, y, siztolc) then begin

         setsiz(tw, 80, 25);
         page(tw);
         writeln(tw, '*** Getsiz does not match setsiz, x: ', x2:1, ' y: ',
                 y2:1, ' vs. x: ', 80:1, ' y: ', y:1);
         writeln(tw, '*** Getsiz does not match setsiz');
         waitnext;
         goto 99

      end;
      page(tw);
      writeln(tw, 'Resize screen buffered character');
      writeln(tw, '*** DON''T MOVE THE WINDOW ***');
      writeln(tw);
      writeln(tw, 'Moving in y');
      waittime(1000)

   end;
   writeln(tw);
   writeln(tw, 'Complete');
   waitnext;
   sizbufg(tw, ox, oy); { the buffer back to its original size }
   winclientg(tw, ox, oy, ox, oy, [wmframe, wmsize, wmsysbar]);
   setsizg(tw, ox, oy);

   { ******************** Resize screen with buffer on pixel ***************** }

   ox := maxxg(tw);
   oy := maxyg(tw);
   sqrrat(xs, ys, 1.5); { find square ratio }
   { Find the maximum size the window manager will grant, which can be less
     than the screen size (windows are typically limited to a single monitor,
     less any panels). Requests past this limit are silently clamped, so cap
     the resize loops to it. }
   scnsizg(tw, mxs, mys);
   setsizg(tw, mxs, mys);
   getsizg(tw, mxs, mys);
   x := xs;
   done := false;
   while not done do begin

      if x > xs*4 then done := true
      else if x > mxs then done := true
      else begin

         setsizeg(tw, x, ys); { the buffer follows the client }
         getsizg(tw, x2, y2);
         if sizoff(x2, x, siztolg) or sizoff(y2, ys, siztolg) then begin

            setsiz(tw, 80, 25);
            page(tw);
            writeln(tw, '*** Getsiz does not match setsiz, x: ', x2:1, ' y: ',
                    y2:1, ' vs. x: ', x:1, ' y: ', ys:1);
            writeln(tw, '*** Getsiz does ! match setsiz');
            waitnext;
            goto 99

         end;
         page(tw);
         writeln(tw, 'Resize screen buffered graphical');
         writeln(tw, '*** DON''T MOVE THE WINDOW ***');
         writeln(tw);
         writeln(tw, 'Moving in x');
         waittime(100);
         x := x+xs div 64

      end

   end;
   writeln(tw);
   writeln(tw, 'Complete');
   waitnext;
   y := ys;
   done := false;
   while not done do begin

      if y > ys*4 then done := true
      else if y > mys then done := true
      else begin

         setsizeg(tw, xs, y);
         getsizg(tw, x2, y2);
         if sizoff(x2, xs, siztolg) or sizoff(y2, y, siztolg) then begin

            setsiz(tw, 80, 25);
            page(tw);
            writeln(tw, '*** Getsiz does not match setsiz, x: ', x2:1, ' y: ',
                    y2:1, ' vs. x: ', xs:1, ' y: ', y:1);
            writeln(tw, '*** Getsiz does ! match setsiz');
            waitnext;
            goto 99

         end;
         page(tw);
         writeln(tw, 'Resize screen buffered graphical');
         writeln(tw, '*** DON''T MOVE THE WINDOW ***');
         writeln(tw);
         writeln(tw, 'Moving in y');
         waittime(100);
         y := y+ys div 64

      end

   end;
   writeln(tw);
   writeln(tw, 'Complete');
   waitnext;
   sizbufg(tw, ox, oy); { the buffer back to its original size }
   winclientg(tw, ox, oy, ox, oy, [wmframe, wmsize, wmsysbar]);
   setsizg(tw, ox, oy);

   { ********************************* Front/back test *********************** }

   if rooted then begin

      { A reference window to flip against: the rooted desktop is bare, so
        the test provides the neighbor. }
      openwin(input, win2, nilwin, wid2);
      winclient(win2, 30, 10, x, y, [wmframe, wmsize, wmsysbar]);
      setsiz(win2, x, y);
      sizbuf(win2, 30, 10);
      setpos(win2, 20, 8);
      bcolor(win2, yellow);
      page(win2);
      writeln(win2, 'reference window')

   end;
   sqrrat(xs, ys, 8); { find square ratio }
   cs := chrsizy(tw); { save the character size }
   page(tw);
   auto(tw, false);
   if rooted then writeln(tw, 'Position this window over the reference window')
   else writeln(tw, 'Position window for front/back test');
   writeln(tw, 'Then hit space to flip front/back status, or return to stop');
   writeln(tw, '(Note system may not implement front/back ordering)');
   fb := false; { clear front/back status }
   font(tw, ftsign);
   fontsiz(tw, ys);

   repeat

      nextevt(er);
      if er.etype = etchar then if er.echar = ' ' then begin { flip front/back }

         fb := not fb;
         if fb then begin

            front(tw);
            fcolor(tw, white);
            prtceng(maxyg(tw) div 2-chrsizy(tw) div 2, 'Back');
            fcolor(tw, black);
            prtceng(maxyg(tw) div 2-chrsizy(tw) div 2, 'Front')

         end else begin

            back(tw);
            fcolor(tw, white);
            prtceng(maxyg(tw) div 2-chrsizy(tw) div 2, 'Front');
            fcolor(tw, black);
            prtceng(maxyg(tw) div 2-chrsizy(tw) div 2, 'Back')

         end

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   if rooted then close(win2);
   home(tw);
   fontsiz(tw, cs);
   font(tw, ftterm);
   auto(tw, true);

   { ********************** Front/back test child window ******************** }

   { The same test on a child window, with a smaller child over it to flip
     against. A desktop may not let a program order its own windows, but
     the children are Ami's to order. }
   page(tw);
   writeln(tw, 'Front/back test on a child window');
   writeln(tw, 'Hit space to flip the large window front/back, or return to stop');
   openwin(input, win2, tw, wid2);
   curvis(win2, false);
   setpos(win2, 3, 4);
   setsize(win2, 50, 15);
   auto(win2, false);
   font(win2, ftsign);
   fontsiz(win2, maxyg(win2) div 3);
   { the reference window, over the large one's lower right corner }
   openwin(input, win3, tw, wid3);
   curvis(win3, false);
   setpos(win3, 38, 13);
   setsize(win3, 24, 8);
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'reference window');
   fb := false; { the large window starts at the back }
   fbsign(win2, fb);
   frmmark(false); { the reference window over the large one }
   if autorun then begin

      { an automatic run flips once each way: the large window in front
        of the reference window, then behind it again }
      front(win2); fbsign(win2, true); frmstep;
      back(win2); fbsign(win2, false); frmstep

   end;
   repeat

      nextevt(er);
      if er.etype = etchar then if er.echar = ' ' then begin { flip front/back }

         fb := not fb;
         if fb then front(win2) else back(win2);
         fbsign(win2, fb)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   close(win2);
   close(win3);
   frmnext;

   { ************************* Frame controls test buffered ****************** }

   page(tw);
   crossbox;
   binvis(tw);
   writeln(tw, 'Ready for frame controls buffered');
   writeln(tw, '(Note system may not implement all -- or any frame controls)');
   waitnext;
   frame(tw, woff);
   writeln(tw, 'Entire frame off');
   waitnext;
   frame(tw, won);
   writeln(tw, 'Entire frame on');
   waitnext;
   sysbar(tw, woff);
   writeln(tw, 'System bar off');
   waitnext;
   sysbar(tw, won);
   writeln(tw, 'System bar on');
   waitnext;
   sizable(tw, woff);
   writeln(tw, 'Size bars off');
   waitnext;
   sizable(tw, won);
   writeln(tw, 'Size bars on');
   waitnext;
   bover(tw);

   { ************************* Frame controls test unbuffered ****************** }

   buffer(tw, woff);
   frametest('Ready for frame controls unbuffered - Resize me!');
   writeln(tw, '(Note system may not implement all -- or any frame controls)');
   frame(tw, woff);
   frametest('Entire frame off');
   frame(tw, won);
   frametest('Entire frame on');
   sysbar(tw, woff);
   frametest('System bar off');
   sysbar(tw, won);
   frametest('System bar on');
   sizable(tw, woff);
   frametest('Size bars off');
   sizable(tw, won);
   frametest('Size bars on');
   buffer(tw, won);

   { ********************************* Menu test ***************************** }

   auto(tw, true);
   page(tw);
   crossbox;
   ml := nil; { clear menu list }
   newmenu(mp, false, false, false, 1, 'Say hello');
   appendmenu(ml, mp);
   newmenu(mp, true, false, true, 2, 'Bark');
   appendmenu(ml, mp);
   newmenu(mp, false, false, false, 3, 'Walk');
   appendmenu(ml, mp);
   newmenu(sm, false, false, false, 4, 'Sublist');
   appendmenu(ml, sm);
   { these are one/of buttons }
   newmenu(mp, false, true, false, 5, 'slow');
   appendmenu(sm^.branch, mp);
   newmenu(mp, false, true, false, 6, 'medium');
   appendmenu(sm^.branch, mp);
   newmenu(mp, false, false, true, 7, 'fast');
   appendmenu(sm^.branch, mp);
   { these are on/off buttons }
   newmenu(mp, true, false, false, 8, 'red');
   appendmenu(sm^.branch, mp);
   newmenu(mp, true, false, false, 9, 'green');
   appendmenu(sm^.branch, mp);
   newmenu(mp, true, false, false, 10, 'blue');
   appendmenu(sm^.branch, mp);
   menu(tw, ml);
   menuena(tw, 3, woff); { disable "Walk" }
   menusel(tw, 5, won); { turn on "slow" }
   menusel(tw, 8, won); { turn on "red" }

   home(tw);
   writeln(tw, 'Use sample menu above');
   writeln(tw, '''Walk'' is disabled');
   writeln(tw, '''Sublist'' is a dropdown');
   writeln(tw, '''slow'', ''medium'' and ''fast'' are a one/of list');
   writeln(tw, '''red'', ''green'' and ''blue'' are on/off');
   writeln(tw, 'There should be a bar between slow-medium-fast groups and');
   writeln(tw, 'red-green-blue groups.');
   sred := won; { set states }
   sgreen := woff;
   sblue := woff;
   repeat

      nextevt(er);
      if er.etype = etterm then goto 99;
      if er.etype = etmenus then begin

         write(tw, 'Menu select: ');
         case er.menuid of

            1:  writeln(tw, 'Say hello');
            2:  writeln(tw, 'Bark');
            3:  writeln(tw, 'Walk');
            4:  writeln(tw, 'Sublist');
            5:  begin writeln(tw, 'slow'); menusel(tw, 5, won) end;
            6:  begin writeln(tw, 'medium'); menusel(tw, 6, won) end;
            7:  begin writeln(tw, 'fast'); menusel(tw, 7, won) end;
            8:  begin writeln(tw, 'red'); sred := 1-sred;
                      menusel(tw, 8, sred) end;
            9:  begin writeln(tw, 'green'); sgreen := 1-sgreen;
                      menusel(tw, 9, sgreen) end;
            10: begin writeln(tw, 'blue'); sblue := 1-sblue;
                      menusel(tw, 10, sblue) end
            else

         end;
         { the selection as reported }
         if autorun then if autoeventstep <> 0 then frmstep

      end

   until (er.etype = etenter) or (er.etype = etterm);
   frmmark(false); { capture the menu as left }
   frmnext;
   menu(tw, nil);

   { ****************************** Standard menu test ******************** }

   page(tw);
   auto(tw, true);
   ml := nil; { clear menu list }
   newmenu(mp, false, false, false, smone, 'one');
   appendmenu(ml, mp);
   newmenu(mp, true, false, true, smtwo, 'two');
   appendmenu(ml, mp);
   newmenu(mp, false, false, false, smthree, 'three');
   appendmenu(ml, mp);
   stdmenu(bitm(smnew)+bitm(smopen)+bitm(smclose)+
           bitm(smsave)+bitm(smsaveas)+bitm(smpageset)+
           bitm(smprint)+bitm(smexit)+bitm(smundo)+
           bitm(smcut)+bitm(smpaste)+bitm(smdelete)+
           bitm(smfind)+bitm(smfindnext)+bitm(smreplace)+
           bitm(smgoto)+bitm(smselectall)+bitm(smnewwindow)+
           bitm(smtilehoriz)+bitm(smtilevert)+bitm(smcascade)+
           bitm(smcloseall)+bitm(smhelptopic)+bitm(smabout),
           mp, ml);
   menu(tw, mp);
   writeln(tw, 'Standard menu appears above');
   writeln(tw, 'Check our ''one'', ''two'', ''three'' buttons are in the program');
   writeln(tw, 'defined position');
   repeat

      nextevt(er);
      if er.etype = etterm then goto 99;
      if er.etype = etmenus then begin

         write(tw, 'Menu select: ');
         case er.menuid of

            smnew:       writeln(tw, 'new');
            smopen:      writeln(tw, 'open');
            smclose:     writeln(tw, 'close');
            smsave:      writeln(tw, 'save');
            smsaveas:    writeln(tw, 'saveas');
            smpageset:   writeln(tw, 'pageset');
            smprint:     writeln(tw, 'print');
            smexit:      writeln(tw, 'exit');
            smundo:      writeln(tw, 'undo');
            smcut:       writeln(tw, 'cut');
            smpaste:     writeln(tw, 'paste');
            smdelete:    writeln(tw, 'delete');
            smfind:      writeln(tw, 'find');
            smfindnext:  writeln(tw, 'findnext');
            smreplace:   writeln(tw, 'replace');
            smgoto:      writeln(tw, 'goto');
            smselectall: writeln(tw, 'selectall');
            smnewwindow: writeln(tw, 'newwindow');
            smtilehoriz: writeln(tw, 'tilehoriz');
            smtilevert:  writeln(tw, 'tilevert');
            smcascade:   writeln(tw, 'cascade');
            smcloseall:  writeln(tw, 'closeall');
            smhelptopic: writeln(tw, 'helptopic');
            smabout:     writeln(tw, 'about');
            smone:       writeln(tw, 'one');
            smtwo:       writeln(tw, 'two');
            smthree:     writeln(tw, 'three')
            else

         end;
         { the selection as reported }
         if autorun then if autoeventstep <> 0 then frmstep

      end

   until (er.etype = etenter) or (er.etype = etterm);
   frmmark(false); { capture the menu as left }
   frmnext;
   menu(tw, nil);

   { ************************* Child windows test character ****************** }

   page(tw);
   chrgrid;
   prtcen(maxy(tw), 'Child windows test character');
   { 22 wide: the frame takes two columns, and "I am child window N" is
     nineteen; at 20 the label wrapped its digit onto the next line }
   openwin(input, win2, tw, wid2);
   curvis(win2, false);
   setpos(win2, 1, 10);
   setsize(win2, 22, 10);
   openwin(input, win3, tw, wid3);
   curvis(win3, false);
   setpos(win3, 23, 10);
   setsize(win3, 22, 10);
   openwin(input, win4, tw, wid4);
   curvis(win4, false);
   setpos(win4, 45, 10);
   setsize(win4, 22, 10);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   bcolor(win4, magenta);
   page(win4);
   writeln(win4, 'I am child window 3');
   home(tw);
   writeln(tw, 'There should be 3 labeled child windows below, with frames   ');
   writeln(tw, '(the system may not implement frames on child windows)      ');
   waitnext;
   frame(win2, woff);
   frame(win3, woff);
   frame(win4, woff);
   home(tw);
   writeln(tw, 'There should be 3 labeled child windows below, without frames');
   writeln(tw, '                                                            ');
   waitnext;
   close(win2);
   close(win3);
   close(win4);
   home(tw);
   writeln(tw, 'Child windows should all be closed                           ');
   waitnext;

   { *************************** Child windows test pixel ******************** }

   page(tw);
   sqrrat(xs, ys, 2.5); { find square ratio }
   { two characters wider than square: the label "I am child window N"
     then sits on one line in a window whose cells run wide. Five was
     too wide: three side by side overran the window's width on a 4K
     display at 150%, whose cells are wide. Three of them fit the client
     in any case. }
   xw := xs+2*chrsizx(tw);
   if xw*3 > maxxg(tw) then xw := maxxg(tw) div 3;
   prtcen(maxy(tw), 'Child windows test pixel');
   openwin(input, win2, tw, wid2);
   curvis(win2, false);
   setposg(win2, xw*0+1, trunc(ys/2.5));
   setsizeg(win2, xw, ys);
   openwin(input, win3, tw, wid3);
   curvis(win3, false);
   setposg(win3, xw*1+1, trunc(ys/2.5));
   setsizeg(win3, xw, ys);
   openwin(input, win4, tw, wid4);
   curvis(win4, false);
   setposg(win4, xw*2+1, trunc(ys/2.5));
   setsizeg(win4, xw, ys);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   bcolor(win4, magenta);
   page(win4);
   writeln(win4, 'I am child window 3');
   home(tw);
   writeln(tw, 'There should be 3 labled child windows below, with frames   ');
   writeln(tw, '(the system may not implement frames on child windows)      ');
   waitnext;
   frame(win2, woff);
   frame(win3, woff);
   frame(win4, woff);
   home(tw);
   writeln(tw, 'There should be 3 labled child windows below, without frames');
   writeln(tw, '                                                            ');
   waitnext;
   close(win2);
   close(win3);
   close(win4);
   home(tw);
   writeln(tw, 'Child windows should all be closed                          ');
   writeln(tw, '                                                            ');
   waitnext;

   { *************** Child windows independent test character ************ }

   curvis(tw, true);
   page(tw);
   chrgrid;
   prtcen(maxy(tw), 'Child windows independent test character');
   openwin(input, win2, tw, wid2);
   setpos(win2, 11, 10);
   setsize(win2, 30, 10);
   openwin(input, win3, tw, wid3);
   setpos(win3, 41, 10);
   setsize(win3, 30, 10);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   home(tw);
   writeln(tw, 'There should be 2 labeled child windows below, with frames   ');
   writeln(tw, '(the system may not implement frames on child windows)       ');
   writeln(tw, 'Test focus can be moved between windows, including the main  ');
   writeln(tw, 'window. Test windows can be minimized and maximized          ');
   writeln(tw, '(if framed), test entering characters to windows.            ');
   repeat

      nextevt(er); { get next event }
      if er.etype = etchar then begin

         if er.winid = wid2 then write(win2, er.echar)
         else if er.winid = wid3 then write(win3, er.echar)

      end else if er.etype = etenter then begin

         { translate the crs so we can test scrolling }
         if er.winid = wid2 then writeln(win2)
         else if er.winid = wid3 then writeln(win3)

      end else if er.etype = etresize then begin

         { buffer following: the child's buffer takes the size of its
           client as the user resizes it, so that wrap and scroll can
           be tried at any size. The resize clears the buffer, and the
           label is written again. }
         if er.winid = wid2 then begin

            sizbuf(win2, er.rszx, er.rszy);
            page(win2);
            writeln(win2, 'I am child window 1')

         end else if er.winid = wid3 then begin

            sizbuf(win3, er.rszx, er.rszy);
            page(win3);
            writeln(win3, 'I am child window 2')

         end

      end else if er.etype = etterm then begin

         { only take terminations from main window }
         if er.winid = mainwid then goto 99

      end;
      { terminate on cr to the main window only }
      done := false;
      if er.etype = etenter then done := er.winid = mainwid

   until done;
   close(win2);
   close(win3);
   home(tw);
   writeln(tw, 'Child windows should all be closed                           ');
   writeln(tw, '                                                             ');
   writeln(tw, '                                                             ');
   writeln(tw, '                                                             ');
   writeln(tw, '                                                             ');
   curvis(tw, false);
   waitnext;

   { ******************** Child windows independent test pixel ************** }

   page(tw);
   sqrrat(xs, ys, 2); { find square ratio }
   prtcen(maxy(tw), 'Child windows test pixel');
   openwin(input, win2, tw, wid2);
   setposg(win2, xs*0+xs div 5, ys div 2);
   setsizeg(win2, xs, ys);
   openwin(input, win3, tw, wid3);
   setposg(win3, xs*1+xs div 5, ys div 2);
   setsizeg(win3, xs, ys);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   home(tw);
   writeln(tw, 'There should be 2 labeled child windows below, with frames   ');
   writeln(tw, '(the system may not implement frames on child windows)      ');
   writeln(tw, 'Test focus can be moved between windows, test windows can be ');
   writeln(tw, 'minimized and maximized (if framed), test entering           ');
   writeln(tw, 'characters to windows.                                       ');
   repeat

      nextevt(er); { get next event }
      if er.etype = etchar then begin

         if er.winid = wid2 then write(win2, er.echar)
         else if er.winid = wid3 then write(win3, er.echar)

      end else if er.etype = etenter then begin

         { translate the crs so we can test scrolling }
         if er.winid = wid2 then writeln(win2)
         else if er.winid = wid3 then writeln(win3)

      end else if er.etype = etresize then begin

         { buffer following: the child's buffer takes the size of its
           client as the user resizes it, so that wrap and scroll can
           be tried at any size. The resize clears the buffer, and the
           label is written again. }
         if er.winid = wid2 then begin

            sizbuf(win2, er.rszx, er.rszy);
            page(win2);
            writeln(win2, 'I am child window 1')

         end else if er.winid = wid3 then begin

            sizbuf(win3, er.rszx, er.rszy);
            page(win3);
            writeln(win3, 'I am child window 2')

         end

      end else if er.etype = etterm then begin

         { only take terminations from main window }
         if er.winid = mainwid then goto 99

      end;
      { terminate on cr to the main window only }
      done := false;
      if er.etype = etenter then done := er.winid = mainwid

   until done;
   close(win2);
   close(win3);
   home(tw);
   writeln(tw, 'Child windows should all be closed                          ');
   writeln(tw, '                                                            ');
   writeln(tw, '                                                            ');
   writeln(tw, '                                                            ');
   writeln(tw, '                                                            ');
   waitnext;

   { ******************* Child windows stacking test pixel ******************* }

   page(tw);
   sqrrat(xs, ys, 2.5); { find square ratio }
   prtcen(maxy(tw), 'Child windows stacking test pixel');
   openwin(input, win2, tw, wid2);
   curvis(win2, false);
   setposg(win2, xs div 2*0+xs div 5, trunc(ys/2.5+ys*0 div 4));
   setsizeg(win2, xs, ys);
   openwin(input, win3, tw, wid3);
   curvis(win3, false);
   setposg(win3, xs div 2*1+xs div 5, trunc(ys/2.5+ys*1 div 4));
   setsizeg(win3, xs, ys);
   openwin(input, win4, tw, wid4);
   curvis(win4, false);
   setposg(win4, xs div 2*2+xs div 5, trunc(ys/2.5+ys*2 div 4));
   setsizeg(win4, xs, ys);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   bcolor(win4, magenta);
   page(win4);
   writeln(win4, 'I am child window 3');
   home(tw);
   writeln(tw, 'There should be 3 labled child windows below, overlapped,   ');
   writeln(tw, 'with child 1 on the bottom, child 2 middle, and child 3 top.');
   waitnext;
   back(win2);
   back(win3);
   back(win4);
   home(tw);
   writeln(tw, 'Now the windows are reordered, with child 1 on top, child 2 ');
   writeln(tw, 'below that, and child 3 on the bottom.                      ');
   waitnext;
   front(win2);
   front(win3);
   front(win4);
   home(tw);
   writeln(tw, 'Now the windows are reordered, with child 3 on top, child 2 ');
   writeln(tw, 'below that, and child 1 on the bottom.                      ');
   waitnext;
   close(win2);
   close(win3);
   close(win4);
   page(tw);
   writeln(tw, 'Child windows should all be closed                          ');
   waitnext;

   { ************** Child windows stacking resize test pixel 1 *************** }

   sqrrat(xs, ys, 5); { find square ratio }
   buffer(tw, woff);
   auto(tw, false);
   openwin(input, win2, tw, wid2);
   setposg(win2, xs div 2*1, ys div 2*1);
   setsizeg(win2, maxxg(tw)-xs*2, maxyg(tw)-ys*2);
   openwin(input, win3, tw, wid3);
   setposg(win3, xs div 2*2, ys div 2*2);
   setsizeg(win3, maxxg(tw)-xs*2, maxyg(tw)-ys*2);
   openwin(input, win4, tw, wid4);
   setposg(win4, xs div 2*3, ys div 2*3);
   setsizeg(win4, maxxg(tw)-xs*2, maxyg(tw)-ys*2);
   curvis(win2, false);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   curvis(win3, false);
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   curvis(win4, false);
   bcolor(win4, magenta);
   page(win4);
   writeln(win4, 'I am child window 3');
   repeat

      nextevt(er);
      { repaint the parent on a main-window redraw or resize }
      if (er.etype = etredraw) or (er.etype = etresize) then
         if er.winid = mainwid then begin

         page(tw);
         prtceng(maxyg(tw)-chrsizy(tw),
                 'Child windows stacking resize test pixel 1');
         prtceng(1, 'move and resize');
         { re-fit the children only on an actual PARENT RESIZE -- not on a
           mere redraw. A child's own resize/move makes the unbuffered parent
           repaint (etredraw, main window); refitting there would setsizg the
           children back to the parent-derived size and revert a manual child
           resize. Two guards are needed: the main window's id excludes the
           child's own etresize, and etresize excludes the parent's redraw. }
         if er.etype = etresize then begin

            setsizg(win3, maxxg(tw)-xs*2, maxyg(tw)-ys*2);
            setsizg(win4, maxxg(tw)-xs*2, maxyg(tw)-ys*2);
            setsizg(win2, maxxg(tw)-xs*2, maxyg(tw)-ys*2)

         end

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   close(win2);
   close(win3);
   close(win4);
   buffer(tw, won);
   page(tw);
   writeln(tw, 'Child windows should all be closed                          ');
   waitnext;

   { ************** Child windows stacking resize test pixel 2 *************** }

   sqrrat(xs, ys, 20); { find square ratio }
   buffer(tw, woff);
   openwin(input, win2, tw, wid2);
   auto(win2, false);
   curvis(win2, false);
   setposg(win2, xs*1, ys*1);
   sizbufg(win2, strsiz(win2, 'I am child window 1'), chrsizy(win2));
   setsizg(win2, maxxg(tw)-xs*1*2, maxyg(tw)-ys*1*2);
   openwin(input, win3, tw, wid3);
   auto(win3, false);
   curvis(win3, false);
   setposg(win3, xs*2, ys*2);
   sizbufg(win3, strsiz(win3, 'I am child window 2'), chrsizy(win3));
   setsizg(win3, maxxg(tw)-xs*2*2, maxyg(tw)-ys*2*2);
   openwin(input, win4, tw, wid4);
   auto(win4, false);
   curvis(win4, false);
   setposg(win4, xs*3, ys*3);
   sizbufg(win4, strsiz(win4, 'I am child window 3'), chrsizy(win4));
   setsizg(win4, maxxg(tw)-xs*3*2, maxyg(tw)-ys*3*2);
   bcolor(win2, cyan);
   page(win2);
   write(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   write(win3, 'I am child window 2');
   bcolor(win4, magenta);
   page(win4);
   write(win4, 'I am child window 3');
   repeat

      nextevt(er);
      { repaint the parent on a main-window redraw or resize; re-fit
        children only on an actual parent resize -- see the note in stacking
        resize test pixel 1 above }
      if (er.etype = etredraw) or (er.etype = etresize) then
         if er.winid = mainwid then begin

         page(tw);
         prtceng(maxyg(tw)-chrsizy(tw),
                 'Child windows stacking resize test pixel 2');
         prtceng(1, 'move and resize');
         if er.etype = etresize then begin

            setsizg(win2, maxxg(tw)-xs*1*2, maxyg(tw)-ys*1*2);
            setsizg(win3, maxxg(tw)-xs*2*2, maxyg(tw)-ys*2*2);
            setsizg(win4, maxxg(tw)-xs*3*2, maxyg(tw)-ys*3*2)

         end

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   close(win2);
   close(win3);
   close(win4);
   buffer(tw, won);
   page(tw);
   writeln(tw, 'Child windows should all be closed                          ');
   waitnext;

   { ******************************* Buffer off test *********************** }

   page(tw);
   cs := chrsizy(tw); { save the character size }
   auto(tw, false);
   buffer(tw, woff);
   { initialize prime size information }
   x := maxxg(tw);
   y := maxyg(tw);
   linewidth(tw, 5); { set large lines }
   font(tw, ftsign);
   binvis(tw);
   if rooted then begin

      { A window on the desktop to cover the test window with. The graphical
        form is covered by whatever else is on the desktop; where the desktop
        is the root window there is nothing else, and the test provides it.
        It lies over the right edge of the test window to start: dragged
        across and away again, the test window must redraw what it
        uncovered. }
      openwin(input, win2, nilwin, wid2);
      winclient(win2, 30, 10, cx, cy, [wmframe, wmsize, wmsysbar]);
      setsiz(win2, cx, cy);
      sizbuf(win2, 30, 10);
      setpos(win2, 70, 6);
      bcolor(win2, yellow);
      page(win2);
      writeln(win2, 'cover window');
      writeln(win2);
      writeln(win2, 'Drag me over the test window');
      writeln(win2, 'and away again')

   end;
   repeat

      nextevt(er); { get next event }
      if (er.etype = etredraw) or (er.etype = etresize) then begin

         { clear screen without overwriting frame }
         fcolor(tw, white);
         frect(tw, 1+5, 1+5, x-5, y-5);
         fcolor(tw, black);
         fontsiz(tw, y div 10);
         prtceng(maxyg(tw) div 2-chrsizy(tw) div 2, 'SIZE AND COVER ME !');
         rect(tw, 1+2, 1+2, x-2, y-2) { frame the window }

      end;
      if er.etype = etresize then begin

         { Save the new demensions, even if not required. This way we must
           get a resize notification for this test to work. }
         x := maxxg(tw);
         y := maxyg(tw)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   if rooted then close(win2); { the cover window goes }
   buffer(tw, won);
   fontsiz(tw, cs);
   font(tw, ftterm);
   home(tw);
   auto(tw, true);

   { ****************************** min/max/norm test ********************* }

   page(tw);
   auto(tw, false);
   buffer(tw, woff);
   font(tw, ftterm);
   mincnt := 0; { clear minimize counter }
   maxcnt := 0; { clear maximize counter }
   nrmcnt := 0; { clear normalize counter }
   repeat

      nextevt(er); { get next event }
      { count minimize, maximize, normalize }
      if er.etype = etmax then maxcnt := maxcnt+1;
      if er.etype = etmin then mincnt := mincnt+1;
      if er.etype = etnorm then nrmcnt := nrmcnt+1;
      if (er.etype = etredraw) or (er.etype = etmax) or
         (er.etype = etmin) or (er.etype = etnorm) then begin

         page(tw);
         writeln(tw, 'Minimize, maximize and restore this window');
         writeln(tw);
         writeln(tw, 'Minimize count:  ', mincnt:1);
         writeln(tw, 'Maximize count:  ', maxcnt:1);
         writeln(tw, 'Normalize count: ', nrmcnt:1)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   buffer(tw, won);

   { ******************** Window size calculate character ***************** }

   page(tw);
   prtceng(maxyg(tw)-chrsizy(tw), 'Window size calculate character');
   home(tw);
   openwin(input, win2, nilwin, wid2);
   { The window is never given a buffer, so its buffer follows its client:
     ten rows, which the ten lines written below fill. With auto on, the
     last line's newline scrolled the first line away; the window is for
     looking at, so nothing scrolls. }
   auto(win2, false);
   linewidth(tw, 1);

   winclient(tw, 20, 10, x, y, [wmframe, wmsize, wmsysbar]);
   writeln(tw, 'For (20, 10) client, full frame, window size is: ', x:1, ',',
           y:1);
   setsiz(win2, x, y);
   surface;
   writeln(tw, 'Check client window has (20, 10) surface');
   waitnext;

   writeln(tw, 'System bar off');
   sysbar(win2, woff);
   winclient(tw, 20, 10, x, y, [wmframe, wmsize]);
   writeln(tw, 'For (20, 10) client, no system bar, window size is: ', x:1,
           ',', y:1);
   setsiz(win2, x, y);
   surface;
   writeln(tw, 'Check client window has (20, 10) surface');
   waitnext;

   writeln(tw, 'Sizing bars off');
   sysbar(win2, won);
   sizable(win2, woff);
   winclient(tw, 20, 10, x, y, [wmframe, wmsysbar]);
   writeln(tw, 'For (20, 10) client, no size bars, window size is: ', x:1,
           ',', y:1);
   setsiz(win2, x, y);
   surface;
   writeln(tw, 'Check client window has (20, 10) surface');
   waitnext;

   writeln(tw, 'frame off');
   sysbar(win2, won);
   sizable(win2, won);
   frame(win2, woff);
   winclient(tw, 20, 10, x, y, [wmsize, wmsysbar]);
   writeln(tw, 'For (20, 10) client, no frame, window size is: ', x:1, ',',
           y:1);
   setsiz(win2, x, y);
   surface;
   writeln(tw, 'Check client window has (20, 10) surface');
   waitnext;

   close(win2);

   { ************************ Window size calculate pixel ******************** }

   page(tw);
   xr := maxxg(tw) div 3; { ratio window but parent }
   prtceng(maxyg(tw)-chrsizy(tw), 'Window size calculate pixel');
   home(tw);
   openwin(input, win2, nilwin, wid2);
   auto(win2, false); { as above: the buffer is the client, no scrolling }
   linewidth(tw, 1);
   fcolor(win2, cyan);
   winclientg(tw, xr, xr, x, y, [wmframe, wmsize, wmsysbar]);
   writeln(tw, 'For (', xr:1, ', ', xr:1,
           ') client, full frame, window size is: ', x:1, ',', y:1);
   setsizg(win2, x, y);
   surfaceg;
   curvis(win2, false);
   writeln(tw, 'Check client window has (', xr:1, ', ', xr:1, ') surface');
   waitnext;

   writeln(tw, 'System bar off');
   sysbar(win2, woff);
   winclientg(tw, xr, xr, x, y, [wmframe, wmsize]);
   writeln(tw, 'For (', xr:1, ', ', xr:1,
           ') client, no system bar, window size is: ', x:1, ',', y:1);
   setsizg(win2, x, y);
   page(win2);
   surfaceg;
   writeln(tw, 'Check client window has (', xr:1, ', ', xr:1, ') surface');
   waitnext;

   writeln(tw, 'Sizing bars off');
   sysbar(win2, won);
   sizable(win2, woff);
   winclientg(tw, xr, xr, x, y, [wmframe, wmsysbar]);
   writeln(tw, 'For (', xr:1, ', ', xr:1,
           ') client, no sizing, window size is: ', x:1, ',', y:1);
   setsizg(win2, x, y);
   page(win2);
   surfaceg;
   writeln(tw, 'Check client window has (', xr:1, ', ', xr:1, ') surface');
   waitnext;

   writeln(tw, 'frame off');
   sysbar(win2, won);
   sizable(win2, won);
   frame(win2, woff);
   winclientg(tw, xr, xr, x, y, [wmsize, wmsysbar]);
   writeln(tw, 'For (', xr:1, ', ', xr:1,
           ') client, no frame, window size is: ', x:1, ',', y:1);
   setsizg(win2, x, y);
   page(win2);
   surfaceg;
   writeln(tw, 'Check client window has (', xr:1, ', ', xr:1, ') surface');
   waitnext;

   close(win2);

   { ******************* Window size calculate minimums pixel *************** }

   { this test does not work, winclient needs to return the minimums (it is
     compiled out of the C original) }

   { ********************** Child windows torture test pixel ***************** }

   getsizg(tw, xs, ys); { get window size }
   if xs > ys then begin xs := trunc(xs/3.5); ys := xs end
   else begin ys := trunc(ys/3.5); xs := ys end;
   c1 := red;
   c2 := green;
   c3 := blue;
   page(tw);
   writeln(tw, 'Child windows torture test pixel');
   t := clock; { get base time }
   for i := 1 to 100 do begin

      openwin(input, win2, tw, wid2);
      setposg(win2, xs div 10, ys div 5);
      setsizeg(win2, xs, ys);
      openwin(input, win3, tw, wid3);
      setposg(win3, xs div 10+xs, ys div 5);
      setsizeg(win3, xs, ys);
      openwin(input, win4, tw, wid4);
      setposg(win4, xs div 10+xs*2, ys div 5);
      setsizeg(win4, xs, ys);
      bcolor(win2, c1);
      c1 := nextcolor(c1);
      page(win2);
      writeln(win2, 'I am child window 1');
      bcolor(win3, c2);
      c2 := nextcolor(c2);
      page(win3);
      writeln(win3, 'I am child window 2');
      bcolor(win4, c3);
      c3 := nextcolor(c3);
      page(win4);
      writeln(win4, 'I am child window 3');
      close(win2);
      close(win3);
      close(win4)

   end;
   et := elapsed(t);
   home(tw);
   bover(tw);
   writeln(tw, 'Child windows should all be closed');
   writeln(tw);
   { the times are never the same twice, so an automatic run, which is
     judged on the screens themselves, leaves them off the screen }
   if not autorun then begin

      writeln(tw, 'Child windows place and remove ', 100:1, ' iterations ',
              et*0.0001:1:6, ' seconds');
      writeln(tw, et*0.0001/100:1:6, ' per iteration')

   end;
   waitnext

end;

{ the closing screen, on the window given }

procedure complete(var tw: text);

begin

   page(tw);
   auto(tw, false);
   font(tw, ftsign);
   fontsiz(tw, 50);
   cursorg(tw, (maxxg(tw) div 2)-(strsiz(tw, 'Test complete') div 2),
           maxyg(tw) div 2-chrsizy(tw) div 2);
   write(tw, 'Test complete')

end;

{ ************************************************************************

   Main program

   ************************************************************************ }

begin

   framenum := 0;
   stepnum := 0;
   tstlo := 0;
   tsthi := 0;
   autorun := false;
   rooted := false;

   getargs;

   { the test window and its windows: the program window and 2..4, or a
     child window and 3..5 when the program window is the desktop }
   mainwid := 1; wid2 := 2; wid3 := 3; wid4 := 4;
   if rooted then begin mainwid := 2; wid2 := 3; wid3 := 4; wid4 := 5 end;

   if rooted then begin

      { The program window is the desktop for this test -- on the frame
        buffer backend it is the root surface, which cannot move or size;
        everything below is applied to a child window on it }
      curvis(output, false);
      auto(output, false);
      page(output);
      writeln(output, 'Graphical window management test -- this window is the desktop');

      { open the window under test }
      openwin(input, twin, output, mainwid);
      test(twin)

   end else test(output); { the program window is under test }

   99: { terminate }

   if rooted then complete(twin) else complete(output)

end.
