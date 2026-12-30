{******************************************************************************
*                                                                             *
*                          GRAPHICS TEST PROGRAM                              *
*                                                                             *
*                    Copyright (C) 2024 Scott A. Franco                       *
*                                                                             *
* This program performs a reasonably complete test of common features in the  *
* graphics level standard. It is the Pascaline equivalent of the Ami          *
* graphics_test.c reference test, frame for frame.                            *
*                                                                             *
* Usage:                                                                      *
*                                                                             *
*     graphics_test [auto [file]] [events] [first [last]]                     *
*                                                                             *
*     auto   Walks every pattern with no input and exits after them: the      *
*            regression mode. A following non-numeric argument names the      *
*            file the screens are captured to. The patterns driven by the     *
*            user take their events from tests/event/graphics_test.evt (see   *
*            amitk/doc/auto_events.md).                                       *
*     events Takes the events of tests/event/graphics_test.evt in an          *
*            interactive run as well, where the file has them for the frame   *
*            at hand.                                                         *
*     first  The first frame to stop on. The patterns before it pass          *
*            without a stop or capture.                                       *
*     last   The last frame; the run ends after it. Left off, the run         *
*            goes from the first frame to the end of the test.                *
*                                                                             *
*     graphics_test bench                                                     *
*                                                                             *
*     Runs the benchmark section alone.                                       *
*                                                                             *
* Each pattern stamps "frame N" on its top line, so a frame can be called     *
* out by number and revisited alone: graphics_test 146 stops on frame 146     *
* and every one after, graphics_test 5 8 on frames 5 through 8 alone.         *
*                                                                             *
* Differences from the C original:                                            *
*                                                                             *
* The terminate event (etterm) is handled by polling in the wait routines,    *
* which perform a non-local goto to the terminate label (99), where C takes   *
* a long jump.                                                                *
*                                                                             *
* The benchmark table is written to the standard error file, as in C.         *
*                                                                             *
******************************************************************************}

program graphics_test(input, output, error, command);

uses graphics,
     services,
     strings,
     gcapture,
     gevent;

label 98, { benchmarks }
      99; { terminate }

const

   s1     = 'Moving string';        { S1 }
   s2     = 'Variable size string'; { S2 }
   s3     = 'Sizing test string';   { S3 }
   s4     = 'Justify test string';  { S4 }
   s5     = 'Invisible body text';  { S5 }
   s6     = 'Example text';         { S6 }
   coldiv = 6;          { number of color divisions }
   autostep = 8;        { pixels the moving string steps per frame in automatic
                          runs; 1 is the interactive pace, and about 1100
                          captured steps }
   colsqr = 20;         { size of color square }
   second = 10000;      { one second in 100 microsecond ticks }
   randmax = 2147483647; { the random number generator's largest value }
   degree = maxint div 360; { ticks per degree }
   maxsquare = 10;      { number of animation squares }
   reprate   = 2;       { number of moves per frame }
   anisteps  = 100;     { steps of the animation in automatic runs }
   argmax    = 250;     { maximum length of a command line argument }
   stampmax  = 40;      { maximum length of a frame stamp }
   eventname = 'graphics_test.evt'; { the events of the automatic run }
   eventfile = 'tests/event/graphics_test.evt'; { where they are from the
                                                  repository }
   { font codes (from amitk/include/graphics.h: AMI_FONT_TERM..AMI_FONT_TECH) }
   ftterm = 1;          { AMI_FONT_TERM }
   ftbook = 2;          { AMI_FONT_BOOK }
   ftsign = 3;          { AMI_FONT_SIGN }
   fttech = 4;          { AMI_FONT_TECH }

type

   { benchmark types, in C 'bench' enum order bnline1..bnpictns }
   bench = (bnline1, bnline10, bnrect1, bnrect10, bnrrect1, bnrrect10,
            bnfrect, bnfrrect, bnellipse1, bnellipse10, bnfellipse,
            bnarc1, bnarc10, bnfarc, bnfchord, bnftriangle,
            bntext, bntextbi, bnpict, bnpictns);
   benchrec = record iter, time: integer end; { benchmark stats record }
   balrec   = record { square animation data record }
                 x, y:   integer; { current position }
                 lx, ly: integer; { last position }
                 xd, yd: integer; { deltas }
                 c:      color     { color }
              end;
   argstr   = packed array [1..argmax] of char;
   stampstr = packed array [1..stampmax] of char;

var

   framenum:               integer; { current frame number }
   bginvis:                boolean; { the background mode the test has set:
                                      the frame stamp changes it for itself
                                      and puts it back, as the library has
                                      no way to ask }
   stampon:                boolean; { a frame stamp is on the screen }
   stampcol:               integer; { where it is, and what it says }
   stamptxt:               stampstr;
   tstlo:                  integer; { first frame in the selected range }
   tsthi:                  integer; { last frame, 0 for no limit }
   stepnum:                integer; { animation step within the frame }
   { "auto" on the command line: walk every pattern without waiting for a
     keypress, so the run can be compared against a standard by the
     regression harness. Every wait for the user answers at once, the
     patterns that are driven by the user (scrolling, the mouse, the
     viewport) take their events from the event file, and the benchmarks,
     whose output is timings and never the same twice, are left out. }
   autorun:                boolean;
   benchrun:               boolean; { "bench": the benchmark section alone }
   bright, bbot:           boolean; { the moving string has bounced right,
                                      bottom }
   stl:                    integer; { length of the viewport status line }
   x, y:                   integer;
   xs, ys:                 integer;
   xsize, ysize:           integer;
   xspace, yspace:         integer;
   i:                      integer;
   dx, dy:                 integer;
   ln:                     integer;
   term:                   boolean; { terminate flag for waitchar }
   w:                      integer;
   l:                      integer;
   a:                      integer;
   r, g, b:                integer;
   c, c1, c2:              color;   { ami_color c, c1, c2 }
   lx, ly:                 integer;
   x1, y1, x2, y2:         integer; { rectangle corner work vars }
   tx1, ty1, tx2, ty2, tx3, ty3: integer;
   h:                      integer;
   cnt:                    integer;
   er:                     evtrec;  { ami_evtrec er, event record }
   fsiz:                   integer;
   aa, ab:                 integer;
   s:                      integer;
   bi:                     bench;
   benchtab:               array [bench] of benchrec;
   fns:                    packed array [1..100] of char; { font name buffer }
   fn:                     packed array [1..100] of char; { picture file name }
   ps:                     real;    { font point size accumulator }
   f:                      real;    { radian work value }
   { viewport scaling test work vars }
   cx, cy, ww, wh, gs:     integer;
   vox, voy:               integer;
   vsx, vsy:               real;
   done:                   boolean;
   { random number generator state: 64 bits, in four 16 bit digits, least
     significant first }
   randstate:              array [0..3] of integer;
   { square animation globals (C: squaresize, halfsquare, baltbl) }
   squaresize:             integer;
   halfsquare:             integer;
   baltbl:                 array [1..maxsquare] of balrec;

{ ************************************************************************

   Helper routines

   ************************************************************************ }

{ find the character length of a string (C strlen). max() cannot be applied
  to a const string identifier directly, but works on a view string
  parameter, so this wrapper provides the C strlen idiom for const strings. }

function strlen(view s: string): integer;

begin

   strlen := max(s)

end;

{ True if a right-padded string is blank/empty. Scan from the last position
  left while blank, stopping at the first position; the string is empty only if
  the scan reaches position 1 and that position is also blank. A leading blank
  alone does NOT mean blank: " rst: rasa" is a real name. }

function blank(view s: string): boolean;

var i: integer;

begin

   i := max(s);
   while (i > 1) and (s[i] = ' ') do i := i-1;
   blank := (i = 1) and (s[1] = ' ')

end;

{ Find random number between 0 and N.

  The test's own generator (Knuth's MMIX linear congruential generator, on
  the high bits), so a run is the same every time on every platform, and the
  same as the C test's. The state is an unsigned 64 bit number that wraps:

  state = state*6364136223846793005+1442695040888963407 (mod 2^64)

  and the value is its top 31 bits. Pascaline integers are signed 64 bit and
  do not wrap, so the state is kept as four 16 bit digits and multiplied
  out by hand. }

function random1: integer;

const m0 = $7f2d; m1 = $4c95; m2 = $f42d; m3 = $5851; { the multiplier }
      c0 = $814f; c1 = $f767; c2 = $7b7e; c3 = $1405; { the increment }

var r0, r1, r2, r3: integer;

begin

   r0 := randstate[0]*m0+c0;
   r1 := randstate[0]*m1+randstate[1]*m0+c1+r0 div 65536;
   r2 := randstate[0]*m2+randstate[1]*m1+randstate[2]*m0+c2+r1 div 65536;
   r3 := randstate[0]*m3+randstate[1]*m2+randstate[2]*m1+randstate[3]*m0+c3+
         r2 div 65536;
   randstate[0] := r0 mod 65536;
   randstate[1] := r1 mod 65536;
   randstate[2] := r2 mod 65536;
   randstate[3] := r3 mod 65536;

   { the state shifted right by 33 }
   random1 := randstate[3]*32768+randstate[2] div 2

end;

function randn(limit: integer): integer;

var rl: real;

begin

   rl := limit; { C: (double)limit*random1()/RANDMAX }
   randn := trunc(rl*random1/randmax)

end;

{ find random number in given range }

function randr(s, e: integer): integer;

begin

   randr := randn(e-s)+s

end;

{ convert a color ordinal (2..7, red..magenta) to a color value }

function intcolor(o: integer): color;

var cl: color;

begin

   cl := black;
   case o of
      0: cl := black;  1: cl := white;  2: cl := red;
      3: cl := green;  4: cl := blue;   5: cl := cyan;
      6: cl := yellow; 7: cl := magenta
   end;
   intcolor := cl

end;

{ swap two integers }

procedure swap(var a, b: integer);

var t: integer;

begin

   t := a;
   a := b;
   b := t

end;

{ wait time in 100 microseconds, with return to terminate }

procedure waitchar(t: integer; var st: boolean);

var er: evtrec;

begin

   if autorun or (framenum < tstlo) then st := true { end the pattern at once }
   else begin

      st := false; { set no space terminate }
      timer(output, 1, t, false);
      repeat event(input, er)
      until (er.etype = ettim) or (er.etype = etterm) or
            (er.etype = etchar) or (er.etype = etenter);
      { no short-circuit: nest the char test }
      if er.etype = etchar then if er.echar = ' ' then st := true;
      if er.etype = etenter then st := true;
      if er.etype = etterm then goto 99

   end

end;

{ Go on to the next frame. Each pattern is a frame, and the frame number
  is advanced at the start of the pattern, so the title while it draws, the
  steps of an animation within it, and the capture at its end all carry the
  same number. Past the selected range the test is over. }

procedure frmnext;

var ts: pstring; { title string }

begin

   framenum := framenum+1;
   stepnum := 0; { the steps count within the frame }
   if tsthi <> 0 then if framenum > tsthi then goto 99;
   autoeventframe(framenum, 0);
   if framenum >= tstlo then begin { in range }

      openstring;
      ts := cat('graphics_test: frame ', ints(framenum));
      title(output, ts^);
      closestring

   end

end;

{ The background mode, through the test's own record of it. The frame
  stamp draws with the background invisible and must put back whatever
  the pattern had set, which the library cannot be asked for. (The names
  are the C test's bover and binvis with a t before them: those names are
  the library's here.) }

procedure tbover;

begin

   bginvis := false;
   bover(output)

end;

procedure tbinvis;

begin

   bginvis := true;
   binvis(output)

end;

procedure bgrestore;

begin

   if bginvis then binvis(output) else bover(output)

end;

{ The next width in a family of lines of growing width, drawn gap pixels
  apart: the width stops at half the gap, so the lines stay apart. The
  widths step in pixels while the gap is a fraction of the window, and in
  a small window the later lines ran together into a solid field. The gap
  of the 45 degree lines is given across them, 7/10 of their step along
  the axis. }

function widlim(w, gap: integer): integer;

var lim: integer;

begin

   lim := gap div 2;
   if lim < 1 then lim := 1;
   if w > lim then widlim := lim else widlim := w

end;

{ clear the screen: the frame stamp goes with it }

procedure clrscr;

begin

   stampon := false;
   page

end;

{ find the length of a stamp, less its trailing blanks }

function stamplen(view txt: stampstr): integer;

var l: integer;

begin

   l := stampmax;
   while (l > 1) and (txt[l] = ' ') do l := l-1;
   stamplen := l

end;

{ set a stamp: "frame N", or "frame N.S" with a step that is not zero }

procedure stampset(var txt: stampstr; frame, step: integer);

var ts: pstring;
    i:  integer;

begin

   openstring;
   ts := cat('frame ', ints(frame));
   if step <> 0 then begin

      ts := cat(ts, '.');
      ts := cat(ts, ints(step))

   end;
   for i := 1 to stampmax do txt[i] := ' ';
   for i := 1 to max(ts^) do if i <= stampmax then txt[i] := ts^[i];
   closestring

end;

{ The frame stamp, drawn in xor so it reads on any field: the same call
  takes it off again. The stamp of the frame before is taken off first
  if the screen was not cleared since, else the two xor into a mess, as
  the polar lines frames did, nine stamps deep. }

procedure stampxor(view txt: stampstr; col: integer);

begin

   binvis(output);
   fxor(output);
   fcolor(output, white);
   cursor(output, col, 1);
   write(txt:*);
   cursor(output, 1, 1); { leave the cursor on a safe place }
   fover(output);
   fcolor(output, black);
   bgrestore

end;

{ Mark and capture the pattern just drawn: the frame number on the title
  and on the top line at the right, a tenth of the width in from the edge,
  out of the way of what the patterns write there, and the capture. The
  label draws in xor with no background, so it reads on any field and can
  be taken off again, and the states touched (foreground mode and color,
  background mode) are left at the test's steady defaults: overwrite,
  black, invisible. Before the selected range nothing is captured. }

procedure frmmark;

var ts:  pstring;  { title string }
    buf: stampstr; { label }

begin

   if framenum >= tstlo then begin { in range }

      openstring;
      ts := cat('graphics_test: frame ', ints(framenum));
      title(output, ts^);
      closestring;
      { the label on the top line, in the current font as the rest of the
        surface's writing, xor so it reads on any field }
      stampset(buf, framenum, 0);
      if stampon then stampxor(stamptxt, stampcol); { the last one off }
      stampcol := maxx(output)-maxx(output) div 10-stamplen(buf)+1;
      stamptxt := buf;
      stampxor(stamptxt, stampcol);
      stampon := true;

      { capture test screens, the label as the picture's title }
      capturelabel(buf);
      capture

   end

end;

{ Mark and capture one step of an animation within the frame being built.

  The step is numbered "frame N.s" after the frame, so the whole frame
  count, and the frame selection on the command line, are unchanged by the
  animation length. The label goes in the title and on the displayed
  surface where the frame mark goes, in xor, and is taken off again after
  the capture so the animation's own drawing is left as it was. Used in
  automatic runs only. }

procedure frmstep;

var ts:  pstring;  { title string }
    buf: stampstr; { label }
    i:   integer;

begin

   if framenum >= tstlo then begin { in range }

      stepnum := stepnum+1;
      stampset(buf, framenum, stepnum);
      openstring;
      ts := cat('graphics_test: ', buf);
      title(output, ts^);
      closestring;
      for i := 0 to 1 do begin { the label on, capture, the label off }

         stampxor(buf, maxx(output)-maxx(output) div 10-stamplen(buf)+1);
         if i = 0 then begin capturelabel(buf); capture end

      end;
      autoeventframe(framenum, stepnum)

   end

end;

{ wait return to be pressed, or handle terminate }

procedure waitnext;

var er: evtrec;

begin

   frmmark; { label and capture the pattern }
   { automatic runs and the frames before the range pass at once }
   if not autorun then if framenum >= tstlo then begin

      repeat event(input, er) until (er.etype = etenter) or (er.etype = etterm);
      if er.etype = etterm then goto 99

   end;
   frmnext { on to the next pattern }

end;

{ print centered string }

procedure prtcen(y: integer; view s: string);

begin

   cursor(output, (maxx(output) div 2)-(max(s) div 2), y);
   write(s)

end;

{ print centered string graphical }

procedure prtceng(y: integer; view s: string);

begin

   cursorg(output, (maxxg(output) div 2)-(strsiz(output, s) div 2), y);
   write(s)

end;

{ print all printable characters }

procedure prtall;

var c: char;
    s: packed array [1..1] of char;

begin

   for c := ' ' to '}' do begin

      s[1] := 'c';
      if curxg(output)+strsiz(output, s) > maxxg(output) then
         cursorg(output, 1, curyg(output)+chrsizy(output));
      write(c)

   end;
   writeln

end;

{ draw a character grid }

procedure chrgrid;

var x, y: integer;

begin

   fcolor(output, yellow);
   y := 1;
   while y < maxyg(output) do begin

      line(output, 1, y, maxxg(output), y);
      y := y+chrsizy(output)

   end;
   x := 1;
   while x < maxxg(output) do begin

      line(output, x, 1, x, maxyg(output));
      x := x+chrsizx(output)

   end;
   fcolor(output, black)

end;

{ find rectangular coordinates from polar, relative to center of circle,
  with given diameter }

procedure rectcord(a, { angle, 0-359 }
                   r: integer; { radius of circle }
                   var x, y: integer); { returns rectangular coordinate }

var angle: real; { angle in radian measure }

begin

   angle := a*0.01745329; { find radian measure }
   x := round(sin(angle)*r); { find distance x }
   y := round(cos(angle)*r)  { find distance y }

end;

{ draw polar coordinate line }

procedure pline(a, { angle of line }
                o, { length of line }
                cx, { center of circle in x and y }
                cy,
                w: integer); { width of line }

var ex, ey: integer; { line start and end }

begin

   rectcord(a, o, ex, ey); { find endpoint of line }
   linewidth(output, w); { set width }
   line(output, cx, cy, cx+ex, cy-ey) { draw line }

end;

{ draw centered justified text }

procedure justcenter(view s: string; l: integer);

var i, x: integer;

begin

   x := maxxg(output) div 2-l div 2;
   cursorg(output, x, curyg(output));
   writejust(output, s, l);
   writeln;
   fcolor(output, white);
   frect(output, x, curyg(output), x+l-1, curyg(output)+chrsizy(output)-1);
   fcolor(output, black);
   rect(output, x, curyg(output), x+l-1, curyg(output)+chrsizy(output)-1);
   for i := 0 to max(s)-1 do
      line(output, x+justpos(output, s, i, l), curyg(output),
           x+justpos(output, s, i, l), curyg(output)+chrsizy(output)-1);
   writeln

end;

{ draw graphics grid }

procedure grid;

var x, y:    integer;
    xspace:  integer;
    yspace:  integer;
    yrat:    real;

begin

   yrat := dpmy(output)/dpmx(output); { find aspect ratio }
   xspace := maxxg(output) div 60;
   yspace := trunc(xspace*yrat);
   linewidth(output, 1);
   fcolor(output, cyan);
   x := 10;
   while x <= maxxg(output) do begin

      line(output, x, 1, x, maxyg(output));
      x := x+xspace

   end;
   y := 10;
   while y <= maxyg(output) do begin

      line(output, 1, y, maxxg(output), y);
      y := y+yspace

   end;
   fcolor(output, black)

end;

{ draw screen edge }

procedure edge;

begin

   { draw boundary lines showing valid coordinate space }
   fcolor(output, red);
   line(output, 1, 1, maxxg(output), 1);
   line(output, 1, maxyg(output), maxxg(output), maxyg(output));
   line(output, 1, 1, 1, maxyg(output));
   line(output, maxxg(output), 1, maxxg(output), maxyg(output));
   fcolor(output, black)

end;

{ check for break (frame tick, terminate, char or enter) }

function chkbrk: boolean;

var er:   evtrec; { event record }
    done: boolean;

begin

   if autorun or (framenum < tstlo) then done := true { one frame of it is
                                                        enough }
   else begin

      done := false;
      repeat event(input, er)
      until (er.etype = etframe) or (er.etype = etterm) or
            (er.etype = etchar) or (er.etype = etenter);
      if er.etype = etterm then goto 99;
      { NO short-circuit: test the two terminating types separately }
      if er.etype = etchar then done := true; { terminate }
      if er.etype = etenter then done := true { terminate }

   end;

   chkbrk := done

end;

{ draw a single animation square }

procedure drawsquare(c: color; x, y: integer);

begin

   fcolor(output, c); { set color }
   frect(output, x-halfsquare+1, y-halfsquare+1, x+halfsquare-1, y+halfsquare-1)

end;

{ move a single square, bouncing off the edges }

procedure movesquare(s: integer);

var nx, ny: integer; { temp coordinate holders }

begin

   nx := baltbl[s].x+baltbl[s].xd; { trial move square }
   ny := baltbl[s].y+baltbl[s].yd;
   { check out of bounds and reverse direction }
   if (nx < halfsquare) or (nx > maxxg(output)-halfsquare+1) then
      baltbl[s].xd := -baltbl[s].xd;
   if (ny < halfsquare) or (ny > maxyg(output)-halfsquare+1) then
      baltbl[s].yd := -baltbl[s].yd;
   baltbl[s].x := baltbl[s].x+baltbl[s].xd; { move square }
   baltbl[s].y := baltbl[s].y+baltbl[s].yd

end;

{ square animation test }

procedure squares;

var cd:   integer; { current display flip select (0/1) }
    i:    integer; { index for table }
    rc:   integer; { repetition counter }
    done: boolean; { done flag }
    steps: integer; { steps run, automatic }

begin

   squaresize := maxyg(output) div 5;
   steps := 0;
   halfsquare := squaresize div 2;
   { initialize square data }
   for i := 1 to maxsquare do begin

      baltbl[i].x := randn(maxxg(output)-squaresize)+halfsquare;
      baltbl[i].y := randn(maxyg(output)-squaresize)+halfsquare;
      if randn(1) = 0 then baltbl[i].xd := +1 else baltbl[i].xd := -1;
      if randn(1) = 0 then baltbl[i].yd := +1 else baltbl[i].yd := -1;
      baltbl[i].lx := baltbl[i].x; { set last position to same }
      baltbl[i].ly := baltbl[i].y;
      baltbl[i].c := intcolor(randr(ord(red), ord(magenta))) { random color }

   end;
   curvis(output, false); { turn off cursor }
   cd := 0; { set 1st display }
   { place squares on display }
   for i := 1 to maxsquare do
      drawsquare(baltbl[i].c, baltbl[i].x, baltbl[i].y);
   done := false; { set ! done }
   while not done do begin

      { select display and update surfaces }
      select(output, (1-cd)+1, cd+1);
      if autorun then if framenum >= tstlo then begin

         { automatic: capture the step, labeled in the displayed surface }
         select(output, cd+1, cd+1);
         frmstep;
         select(output, (1-cd)+1, cd+1)

      end;
      clrscr;
      fover(output);
      fcolor(output, black);
      prtcen(maxy(output), 'Animation test');
      fxor(output);
      { save old positions }
      for i := 1 to maxsquare do begin

         baltbl[i].lx := baltbl[i].x; { save last position }
         baltbl[i].ly := baltbl[i].y

      end;
      { move squares }
      for rc := 1 to reprate do { repeats per frame }
         for i := 1 to maxsquare do movesquare(i); { process squares }
      { draw squares }
      for i := 1 to maxsquare do
         drawsquare(baltbl[i].c, baltbl[i].x, baltbl[i].y);
      cd := 1-cd; { flip display and update surfaces }
      { automatic: run for a while, at once if the frame is not selected }
      if autorun then begin

         if framenum < tstlo then done := true
         else begin

            steps := steps+1;
            done := steps >= anisteps

         end

      end else done := chkbrk { check complete }

   end;
   select(output, 1, 1); { restore buffer surfaces }
   fover(output); { restore foreground overwrite }
   frmmark; { capture where the squares got to }
   frmnext

end;

{ draw standard graphical test, which is all the figures possible
  arranged on the screen }

procedure graphtest(lw: integer); { line width }

var fsiz:    integer;
    x, y:    integer;
    xsize:   integer; { total space x for figures }
    xspace:  integer; { x space between figures }
    yspace:  integer; { y space between figures }
    xfigsiz: integer; { size of figure x }
    yfigsiz: integer; { size of figure y }
    yrat:    real;    { aspect ratio of y to x }

begin

   auto(output, false);
   font(output, ftsign);
   fsiz := chrsizy(output); { save character size to restore }
   fontsiz(output, maxyg(output) div 20);
   bcolor(output, yellow);
   cursorg(output, maxxg(output) div 2-strsiz(output, s6) div 2, curyg(output));
   writeln(s6);
   writeln;
   { note: after this we can't use text spacing }

   { we assume x > y }
   yrat := dpmy(output)/dpmx(output); { find aspect ratio }
   xsize := maxxg(output) div 5; { set spacing of figures }
   xspace := xsize div 5; { set x space between figures }
   xfigsiz := xsize-xspace; { net x size of figure }
   yfigsiz := trunc(xfigsiz*yrat); { net y size of figure }
   yspace := trunc(xspace*yrat); { set y space between figures }

   { first row of figures }
   fcolor(output, magenta);
   linewidth(output, lw);
   y := curyg(output); { set y location to current }
   x := xspace div 2; { set x location to after space left }
   rect(output, x, y, x+xfigsiz-1, y+yfigsiz-1);
   fcolor(output, green);
   x := x+xfigsiz+xspace;
   frect(output, x, y, x+xfigsiz-1, y+yfigsiz-1);
   fcolor(output, yellow);
   x := x+xfigsiz+xspace;
   ftriangle(output, x, y+yfigsiz-1, x+xfigsiz div 2-1, y,
                     x+xfigsiz-1, y+yfigsiz-1);
   fcolor(output, red);
   x := x+xfigsiz+xspace;
   rrect(output, x, y, x+xfigsiz-1, y+yfigsiz-1, 20, 20);
   fcolor(output, magenta);
   x := x+xfigsiz+xspace;
   arc(output, x, y, x+xfigsiz-1, y+yfigsiz-1, 0, maxint div 4);
   fcolor(output, green);
   farc(output, x, y, x+xfigsiz-1, y+xfigsiz-1,
                      maxint div 2, maxint div 2+maxint div 4);
   y := y+yfigsiz+yspace;
   x := xspace div 2;

   { second row of figures }
   fcolor(output, blue);
   frect(output, x, y, x+xfigsiz-1, y+yfigsiz-1);
   x := x+xfigsiz+xspace;
   fcolor(output, magenta);
   frrect(output, x, y, x+xfigsiz-1, y+yfigsiz-1, 20, 20);
   x := x+xfigsiz+xspace;
   fcolor(output, green);
   ellipse(output, x, y, x+xfigsiz-1, y+yfigsiz-1);
   x := x+xfigsiz+xspace;
   fcolor(output, yellow);
   fellipse(output, x, y, x+xfigsiz-1, y+yfigsiz-1);
   x := x+xfigsiz+xspace;
   fcolor(output, blue);
   fchord(output, x, y, x+xfigsiz-1, y+yfigsiz-1, 0, maxint div 2);
   y := y+xfigsiz+xspace;

   { third row of figures (lines) }
   fcolor(output, red);
   linewidth(output, 1);
   line(output, 20, y, maxxg(output)-20, y);
   y := y+10;
   fcolor(output, green);
   linewidth(output, 3);
   line(output, 20, y, maxxg(output)-20, y);
   y := y+10;
   fcolor(output, blue);
   linewidth(output, 7);
   line(output, 20, y, maxxg(output)-20, y);
   y := y+20;
   fcolor(output, magenta);
   linewidth(output, 15);
   line(output, 20, y, maxxg(output)-20, y);
   linewidth(output, 1);
   fontsiz(output, fsiz); { restore font size }
   fcolor(output, black);
   bcolor(output, white);
   font(output, ftterm)

end;

{ ************************************************************************

   Benchmark speed routines

   ************************************************************************ }

{ test line speed }

procedure linespeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   auto(output, false);
   curvis(output, false);
   clrscr;
   linewidth(output, w);
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      line(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                   randr(1, maxxg(output)), randr(1, maxyg(output)))

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test rectangle speed }

procedure rectspeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   auto(output, false);
   curvis(output, false);
   clrscr;
   linewidth(output, w);
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      rect(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                   randr(1, maxxg(output)), randr(1, maxyg(output)))

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test rounded rectangle speed }

procedure rrectspeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   auto(output, false);
   curvis(output, false);
   clrscr;
   linewidth(output, w);
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      rrect(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                    randr(1, maxxg(output)), randr(1, maxyg(output)),
                    randn(100-1)+1, randn(100-1)+1)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test filled rectangle speed }

procedure frectspeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      frect(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                    randr(1, maxxg(output)), randr(1, maxyg(output)))

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test filled rounded rectangle speed }

procedure frrectspeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      frrect(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                     randr(1, maxxg(output)), randr(1, maxyg(output)),
                     randn(100-1)+1, randn(100-1)+1)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test ellipse speed }

procedure ellipsespeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   auto(output, false);
   curvis(output, false);
   clrscr;
   linewidth(output, w);
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      ellipse(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                      randr(1, maxxg(output)), randr(1, maxyg(output)))

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test filled ellipse speed }

procedure fellipsespeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      fellipse(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                       randr(1, maxxg(output)), randr(1, maxyg(output)))

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test arc speed }

procedure arcspeed(w, t: integer; var s: integer);

var
   i:      integer;
   c:      integer;
   sa, ea: integer;
   cl:     color;

begin

   auto(output, false);
   curvis(output, false);
   clrscr;
   linewidth(output, w);
   c := clock;
   for i := 1 to t do begin

      repeat

         sa := randn(maxint);
         ea := randn(maxint)

      until not (ea <= sa);
      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      arc(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                  randr(1, maxxg(output)), randr(1, maxyg(output)),
                  sa, ea)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test filled arc speed }

procedure farcspeed(w, t: integer; var s: integer);

var
   i:      integer;
   c:      integer;
   sa, ea: integer;
   cl:     color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      repeat

         sa := randn(maxint);
         ea := randn(maxint)

      until not (ea <= sa);
      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      farc(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                   randr(1, maxxg(output)), randr(1, maxyg(output)),
                   sa, ea)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test filled chord speed }

procedure fchordspeed(w, t: integer; var s: integer);

var
   i:      integer;
   c:      integer;
   sa, ea: integer;
   cl:     color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      repeat

         sa := randn(maxint);
         ea := randn(maxint)

      until not (ea <= sa);
      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      fchord(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                     randr(1, maxxg(output)), randr(1, maxyg(output)),
                     sa, ea)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test filled triangle speed }

procedure ftrianglespeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      ftriangle(output, randr(1, maxxg(output)), randr(1, maxyg(output)),
                        randr(1, maxxg(output)), randr(1, maxyg(output)),
                        randr(1, maxxg(output)), randr(1, maxyg(output)))

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test text speed }

procedure ftextspeed(w, t: integer; var s: integer);

var
   i:  integer;
   c:  integer;
   cl: color;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   c := clock;
   for i := 1 to t do begin

      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      fcolor(output, cl);
      case randr(ord(red), ord(magenta)) of
         2: cl := red;   3: cl := green;  4: cl := blue;
         5: cl := cyan;  6: cl := yellow; 7: cl := magenta
      end;
      bcolor(output, cl);
      cursorg(output, randr(1, maxxg(output)), randr(1, maxyg(output)));
      write('Test text')

   end;
   s := elapsed(c);
   fcolor(output, black);
   bcolor(output, white)

end;

{ test picture draw speed }

procedure fpictspeed(w, t: integer; var s: integer);

var
   i:              integer;
   c:              integer;
   x1, y1, x2, y2: integer;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   loadpict(output, 1, 'tests/mypic');
   c := clock;
   for i := 1 to t do begin

      x1 := randr(1, maxxg(output));
      x2 := randr(1, maxxg(output));
      if x1 > x2 then swap(x1, x2);
      y1 := randr(1, maxyg(output));
      y2 := randr(1, maxyg(output));
      if y1 > y2 then swap(y1, y2);
      picture(output, 1, x1, y1, x2, y2)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ test picture draw speed, no scaling }

procedure fpictnsspeed(w, t: integer; var s: integer);

var
   i:      integer;
   c:      integer;
   x, y:   integer;
   xs, ys: integer;

begin

   refer(w); { unused by filled shapes; required by the benchtest fp signature }
   auto(output, false);
   curvis(output, false);
   clrscr;
   loadpict(output, 1, 'tests/mypic');
   xs := pictsizx(output, 1);
   ys := pictsizy(output, 1);
   c := clock;
   for i := 1 to t do begin

      x := randr(1, maxxg(output));
      y := randr(1, maxyg(output));
      picture(output, 1, x, y, x+xs-1, y+ys-1)

   end;
   s := elapsed(c);
   fcolor(output, black)

end;

{ Block copy tests: blockcopyg moves a block of pixels from one buffer
  to another, or elsewhere in the same buffer, stretched to the destination
  box and placed with the write mode of the update buffer. Six patterns:
  simple figures moved and resized within the display buffer; a picture,
  parts of it moved and enlarged; a picture and figures drawn in a hidden
  buffer and moved into the display; then the write modes, which make
  stencils: an and copy shows the block only in the white parts of a black
  and white stencil, an or copy only in the black parts, and an xor copy
  reverses the colors, twice over giving them back. }

procedure blockcopy;

var fn:     packed array [1..100] of char;
    p:      integer; { the panel: a square, a third of the height }
    m:      integer; { the margin between panels }
    cx, cy: integer; { the center of the right panel }
    q, g:   integer; { a quarter enlarged, and the gap between quarters }
    ox, oy: integer; { the top left of the quarters set out }
    x, y, x2, y2: integer;
    fsiz:   integer;

begin

   p := maxyg(output) div 3;
   m := (maxxg(output)-3*p) div 4;
   y := maxyg(output) div 2-p div 2;
   y2 := y+p-1;
   cx := m+2*(p+m)+p div 2;
   cy := maxyg(output) div 2;

   { ********************* Block copy within a buffer ******************** }

   clrscr;
   grid;
   { three figures in the left panel }
   x := m;
   x2 := x+p-1;
   fcolor(output, red);
   fellipse(output, x+p div 8, y+p div 8, x+p div 2, y+p div 2);
   fcolor(output, blue);
   frect(output, x+p div 2, y+p div 2, x+p-p div 8, y+p-p div 8);
   fcolor(output, green);
   ftriangle(output, x+p div 2+p div 4, y+p div 8, x+p div 2,
             y+p div 2-p div 8, x+p-p div 8, y+p div 2-p div 8);
   fcolor(output, black);
   rect(output, x, y, x2, y2);
   { the same size in the middle, half again as large at the right, and
     the top left quarter at half size below that }
   blockcopyg(output, 1, 1, x, y, x2, y2, x+p+m, y, x2+p+m, y2);
   blockcopyg(output, 1, 1, x, y, x2, y2,
              cx-3*p div 4, y-p div 4, cx+3*p div 4-1, y2+p div 4);
   blockcopyg(output, 1, 1, x, y, x+p div 2-1, y+p div 2-1,
              cx-p div 8, y2+p div 4+m div 4, cx+p div 8-1,
              y2+p div 4+m div 4+p div 4-1);
   prtcen(2, 'The figures at the left are copied to the middle, half again');
   prtcen(3, 'as large at the right, and their top left quarter halved below that');
   prtcen(maxy(output), 'Block copy within a buffer test');
   waitnext;

   { ********************* Block copy of a picture ******************** }

   clrscr;
   grid;
   maknam(fn, 'tests', 'mypic', '');
   loadpict(output, 1, fn);
   x := m;
   x2 := x+p-1;
   picture(output, 1, x, y, x2, y2);
   delpict(output, 1);
   { the whole in the middle, then its four quarters enlarged and set out
     around the right panel's center }
   blockcopyg(output, 1, 1, x, y, x2, y2, x+p+m, y, x2+p+m, y2);
   q := 3*p div 4;
   g := m div 2;
   ox := cx-(2*q+g) div 2;
   oy := cy-(2*q+g) div 2;
   blockcopyg(output, 1, 1, x, y, x+p div 2-1, y+p div 2-1,
              ox, oy, ox+q-1, oy+q-1);
   blockcopyg(output, 1, 1, x+p div 2, y, x2, y+p div 2-1,
              ox+q+g, oy, ox+2*q+g-1, oy+q-1);
   blockcopyg(output, 1, 1, x, y+p div 2, x+p div 2-1, y2,
              ox, oy+q+g, ox+q-1, oy+2*q+g-1);
   blockcopyg(output, 1, 1, x+p div 2, y+p div 2, x2, y2,
              ox+q+g, oy+q+g, ox+2*q+g-1, oy+2*q+g-1);
   prtcen(2, 'The picture at the left is copied to the middle, and its');
   prtcen(3, 'quarters are enlarged and set apart at the right');
   prtcen(maxy(output), 'Block copy of a picture test');
   waitnext;

   { ******************** Block copy between buffers ******************* }

   { the picture and the figures are drawn in buffer 2 and shown there
     first, the source; then buffer 1 is shown again, empty but for the
     grid, and they are moved into it, the destination }
   clrscr;
   grid;
   select(output, 2, 2); { draw in 2, and show it }
   clrscr;
   maknam(fn, 'tests', 'mypic1', 'bmp');
   loadpict(output, 1, fn);
   x := m;
   x2 := x+p-1;
   picture(output, 1, x, y, x2, y2);
   delpict(output, 1);
   fcolor(output, magenta);
   fellipse(output, x+p+m, y, x2+p+m, y2);
   fcolor(output, cyan);
   frect(output, x+p+m+p div 4, y+p div 4, x2+p+m-p div 4, y2-p div 4);
   fcolor(output, black);
   prtcen(2, 'A picture and figures drawn in buffer 2, on display: the source');
   prtcen(3, 'of the copy on the next screen, which shows buffer 1');
   prtcen(maxy(output), 'Block copy between buffers source test');
   waitnext;
   select(output, 1, 1); { back to the display buffer, with the grid }
   blockcopyg(output, 2, 1, x, y, x2+p+m, y2, x, y, x2+p+m, y2);
   blockcopyg(output, 2, 1, x, y, x2, y2,
              x+2*(p+m), y+p div 4, x2+2*(p+m)-p div 2, y2-p div 4);
   prtcen(2, 'Buffer 1, with the picture and figures moved into it from buffer 2,');
   prtcen(3, 'whole at the left, and the picture narrowed at the right');
   prtcen(maxy(output), 'Block copy between buffers destination test');
   waitnext;

   { ********************** Block copy and stencil ********************** }

   { the display holds a stencil, white figures on black; the picture in
     buffer 2 is copied over it with and, and shows in the white alone }
   fsiz := chrsizy(output); { save character size to restore }
   clrscr;
   select(output, 2, 1); { the picture in 2, across the three panels }
   clrscr;
   maknam(fn, 'tests', 'mypic', '');
   loadpict(output, 1, fn);
   x := m;
   x2 := m+3*p+2*m-1;
   picture(output, 1, x, y, x2, y2);
   delpict(output, 1);
   select(output, 1, 1);
   { the stencil }
   fcolor(output, black);
   frect(output, x, y, x2, y2);
   fcolor(output, white);
   fellipse(output, x+p div 8, y+p div 8, x+p-p div 8, y2-p div 8);
   frect(output, x+p+m+p div 8, y+p div 8, x+2*p+m-p div 8, y2-p div 8);
   font(output, ftsign);
   fontsiz(output, p div 2);
   cursorg(output, x+2*(p+m)+p div 2-strsiz(output, 'Ami') div 2,
           y+p div 2-p div 4);
   tbinvis;
   write('Ami');
   fontsiz(output, fsiz);
   font(output, ftterm);
   fcolor(output, black);
   { the copy, with and }
   fand(output);
   blockcopyg(output, 2, 1, x, y, x2, y2, x, y, x2, y2);
   fover(output);
   prtcen(2, 'A picture copied with and over a stencil of white figures on');
   prtcen(3, 'black: it shows in the white parts alone');
   prtcen(maxy(output), 'Block copy and stencil test');
   waitnext;

   { *********************** Block copy or stencil ********************** }

   { the stencil reversed, black figures on white, and the copy with or:
     the picture shows in the black alone }
   clrscr;
   fcolor(output, black);
   fellipse(output, x+p div 8, y+p div 8, x+p-p div 8, y2-p div 8);
   frect(output, x+p+m+p div 8, y+p div 8, x+2*p+m-p div 8, y2-p div 8);
   font(output, ftsign);
   fontsiz(output, p div 2);
   cursorg(output, x+2*(p+m)+p div 2-strsiz(output, 'Ami') div 2,
           y+p div 2-p div 4);
   write('Ami');
   fontsiz(output, fsiz);
   font(output, ftterm);
   rect(output, x, y, x2, y2);
   flor(output);
   blockcopyg(output, 2, 1, x, y, x2, y2, x, y, x2, y2);
   fover(output);
   prtcen(2, 'The same picture copied with or over the stencil reversed,');
   prtcen(3, 'black figures on white: it shows in the black parts alone');
   prtcen(maxy(output), 'Block copy or stencil test');
   waitnext;

   { ************************** Block copy xor ************************** }

   { the picture at the left; copied with xor onto white in the middle it
     comes out reversed; the middle copied with xor onto white at the right
     comes out reversed again, the picture itself }
   clrscr;
   grid;
   select(output, 2, 1);
   clrscr;
   select(output, 1, 1);
   maknam(fn, 'tests', 'mypic1', 'bmp');
   loadpict(output, 1, fn);
   x := m;
   x2 := x+p-1;
   picture(output, 1, x, y, x2, y2);
   delpict(output, 1);
   fcolor(output, white);
   frect(output, x+p+m, y, x2+2*(p+m), y2); { white to copy onto }
   fcolor(output, black);
   fxor(output);
   blockcopyg(output, 1, 1, x, y, x2, y2, x+p+m, y, x2+p+m, y2);
   blockcopyg(output, 1, 1, x+p+m, y, x2+p+m, y2,
              x+2*(p+m), y, x2+2*(p+m), y2);
   fover(output);
   rect(output, x, y, x2, y2);
   rect(output, x+p+m, y, x2+p+m, y2);
   rect(output, x+2*(p+m), y, x2+2*(p+m), y2);
   prtcen(2, 'The picture at the left copied with xor onto white is reversed');
   prtcen(3, 'in the middle, and the middle copied the same way is the picture again');
   prtcen(maxy(output), 'Block copy xor test');
   waitnext;
   tbinvis

end;

{ run benchmark test

  Since different processors take different amounts of time to run the tests,
  we normalize them to gather as much data as needed to run for 5 seconds per
  test. To find out how many tests we need to run for that time, we measure a
  small number of tests, then extrapolate that time to 5 seconds. Since the
  test could iterate in a very short (unmeasurable) time, we run the tests at
  progressive orders of magnitude until we run at least 10ms of test time and
  at least 10 iterations. }

procedure benchtest(procedure fp(w, t: integer; var s: integer);
                    bn: bench; w: integer);

var
   i:  integer;
   t:  integer;
   et: integer;
   s:  integer;

begin

   { test how many iterations we need to get a measurable timebase }
   i := 10;
   repeat

      t := clock;            { get base time }
      fp(w, i, s);           { perform test }
      et := elapsed(t);      { find time to execute }
      i := i*2               { scale for next pass }

   until not (et < second);  { set minimum time to measure for stability }
   i := i div 2;             { remove last scale }
   { find iterations for 5 second run }
   i := trunc((second*5*0.0001)/(et*0.0001/i));
   fp(w, i, s);              { run final test }
   benchtab[bn].iter := i;   { place iterations }
   benchtab[bn].time := s    { place time to run }

end;

{ the number of characters an integer prints in (C %d) }

function intlen(v: integer): integer;

var l: integer;

begin

   l := 1;
   if v < 0 then begin l := 2; v := -v end;
   while v >= 10 do begin v := v div 10; l := l+1 end;
   intlen := l

end;

{ the number of characters a real prints in with two decimal places
  (C %.2f) }

function reallen(v: real): integer;

begin

   { the digits before the point as the print rounds them, the point and
     the two after }
   reallen := intlen(trunc((round(abs(v)*100.0))/100.0))+3+ord(v < 0.0)

end;

{ Get the command line.

  "graphics_test bench" runs the benchmark section alone, without walking
  the interactive patterns: for timing comparisons and the headless rig.

  "graphics_test auto" walks every pattern with no input at all and exits at
  the end of them, which is how the regression runs it. A following
  argument that is not a number names the file the screens are captured to,
  so runs beside each other do not write over one another.

  "graphics_test events" plays the event file in an interactive run.

  "graphics_test [auto [file]] first [last]" runs the numbered frames alone:
  the patterns before the first pass without a stop, and the run ends after
  the last. With no last it runs from the first frame to the end of the
  test. }

procedure getargs;

var w: argstr;  { argument }
    l: integer; { length of argument, 0 if there is none }
    p: pstring;
    i: integer;

{ get the next blank delimited argument from the command line. An argument
  with a blank in it (a file name in a path with one) is given in quotes,
  which group it and are not part of it. }

procedure getarg;

var c:    char;
    done: boolean;
    q:    boolean; { within quotes }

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

{ the argument starts with a digit }

function argnum: boolean;

var r: boolean;

begin

   r := false;
   if l > 0 then r := (w[1] >= '0') and (w[1] <= '9');
   argnum := r

end;

{ C atoi: the leading digits of the argument }

function argval: integer;

var i, v: integer;
    done: boolean;

begin

   v := 0;
   i := 1;
   done := false;
   while (i <= l) and not done do begin

      if (w[i] >= '0') and (w[i] <= '9') then begin

         v := v*10+ord(w[i])-ord('0');
         i := i+1

      end else done := true

   end;
   argval := v

end;

begin

   getarg;
   if argis('bench') then benchrun := true
   else begin

      if argis('auto') then begin

         autorun := true;
         autohold(false); { end when the patterns end }
         autoeventname(eventfile);
         getarg;
         { a non-numeric argument names the capture file }
         if l > 0 then if not argnum then if not argis('events') then begin

            new(p, l);
            for i := 1 to l do p^[i] := w[i];
            capturename(p^);
            autoeventbeside(p^, eventname); { the events beside it }
            dispose(p);
            getarg

         end

      end;
      { "graphics_test events" plays the event file in an interactive run }
      if argis('events') then begin

         autoeventname(eventfile);
         getarg

      end;
      if l > 0 then begin

         tstlo := argval;
         if tstlo < 1 then tstlo := 1;
         getarg

      end;
      if l > 0 then tsthi := argval

   end

end;

{ ************************************************************************

   Main program

   ************************************************************************ }

begin

   { initialize the random generator state: a fixed seed, 1 }
   randstate[0] := 1;
   randstate[1] := 0;
   randstate[2] := 0;
   randstate[3] := 0;
   framenum := 0;
   bginvis := false;
   stampon := false;
   stampcol := 1;
   tstlo := 1;
   tsthi := 0;
   stepnum := 0;
   autorun := false;
   benchrun := false;
   { clear the benchmark table: a terminate can reach the end before any
     benchmark has run }
   for bi := bnline1 to bnpictns do begin

      benchtab[bi].iter := 0;
      benchtab[bi].time := 0

   end;

   { start frame timer }
   frametimer(output, true);
   curvis(output, false);
   tbinvis;
   getargs;
   if benchrun then goto 98; { the benchmark section alone }
   frmnext; { the first frame }
   writeln('Graphics screen test vs. 0.1');
   writeln;
   writeln('Screen size in characters: x -> ', maxx(output):1,
           ' y -> ', maxy(output):1);
   writeln('            in pixels:     x -> ', maxxg(output):1,
           ' y -> ', maxyg(output):1);
   writeln('Size of character in default font: x -> ', chrsizx(output):1,
           ' y -> ', chrsizy(output):1);
   writeln('Dots per meter: dpmx: ', dpmx(output):1, ' dpmy: ', dpmy(output):1);
   writeln('Aspect ratio: ', dpmx(output)/dpmy(output):1:6);
   prtcen(maxy(output),
          'Press return to start test (and to pass each pattern)');
   waitnext;

   { ******************** Graphical figures test ******************** }

   clrscr;

   grid;
   writeln;
   tbover;
   graphtest(1);
   tbinvis;
   prtcen(maxy(output), 'Graphical figures test, linewidth == 1');
   waitnext;

   clrscr;
   grid;
   writeln;
   graphtest(2);
   prtcen(maxy(output), 'Graphical figures test, linewidth == 2');
   waitnext;

   clrscr;
   grid;
   writeln;
   graphtest(3);
   prtcen(maxy(output), 'Graphical figures test, linewidth == 3');
   waitnext;

   clrscr;
   grid;
   writeln;
   graphtest(5);
   prtcen(maxy(output), 'Graphical figures test, linewidth == 5');
   waitnext;

   clrscr;
   grid;
   writeln;
   graphtest(11);
   prtcen(maxy(output), 'Graphical figures test, linewidth == 11');
   waitnext;

   { ******************** Standard Fonts test ******************** }

   clrscr;
   chrgrid;
   prtcen(maxy(output), 'Standard fonts test');
   auto(output, false);
   home(output);
   tbinvis;
   fontnam(output, ftterm, fns);
   if not blank(fns) then begin

      font(output, ftterm);
      writeln('This is the terminal font: System name: "', fns:*, '"');
      writeln('Size x -> ', chrsizx(output):1, ' y -> ', chrsizy(output):1);
      prtall;
      writeln

   end else begin

      writeln('There is no terminal font');
      writeln

   end;
   fontnam(output, ftbook, fns);
   if not blank(fns) then begin

      font(output, ftbook);
      writeln('This is the book font: System name: "', fns:*, '"');
      writeln('Size x -> ', chrsizx(output):1, ' y -> ', chrsizy(output):1);
      prtall;
      writeln

   end else begin

      writeln('There is no book font');
      writeln

   end;
   fontnam(output, ftsign, fns);
   if not blank(fns) then begin

      font(output, ftsign);
      writeln('This is the sign font: System name: "', fns:*, '"');
      writeln('Size x -> ', chrsizx(output):1, ' y -> ', chrsizy(output):1);
      prtall;
      writeln

   end else begin

      writeln('There is no sign font');
      writeln

   end;
   fontnam(output, fttech, fns);
   if not blank(fns) then begin

      font(output, fttech);
      writeln('This is the technical font: System name: "', fns:*, '"');
      writeln('Size x -> ', chrsizx(output):1, ' y -> ', chrsizy(output):1);
      prtall;
      writeln

   end else begin

      writeln('There is no technical font');
      writeln

   end;
   font(output, ftterm);
   writeln('Complete');
   waitnext;

   { ********************** Graphical cursor movement test ******************* }

   clrscr;
   auto(output, false);
   prtcen(maxy(output), 'Graphical cursor movement test');
   x := 1;
   y := 1;
   i := 10000;
   dx := +1;
   dy := +1;
   if autorun then begin dx := autostep; dy := autostep end; { automatic: a
                                                               fair pace }
   ln := strsiz(output, s1);
   term := false;
   bright := false; { no bounces yet }
   bbot := false;
   while term = false do begin

      cursorg(output, x, y);
      write(s1);
      xs := x;
      ys := y;
      x := x+dx;
      y := y+dy;
      if (x < 1) or (x+ln-1 > maxxg(output)) then begin

         x := xs;
         dx := -dx;
         if dx < 0 then bright := true { bounced off the right side }

      end;
      if (y < 1) or (y+chrsizy(output)*2 > maxyg(output)) then begin

         y := ys;
         dy := -dy;
         if dy < 0 then bbot := true { bounced off the bottom }

      end;
      if autorun and (framenum >= tstlo) then begin

         { automatic: capture each step, and run until the string has
           bounced off both the bottom and the right side }
         frmstep;
         term := bright and bbot

      end else waitchar(100, term);
      if not term then begin { take the string off for the next step }

         cursorg(output, xs, ys);
         fcolor(output, white);
         write(s1);
         fcolor(output, black)

      end

   end;
   frmmark; { capture where the string stopped }
   frmnext;

   { ******************** Horizontal lines test ******************** }

   clrscr;
   grid;
   prtcen(maxy(output), 'Horizontal lines test');
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 50;
   y := yspace;
   w := 1;
   while y+w div 2 < maxyg(output)-chrsizy(output) do begin

      linewidth(output, w);
      line(output, xspace, y, maxxg(output)-xspace, y);
      y := y+yspace;
      w := widlim(w+1, yspace)

   end;
   linewidth(output, 1);
   waitnext;

   { ******************** Vertical lines test ******************** }

   clrscr;
   grid;
   prtcen(maxy(output), 'Vertical lines test');
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 20;
   x := xspace;
   w := 1;
   while x+w div 2 < maxxg(output)-20 do begin

      linewidth(output, w);
      line(output, x, yspace, x, maxyg(output)-chrsizy(output));
      x := x+xspace;
      w := widlim(w+1, xspace)

   end;
   linewidth(output, 1);
   waitnext;

   { ******************** 45 degree lines test ******************** }

   clrscr;
   grid;
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 20;
   { Lines have slope 1 (y = x + y_intercept). Draw them long enough to
     exit the window on both ends. Stepping the y-intercept from below the
     top-right corner down to above the bottom-left fills the whole usable
     window with parallel diagonals. }
   ysize := maxxg(output)+maxyg(output);
   y := -(maxxg(output)-xspace);
   w := 1;
   while y+w div 2 < maxyg(output)-chrsizy(output)-yspace do begin

      linewidth(output, w);
      line(output, 0, y, ysize, y+ysize);
      y := y+xspace;
      w := widlim(w+1, xspace*7 div 10)

   end;
   linewidth(output, 1);
   { caption last - the text blanks the background behind it, so it's
     still readable after the diagonals have swept through the bottom }
   prtcen(maxy(output), '45 degree lines test');
   waitnext;

   { ******************** Horizontal lines test - dashed ******************** }

   clrscr;
   grid;
   linestyle(output, lsdash);
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 50;
   y := yspace;
   w := 1;
   while y+w div 2 < maxyg(output)-chrsizy(output) do begin

      linewidth(output, w);
      line(output, xspace, y, maxxg(output)-xspace, y);
      y := y+yspace;
      w := widlim(w+1, yspace)

   end;
   linewidth(output, 1);
   linestyle(output, lssolid);
   prtcen(maxy(output), 'Horizontal lines test (dashed)');
   waitnext;

   { ******************** Horizontal lines test - dotted ******************** }

   clrscr;
   grid;
   linestyle(output, lsdot);
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 50;
   y := yspace;
   w := 1;
   while y+w div 2 < maxyg(output)-chrsizy(output) do begin

      linewidth(output, w);
      line(output, xspace, y, maxxg(output)-xspace, y);
      y := y+yspace;
      w := widlim(w+1, yspace)

   end;
   linewidth(output, 1);
   linestyle(output, lssolid);
   prtcen(maxy(output), 'Horizontal lines test (dotted)');
   waitnext;

   { ******************** Vertical lines test - dashed ******************** }

   clrscr;
   grid;
   linestyle(output, lsdash);
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 20;
   x := xspace;
   w := 1;
   while x+w div 2 < maxxg(output)-20 do begin

      linewidth(output, w);
      line(output, x, yspace, x, maxyg(output)-chrsizy(output));
      x := x+xspace;
      w := widlim(w+1, xspace)

   end;
   linewidth(output, 1);
   linestyle(output, lssolid);
   prtcen(maxy(output), 'Vertical lines test (dashed)');
   waitnext;

   { ******************** Vertical lines test - dotted ******************** }

   clrscr;
   grid;
   linestyle(output, lsdot);
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 20;
   x := xspace;
   w := 1;
   while x+w div 2 < maxxg(output)-20 do begin

      linewidth(output, w);
      line(output, x, yspace, x, maxyg(output)-chrsizy(output));
      x := x+xspace;
      w := widlim(w+1, xspace)

   end;
   linewidth(output, 1);
   linestyle(output, lssolid);
   prtcen(maxy(output), 'Vertical lines test (dotted)');
   waitnext;

   { ******************** 45 degree lines test - dashed ******************** }

   clrscr;
   grid;
   linestyle(output, lsdash);
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 20;
   ysize := maxxg(output)+maxyg(output);
   y := -(maxxg(output)-xspace);
   w := 1;
   while y+w div 2 < maxyg(output)-chrsizy(output)-yspace do begin

      linewidth(output, w);
      line(output, 0, y, ysize, y+ysize);
      y := y+xspace;
      w := widlim(w+1, xspace*7 div 10)

   end;
   linewidth(output, 1);
   linestyle(output, lssolid);
   prtcen(maxy(output), '45 degree lines test (dashed)');
   waitnext;

   { ******************** 45 degree lines test - dotted ******************** }

   clrscr;
   grid;
   linestyle(output, lsdot);
   yspace := maxyg(output) div 20;
   xspace := maxxg(output) div 20;
   ysize := maxxg(output)+maxyg(output);
   y := -(maxxg(output)-xspace);
   w := 1;
   while y+w div 2 < maxyg(output)-chrsizy(output)-yspace do begin

      linewidth(output, w);
      line(output, 0, y, ysize, y+ysize);
      y := y+xspace;
      w := widlim(w+1, xspace*7 div 10)

   end;
   linewidth(output, 1);
   linestyle(output, lssolid);
   prtcen(maxy(output), '45 degree lines test (dotted)');
   waitnext;

   { **************************** Polar lines test ************************** }

   clrscr;
   grid;
   prtcen(maxy(output), 'Polar lines test');
   x := maxxg(output) div 2;
   y := maxyg(output) div 2;
   if maxxg(output) > maxyg(output) then l := maxyg(output) div 2-chrsizy(output)
   else l := maxxg(output) div 2-chrsizy(output);
   w := 1;
   fcolor(output, blue);
   ellipse(output, x-l, y-l, x+l, y+l);
   fcolor(output, black);
   tbover;
   while w < 10 do begin

      a := 0; { set angle }
      while a < 360 do begin

         pline(a, l, x, y, w);
         a := a+10

      end;
      home(output);
      writeln('Line width: ', w:1);
      w := w+1;
      waitnext

   end;
   tbinvis;
   linewidth(output, 1);

   { ******************************* Color test 1 ****************************** }

   clrscr;
   y := 1; { set 1st row }
   r := 0; { set colors }
   g := 0;
   b := 0;
   while y < maxyg(output) do begin

      x := 1;
      while x < maxxg(output) do begin

         fcolorg(output, r, g, b);
         frect(output, x, y, x+colsqr-1, y+colsqr-1);
         x := x+colsqr;
         if r <= maxint-maxint div coldiv then r := r+maxint div coldiv
         else begin

            r := 0;
            if g <= maxint-maxint div coldiv then g := g+maxint div coldiv
            else begin

               g := 0;
               if b <= maxint-maxint div coldiv then b := b+maxint div coldiv
               else b := 0

            end

         end

      end;
      y := y+colsqr

   end;
   fcolor(output, black);
   bcolor(output, white);
   tbover;
   prtcen(maxy(output), 'Color test 1');
   tbinvis;
   waitnext;

   { ******************************* Color test 2 ****************************** }

   clrscr;
   x := 1; { set 2st collumn }
   while x < maxxg(output) do begin

      fcolorg(output, maxint div maxxg(output)*x, 0, 0);
      line(output, x, 1, x, maxyg(output));
      x := x+1

   end;
   tbinvis;
   fcolor(output, black);
   bcolor(output, white);
   tbover;
   prtcen(maxy(output), 'Color test 2');
   tbinvis;
   waitnext;

   { ******************************* Color test 3 ****************************** }

   clrscr;
   x := 1; { set 2st collumn }
   while x < maxxg(output) do begin

      fcolorg(output, 0, maxint div maxxg(output)*x, 0);
      line(output, x, 1, x, maxyg(output));
      x := x+1

   end;
   tbinvis;
   fcolor(output, black);
   bcolor(output, white);
   tbover;
   prtcen(maxy(output), 'Color test 3');
   tbinvis;
   waitnext;

   { ******************************* Color test 4 ****************************** }

   clrscr;
   x := 1; { set 2st collumn }
   while x < maxxg(output) do begin

      fcolorg(output, 0, 0, maxint div maxxg(output)*x);
      line(output, x, 1, x, maxyg(output));
      x := x+1

   end;
   tbinvis;
   fcolor(output, black);
   bcolor(output, white);
   tbover;
   prtcen(maxy(output), 'Color test 4');
   tbinvis;
   waitnext;

   { ***************************** Rectangle test **************************** }

   clrscr;
   grid;
   l := 10;
   x := maxxg(output) div 2; { find center }
   y := maxyg(output) div 2;
   w := 1;
   c := black;
   while (l < maxxg(output) div 2) and (l < maxyg(output) div 2-chrsizy(output)) do begin

      fcolor(output, c);
      linewidth(output, w);
      rect(output, x-l, y-l, x+l, y+l);
      l := l+20;
      w := w+1;
      if c < magenta then c := succ(c) else c := black;
      if c = white then c := succ(c)

   end;
   linewidth(output, 1);
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Rectangle test');
   waitnext;

   { ************************ Filled rectangle test 1 ************************ }

   clrscr;
   grid;
   if maxxg(output) > maxyg(output) then l := maxyg(output) div 2-chrsizy(output)
   else l := maxxg(output) div 2-chrsizy(output);
   x := maxxg(output) div 2; { find center }
   y := maxyg(output) div 2;
   c := black;
   while l >= 10 do begin

      fcolor(output, c);
      frect(output, x-l, y-l, x+l, y+l);
      l := l-20;
      if c < magenta then c := succ(c) else c := black;
      if c = white then c := succ(c)

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled rectangle test 1');
   waitnext;

   { ************************ Filled rectangle test 2 ************************ }

   clrscr;
   grid;
   l := 10;
   x := 20;
   y := 20;
   c := black;
   while y+l*2 < maxyg(output)-chrsizy(output) do begin

      while x+l*2 < maxxg(output)-chrsizy(output) do begin

         fcolor(output, c);
         frect(output, x, y, x+l*2, y+l*2);
         x := x+l*2+20;
         l := l+5;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 10;
      y := y+l*2+10

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled rectangle test 2');
   waitnext;

   { ************************* Rounded rectangle test ************************ }

   tbinvis;
   r := 1;
   while r < 100 do begin

      clrscr;
      grid;
      l := 10;
      x := maxxg(output) div 2; { find center }
      y := maxyg(output) div 2;
      w := 1;
      c := black;
      writeln('r: ', r:1);
      while (l+w div 2 < maxxg(output) div 2) and (l < maxyg(output) div 2-chrsizy(output)) do begin

         fcolor(output, c);
         linewidth(output, w);
         rrect(output, x-l, y-l, x+l, y+l, r, r);
         l := l+w;
         w := w+1;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      linewidth(output, 1);
      fcolor(output, black);
      prtcen(maxy(output), 'Rounded rectangle test');
      waitnext;
      r := r+10

   end;

   { ******** Rounded rectangle minimums test ******** }

   clrscr;
   xs := maxxg(output) div 20;
   ys := maxyg(output) div 20;

   { paint the grid }
   fcolor(output, cyan);
   x1 := 1;
   while x1 < maxxg(output) do begin

      line(output, x1, 1, x1, maxyg(output));
      x1 := x1+xs

   end;
   y1 := 1;
   while y1 < maxyg(output) do begin

      line(output, 1, y1, maxxg(output), y1);
      y1 := y1+ys

   end;
   fcolor(output, black);

   { draw vertical }
   x1 := 1+xs;
   y1 := 1+ys;
   x2 := x1+xs*2;
   y2 := y1;
   while y2+ys < maxyg(output) do begin

      rrect(output, x1, y1, x2, y2, 10, 10);
      y1 := y1+ys;
      y2 := y2+ys+1

   end;

   { draw horizontal }
   x1 := 1+xs*4;
   y1 := 1+ys;
   x2 := x1;
   y2 := ys*4;
   while x2+xs < maxxg(output) do begin

      rrect(output, x1, y1, x2, y2, 10, 10);
      x1 := x1+xs;
      x2 := x2+xs+1

   end;

   { draw boxes }
   x1 := 1+xs*4;
   y1 := 1+ys*6;
   x2 := x1;
   y2 := y1;
   while x2 < maxxg(output) do begin

      rrect(output, x1, y1, x2, y2, 10, 10);
      x1 := x1+xs;
      x2 := x2+xs+1;
      y2 := y2+1

   end;
   prtcen(maxy(output), 'Rounded Rectangle Minimums Test');
   waitnext;

   { ******** Filled rounded rectangle test 1 ******** }

   tbinvis;
   r := 1;
   while r < 100 do begin

      clrscr;
      grid;
      if maxxg(output) > maxyg(output) then l := maxyg(output) div 2-chrsizy(output)
      else l := maxxg(output) div 2-chrsizy(output);
      x := maxxg(output) div 2; { find center }
      y := maxyg(output) div 2;
      c := black;
      writeln('r: ', r:1);
      while l >= 10 do begin

         fcolor(output, c);
         frrect(output, x-l, y-l, x+l, y+l, r, r);
         l := l-20;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      fcolor(output, black);
      prtcen(maxy(output), 'Filled rounded rectangle test 1');
      waitnext;
      r := r+10

   end;

   { ******** Filled rounded rectangle test 2 ******** }

   tbinvis;
   r := 1;
   while r < 100 do begin

      clrscr;
      grid;
      writeln('r: ', r:1);
      l := 10;
      x := 20;
      y := curyg(output);
      c := black;
      while y+l*2 < maxyg(output)-20 do begin

         while x+l*2 < maxxg(output)-20 do begin

            fcolor(output, c);
            frrect(output, x, y, x+l*2, y+l*2, r, r);
            x := x+l*2+20;
            l := l+5;
            if c < magenta then c := succ(c) else c := black;
            if c = white then c := succ(c)

         end;
         x := 10;
         y := y+l*2+10

      end;
      fcolor(output, black);
      tbinvis;
      prtcen(maxy(output), 'Filled rounded rectangle test 2');
      waitnext;
      r := r+10

   end;

   { ******** Filled rounded rectangle minimums test ******** }

   clrscr;
   xs := maxxg(output) div 20;
   ys := maxyg(output) div 20;

   { paint the grid }
   fcolor(output, cyan);
   x1 := 1;
   while x1 < maxxg(output) do begin

      line(output, x1, 1, x1, maxyg(output));
      x1 := x1+xs

   end;
   y1 := 1;
   while y1 < maxyg(output) do begin

      line(output, 1, y1, maxxg(output), y1);
      y1 := y1+ys

   end;
   fcolor(output, black);

   { draw vertical }
   x1 := 1+xs;
   y1 := 1+ys;
   x2 := x1+xs*2;
   y2 := y1;
   while y2+ys < maxyg(output) do begin

      frrect(output, x1, y1, x2, y2, 10, 10);
      y1 := y1+ys;
      y2 := y2+ys+1

   end;

   { draw horizontal }
   x1 := 1+xs*4;
   y1 := 1+ys;
   x2 := x1;
   y2 := ys*4;
   while x2+xs < maxxg(output) do begin

      frrect(output, x1, y1, x2, y2, 10, 10);
      x1 := x1+xs;
      x2 := x2+xs+1

   end;

   { draw boxes }
   x1 := 1+xs*4;
   y1 := 1+ys*6;
   x2 := x1;
   y2 := y1;
   while x2 < maxxg(output) do begin

      frrect(output, x1, y1, x2, y2, 10, 10);
      x1 := x1+xs;
      x2 := x2+xs+1;
      y2 := y2+1

   end;
   prtcen(maxy(output), 'Filled Rectangle Minimums Test');
   waitnext;

   { ******** Ellipse test ******** }

   tbinvis;
   w := 1;
   while w < 10 do begin

      clrscr;
      grid;
      lx := maxxg(output) div 2-10;
      lx := lx-lx mod 10;
      ly := maxyg(output) div 2-10-chrsizy(output);
      ly := ly-ly mod 10;
      x := maxxg(output) div 2; { find center }
      y := maxyg(output) div 2;
      x := x-x mod 10;
      y := y-y mod 10;
      c := black;
      writeln('width: ', w:1);
      while (lx >= 10) and (ly >= 10) do begin

         fcolor(output, c);
         linewidth(output, w);
         ellipse(output, x-lx, y-ly, x+lx, y+ly);
         lx := lx-20;
         ly := ly-20;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      fcolor(output, black);
      prtcen(maxy(output), 'Ellipse test');
      waitnext;
      w := w+1

   end;
   linewidth(output, 1);

   { ******** Filled ellipse test 1 ******** }

   clrscr;
   grid;
   lx := maxxg(output) div 2-10;
   lx := lx-lx mod 10;
   ly := maxyg(output) div 2-10-chrsizy(output);
   ly := ly-ly mod 10;
   x := maxxg(output) div 2; { find center }
   y := maxyg(output) div 2;
   x := x-x mod 10;
   y := y-y mod 10;
   c := black;
   while (lx >= 10) and (ly >= 10) do begin

      fcolor(output, c);
      fellipse(output, x-lx, y-ly, x+lx, y+ly);
      lx := lx-20;
      ly := ly-20;
      if c < magenta then c := succ(c) else c := black;
      if c = white then c := succ(c)

   end;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled ellipse test 1');
   waitnext;

   { ******** Filled ellipse test 2 ******** }

   clrscr;
   grid;
   l := 10;
   x := 20;
   y := 20;
   c := black;
   while y+l*2 < maxyg(output)-20 do begin

      while x+l*2 < maxxg(output)-20 do begin

         fcolor(output, c);
         fellipse(output, x, y, x+l*2, y+l*2);
         x := x+l*2+20;
         l := l+5;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 10;
      y := y+l*2+10

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled ellipse test 2');
   waitnext;

   { ******************************* Arc test 1 ******************************** }

   tbinvis;
   w := 1;
   while w < 10 do begin

      clrscr;
      grid;
      a := 0;
      c := black;
      i := 10;
      write('Linewidth: ', w:1);
      while (i < maxxg(output) div 2) and
            (i < (maxyg(output)-chrsizy(output)) div 2) do begin

         a := 0;
         while a <= maxint-maxint div 10 do begin

            fcolor(output, c);
            linewidth(output, w);
            arc(output, i, i, maxxg(output)-i,
                maxyg(output)-chrsizy(output)-i, a, a+maxint div 10);
            a := a+maxint div 5;
            if c < magenta then c := succ(c) else c := black;
            if c = white then c := succ(c)

         end;
         i := i+20

      end;
      fcolor(output, black);
      prtcen(maxy(output), 'Arc test 1');
      waitnext;
      w := w+1

   end;

   { ************************ Arc test 2 ************************ }

   tbinvis;
   w := 1;
   xspace := maxxg(output) div 40;
   yspace := maxyg(output) div 40;
   while w < 10 do begin

      clrscr;
      grid;
      writeln('Linewidth: ', w:1);
      l := maxxg(output) div 40;
      x := xspace;
      y := curyg(output);
      c := black;
      aa := 0;
      ab := maxint div 360*90;
      while y+l*2 < maxyg(output)-yspace do begin

         while x+l*2 < maxxg(output)-xspace do begin

            fcolor(output, red);
            linewidth(output, 1);
            rect(output, x, y, x+l*2, y+l*2);
            fcolor(output, black);
            linewidth(output, w);
            arc(output, x, y, x+l*2, y+l*2, aa, ab);
            x := x+l*2+xspace;
            l := l+maxxg(output) div 60

         end;
         x := xspace;
         y := y+l*2+yspace

      end;
      tbinvis;
      prtcen(maxy(output), 'Arc test 2');
      waitnext;
      w := w+1

   end;

   { ************************ Arc test 3 ************************ }

   tbinvis;
   w := 1;
   xspace := maxxg(output) div 25;
   yspace := xspace;
   while w < 10 do begin

      clrscr;
      grid;
      writeln('Linewidth: ', w:1);
      l := xspace;
      x := xspace;
      y := curyg(output);
      c := black;
      aa := 0;
      ab := 10;
      while (y+l*2 < maxyg(output)-yspace) and (ab <= 360) do begin

         while (x+l*2 < maxxg(output)-xspace) and (ab <= 360) do begin

            fcolor(output, red);
            linewidth(output, 1);
            rect(output, x, y, x+l*2, y+l*2);
            fcolor(output, black);
            linewidth(output, w);
            arc(output, x, y, x+l*2, y+l*2, aa*degree, ab*degree);
            x := x+l*2+xspace;
            ab := ab+10

         end;
         x := xspace;
         y := y+l*2+yspace

      end;
      tbinvis;
      prtcen(maxy(output), 'Arc test 3');
      waitnext;
      w := w+1

   end;

   { ************************ Arc test 4 ************************ }

   tbinvis;
   w := 1;
   xspace := maxxg(output) div 25;
   yspace := xspace;
   while w < 10 do begin

      clrscr;
      grid;
      writeln('Linewidth: ', w:1);
      l := xspace;
      x := xspace;
      y := curyg(output);
      c := black;
      aa := 0;
      ab := 360;
      while (y+l*2 < maxyg(output)-yspace) and (aa < 360) do begin

         while (x+l*2 < maxxg(output)-xspace) and (aa < 360) do begin

            fcolor(output, red);
            linewidth(output, 1);
            rect(output, x, y, x+l*2, y+l*2);
            fcolor(output, black);
            linewidth(output, w);
            arc(output, x, y, x+l*2, y+l*2, aa*degree, ab*degree);
            x := x+l*2+xspace;
            aa := aa+10

         end;
         x := xspace;
         y := y+l*2+yspace

      end;
      tbinvis;
      prtcen(maxy(output), 'Arc test 4');
      waitnext;
      w := w+1

   end;

   { **************************** Filled arc test 1 **************************** }

   clrscr;
   grid;
   a := 0;
   c := black;
   a := 0;
   x := maxxg(output)-10;
   x := x-x mod 10;
   y := maxyg(output)-chrsizy(output)-10;
   y := y-y mod 10;
   while a <= maxint-maxint div 10 do begin

      fcolor(output, c);
      farc(output, 10, 10, x, y, a, a+maxint div 10);
      a := a+maxint div 5;
      if c < magenta then c := succ(c) else c := black;
      if c = white then c := succ(c)

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled arc test 1');
   waitnext;

   { ************************ filled arc test 2 ************************ }

   clrscr;
   xspace := maxxg(output) div 40;
   yspace := maxyg(output) div 40;
   grid;
   l := maxxg(output) div 50;
   x := xspace;
   y := yspace;
   c := black;
   aa := 0;
   ab := maxint div 360*90;
   while y+l*2 < maxyg(output)-yspace do begin

      while x+l*2 < maxxg(output)-xspace do begin

         fcolor(output, red);
         linewidth(output, 1);
         rect(output, x, y, x+l*2, y+l*2);
         fcolor(output, c);
         farc(output, x, y, x+l*2, y+l*2, aa, ab);
         x := x+l*2+xspace;
         l := l+maxxg(output) div 40;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := xspace;
      y := y+l*2+yspace

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled arc test 2');
   waitnext;

   { ************************ Filled arc test 3 ************************ }

   clrscr;
   xspace := maxxg(output) div 40;
   yspace := maxyg(output) div 40;
   grid;
   l := maxxg(output) div 21;
   x := xspace;
   y := yspace;
   c := black;
   aa := 0;
   ab := 10;
   while (y+l*2 < maxyg(output)-yspace) and (ab <= 360) do begin

      while (x+l*2 < maxxg(output)-xspace) and (ab <= 360) do begin

         fcolor(output, c);
         farc(output, x, y, x+l*2, y+l*2, aa*degree, ab*degree);
         x := x+l*2+xspace;
         ab := ab+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := xspace;
      y := y+l*2+yspace

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Arc test 3');
   waitnext;

   { ************************ Filled arc test 4 ************************ }

   clrscr;
   xspace := maxxg(output) div 40;
   yspace := maxyg(output) div 40;
   grid;
   l := maxxg(output) div 21;
   x := xspace;
   y := yspace;
   c := black;
   aa := 0;
   ab := 360;
   while (y+l*2 < maxyg(output)-yspace) and (aa < 360) do begin

      while (x+l*2 < maxxg(output)-xspace) and (aa < 360) do begin

         fcolor(output, c);
         farc(output, x, y, x+l*2, y+l*2, aa*degree, ab*degree);
         x := x+l*2+xspace;
         aa := aa+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := xspace;
      y := y+l*2+yspace

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Arc test 4');
   waitnext;

   { *************************** Filled chord test 1 *************************** }

   clrscr;
   grid;
   a := 0;
   c := black;
   a := 0;
   i := 8;
   x := maxxg(output)-10;
   x := x-x mod 10;
   y := maxyg(output)-chrsizy(output)-10;
   y := y-y mod 10;
   while a <= maxint-maxint div i do begin

      fcolor(output, c);
      fchord(output, 10, 10, x, y, a, a+maxint div i);
      a := a+maxint div (i div 2);
      if c < magenta then c := succ(c) else c := black;
      if c = white then c := succ(c)

   end;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled chord test 1');
   waitnext;

   { ************************ Filled chord test 2 ************************ }

   clrscr;
   xspace := maxxg(output) div 50;
   yspace := xspace;
   grid;
   l := maxxg(output) div 100;
   x := xspace;
   y := yspace;
   c := black;
   aa := 0;
   ab := maxint div 360*90;
   while y+l*2 < maxyg(output)-yspace do begin

      while x+l*2 < maxxg(output)-xspace do begin

         fcolor(output, c);
         fchord(output, x, y, x+l*2, y+l*2, aa, ab);
         x := x+l*2+xspace;
         l := l+maxxg(output) div 100;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := xspace;
      y := y+l*2+yspace

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled chord test 2');
   waitnext;

   { ************************ Filled chord test 3 ************************ }

   clrscr;
   xspace := maxxg(output) div 50;
   yspace := xspace;
   grid;
   l := maxxg(output) div 20;
   x := xspace;
   y := yspace;
   c := black;
   aa := 0;
   ab := 10;
   while (y+l*2 < maxyg(output)-yspace) and (ab <= 360) do begin

      while (x+l*2 < maxxg(output)-xspace) and (ab <= 360) do begin

         fcolor(output, c);
         fchord(output, x, y, x+l*2, y+l*2, aa*degree, ab*degree);
         x := x+l*2+xspace;
         ab := ab+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := xspace;
      y := y+l*2+yspace

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled chord test 3');
   waitnext;

   { ************************ Filled chord test 4 ************************ }

   clrscr;
   xspace := maxxg(output) div 50;
   yspace := xspace;
   grid;
   l := maxxg(output) div 20;
   x := xspace;
   y := yspace;
   c := black;
   aa := 0;
   ab := 360;
   while (y+l*2 < maxyg(output)-yspace) and (aa < 360) do begin

      while (x+l*2 < maxxg(output)-xspace) and (aa < 360) do begin

         fcolor(output, c);
         fchord(output, x, y, x+l*2, y+l*2, aa*degree, ab*degree);
         x := x+l*2+xspace;
         aa := aa+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := xspace;
      y := y+l*2+yspace

   end;
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled chord test 4');
   waitnext;

   { ************************** Filled triangle test 1 ************************* }

   clrscr;
   grid;
   tx1 := 10;
   ty1 := maxyg(output)-chrsizy(output)-10;
   ty1 := ty1-ty1 mod 10;
   tx2 := maxxg(output) div 2;
   ty2 := 10;
   tx3 := maxxg(output)-10;
   tx3 := tx3-tx3 mod 10;
   ty3 := maxyg(output)-chrsizy(output)-10;
   ty3 := ty3-ty3 mod 10;
   c := black;
   i := 40;
   while (tx1 <= tx3-10) and (ty2 <= ty3-10) do begin

      fcolor(output, c);
      ftriangle(output, tx1, ty1, tx2, ty2, tx3, ty3);
      tx1 := tx1+i;
      ty1 := ty1-i div 2;
      ty2 := ty2+i;
      tx3 := tx3-i;
      ty3 := ty3-i div 2;
      if c < magenta then c := succ(c) else c := black;
      if c = white then c := succ(c)

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 1');
   waitnext;

   { ************************** Filled triangle test 2 ************************* }

   clrscr;
   grid;
   x := 20;
   y := 20;
   l := 20;
   while y < maxyg(output)-20-l do begin

      while (y < maxyg(output)-20-l) and (x < maxxg(output)-20-l) do begin

         fcolor(output, c);
         ftriangle(output, x, y+l, x+l div 2, y, x+l, y+l);
         x := x+l+20;
         l := l+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 20;
      y := y+l+20

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 2');
   waitnext;

   { ************************** Filled triangle test 3 ************************* }

   clrscr;
   grid;
   x := 20;
   y := 20;
   l := 20;
   while y < maxyg(output)-20-l do begin

      while (y < maxyg(output)-20-l) and (x < maxxg(output)-20-l) do begin

         fcolor(output, c);
         ftriangle(output, x, y+l, x, y, x+l, y+l);
         x := x+l+20;
         l := l+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 20;
      y := y+l+20

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 3');
   waitnext;

   { ************************** Filled triangle test 4 ************************* }

   clrscr;
   grid;
   x := 20;
   y := 20;
   l := 20;
   while y < maxyg(output)-20-l do begin

      while (y < maxyg(output)-20-l) and (x < maxxg(output)-20-l) do begin

         fcolor(output, c);
         ftriangle(output, x, y+l, x, y, x+l, y);
         x := x+l+20;
         l := l+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 20;
      y := y+l+20

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 4');
   waitnext;

   { ************************** Filled triangle test 5 ************************* }

   clrscr;
   grid;
   x := 20;
   y := 20;
   l := 20;
   while y < maxyg(output)-20-l do begin

      while (y < maxyg(output)-20-l) and (x < maxxg(output)-20-l) do begin

         fcolor(output, c);
         ftriangle(output, x+l div 2, y+l, x, y, x+l, y);
         x := x+l+20;
         l := l+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 20;
      y := y+l+20

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 5');
   waitnext;

   { ************************** Filled triangle test 6 ************************* }

   clrscr;
   grid;
   x := 20;
   y := 20;
   l := 20;
   c := black;
   while y < maxyg(output)-20-l do begin

      while (y < maxyg(output)-20-l) and (x < maxxg(output)-20-l) do begin

         fcolor(output, c);
         ftriangle(output, x+l, y+l, x, y, x+l, y);
         x := x+l+20;
         l := l+10;
         if c < magenta then c := succ(c) else c := black;
         if c = white then c := succ(c)

      end;
      x := 20;
      y := y+l+20

   end;
   fcolor(output, black);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 6');
   waitnext;

   { ************************** Filled triangle test 7 ************************* }

   clrscr;
   grid;
   c := black;
   fcolor(output, c);
   ftriangle(output, 50, 50, 50, 100, 200, 50);
   if c < magenta then c := succ(c) else c := black;
   if c = white then c := succ(c);
   fcolor(output, c);
   ftriangle(output, 50, 100, 300, 200, 200, 50);
   if c < magenta then c := succ(c) else c := black;
   if c = white then c := succ(c);
   fcolor(output, c);
   ftriangle(output, 200, 50, 300, 200, 350, 100);
   if c < magenta then c := succ(c) else c := black;
   if c = white then c := succ(c);
   fcolor(output, c);
   ftriangle(output, 350, 100, 400, 300, 300, 200);
   if c < magenta then c := succ(c) else c := black;
   if c = white then c := succ(c);
   tbinvis;
   fcolor(output, black);
   prtcen(maxy(output), 'Filled triangle test 7');
   waitnext;

   { ************************** Filled triangle test 8 ************************* }

   clrscr;
   grid;
   fcolor(output, black);
   ftriangle(output, 50, 50, 50, 100, 200, 50);
   ftriangle(output, 50, 100, 300, 200, 200, 50);
   ftriangle(output, 200, 50, 300, 200, 350, 100);
   ftriangle(output, 350, 100, 400, 300, 300, 200);
   tbinvis;
   prtcen(maxy(output), 'Filled triangle test 8');
   waitnext;

   { ******** Font sizing test ******** }

   clrscr;
   grid;
   fsiz := chrsizy(output); { save character size to restore }
   h := 10;
   auto(output, false);
   font(output, ftsign);
   c1 := black;
   c2 := blue;
   tbover;
   while curyg(output)+chrsizy(output) <= maxyg(output)-20 do begin

      fcolor(output, c1);
      bcolor(output, c2);
      fontsiz(output, h);
      writeln(chrsizy(output):1, ':', points(output):1:1, ': ', s2);
      h := h+5;
      if c1 < magenta then c1 := succ(c1) else c1 := black;
      if c1 = white then c1 := succ(c1);
      if c2 < magenta then c2 := succ(c2) else c2 := black;
      if c2 = white then c2 := succ(c2)

   end;
   fontsiz(output, fsiz); { restore font size }
   fcolor(output, black);
   bcolor(output, white);
   font(output, ftterm);
   tbinvis;
   prtcen(maxy(output), 'Font sizing test');
   waitnext;

   { ******** Font point sizing test ******** }

   clrscr;
   grid;
   fsiz := chrsizy(output); { save character size to restore }
   ps := 6.0;
   auto(output, false);
   font(output, ftsign);
   c1 := black;
   c2 := blue;
   tbover;
   while curyg(output)+chrsizy(output) <= maxyg(output)-20 do begin

      fcolor(output, c1);
      bcolor(output, c2);
      setpoints(output, ps);
      writeln(chrsizy(output):1, ':', points(output):1:1, ': ', s2);
      ps := ps+3.0;
      if c1 < magenta then c1 := succ(c1) else c1 := black;
      if c1 = white then c1 := succ(c1);
      if c2 < magenta then c2 := succ(c2) else c2 := black;
      if c2 = white then c2 := succ(c2)

   end;
   fontsiz(output, fsiz); { restore font size }
   fcolor(output, black);
   bcolor(output, white);
   font(output, ftterm);
   tbinvis;
   prtcen(maxy(output), 'Font point sizing test');
   waitnext;

   { ******** Font list test ******** }

   clrscr;
   grid;
   writeln('Number of fonts: ', fonts(output):1);
   writeln;
   { Iterate font codes 1..fonts() directly and skip only genuinely blank names
     (blank() tests right-padded strings, so leading-space names like
     " rst: rasa" are kept). Bounding the loop by the code count also keeps the
     index from ever running past the last font. }
   cnt := fonts(output);
   for i := 1 to cnt do begin

      fontnam(output, i, fns);
      if not blank(fns) then begin { defined font }

         writeln(i:1, ': ', fns:*);
         if cury(output) >= maxy(output) then begin { screen overflows }

            writeln('Press return to continue');
            waitnext;
            clrscr;
            grid

         end

      end

   end;
   writeln;
   writeln('List complete');
   waitnext;

   { ******** Font examples test ******** }

   clrscr;
   grid;
   auto(output, false);
   bcolor(output, cyan);
   tbover;
   cnt := fonts(output);
   for i := 1 to cnt do begin

      fontnam(output, i, fns);
      if not blank(fns) then begin { defined font }

         font(output, i);
         writeln(i:1, ': ', fns:*);
         if cury(output) >= maxy(output) then begin { screen overflows }

            font(output, ftterm);
            writeln('Press return to continue');
            waitnext;
            bcolor(output, white);
            clrscr;
            grid;
            bcolor(output, cyan)

         end

      end

   end;
   bcolor(output, white);
   font(output, ftterm);
   tbinvis;
   writeln;
   writeln('List complete');
   waitnext;

   { ******** Extended effects test ******** }

   clrscr;
   grid;
   auto(output, false);
   font(output, ftsign);
   condensed(output, 1);
   writeln('Condensed');
   condensed(output, 0);
   extended(output, 1);
   writeln('Extended');
   extended(output, 0);
   xlight(output, 1);
   writeln('Extra light');
   xlight(output, 0);
   light(output, 1);
   writeln('Light');
   light(output, 0);
   xbold(output, 1);
   writeln('Extra bold');
   xbold(output, 0);
   hollow(output, 1);
   writeln('Hollow');
   hollow(output, 0);
   raised(output, 1);
   writeln('Raised');
   raised(output, 0);
   font(output, ftterm);
   prtcen(maxy(output), 'Extended effects test');
   waitnext;

   { ******** Character sizes and positions test ******** }

   clrscr;
   grid;
   auto(output, false);
   fsiz := chrsizy(output); { save character size to restore }
   font(output, ftsign);
   fontsiz(output, maxyg(output) div 12);
   writeln('Size of test string: ', strsiz(output, s3):1);
   writeln;
   x := (maxxg(output) div 2)-(strsiz(output, s3) div 2);
   cursorg(output, x, curyg(output)); { go to centered }
   bcolor(output, cyan);
   tbover;
   writeln(s3);
   fcolor(output, white);
   frect(output, x, curyg(output), x+strsiz(output, s3)-1,
         curyg(output)+chrsizy(output)-1);
   fcolor(output, black);
   rect(output, x, curyg(output), x+strsiz(output, s3)-1,
        curyg(output)+chrsizy(output)-1);
   for i := 0 to strlen(s3)-1 do
      line(output, x+chrpos(output, s3, i), curyg(output),
           x+chrpos(output, s3, i),
           curyg(output)+chrsizy(output)-1);
   writeln;

   l := strsiz(output, s4); { get minimum sizing for string }
   justcenter(s4, l);
   justcenter(s4, l+40);
   justcenter(s4, l+80);

   fontsiz(output, fsiz); { restore font size }
   font(output, ftterm);
   tbinvis;
   prtcen(maxy(output), 'Character sizes and positions');
   waitnext;
   bcolor(output, white);

   { ******** Polar text lines test ******** }

   clrscr;
   grid;
   auto(output, false); { rotated text is incompatible with the text grid }
   x := maxxg(output) div 2; { window center }
   y := maxyg(output) div 2;
   l := chrsizx(output)*5; { start radius - 5 char widths from center }
   fcolor(output, black);
   tbover;
   a := 0;
   while a < 360 do begin

      { Endpoint of radial at angle a, radius l. }
      rectcord(a, l, tx1, ty1);
      { Rotate text so it reads OUTWARD along the radial. path uses
        the same compass convention as rectcord (0 = north, 90 = east),
        ratioed to maxint = 360 degrees. }
      path(output, a*degree);
      { Shift origin perpendicular to the drawing direction by half the
        character height, so the radial passes through the vertical
        center of the text (not the default top-left origin). }
      f := a*0.01745329; { degrees to radians (matches rectcord) }
      cursorg(output,
              x+tx1 - trunc(chrsizy(output)/2.0 * cos(f)),
              y-ty1 - trunc(chrsizy(output)/2.0 * sin(f)));
      write('this is a test string');
      a := a+10

   end;
   path(output, maxint div 4); { restore default (90 deg / east-reading) }
   tbinvis;
   prtcen(maxy(output), 'Polar text lines');
   waitnext;
   auto(output, true); { re-enable the text grid }

   { ******** Graphical tabbing test ******** }

   clrscr;
   grid;
   auto(output, false);
   font(output, ftterm);
   for i := 1 to 5 do begin

      for x := 1 to i do write(chr(9));
      writeln('Terminal tab: ', i:1)

   end;
   clrtab(output);
   for i := 1 to 5 do settabg(output, i*43);
   for i := 1 to 5 do begin

      for x := 1 to i do write(chr(9));
      writeln('Graphical tab number: ', i:1, ' position: ', i*43:1)

   end;
   restabg(output, 2*43);
   restabg(output, 4*43);
   writeln;
   writeln('After removing tabs ', 2*43:1, ' and ', 4*43:1);
   writeln;
   for i := 1 to 5 do begin

      for x := 1 to i do write(chr(9));
      writeln('Graphical tab number: ', i:1)

   end;
   prtcen(maxy(output), 'Graphical tabbing test');
   waitnext;

   { ************************** Picture draw test **************************** }

   clrscr;
   grid;
   maknam(fn, 'tests', 'mypic', '');
   loadpict(output, 1, fn);
   writeln('Picture size for 1: x: ', pictsizx(output, 1):1, ' y: ',
           pictsizy(output, 1):1);
   maknam(fn, 'tests', 'mypic1', 'bmp');
   loadpict(output, 2, fn);
   writeln('Picture size for 2: x: ', pictsizx(output, 2):1, ' y: ',
           pictsizy(output, 2):1);
   writeln;
   y := curyg(output);
   xspace := maxxg(output) div 20;
   xsize := maxxg(output) div 6;
   yspace := xspace;
   ysize := xsize;
   picture(output, 1, xspace, y, xspace+xsize, y+ysize);
   picture(output, 1, xspace+xsize, y+ysize, xspace+xsize*2, y+ysize*2);
   picture(output, 1, xspace, y+ysize*2, xspace+xsize, y+ysize*3);
   picture(output, 2, xspace+maxxg(output) div 2, y,
                      xspace+xsize+maxxg(output) div 2, y+ysize);
   picture(output, 2, xspace+xsize+maxxg(output) div 2, y+ysize,
                      xspace+xsize*2+maxxg(output) div 2, y+ysize+ysize div 2);
   picture(output, 2, xspace+maxxg(output) div 2, y+ysize*2,
                      xspace+xsize div 2+maxxg(output) div 2, y+ysize*3);
   delpict(output, 1);
   delpict(output, 2);
   prtcen(maxy(output), 'Picture draw test');
   waitnext;

   { ********************** Invisible foreground test ************************ }

   clrscr;
   grid;
   writeln;
   tbover;
   finvis(output);
   graphtest(1);
   tbinvis;
   fover(output);
   prtcen(maxy(output), 'Invisible foreground test');
   waitnext;
   fover(output);

   { ********************** Invisible background test ************************ }

   clrscr;
   grid;
   writeln;
   tbinvis;
   fover(output);
   graphtest(1);
   tbinvis;
   fover(output);
   prtcen(maxy(output), 'Invisible background test');
   waitnext;
   tbover;

   { ************************** Xor foreground test ************************** }

   clrscr;
   grid;
   writeln;
   tbover;
   fxor(output);
   graphtest(1);
   tbinvis;
   fover(output);
   prtcen(maxy(output), 'Xor foreground test');
   waitnext;
   fover(output);

   { ************************* Xor background test *************************** }

   clrscr;
   grid;
   writeln;
   bxor(output);
   fover(output);
   graphtest(1);
   tbinvis;
   fover(output);
   prtcen(maxy(output), 'Xor background test');
   waitnext;
   tbover;

   { ********************** Graphical scrolling test *********************** }

   clrscr;
   grid;
   tbinvis;
   prtcen(2, 'Use up, down, right && left keys to scroll by pixel');
   prtcen(3, 'Hit enter to continue');
   prtcen(4, 'Note that edges will clear to green as screen moves');
   prtcen(maxy(output), 'Graphical scrolling test');
   bcolor(output, green);
   { the user scrolls with the arrows, or the event file does: an automatic
     run goes through the loop only while the file has events for it, and
     captures a step for each }
   done := framenum < tstlo;
   if not done then if autorun then done := autoeventready = 0;
   while not done do begin

      autoevent(input, er);
      if er.etype = etup then scrollg(output, 0, -1);
      if er.etype = etdown then scrollg(output, 0, 1);
      if er.etype = etright then scrollg(output, 1, 0);
      if er.etype = etleft then scrollg(output, -1, 0);
      if er.etype = etterm then goto 99;
      if autorun then if autoeventstep <> 0 then frmstep;
      done := er.etype = etenter;
      if not done then if autorun then done := autoeventready = 0

   end;
   frmmark; { capture where the scrolling left it }
   frmnext;
   tbover;
   bcolor(output, white);

   { ********************** Graphical mouse movement test ***************** }

   clrscr;
   prtcen(2, 'Move the mouse around');
   prtcen(3, 'Hit Enter to continue');
   prtcen(maxy(output), 'Graphical mouse movement test');
   x := -1;
   y := -1;
   { the user moves the mouse, or the event file does: an automatic run
     goes through the loop only while the file has events for it, and
     captures a step for each }
   done := framenum < tstlo;
   if not done then if autorun then done := autoeventready = 0;
   while not done do begin

      autoevent(input, er);
      if er.etype = etmoumovg then begin

         { NO short-circuit: nest the position test }
         if x > 0 then if y > 0 then line(output, x, y, er.moupxg, er.moupyg);
         x := er.moupxg;
         y := er.moupyg

      end;
      if er.etype = etterm then goto 99;
      if autorun then if autoeventstep <> 0 then frmstep;
      done := er.etype = etenter;
      if not done then if autorun then done := autoeventready = 0

   end;
   frmmark; { capture what the mouse drew }
   frmnext;

   { ************************** Animation test ***************************** }

   squares;

   { ************************** View offset test ************************** }

   clrscr;
   auto(output, false); { turn off autoscroll }
   curvis(output, false); { turn off cursor }
   edge;
   { move the origin right and down }
   viewoffg(output, maxxg(output) div 2, maxyg(output) div 2);
   grid;
   fcolor(output, green);
   frect(output, 0, 0, 100, 100);
   cursorg(output, 1, -(maxyg(output) div 2));
   { reset origin }
   viewoffg(output, 0, 0);
   fcolor(output, black);
   prtcen(maxy(output), 'View offset test');
   { the C string ends in a newline: it counts in the centering, and is
     written }
   cursor(output, (maxx(output) div 2)-(39 div 2), 2);
   writeln('The 1,1 origin is now at screen center');
   waitnext;
   auto(output, true); { back to normal character }
   curvis(output, true); { turn on cursor }

   { ************************** View scale test ************************** }

   clrscr;
   auto(output, false);
   curvis(output, false); { turn off cursor }
   edge;
   viewscale(output, 0.5, 0.5);
   grid;
   fcolor(output, green);
   frect(output, 0, 0, 100, 100);
   fcolor(output, black);
   { reset origin and scale }
   viewscale(output, 1.0, 1.0);
   viewoffg(output, 0, 0);
   prtcen(2, 'Logical coordinates are now 1/2 size');
   prtcen(maxy(output), 'View scale test');
   waitnext;
   auto(output, true); { back to normal character }
   curvis(output, true); { turn on cursor }

   { ************************ Viewport scaling test ************************** }

   clrscr;
   auto(output, false);
   curvis(output, false); { turn off cursor }
   fsiz := chrsizy(output); { save default font size }
   font(output, ftsign);
   cx := maxxg(output) div 2; { center x }
   cy := maxyg(output) div 2; { center y }
   ww := maxxg(output);       { window width }
   wh := maxyg(output);       { window height }
   gs := 80;                  { gate size }
   vsx := 1.0; vsy := 1.0;
   vox := 0; voy := 0;
   done := false;
   { initial offset: center the drawing }
   vox := trunc(ww/2 - (cx-1) * vsx);
   voy := trunc(wh/2 - (cy-1) * vsy);
   viewoffg(output, vox, voy);
   while not done do begin
      clrscr;
      { draw boundary lines showing valid coordinate space }
      fcolor(output, cyan);
      line(output, 1, 1, maxxg(output), 1);
      line(output, 1, maxyg(output), maxxg(output), maxyg(output));
      line(output, 1, 1, 1, maxyg(output));
      line(output, maxxg(output), 1, maxxg(output), maxyg(output));
      { draw a simple CMOS inverter schematic }
      fcolor(output, black);
      { VDD and VSS rails }
      line(output, cx-gs*2, cy-gs*2, cx+gs*2, cy-gs*2); { VDD }
      line(output, cx-gs*2, cy+gs*2, cx+gs*2, cy+gs*2); { VSS }
      { PMOS: gate on left, source/drain vertical }
      rect(output, cx-gs div 2, cy-gs*3 div 2, cx+gs div 2, cy-gs div 2); { body }
      line(output, cx-gs, cy-gs, cx-gs div 2, cy-gs); { gate }
      line(output, cx, cy-gs*2, cx, cy-gs*3 div 2); { source to VDD }
      line(output, cx, cy-gs div 2, cx, cy); { drain to mid }
      { NMOS: gate on left, source/drain vertical }
      rect(output, cx-gs div 2, cy+gs div 2, cx+gs div 2, cy+gs*3 div 2); { body }
      line(output, cx-gs, cy+gs, cx-gs div 2, cy+gs); { gate }
      line(output, cx, cy+gs*3 div 2, cx, cy+gs*2); { source to VSS }
      line(output, cx, cy, cx, cy+gs div 2); { drain from mid }
      { input line }
      line(output, cx-gs*2, cy, cx-gs, cy);
      line(output, cx-gs, cy-gs, cx-gs, cy+gs);
      { output line }
      line(output, cx, cy, cx+gs*2, cy);
      { output dot }
      fellipse(output, cx+gs div 4-5, cy-5, cx+gs div 4+5, cy+5);
      { labels }
      fontsiz(output, 20);
      cursorg(output, cx-gs div 4, cy-gs*2-5);
      write('VDD');
      cursorg(output, cx-gs div 4, cy+gs*2+20);
      write('VSS');
      cursorg(output, cx-gs*2-30, cy+6);
      write('IN');
      cursorg(output, cx+gs*2+5, cy+6);
      write('OUT');
      { status at top, caption at bottom - draw at identity scale
        so UI text stays the same physical size regardless of zoom }
      viewscale(output, 1.0, 1.0);
      viewoffg(output, 0, 0);
      fontsiz(output, fsiz);
      font(output, ftterm);
      { the status line, centered on line 2: C formats it to a buffer
        and centers that, here its length is found from its parts }
      stl := 3+reallen(vsx)+4+reallen(vsy)+5+intlen(vox)+1+intlen(voy)+50;
      cursor(output, (maxx(output) div 2)-(stl div 2), 2);
      write('Sx:', vsx:1:2, ' Sy:', vsy:1:2, ' Off:', vox:1, ',', voy:1,
            ' PgUp/Dn=zoom Arrows=pan Home/End=Yzoom Enter=next');
      prtcen(maxy(output), 'View drawing scale test');
      { restore the current scale for next redraw }
      viewscale(output, vsx, vsy);
      viewoffg(output, vox, voy);
      { wait for key: the user's, or the event file's; an automatic run
        goes on only while the file has one for it }
      if framenum < tstlo then done := true
      else if autorun then done := autoeventready = 0;
      if not done then begin

      repeat

         autoevent(input, er);
         { a line of the file has done its work: the view as redrawn
           after the key is a step }
         if autorun then if autoeventstep <> 0 then frmstep

      until (er.etype = etenter) or
         (er.etype = etterm) or (er.etype = etpagu) or
         (er.etype = etpagd) or (er.etype = etup) or
         (er.etype = etdown) or (er.etype = etleft) or
         (er.etype = etright) or (er.etype = ethomel) or
         (er.etype = etendl);
      if er.etype = etterm then goto 99
      else if er.etype = etenter then done := true
      else if er.etype = etpagu then begin
         vsx := vsx*1.25;
         vsy := vsy*1.25;
         viewscale(output, vsx, vsy);
         vox := trunc(ww/2 - (cx-1) * vsx);
         voy := trunc(wh/2 - (cy-1) * vsy);
         viewoffg(output, vox, voy)
      end
      else if er.etype = etpagd then begin
         vsx := vsx/1.25;
         vsy := vsy/1.25;
         if vsx < 0.01 then vsx := 0.01;
         if vsy < 0.01 then vsy := 0.01;
         viewscale(output, vsx, vsy);
         vox := trunc(ww/2 - (cx-1) * vsx);
         voy := trunc(wh/2 - (cy-1) * vsy);
         viewoffg(output, vox, voy)
      end
      else if er.etype = ethomel then begin
         vsy := vsy*1.25;
         viewscale(output, vsx, vsy);
         voy := trunc(wh/2 - (cy-1) * vsy);
         viewoffg(output, vox, voy)
      end
      else if er.etype = etendl then begin
         vsy := vsy/1.25;
         if vsy < 0.01 then vsy := 0.01;
         viewscale(output, vsx, vsy);
         voy := trunc(wh/2 - (cy-1) * vsy);
         viewoffg(output, vox, voy)
      end
      else if er.etype = etup then begin
         voy := voy-20;
         viewoffg(output, vox, voy)
      end
      else if er.etype = etdown then begin
         voy := voy+20;
         viewoffg(output, vox, voy)
      end
      else if er.etype = etleft then begin
         vox := vox-20;
         viewoffg(output, vox, voy)
      end
      else if er.etype = etright then begin
         vox := vox+20;
         viewoffg(output, vox, voy)
      end

      end
   end;
   { reset to identity: the label of the capture draws unscaled }
   viewscale(output, 1.0, 1.0);
   viewoffg(output, 0, 0);
   frmmark; { capture the view as left }
   frmnext;
   curvis(output, false); { turn off cursor }

   { ************************* Block copy tests ************************ }

   blockcopy;

   { ************************** Benchmarks **************************** }

   { the benchmarks report times, which are never the same twice, so an
     automatic run ends before them }
   if autorun then goto 99;

   98: { benchmarks }

   tbover;

   benchtest(linespeed, bnline1, 1);
   i := benchtab[bnline1].iter;
   s := benchtab[bnline1].time;
   writeln('Line speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per line ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(linespeed, bnline10, 10);
   i := benchtab[bnline10].iter;
   s := benchtab[bnline10].time;
   writeln('Line speed for width: 10, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per line ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(rectspeed, bnrect1, 1);
   i := benchtab[bnrect1].iter;
   s := benchtab[bnrect1].time;
   writeln('Rectangle speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per rectangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(rectspeed, bnrect10, 10);
   i := benchtab[bnrect10].iter;
   s := benchtab[bnrect10].time;
   writeln('Rectangle speed for width: 10, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per rectangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(rrectspeed, bnrrect1, 1);
   i := benchtab[bnrrect1].iter;
   s := benchtab[bnrrect1].time;
   writeln('Rounded rectangle speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per rounded rectangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(rrectspeed, bnrrect10, 10);
   i := benchtab[bnrrect10].iter;
   s := benchtab[bnrrect10].time;
   writeln('Rounded rectangle speed for width: 10, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per rounded rectangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(frectspeed, bnfrect, 1);
   i := benchtab[bnfrect].iter;
   s := benchtab[bnfrect].time;
   writeln('Filled rectangle speed, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per filled rectangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(frrectspeed, bnfrrect, 1);
   i := benchtab[bnfrrect].iter;
   s := benchtab[bnfrrect].time;
   writeln('Filled rounded rectangle speed, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per filled rounded rectangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(ellipsespeed, bnellipse1, 1);
   i := benchtab[bnellipse1].iter;
   s := benchtab[bnellipse1].time;
   writeln('Ellipse speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per ellipse ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(ellipsespeed, bnellipse10, 10);
   i := benchtab[bnellipse10].iter;
   s := benchtab[bnellipse10].time;
   writeln('Ellipse speed for width: 10, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per ellipse ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(fellipsespeed, bnfellipse, 1);
   i := benchtab[bnfellipse].iter;
   s := benchtab[bnfellipse].time;
   writeln('Filled ellipse speed, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per filled ellipse ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(arcspeed, bnarc1, 1);
   i := benchtab[bnarc1].iter;
   s := benchtab[bnarc1].time;
   writeln('Arc speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per arc ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(arcspeed, bnarc10, 1);
   i := benchtab[bnarc10].iter;
   s := benchtab[bnarc10].time;
   writeln('Arc speed for width: 10, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per arc ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(farcspeed, bnfarc, 1);
   i := benchtab[bnfarc].iter;
   s := benchtab[bnfarc].time;
   writeln('Filled arc speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per filled arc ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(fchordspeed, bnfchord, 1);
   i := benchtab[bnfchord].iter;
   s := benchtab[bnfchord].time;
   writeln('Filled chord speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per filled chord ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(ftrianglespeed, bnftriangle, 1);
   i := benchtab[bnftriangle].iter;
   s := benchtab[bnftriangle].time;
   writeln('Filled triangle speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per filled triangle ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   tbover;
   fover(output);
   benchtest(ftextspeed, bntext, 1);
   i := benchtab[bntext].iter;
   s := benchtab[bntext].time;
   home(output);
   writeln('Text speed, with overwrite, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per write ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   tbinvis;
   fover(output);
   benchtest(ftextspeed, bntextbi, 1);
   i := benchtab[bntextbi].iter;
   s := benchtab[bntextbi].time;
   home(output);
   tbover;
   writeln('Text speed, invisible background, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per write ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(fpictspeed, bnpict, 1);
   i := benchtab[bnpict].iter;
   s := benchtab[bnpict].time;
   writeln('Picture draw speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per picture ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   benchtest(fpictnsspeed, bnpictns, 1);
   i := benchtab[bnpictns].iter;
   s := benchtab[bnpictns].time;
   writeln('No scale picture draw speed for width: 1, ', i:1, ' iterations ', s*0.0001:1:6, ' seconds');
   writeln('Seconds per picture ', s*0.0001/i:1:6);
   if chkbrk then; { check user break }

   { output table }

   writeln(error);
   writeln(error, 'Benchmark table');
   writeln(error);
   writeln(error, 'Type                        Seconds   Per fig');
   writeln(error, '--------------------------------------------------');
   for bi := bnline1 to bnpictns do begin

      case bi of { benchmark type }

         bnline1:     write(error, 'line width 1                ');
         bnline10:    write(error, 'line width 10               ');
         bnrect1:     write(error, 'rectangle width 1           ');
         bnrect10:    write(error, 'rectangle width 10          ');
         bnrrect1:    write(error, 'rounded rectangle width 1   ');
         bnrrect10:   write(error, 'rounded rectangle width 10  ');
         bnfrect:     write(error, 'filled rectangle            ');
         bnfrrect:    write(error, 'filled rounded rectangle    ');
         bnellipse1:  write(error, 'ellipse width 1             ');
         bnellipse10: write(error, 'ellipse width 10            ');
         bnfellipse:  write(error, 'filled ellipse              ');
         bnarc1:      write(error, 'arc width 1                 ');
         bnarc10:     write(error, 'arc width 10                ');
         bnfarc:      write(error, 'filled arc                  ');
         bnfchord:    write(error, 'filled chord                ');
         bnftriangle: write(error, 'filled triangle             ');
         bntext:      write(error, 'text                        ');
         bntextbi:    write(error, 'background invisible text   ');
         bnpict:      write(error, 'Picture draw                ');
         bnpictns:    write(error, 'No scaling picture draw     ')

      end;
      write(error, benchtab[bi].time*0.0001:6:2, '    ');
      writeln(error, benchtab[bi].time*0.0001/benchtab[bi].iter:1:6)

   end;

   99: ; { terminate }

   clrscr;
   auto(output, false);
   font(output, ftsign);
   fontsiz(output, 50);
   prtceng(maxy(output) div 2, 'Test complete')

end.
