{******************************************************************************
*                                                                             *
*              WINDOW MANAGEMENT TEST PROGRAM, CHARACTER MODE                 *
*                                                                             *
*                    Copyright (C) 2005 Scott A. Moore                        *
*                                                                             *
* Tests text windows management calls. The root window serves as the          *
* desktop: all testing is applied to a child window, a standard 80x25         *
* terminal surface, the way the graphical form of this test applies to a      *
* program window on the desktop. Tests that create child windows make them    *
* children of the test window, a child of a child. Maximize the root window   *
* to give the test room to work.                                              *
*                                                                             *
* It is the Pascaline equivalent of the Ami window_testc.c reference test.    *
*                                                                             *
* Usage:                                                                      *
*                                                                             *
*     window_testc [auto [file]] [first [last]]                               *
*                                                                             *
*     auto   Walks every screen with no input and exits after them: the       *
*            regression mode. A following non-numeric argument names the      *
*            file the screens are captured to.                                *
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
* The C original holds the window under test in a FILE*, tw, which is         *
* pointed at stdout while the test window is down for a phase run on the      *
* root window. A Pascaline file variable cannot alias another, so here the    *
* test window is the file twin, and the flag onroot says tw stands for the    *
* root (output) instead.                                                      *
*                                                                             *
******************************************************************************}

program window_testc(input, output, command);

uses windowc,
     services,
     strings,
     tcapture;

label 99; { terminate }

const

   { standard menu ids (from amitk/include/terminalw.h: AMI_SMNEW..AMI_SMMAX) }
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

   { Window-size round-trip tolerance, in character cells }
   siztolc = 1;

   { "window_testc auto" walks every screen with no input at all, capturing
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

   twin:           text;    { the window under test }
   onroot:         boolean; { the test window is down: tw is the root }
   win2:           text;
   win3:           text;
   win4:           text;
   nilwin:         text;    { never opened, stands in for C NULL parent }
   x, x2, y, y2:   integer;
   ox, oy:         integer; { original size of window }
   fb:             boolean; { front/back flipper }
   er:             evtrec;
   mp:             menuptr; { menu pointer }
   ml:             menuptr; { menu list }
   framenum:       integer;
   tstlo:          integer; { first frame in the selected range }
   tsthi:          integer; { last frame, 0 for no limit }
   autorun:        boolean; { walk every screen with no input }
   autowin:        integer; { the window an automatic return comes from }
   sm:             menuptr; { submenu list }
   sred:           integer; { state variables }
   sgreen:         integer;
   sblue:          integer;
   mincnt:         integer; { minimize counter }
   maxcnt:         integer; { maximize counter }
   nrmcnt:         integer; { normalize counter }
   xs, ys:         integer;
   t, et:          integer;
   c1, c2, c3:     color;
   stepnum:        integer; { the step within the frame being drawn }
   cx, cy:         integer; { the cover window's size }

{ ************************************************************************

   Helper routines

   ************************************************************************ }

{ let the screen settle: pump events until the settle timer matures }

procedure autosettle;

var er:   evtrec;
    done: boolean;

begin

   timer(output, autotim, autosetl, false);
   done := false;
   repeat

      event(input, er);
      if er.etype = etterm then goto 99;
      if er.etype = ettim then done := er.timnum = autotim

   until done

end;

{ Every wait for the user comes through here. An automatic run lets the
  screen settle and answers with the return the screen was waiting for,
  from the window the test is on. Before the selected range every wait
  answers at once. }

procedure nextevt(var er: evtrec);

begin

   if framenum < tstlo then begin

      er.etype := etenter;
      er.winid := autowin

   end else if autorun then begin

      autosettle;
      er.etype := etenter;
      er.winid := autowin

   end else event(input, er)

end;

{ set the title of the window under test }

procedure twtitle(view s: string);

begin

   if onroot then title(output, s) else title(twin, s)

end;

{ A step of an animation, in an automatic run: the number of the frame
  being drawn and the step within it as a fraction, frame 18.1, 18.2 and
  so on, stamped into the title as the frame mark is, so the frame count
  and the frame range a run selects are untouched; then the capture. The
  frame's own mark ends the run of steps. Outside the selected range
  nothing is captured. }

procedure frmstep;

var ts: pstring; { title string }

begin

   if (framenum+1 >= tstlo) and ((tsthi = 0) or (framenum+1 <= tsthi)) then
      begin

      stepnum := stepnum+1;
      openstring;
      ts := cat('window_test: frame ', ints(framenum+1));
      ts := cat(ts, '.');
      ts := cat(ts, ints(stepnum));
      twtitle(ts^);
      closestring;
      autosettle; { let the screen settle before the capture }
      capture

   end

end;

{ wait return to be pressed, or handle terminate }

procedure waitnextt(keeptitle: boolean);

var er: evtrec;  { event record }
    ts: pstring; { title string }

begin

   framenum := framenum+1;
   stepnum := 0; { the next frame's steps count from one }
   if (tsthi <> 0) and (framenum > tsthi) then goto 99;
   if framenum >= tstlo then begin { in the range }

      { Stamp the frame number into the title bar, unless the caller is
        testing title itself: keeptitle preserves the title under test
        instead of clobbering it. }
      if not keeptitle then begin

         openstring;
         ts := cat('window_test: frame ', ints(framenum));
         twtitle(ts^);
         closestring

      end;
      if autorun then autosettle; { let the screen settle before the capture }
      capture;
      if not autorun then begin { the capture was the point otherwise: pass }

         repeat event(input, er)
         until (er.etype = etenter) or (er.etype = etterm);
         if er.etype = etterm then goto 99

      end

   end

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
         writeln(twin, 'Window: ', er.winid:1, ' char: ', er.echar)

   until (er.etype = etenter) or (er.etype = etterm);
   if er.etype = etterm then goto 99

end;

{ print centered string }

procedure prtcen(var f: text; y: integer; view s: string);

begin

   cursor(f, (maxx(f) div 2)-(max(s) div 2), y);
   write(f, s)

end;

{ wait time in 100 microseconds }

procedure waittime(t: integer);

var er: evtrec;

begin

   if onroot then timer(output, 1, t, false) else timer(twin, 1, t, false);
   repeat event(input, er)
   until (er.etype = ettim) or (er.etype = etterm);
   if er.etype = etterm then goto 99;
   { an automatic run captures the step: the resizes are judged on every
     step and not on their last screen alone }
   if autorun then frmstep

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

{ display frame test }

{ Box a window in characters. The graphical form of this test rules a
  rectangle and its diagonals; on a character surface the box alone
  carries the same meaning, which is that the window is the size and in
  the place the test asked for. }

procedure charbox(var f: text; x, y: integer);

var i: integer;

begin

   { Auto off: the box includes the bottom right corner cell, and with
     auto on writing it scrolls the window, shifting the box just drawn. }
   auto(f, false);
   cursor(f, 1, 1);
   for i := 1 to x do write(f, '-');
   cursor(f, 1, y);
   for i := 1 to x do write(f, '-');
   for i := 1 to y do begin cursor(f, 1, i); write(f, '|') end;
   for i := 1 to y do begin cursor(f, x, i); write(f, '|') end

end;

procedure frameinside(view s: string; x, y: integer);

var i: integer;

begin

   { draw the frame as a box of characters, with the corners joined, which
     is the character surface equivalent of the ruled rectangle and
     diagonals the graphical form draws }
   page(twin);
   auto(twin, false); { the box includes the bottom right corner cell }
   cursor(twin, 1, 1);
   for i := 1 to x do write(twin, '-');
   cursor(twin, 1, y);
   for i := 1 to x do write(twin, '-');
   for i := 1 to y do begin cursor(twin, 1, i); write(twin, '|') end;
   for i := 1 to y do begin cursor(twin, x, i); write(twin, '|') end;
   prtcen(twin, y div 2, s)

end;

procedure frametest(view s: string);

var er:   evtrec;
    x, y: integer;

begin

   x := maxx(twin); { set size }
   y := maxy(twin);
   frameinside(s, x, y);
   repeat

      nextevt(er); { get next event }
      if er.etype = etredraw then frameinside(s, x, y);
      if er.etype = etresize then begin

         { Save the new dimensions, even if not required. This way we must
           get a resize notification for this test to work. }
         x := maxx(twin);
         y := maxy(twin)

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter

end;

{ Fit the test window to its 80 by 25 buffer with the menu bar on or off.
  The bar takes a row from the client, so a window sized for the buffer
  alone shows scroll bars once the menu is up. The root is frameless and
  follows the terminal, so it is left as it is. }

procedure menufit(var w: text; mon: boolean);

var x, y: integer;

begin

   if not onroot then begin

      if mon then winclient(w, 80, 25, x, y, [wmframe, wmsize, wmsysbar, wmmenu])
      else winclient(w, 80, 25, x, y, [wmframe, wmsize, wmsysbar]);
      setsiz(w, x, y)

   end

end;

{ Run the sample menu on the given window: install it, exercise it until
  return is hit, then remove it. Used on the root window and then on the
  test window; the menu list ml must be built by the caller. }

procedure samplemenu(var w: text);

var er: evtrec;

begin

   auto(w, true);
   menufit(w, true); { the client keeps the buffer under the menu }
   menu(w, ml);
   menuena(w, 3, woff); { disable "Walk" }
   menusel(w, 5, won); { turn on "slow" }
   menusel(w, 8, won); { turn on "red" }

   home(w);
   writeln(w, 'Use sample menu above');
   writeln(w, '''Walk'' is disabled');
   writeln(w, '''Sublist'' is a dropdown');
   writeln(w, '''slow'', ''medium'' and ''fast'' are a one/of list');
   writeln(w, '''red'', ''green'' and ''blue'' are on/off');
   writeln(w, 'There should be a bar between slow-medium-fast groups and');
   writeln(w, 'red-green-blue groups.');
   sred := won; { set states }
   sgreen := woff;
   sblue := woff;
   repeat

      nextevt(er);
      if er.etype = etterm then goto 99;
      if er.etype = etmenus then begin

         write(w, 'Menu select: ');
         case er.menuid of

            1:  writeln(w, 'Say hello');
            2:  writeln(w, 'Bark');
            3:  writeln(w, 'Walk');
            4:  writeln(w, 'Sublist');
            5:  begin writeln(w, 'slow'); menusel(w, 5, won) end;
            6:  begin writeln(w, 'medium'); menusel(w, 6, won) end;
            7:  begin writeln(w, 'fast'); menusel(w, 7, won) end;
            8:  begin writeln(w, 'red'); sred := 1-sred;
                      menusel(w, 8, sred) end;
            9:  begin writeln(w, 'green'); sgreen := 1-sgreen;
                      menusel(w, 9, sgreen) end;
            10: begin writeln(w, 'blue'); sblue := 1-sblue;
                      menusel(w, 10, sblue) end
            else

         end

      end

   until (er.etype = etenter) or (er.etype = etterm);
   menu(w, nil);
   menufit(w, false) { back to the window the buffer alone needs }

end;

{ Run the standard menu on the given window: build it with the program's
  own entries appended, exercise it until return is hit, then remove it.
  Uses its own menu list, leaving the sample menu list intact. }

procedure stdmenutest(var w: text);

var er:  evtrec;
    lml: menuptr; { this test's own menu list }
    lmp: menuptr;

begin

   page(w);
   auto(w, true);
   lml := nil; { clear menu list }
   newmenu(lmp, false, false, false, smone, 'one');
   appendmenu(lml, lmp);
   newmenu(lmp, true, false, true, smtwo, 'two');
   appendmenu(lml, lmp);
   newmenu(lmp, false, false, false, smthree, 'three');
   appendmenu(lml, lmp);
   stdmenu(bitm(smnew)+bitm(smopen)+bitm(smclose)+
           bitm(smsave)+bitm(smsaveas)+bitm(smpageset)+
           bitm(smprint)+bitm(smexit)+bitm(smundo)+
           bitm(smcut)+bitm(smpaste)+bitm(smdelete)+
           bitm(smfind)+bitm(smfindnext)+bitm(smreplace)+
           bitm(smgoto)+bitm(smselectall)+bitm(smnewwindow)+
           bitm(smtilehoriz)+bitm(smtilevert)+bitm(smcascade)+
           bitm(smcloseall)+bitm(smhelptopic)+bitm(smabout),
           lmp, lml);
   menufit(w, true); { the client keeps the buffer under the menu }
   menu(w, lmp);
   writeln(w, 'Standard menu appears above');
   writeln(w, 'Check our ''one'', ''two'', ''three'' buttons are in the program');
   writeln(w, 'defined position');
   repeat

      nextevt(er);
      if er.etype = etterm then goto 99;
      if er.etype = etmenus then begin

         write(w, 'Menu select: ');
         case er.menuid of

            smnew:       writeln(w, 'new');
            smopen:      writeln(w, 'open');
            smclose:     writeln(w, 'close');
            smsave:      writeln(w, 'save');
            smsaveas:    writeln(w, 'saveas');
            smpageset:   writeln(w, 'pageset');
            smprint:     writeln(w, 'print');
            smexit:      writeln(w, 'exit');
            smundo:      writeln(w, 'undo');
            smcut:       writeln(w, 'cut');
            smpaste:     writeln(w, 'paste');
            smdelete:    writeln(w, 'delete');
            smfind:      writeln(w, 'find');
            smfindnext:  writeln(w, 'findnext');
            smreplace:   writeln(w, 'replace');
            smgoto:      writeln(w, 'goto');
            smselectall: writeln(w, 'selectall');
            smnewwindow: writeln(w, 'newwindow');
            smtilehoriz: writeln(w, 'tilehoriz');
            smtilevert:  writeln(w, 'tilevert');
            smcascade:   writeln(w, 'cascade');
            smcloseall:  writeln(w, 'closeall');
            smhelptopic: writeln(w, 'helptopic');
            smabout:     writeln(w, 'about');
            smone:       writeln(w, 'one');
            smtwo:       writeln(w, 'two');
            smthree:     writeln(w, 'three')
            else

         end

      end

   until (er.etype = etenter) or (er.etype = etterm);
   menu(w, nil);
   menufit(w, false) { back to the window the buffer alone needs }

end;

{ Take the test window down for a phase run on the root window; status
  output and the waits target the root while it is down. }

procedure suspendtestwin;

begin

   close(twin);
   onroot := true; { status and waits go to the root }
   auto(output, true);
   page(output)

end;

{ Restore the desktop banner and bring the test window back. }

procedure resumetestwin;

var x, y: integer;

begin

   auto(output, false);
   page(output);
   writeln(output, 'Character mode window management test -- this window is the desktop');
   openwin(input, twin, output, 2);
   onroot := false;
   winclient(twin, 80, 25, x, y, [wmframe, wmsize, wmsysbar]);
   setsiz(twin, x, y);
   setpos(twin, 2, 2);
   sizbuf(twin, 80, 25);
   auto(twin, false);
   curvis(twin, false)

end;

{ set window and client size

  given a window size, sets the window to that size, then sets the buffer size
  to be the net resulting client size. }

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
   { A window shrunk below its decorations, as when the terminal is
     dragged down below the stacking tests' children, has no client at
     all. The buffer still needs a cell: a buffer of no size is an
     error, not a window with nothing to show. }
   if x < 1 then x := 1;
   if y < 1 then y := 1;
   sizbuf(f, x, y) { the buffer is the client }

end;

{ Run the child windows test with children of the given parent. }

procedure childtest(var par: text);

begin

   page(par);
   prtcen(par, maxy(par), 'Child windows test character');
   { 22 wide: the frame takes two columns, and "I am child window N" is
     nineteen; at 20 the label wrapped its digit onto the next line }
   openwin(input, win2, par, 3);
   curvis(win2, false);
   setpos(win2, 1, 10);
   setsize(win2, 22, 10);
   openwin(input, win3, par, 4);
   curvis(win3, false);
   setpos(win3, 23, 10);
   setsize(win3, 22, 10);
   openwin(input, win4, par, 5);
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
   home(par);
   writeln(par, 'There should be 3 labeled child windows below, with frames   ');
   writeln(par, '(the system may not implement frames on child windows)      ');
   waitnext;
   frame(win2, woff);
   frame(win3, woff);
   frame(win4, woff);
   home(par);
   writeln(par, 'There should be 3 labeled child windows below, without frames');
   writeln(par, '                                                            ');
   waitnext;
   close(win2);
   close(win3);
   close(win4);
   home(par);
   autowin := 2;
   writeln(par, 'Child windows should all be closed                           ');
   waitnext

end;

{ Run the independent child windows test with children of the given
  parent; parid is the parent's window id, whose return ends the test. }

procedure childindtest(var par: text; parid: integer);

var done: boolean;

begin

   curvis(par, true);
   page(par);
   prtcen(par, maxy(par), 'Child windows independent test character');
   openwin(input, win2, par, 3);
   setpos(win2, 11, 10);
   setsize(win2, 30, 10);
   openwin(input, win3, par, 4);
   setpos(win3, 41, 10);
   setsize(win3, 30, 10);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   home(par);
   writeln(par, 'There should be 2 labeled child windows below, with frames   ');
   writeln(par, '(the system may not implement frames on child windows)       ');
   writeln(par, 'Test focus can be moved between windows, including the main  ');
   writeln(par, 'window. Test windows can be minimized and maximized          ');
   writeln(par, '(if framed), test entering characters to windows.            ');
   autowin := parid; { an automatic return comes from the parent }
   repeat

      nextevt(er); { get next event }
      if er.etype = etchar then begin

         if er.winid = 3 then write(win2, er.echar)
         else if er.winid = 4 then write(win3, er.echar)

      end else if er.etype = etenter then begin

         { translate the crs so we can test scrolling }
         if er.winid = 3 then writeln(win2)
         else if er.winid = 4 then writeln(win3)

      end else if er.etype = etresize then begin

         { buffer following: the child's buffer takes the size of its
           client as the user resizes it, so that wrap and scroll can
           be tried at any size. The resize clears the buffer, and the
           label is written again. }
         if er.winid = 3 then begin

            sizbuf(win2, er.rszx, er.rszy);
            page(win2);
            writeln(win2, 'I am child window 1')

         end else if er.winid = 4 then begin

            sizbuf(win3, er.rszx, er.rszy);
            page(win3);
            writeln(win3, 'I am child window 2')

         end

      end else if er.etype = etterm then begin

         { only take terminations from the desktop or the parent }
         if (er.winid = 1) or (er.winid = parid) then goto 99

      end;
      { terminate on cr to the parent window only }
      done := false;
      if er.etype = etenter then done := er.winid = parid

   until done;
   close(win2);
   close(win3);
   home(par);
   autowin := 2;
   writeln(par, 'Child windows should all be closed                           ');
   writeln(par, '                                                             ');
   writeln(par, '                                                             ');
   writeln(par, '                                                             ');
   writeln(par, '                                                             ');
   curvis(par, false);
   waitnext

end;

{ Child windows stacking test: three overlapped children of the given
  parent, reordered with back and front. }

procedure childstacktest(var par: text);

procedure place(var w: text; i: integer);

begin

   curvis(w, false);
   setpos(w, 5+10*i, 6+3*i);
   setsize(w, 20, 10) { the buffer is the client }

end;

begin

   page(par);
   prtcen(par, maxy(par), 'Child windows stacking test character');
   openwin(input, win2, par, 3);
   openwin(input, win3, par, 4);
   openwin(input, win4, par, 5);
   place(win2, 0);
   place(win3, 1);
   place(win4, 2);
   bcolor(win2, cyan);
   page(win2);
   writeln(win2, 'I am child window 1');
   bcolor(win3, yellow);
   page(win3);
   writeln(win3, 'I am child window 2');
   bcolor(win4, magenta);
   page(win4);
   writeln(win4, 'I am child window 3');
   home(par);
   writeln(par, 'There should be 3 labeled child windows below, overlapped,  ');
   writeln(par, 'with child 1 on the bottom, child 2 middle, and child 3 top.');
   waitnext;
   back(win2);
   back(win3);
   back(win4);
   home(par);
   writeln(par, 'Now the windows are reordered, with child 1 on top, child 2 ');
   writeln(par, 'below that, and child 3 on the bottom.                      ');
   waitnext;
   front(win2);
   front(win3);
   front(win4);
   home(par);
   writeln(par, 'Now the windows are reordered, with child 3 on top, child 2 ');
   writeln(par, 'below that, and child 1 on the bottom.                      ');
   waitnext;
   close(win2);
   close(win3);
   close(win4);
   page(par);
   writeln(par, 'Child windows should all be closed                          ');
   waitnext

end;

{ Child windows stacking resize test: three stacked children over the
  unbuffered parent, moved and resized by hand to exercise the repaint
  speed. Variant 1 gives the children full buffers; variant 2 gives them
  a one line buffer, the rest of each face being background fill. }

procedure childstackrsz(var par: text; parid: integer; variant: integer);

var mx, my, xs, ys: integer;
    er:             evtrec;

procedure place(var w: text; i: integer);

begin

   curvis(w, false);
   setpos(w, xs*i, ys*i);
   if variant = 1 then setsize(w, mx-xs*4, my-ys*4) { buffer is client }
   else begin

      sizbuf(w, 19, 1); { the label line; the rest is fill }
      setsiz(w, mx-xs*4, my-ys*4)

   end

end;

begin

   buffer(par, woff);
   auto(par, false);
   mx := maxx(par);
   my := maxy(par);
   xs := mx div 10; { stack step }
   ys := my div 10;
   if xs < 2 then xs := 2;
   if ys < 1 then ys := 1;
   openwin(input, win2, par, 3);
   openwin(input, win3, par, 4);
   openwin(input, win4, par, 5);
   place(win2, 1);
   place(win3, 2);
   place(win4, 3);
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
      { repaint the parent on its own redraw or resize }
      if ((er.etype = etredraw) or (er.etype = etresize)) and
         (er.winid = parid) then begin

         page(par);
         if variant = 1 then
            prtcen(par, maxy(par),
                   'Child windows stacking resize test character 1')
         else
            prtcen(par, maxy(par),
                   'Child windows stacking resize test character 2');
         cursor(par, 1, 1);
         write(par, 'move and resize');
         if er.etype = etresize then begin

            { re-fit the children to the new parent size }
            mx := maxx(par);
            my := maxy(par);
            if variant = 1 then begin

               { the buffers follow the clients }
               setsize(win2, mx-xs*4, my-ys*4);
               setsize(win3, mx-xs*4, my-ys*4);
               setsize(win4, mx-xs*4, my-ys*4)

            end else begin

               setsiz(win2, mx-xs*4, my-ys*4);
               setsiz(win3, mx-xs*4, my-ys*4);
               setsiz(win4, mx-xs*4, my-ys*4)

            end

         end

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   close(win2);
   close(win3);
   close(win4);
   buffer(par, won);
   page(par);
   writeln(par, 'Child windows should all be closed                          ');
   waitnext

end;

function nextcolor(c: color): color;

begin

   if c = magenta then nextcolor := red
   else nextcolor := succ(c)

end;

{ Child windows torture test: place and remove three child windows of
  the given parent against the clock, one hundred times, cycling their
  colors, and report the rate. }

procedure childtorture(var par: text);

var i: integer;

begin

   xs := maxx(par) div 4; { size children to the parent }
   ys := maxy(par) div 3;
   if xs < 8 then xs := 8;
   if ys < 4 then ys := 4;
   c1 := red;
   c2 := green;
   c3 := blue;
   page(par);
   writeln(par, 'Child windows torture test character');
   t := clock; { get base time }
   for i := 1 to 100 do begin

      openwin(input, win2, par, 3);
      setpos(win2, 2, 3);
      setsize(win2, xs, ys);
      openwin(input, win3, par, 4);
      setpos(win3, 2+xs, 3);
      setsize(win3, xs, ys);
      openwin(input, win4, par, 5);
      setpos(win4, 2+xs*2, 3);
      setsize(win4, xs, ys);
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
   home(par);
   writeln(par, 'Child windows should all be closed');
   writeln(par);
   writeln(par, 'Child windows place and remove ', 100:1, ' iterations ',
           et*0.0001:1:6, ' seconds');
   writeln(par, et*0.0001/100:1:6, ' per iteration');
   waitnext

end;

{ print the ten rows of the (20, 10) client surface check to window 2 }

procedure surface;

begin

   page(win2);
   fcolor(win2, black);
   { the line fills the client's width, and the cursor goes on to the
     next row of itself: a newline here would make a blank row of it }
   write(win2, '12345678901234567890');
   writeln(win2, '2');
   writeln(win2, '3');
   writeln(win2, '4');
   writeln(win2, '5');
   writeln(win2, '6');
   writeln(win2, '7');
   writeln(win2, '8');
   writeln(win2, '9');
   { the last row: a newline here would scroll the ten rows up one }
   write(win2, '0');
   curvis(win2, false)

end;

{ "window_testc auto" runs every screen with no input, for the regression;
  it ends when the screens do. A following name is the file the screens are
  captured to. "window_testc [first [last]]" runs the numbered frames
  alone. }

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

begin

   repeat

      getarg;
      if l > 0 then begin

         if (l = 4) and (w[1] = 'a') and (w[2] = 'u') and (w[3] = 't') and
            (w[4] = 'o') then begin

            autorun := true;
            autohold(false)

         end else if (w[1] >= '0') and (w[1] <= '9') then begin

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

            new(p, l);
            for i := 1 to l do p^[i] := w[i];
            capturename(p^);
            dispose(p)

         end

      end

   until l = 0;
   if tstlo < 1 then tstlo := 1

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
   autowin := 2;
   onroot := true; { until the test window is open }

   getargs;

   { The root window is the desktop for this test; everything below is
     applied to a child window on it }
   curvis(output, false);
   auto(output, false);
   page(output);
   writeln(output, 'Character mode window management test -- this window is the desktop');

   { open the window under test, a standard 80x25 terminal surface }
   openwin(input, twin, output, 2);
   onroot := false;
   winclient(twin, 80, 25, x, y, [wmframe, wmsize, wmsysbar]);
   setsiz(twin, x, y);
   setpos(twin, 2, 2);
   sizbuf(twin, 80, 25);

   auto(twin, false);
   curvis(twin, false);
   writeln(twin, 'Managed screen test vs. 0.1');
   writeln(twin);
   { The graphical form of this test reports each measure twice, once in
     characters and once in pixels. A character surface has only the one
     measure, so each is reported once. }
   scnsiz(twin, x, y);
   writeln(twin, 'Screen size character: x: ', x:1, ' y: ', y:1);
   writeln(twin);
   getsiz(twin, x, y);
   writeln(twin, 'Window size character: x: ', x:1, ' y: ', y:1);
   writeln(twin);
   writeln(twin, 'Client size character: x: ', maxx(twin):1, ' y: ',
           maxy(twin):1);
   writeln(twin);
   writeln(twin, 'If this window does not fit the desktop, expand or maximize');
   writeln(twin, 'the desktop window, and/or move this window, before continuing');
   writeln(twin);
   writeln(twin, 'Hit return in any window to continue for each test');
   waitnext;

   { ************************** Window titling test ************************** }

   title(twin, 'This is a mangement test window');
   writeln(twin, 'The title bar of this window should read: This is a mangement test window');
   prtcen(twin, maxy(twin), 'Window title test');
   waitnextt(true); { keep the title we just set -- this frame IS the title test }

   { ************************** Multiple windows ************************** }

   page(twin);
   curvis(twin, true);
   prtcen(twin, maxy(twin), 'Multiple window test');
   home(twin);
   auto(twin, true);
   write(twin, 'This is the main window');
   writeln(twin);
   writeln(twin, 'Select back and forth between each window, and make sure the');
   writeln(twin, 'cursor follows');
   writeln(twin);
   write(twin, 'Here is the cursor->');
   { the second window is a standard 80x25 terminal like the test window,
     offset on the desktop so both stay reachable }
   openwin(input, win2, nilwin, 3);
   winclient(win2, 80, 25, x, y, [wmframe, wmsize, wmsysbar]);
   setsiz(win2, x, y);
   setpos(win2, 6, 6);
   sizbuf(win2, 80, 25);
   writeln(win2, 'This is the second window');
   writeln(win2);
   write(win2, 'Here is the cursor->');
   waitnext;
   writeln(twin);
   writeln(twin, 'Now enter characters to each window, then end with return');
   waitnextprint;
   close(win2);
   page(twin);
   writeln(twin, 'Second window now closed');
   waitnext;
   curvis(twin, false);
   auto(twin, false);

   { ********************* Resize buffer window character ******************** }

   ox := maxx(twin);
   oy := maxy(twin);
   bcolor(twin, white);
   sizbuf(twin, 50, 50);
   bcolor(twin, cyan);
   page(twin);
   for x := 1 to maxx(twin) do write(twin, '*');
   cursor(twin, 1, maxy(twin));
   for x := 1 to maxx(twin) do write(twin, '*');
   for y := 1 to maxy(twin) do begin cursor(twin, 1, y); write(twin, '*') end;
   for y := 1 to maxy(twin) do
      begin cursor(twin, maxx(twin), y); write(twin, '*') end;
   home(twin);
   writeln(twin, 'Buffer should now be 50 by 50 characters, and');
   writeln(twin, 'painted blue');
   writeln(twin, 'maxx: ', maxx(twin):1, ' maxy: ', maxy(twin):1);
   writeln(twin, 'Open up window to verify this');
   { the C string carries a newline, which counts in the centering }
   cursor(twin, (maxx(twin) div 2)-(29 div 2), maxy(twin));
   writeln(twin, 'Buffer resize character test');
   bcolor(twin, white);
   waitnext;
   sizbuf(twin, ox, oy);

   { ****************** Resize screen with buffer on character *************** }

   ox := maxx(twin);
   oy := maxy(twin);
   for x := 20 to 80 do begin

      setsize(twin, x, 25); { the buffer follows the client }
      getsiz(twin, x2, y2);
      if (abs(x2-x) > siztolc) or (abs(y2-25) > siztolc) then begin

         setsiz(twin, 80, 25);
         page(twin);
         writeln(twin, '*** Getsiz does not match setsiz, x: ', x2:1, ' y: ',
                 y2:1, ' vs. x: ', x:1, ' y: ', 25:1);
         waitnext;
         goto 99

      end;
      page(twin);
      writeln(twin, 'Resize screen buffered character');
      writeln(twin, '*** DON''T MOVE THE WINDOW ***');
      writeln(twin);
      writeln(twin, 'Moving in x');
      waittime(1000)

   end;
   writeln(twin);
   write(twin, 'Complete');
   waitnext;
   for y := 10 to 50 do begin

      setsize(twin, 80, y); { the buffer follows the client }
      getsiz(twin, x2, y2);
      if (abs(x2-80) > siztolc) or (abs(y2-y) > siztolc) then begin

         setsiz(twin, 80, 25);
         page(twin);
         writeln(twin, '*** Getsiz does not match setsiz, x: ', x2:1, ' y: ',
                 y2:1, ' vs. x: ', 80:1, ' y: ', y:1);
         writeln(twin, '*** Getsiz does not match setsiz');
         waitnext;
         goto 99

      end;
      page(twin);
      writeln(twin, 'Resize screen buffered character');
      writeln(twin, '*** DON''T MOVE THE WINDOW ***');
      writeln(twin);
      writeln(twin, 'Moving in y');
      waittime(1000)

   end;
   writeln(twin);
   writeln(twin, 'Complete');
   waitnext;
   sizbuf(twin, ox, oy); { the buffer back to its original size }
   winclient(twin, ox, oy, ox, oy, [wmframe, wmsize, wmsysbar]);
   setsiz(twin, ox, oy);

   { ********************************* Front/back test *********************** }

   { A reference window on the desktop to flip against. The graphical form
     flips the window against whatever else is on the desktop; here the
     desktop is the root window, so the test provides the neighbor. }
   xs := 30;
   ys := 10;
   openwin(input, win2, nilwin, 3);
   winclient(win2, xs, ys, x, y, [wmframe, wmsize, wmsysbar]);
   setsiz(win2, x, y);
   sizbuf(win2, xs, ys);
   setpos(win2, 20, 8);
   bcolor(win2, yellow);
   page(win2);
   writeln(win2, 'reference window');
   page(twin);
   auto(twin, false);
   writeln(twin, 'Position this window over the reference window');
   writeln(twin, 'Then hit space to flip front/back status, or return to stop');
   fb := false; { clear front/back status }

   repeat

      nextevt(er);
      if er.etype = etchar then if er.echar = ' ' then begin

         { flip front/back }
         fb := not fb;
         if fb then begin

            front(twin);
            fcolor(twin, white);
            prtcen(twin, maxy(twin) div 2, 'Back');
            fcolor(twin, black);
            prtcen(twin, maxy(twin) div 2, 'Front')

         end else begin

            back(twin);
            fcolor(twin, white);
            prtcen(twin, maxy(twin) div 2, 'Front');
            fcolor(twin, black);
            prtcen(twin, maxy(twin) div 2, 'Back')

         end

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   close(win2);
   home(twin);
   auto(twin, true);

   { ************************* Frame controls test buffered ****************** }

   page(twin);
   fcolor(twin, cyan);
   charbox(twin, maxx(twin), maxy(twin));
   home(twin);
   fcolor(twin, black);
   writeln(twin, 'Ready for frame controls buffered');
   writeln(twin, '(Note system may not implement all -- or any frame controls)');
   waitnext;
   frame(twin, woff);
   writeln(twin, 'Entire frame off');
   waitnext;
   frame(twin, won);
   writeln(twin, 'Entire frame on');
   waitnext;
   sysbar(twin, woff);
   writeln(twin, 'System bar off');
   waitnext;
   sysbar(twin, won);
   writeln(twin, 'System bar on');
   waitnext;
   sizable(twin, woff);
   writeln(twin, 'Size bars off');
   waitnext;
   sizable(twin, won);
   writeln(twin, 'Size bars on');
   waitnext;

   { ************************* Frame controls test unbuffered ****************** }

   buffer(twin, woff);
   frametest('Ready for frame controls unbuffered - Resize me!');
   writeln(twin, '(Note system may not implement all -- or any frame controls)');
   frame(twin, woff);
   frametest('Entire frame off');
   frame(twin, won);
   frametest('Entire frame on');
   sysbar(twin, woff);
   frametest('System bar off');
   sysbar(twin, won);
   frametest('System bar on');
   sizable(twin, woff);
   frametest('Size bars off');
   sizable(twin, won);
   frametest('Size bars on');
   buffer(twin, won);

   { ********************************* Menu test ***************************** }

   { build the sample menu, used on the root window and the test window }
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

   { The menu presents on the root window as well as child windows. The
     test window is taken down so the desktop carries the menu alone;
     the root is frameless, so the bar takes its first line. }
   suspendtestwin;
   samplemenu(output);
   stdmenutest(output);
   resumetestwin;

   { and the same menu presents on it }
   auto(twin, true);
   page(twin);
   fcolor(twin, cyan);
   charbox(twin, maxx(twin), maxy(twin));
   fcolor(twin, black);
   samplemenu(twin);

   { ****************************** Standard menu test ******************** }

   stdmenutest(twin);

   { ************************* Child windows test character ****************** }

   { on the root window first, then on the test window }
   suspendtestwin;
   childtest(output);
   resumetestwin;
   childtest(twin);

   { *************** Child windows independent test character ************ }

   { on the root window first, then on the test window }
   suspendtestwin;
   childindtest(output, 1);
   resumetestwin;
   childindtest(twin, 2);

   { ************** Child windows stacking test character ***************** }

   { on the root window first, then on the test window }
   suspendtestwin;
   childstacktest(output);
   resumetestwin;
   childstacktest(twin);

   { ********* Child windows stacking resize test character 1 ************* }

   suspendtestwin;
   childstackrsz(output, 1, 1);
   resumetestwin;
   childstackrsz(twin, 2, 1);

   { ********* Child windows stacking resize test character 2 ************* }

   suspendtestwin;
   childstackrsz(output, 1, 2);
   resumetestwin;
   childstackrsz(twin, 2, 2);

   { ******************************* Buffer off test *********************** }

   page(twin);
   auto(twin, false);
   buffer(twin, woff);
   { initialize prime size information }
   x := maxx(twin);
   y := maxy(twin);
   { A window on the desktop to cover the test window with. The graphical
     form is covered by whatever else is on the desktop; where the desktop
     is the root window there is nothing else, and the test provides it.
     It lies over the right edge of the test window to start: dragged
     across and away again, the test window must redraw what it uncovered. }
   openwin(input, win2, nilwin, 3);
   winclient(win2, 30, 10, cx, cy, [wmframe, wmsize, wmsysbar]);
   setsiz(win2, cx, cy);
   sizbuf(win2, 30, 10);
   setpos(win2, 70, 6);
   bcolor(win2, yellow);
   page(win2);
   writeln(win2, 'cover window');
   writeln(win2);
   writeln(win2, 'Drag me over the test window');
   writeln(win2, 'and away again');
   repeat

      nextevt(er); { get next event }
      if er.etype = etresize then begin

         { The new dimensions, taken before any drawing: drawing first
           boxed the window at the old size, and the redraw that
           followed boxed it again at the new -- a doubled border. }
         x := maxx(twin);
         y := maxy(twin)

      end;
      if (er.etype = etredraw) or (er.etype = etresize) then begin

         { The graphical form fills a rectangle here, which is also
           its clear; the character clear is the form feed. }
         page(twin);
         prtcen(twin, maxy(twin) div 2, 'SIZE AND COVER ME !');
         charbox(twin, x, y) { frame the window }

      end;
      if er.etype = etterm then goto 99

   until er.etype = etenter;
   close(win2); { the cover window goes }
   buffer(twin, won);
   home(twin);
   auto(twin, true);

   { ****************************** min/max/norm test ********************* }

   page(twin);
   auto(twin, false);
   buffer(twin, woff);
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

         page(twin);
         writeln(twin, 'Minimize, maximize and restore this window');
         writeln(twin);
         writeln(twin, 'Minimize count:  ', mincnt:1);
         writeln(twin, 'Maximize count:  ', maxcnt:1);
         writeln(twin, 'Normalize count: ', nrmcnt:1)

      end;

      if er.etype = etterm then goto 99

   until er.etype = etenter;
   buffer(twin, won);

   { ******************** Window size calculate character ***************** }

   page(twin);
   prtcen(twin, maxy(twin), 'Window size calculate character');
   home(twin);
   openwin(input, win2, twin, 3); { a child of the test window }
   setpos(win2, 30, 8);

   winclient(twin, 20, 10, x, y, [wmframe, wmsize, wmsysbar]);
   writeln(twin, 'For (20, 10) client, full frame, window size is: ', x:1,
           ',', y:1);
   setsiz(win2, x, y);
   sizbuf(win2, 20, 10); { the buffer is the client }
   surface;
   writeln(twin, 'Check client window has (20, 10) surface');
   waitnext;

   writeln(twin, 'System bar off');
   sysbar(win2, woff);
   winclient(twin, 20, 10, x, y, [wmframe, wmsize]);
   writeln(twin, 'For (20, 10) client, no system bar, window size is: ', x:1,
           ',', y:1);
   setsiz(win2, x, y);
   sizbuf(win2, 20, 10); { the buffer is the client }
   surface;
   writeln(twin, 'Check client window has (20, 10) surface');
   waitnext;

   writeln(twin, 'Sizing bars off');
   sysbar(win2, won);
   sizable(win2, woff);
   winclient(twin, 20, 10, x, y, [wmframe, wmsysbar]);
   writeln(twin, 'For (20, 10) client, no size bars, window size is: ', x:1,
           ',', y:1);
   setsiz(win2, x, y);
   sizbuf(win2, 20, 10); { the buffer is the client }
   surface;
   writeln(twin, 'Check client window has (20, 10) surface');
   waitnext;

   writeln(twin, 'frame off');
   sysbar(win2, won);
   sizable(win2, won);
   frame(win2, woff);
   winclient(twin, 20, 10, x, y, [wmsize, wmsysbar]);
   writeln(twin, 'For (20, 10) client, no frame, window size is: ', x:1,
           ',', y:1);
   setsiz(win2, x, y);
   sizbuf(win2, 20, 10); { the buffer is the client }
   surface;
   writeln(twin, 'Check client window has (20, 10) surface');
   waitnext;

   close(win2);

   { ******************* Child windows torture test character ************** }

   { on the root window first, then on the test window }
   suspendtestwin;
   childtorture(output);
   resumetestwin;
   childtorture(twin);

   99: { terminate }

   if onroot then begin

      page(output);
      auto(output, false);
      prtcen(output, maxy(output) div 2, 'Test complete')

   end else begin

      page(twin);
      auto(twin, false);
      prtcen(twin, maxy(twin) div 2, 'Test complete')

   end

end.
