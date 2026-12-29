{******************************************************************************
*                                                                             *
*            AUTOMATIC EVENT INPUT FOR THE GRAPHICS LIBRARY TESTS             *
*                                                                             *
* The Pascaline interface of the Ami automatic event module                   *
* (amitk/tests/source/auto_event.c, see amitk/doc/auto_events.md), built for  *
* the graphics library: it feeds a test the events of a text file, so a       *
* pattern driven by the user, the keys, the mouse or the joystick, is walked  *
* by the regression the same way every run. On the X display the mouse and    *
* key events of the file are put in at the display, as if a person made them. *
*                                                                             *
* The routines are those of the C module, auto_event_xxx as autoeventxxx.     *
* The event record is the graphics library's.                                 *
*                                                                             *
******************************************************************************}

module gevent;

uses graphics;

{ the file the events are read from }
procedure autoeventname(view fn: string); external;
{ the file of that name beside a capture file }
procedure autoeventbeside(view capfile: string; view name: string); external;
{ where the test is: called as it numbers its frames and steps }
procedure autoeventframe(frame: integer; step: integer); external;
{ an event is ready in the file for where the test is }
function autoeventready: integer; external;
{ a line of the file has run its course: a step to capture }
function autoeventstep: integer; external;
{ the next event, from the file if one is ready there, the library's if not }
procedure autoevent(var f: text; var er: evtrec); external;
{ the devices of the run: the file's counts when set, the desk's otherwise }
function automouse(var f: text): integer; external;
function automousebutton(var f: text; m: integer): integer; external;
function autojoystick(var f: text): integer; external;
function autojoybutton(var f: text; j: integer): integer; external;
function autojoyaxis(var f: text; j: integer): integer; external;

begin
end.
