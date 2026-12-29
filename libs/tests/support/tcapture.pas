{******************************************************************************
*                                                                             *
*                    TERMINAL SCREEN CAPTURE FOR THE TESTS                    *
*                                                                             *
* The Pascaline interface to the Ami terminal screen capture module           *
* (amitk/linux/terminal_capture.c), which the library tests use to record     *
* the screens of an automatic run. The screen of a terminal program belongs   *
* to the terminal, so the capture is characters: at each capture the          *
* terminal is asked to print its screen, and the pages it prints are the      *
* listing the test is judged on. See bin/libregress.                          *
*                                                                             *
* This is not part of the libraries: it is linked with the test programs      *
* only.                                                                       *
*                                                                             *
******************************************************************************}

module tcapture;

{ name the listing the pages land in: this turns the capture on. Without it
  capture does nothing, so an interactive run prints no pages. }
procedure capturename(view fn: string); external;

{ capture the screen: ask the terminal for a page, and wait for it. The
  terminal has one screen, whatever window of it the file is: the file form
  is there for the shape the library routines have, a file form and a default
  form. (It also marks the module as one that carries code, which is what has
  pc link its archive: a module of declarations alone is taken for a
  definition file and left out of the link.) }
procedure capture(var f: text); external;
overload procedure capture; external;

begin
end.
