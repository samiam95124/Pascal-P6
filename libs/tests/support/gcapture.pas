{******************************************************************************
*                                                                             *
*              SCREEN PICTURE CAPTURE FOR THE GRAPHICS LIBRARY TESTS          *
*                                                                             *
* The Pascaline interface of the Ami screen capture module                    *
* (amitk/linux/screen_capture.c): it takes a picture of the program's window  *
* as the display shows it, frame and all, and appends it as a PNG to a file.  *
* The file of an automatic run of a test is its listing, a stream of          *
* pictures, one a frame, which the regression compares against a standard     *
* (see bin/libregress) and bin/testviewer shows.                              *
*                                                                             *
******************************************************************************}

module gcapture;

{ name the file the pictures go to, before the first of them is taken }
procedure capturename(view fn: string); external;
{ label the next picture, "frame N" or "frame N.S": it is kept in the picture
  as its title, and the viewer steps by it }
procedure capturelabel(view s: string); external;
{ take a picture of the window. The module finds the program's window by
  itself, whatever window the file is: the file form is there for the shape
  the library routines have, a file form and a default form. (It also marks
  the module as one that carries code, which is what has pc link its archive:
  a module of declarations alone is taken for a definition file and left out
  of the link.) }
procedure capture(var f: text); external;
overload procedure capture; external;

begin
end.
