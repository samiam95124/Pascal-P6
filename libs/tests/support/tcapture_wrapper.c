/*******************************************************************************
*                                                                              *
*        Terminal screen capture wrapper for the Pascaline library tests       *
*                                                                              *
* The C side of tcapture.pas: the two routines of the Ami screen capture       *
* module, the name a Pascaline string.                                         *
*                                                                              *
*******************************************************************************/

#include <stdio.h>
#include <support.h>

extern void screen_capture(void);
extern void screen_capture_name(const char* fn);

void wrapper_capturename(string fn, int fnl)
{
    screen_capture_name(cstrz(fn, fnl));
}

void wrapper_capture(void)
{
    screen_capture();
}

/* the file form: the terminal has one screen, so the file is not used */
void wrapper_capturef(pfile pfp)
{
    (void)pfp;
    screen_capture();
}
