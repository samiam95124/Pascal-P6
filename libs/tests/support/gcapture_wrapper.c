/*******************************************************************************
*                                                                              *
*        Screen picture capture wrapper for the Pascaline library tests        *
*                                                                              *
* The C side of gcapture.pas: the routines of the Ami screen capture module,   *
* the strings Pascaline strings.                                               *
*                                                                              *
*******************************************************************************/

#include <stdio.h>
#include <string.h>
#include <support.h>

extern void screen_capture(void);
extern void screen_capture_name(const char* fn);
extern void screen_capture_label(const char* s);

/* copy a Pascaline string to a buffer as a C string, trailing blanks off */
static void pstr(char* d, size_t dl, string s, int sl)
{
    while (sl > 0 && s[sl-1] == ' ') sl--;
    if ((size_t)sl >= dl) sl = (int)dl-1;
    memcpy(d, s, sl);
    d[sl] = 0;
}

void wrapper_capturename(string fn, int fnl)
{
    char b[1000];

    pstr(b, sizeof(b), fn, fnl);
    screen_capture_name(b);
}

void wrapper_capturelabel(string s, int sl)
{
    char b[250];

    pstr(b, sizeof(b), s, sl);
    screen_capture_label(b);
}

void wrapper_capture(void)
{
    screen_capture();
}

/* the file form: the module finds the window itself, so the file is not used */
void wrapper_capturef(pfile pfp)
{
    (void)pfp;
    screen_capture();
}
