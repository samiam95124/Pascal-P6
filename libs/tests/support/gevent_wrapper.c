/*******************************************************************************
*                                                                              *
*      Automatic event input wrapper for the Pascaline graphics tests          *
*                                                                              *
* The C side of gevent.pas: the routines of the Ami automatic event module,    *
* built for the graphics library, with Pascaline strings, files and event      *
* records. The event record is converted by the graphics binding's own         *
* cevt2pascaline (libs/source/graphics_support.c).                             *
*                                                                              *
*******************************************************************************/

#include <stdio.h>
#include <string.h>
#include <graphics.h>
#include <support.h>

extern void auto_event_name(const char* fn);
extern void auto_event_beside(const char* capfile, const char* name);
extern void auto_event_frame(int frame, int step);
extern int  auto_event_ready(void);
extern int  auto_event_step(void);
extern void auto_event(FILE* f, ami_evtrec* er);
extern ami_long auto_mouse(FILE* f);
extern ami_long auto_mousebutton(FILE* f, ami_long m);
extern ami_long auto_joystick(FILE* f);
extern ami_long auto_joybutton(FILE* f, ami_long j);
extern ami_long auto_joyaxis(FILE* f, ami_long j);

extern void cevt2pascaline(ami_evtrec* ce, char* pe);

/* copy a Pascaline string to a buffer as a C string, trailing blanks off */
static void pstr(char* d, size_t dl, string s, int sl)
{
    while (sl > 0 && s[sl-1] == ' ') sl--;
    if ((size_t)sl >= dl) sl = (int)dl-1;
    memcpy(d, s, sl);
    d[sl] = 0;
}

void wrapper_autoeventname(string fn, int fnl)
{
    char b[1000];

    pstr(b, sizeof(b), fn, fnl);
    auto_event_name(b);
}

void wrapper_autoeventbeside(string cf, int cfl, string nm, int nml)
{
    char b[1000];
    char n[250];

    pstr(b, sizeof(b), cf, cfl);
    pstr(n, sizeof(n), nm, nml);
    auto_event_beside(b, n);
}

void wrapper_autoeventframe(long frame, long step)
{
    auto_event_frame((int)frame, (int)step);
}

/* the results are whole words: a C int leaves the top of the register as it
   was */
long wrapper_autoeventready(void)
{
    return (auto_event_ready() != 0);
}

long wrapper_autoeventstep(void)
{
    return (auto_event_step() != 0);
}

void wrapper_autoevent(pfile pfp, char* per)
{
    FILE* f = psystem_libcrdfil(pfp);
    ami_evtrec ce;

    auto_event(f, &ce);
    cevt2pascaline(&ce, per);
}

long wrapper_automouse(pfile pfp)
{
    return (auto_mouse(psystem_libcwrfil(pfp)));
}

long wrapper_automousebutton(pfile pfp, long m)
{
    return (auto_mousebutton(psystem_libcwrfil(pfp), m));
}

long wrapper_autojoystick(pfile pfp)
{
    return (auto_joystick(psystem_libcwrfil(pfp)));
}

long wrapper_autojoybutton(pfile pfp, long j)
{
    return (auto_joybutton(psystem_libcwrfil(pfp), j));
}

long wrapper_autojoyaxis(pfile pfp, long j)
{
    return (auto_joyaxis(psystem_libcwrfil(pfp), j));
}
