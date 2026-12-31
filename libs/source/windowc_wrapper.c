/* Generated windowc wrappers, the subset of the graphics wrappers that
   terminalw.h declares. Do not edit by hand: see tools/wincgen/gen.py. */

#include <terminalw.h>
#include <support.h>

long wrapper_curbndf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_curbnd(f);
}

long wrapper_curbnd(void)
{
    return ami_curbnd(stdout);
}

long wrapper_curxf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_curx(f);
}

long wrapper_curx(void)
{
    return ami_curx(stdout);
}

long wrapper_curyf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_cury(f);
}

long wrapper_cury(void)
{
    return ami_cury(stdout);
}

long wrapper_funkeyf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_funkey(f);
}

long wrapper_funkey(void)
{
    return ami_funkey(stdout);
}

long wrapper_getwigidf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_getwigid(f);
}

long wrapper_getwigid(void)
{
    return ami_getwigid(stdout);
}

long wrapper_getwinid(void)
{
    return ami_getwinid();
}

long wrapper_joyaxisf(pfile pfp, long j)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_joyaxis(f, j);
}

long wrapper_joyaxis(long j)
{
    return ami_joyaxis(stdout, j);
}

long wrapper_joybuttonf(pfile pfp, long j)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_joybutton(f, j);
}

long wrapper_joybutton(long j)
{
    return ami_joybutton(stdout, j);
}

long wrapper_joystickf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_joystick(f);
}

long wrapper_joystick(void)
{
    return ami_joystick(stdout);
}

long wrapper_maxxf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_maxx(f);
}

long wrapper_maxx(void)
{
    return ami_maxx(stdout);
}

long wrapper_maxyf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_maxy(f);
}

long wrapper_maxy(void)
{
    return ami_maxy(stdout);
}

long wrapper_mousebuttonf(pfile pfp, long m)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_mousebutton(f, m);
}

long wrapper_mousebutton(long m)
{
    return ami_mousebutton(stdout, m);
}

long wrapper_mousef(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    return ami_mouse(f);
}

long wrapper_mouse(void)
{
    return ami_mouse(stdout);
}

void wrapper_alert(string title, int titlel, string message, int messagel)
{
    ami_alert(cstrz(title, titlel), cstrz(message, messagel));
}

void wrapper_autof(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_auto(f, e);
}

void wrapper_auto(long e)
{
    ami_auto(stdout, e);
}

void wrapper_autohold(long e)
{
    ami_autohold(e);
}

void wrapper_backf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_back(f);
}

void wrapper_back(void)
{
    ami_back(stdout);
}

void wrapper_backgroundf(pfile pfp, long x1, long y1, long x2, long y2, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_background(f, x1, y1, x2, y2, id);
}

void wrapper_background(long x1, long y1, long x2, long y2, long id)
{
    ami_background(stdout, x1, y1, x2, y2, id);
}

void wrapper_backwidgetf(pfile pfp, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_backwidget(f, id);
}

void wrapper_backwidget(long id)
{
    ami_backwidget(stdout, id);
}

void wrapper_bcolorcf(pfile pfp, long r, long g, long b)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_bcolorc(f, r, g, b);
}

void wrapper_bcolorc(long r, long g, long b)
{
    ami_bcolorc(stdout, r, g, b);
}

void wrapper_bcolorf(pfile pfp, int c)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_bcolor(f, c);
}

void wrapper_bcolor(int c)
{
    ami_bcolor(stdout, c);
}

void wrapper_blinkf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_blink(f, e);
}

void wrapper_blink(long e)
{
    ami_blink(stdout, e);
}

void wrapper_boldf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_bold(f, e);
}

void wrapper_bold(long e)
{
    ami_bold(stdout, e);
}

void wrapper_bufferf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_buffer(f, e);
}

void wrapper_buffer(long e)
{
    ami_buffer(stdout, e);
}

void wrapper_buttonf(pfile pfp, long x1, long y1, long x2, long y2,
#if !defined(_WIN32) && !defined(__APPLE__)
    long r9pad, /* SysV only: the string pair straddles slot 6, leaving r9 dead;
                   on win64 the whole pair is stacked and no slot is skipped,
                   and an Apple arm64 machine has eight slots */
#endif
    string s, int sl, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_button(f, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_button(long x1, long y1, long x2, long y2, string s, int sl, long id)
{
    ami_button(stdout, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_buttonsizf(pfile pfp, string s, int sl, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_buttonsiz(f, cstrz(s, sl), w, h);
}

void wrapper_buttonsiz(string s, int sl, long* w, long* h)
{
    ami_buttonsiz(stdout, cstrz(s, sl), w, h);
}

void wrapper_checkboxf(pfile pfp, long x1, long y1, long x2, long y2,
#if !defined(_WIN32) && !defined(__APPLE__)
    long r9pad, /* SysV only: the string pair straddles slot 6, leaving r9 dead;
                   on win64 the whole pair is stacked and no slot is skipped,
                   and an Apple arm64 machine has eight slots */
#endif
    string s, int sl, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_checkbox(f, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_checkbox(long x1, long y1, long x2, long y2, string s, int sl, long id)
{
    ami_checkbox(stdout, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_checkboxsizf(pfile pfp, string s, int sl, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_checkboxsiz(f, cstrz(s, sl), w, h);
}

void wrapper_checkboxsiz(string s, int sl, long* w, long* h)
{
    ami_checkboxsiz(stdout, cstrz(s, sl), w, h);
}

void wrapper_clrtabf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_clrtab(f);
}

void wrapper_clrtab(void)
{
    ami_clrtab(stdout);
}

void wrapper_cursorf(pfile pfp, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_cursor(f, x, y);
}

void wrapper_cursor(long x, long y)
{
    ami_cursor(stdout, x, y);
}

void wrapper_curvisf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_curvis(f, e);
}

void wrapper_curvis(long e)
{
    ami_curvis(stdout, e);
}

void wrapper_delf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_del(f);
}

void wrapper_del(void)
{
    ami_del(stdout);
}

void wrapper_downf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_down(f);
}

void wrapper_down(void)
{
    ami_down(stdout);
}

void wrapper_editboxf(pfile pfp, long x1, long y1, long x2, long y2, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_editbox(f, x1, y1, x2, y2, id);
}

void wrapper_editbox(long x1, long y1, long x2, long y2, long id)
{
    ami_editbox(stdout, x1, y1, x2, y2, id);
}

void wrapper_editboxsizf(pfile pfp, string s, int sl, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_editboxsiz(f, cstrz(s, sl), w, h);
}

void wrapper_editboxsiz(string s, int sl, long* w, long* h)
{
    ami_editboxsiz(stdout, cstrz(s, sl), w, h);
}

void wrapper_enablewidgetf(pfile pfp, long id, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_enablewidget(f, id, e);
}

void wrapper_enablewidget(long id, long e)
{
    ami_enablewidget(stdout, id, e);
}

void wrapper_fcolorcf(pfile pfp, long r, long g, long b)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_fcolorc(f, r, g, b);
}

void wrapper_fcolorc(long r, long g, long b)
{
    ami_fcolorc(stdout, r, g, b);
}

void wrapper_fcolorf(pfile pfp, int c)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_fcolor(f, c);
}

void wrapper_fcolor(int c)
{
    ami_fcolor(stdout, c);
}

void wrapper_focusf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_focus(f);
}

void wrapper_focus(void)
{
    ami_focus(stdout);
}

void wrapper_focuswidgetf(pfile pfp, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_focuswidget(f, id);
}

void wrapper_focuswidget(long id)
{
    ami_focuswidget(stdout, id);
}

void wrapper_framef(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_frame(f, e);
}

void wrapper_frame(long e)
{
    ami_frame(stdout, e);
}

void wrapper_frametimerf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_frametimer(f, e);
}

void wrapper_frametimer(long e)
{
    ami_frametimer(stdout, e);
}

void wrapper_frontf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_front(f);
}

void wrapper_front(void)
{
    ami_front(stdout);
}

void wrapper_frontwidgetf(pfile pfp, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_frontwidget(f, id);
}

void wrapper_frontwidget(long id)
{
    ami_frontwidget(stdout, id);
}

void wrapper_getsizf(pfile pfp, long* x, long* y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_getsiz(f, x, y);
}

void wrapper_getsiz(long* x, long* y)
{
    ami_getsiz(stdout, x, y);
}

void wrapper_getwidgettextf(pfile pfp, long id, string s, int sl)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_getwidgettext(f, id, s, sl);
    { int _p = 0; while (_p < sl && s[_p]) _p++; while (_p < sl) s[_p++] = ' '; }
}

void wrapper_getwidgettext(long id, string s, int sl)
{
    ami_getwidgettext(stdout, id, s, sl);
    { int _p = 0; while (_p < sl && s[_p]) _p++; while (_p < sl) s[_p++] = ' '; }
}

void wrapper_groupf(pfile pfp, long x1, long y1, long x2, long y2,
#if !defined(_WIN32) && !defined(__APPLE__)
    long r9pad, /* SysV only: the string pair straddles slot 6, leaving r9 dead;
                   on win64 the whole pair is stacked and no slot is skipped,
                   and an Apple arm64 machine has eight slots */
#endif
    string s, int sl, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_group(f, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_group(long x1, long y1, long x2, long y2, string s, int sl, long id)
{
    ami_group(stdout, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_groupsizf(pfile pfp, string s, int sl, long cw, long ch, long* w, long* h, long* ox, long* oy)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_groupsiz(f, cstrz(s, sl), cw, ch, w, h, ox, oy);
}

void wrapper_groupsiz(string s, int sl, long cw, long ch, long* w, long* h, long* ox, long* oy)
{
    ami_groupsiz(stdout, cstrz(s, sl), cw, ch, w, h, ox, oy);
}

void wrapper_homef(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_home(f);
}

void wrapper_home(void)
{
    ami_home(stdout);
}

void wrapper_italicf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_italic(f, e);
}

void wrapper_italic(long e)
{
    ami_italic(stdout, e);
}

void wrapper_killtimerf(pfile pfp, long i)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_killtimer(f, i);
}

void wrapper_killtimer(long i)
{
    ami_killtimer(stdout, i);
}

void wrapper_killwidgetf(pfile pfp, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_killwidget(f, id);
}

void wrapper_killwidget(long id)
{
    ami_killwidget(stdout, id);
}

void wrapper_leftf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_left(f);
}

void wrapper_left(void)
{
    ami_left(stdout);
}

void wrapper_menuenaf(pfile pfp, long id, long onoff)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_menuena(f, id, onoff);
}

void wrapper_menuena(long id, long onoff)
{
    ami_menuena(stdout, id, onoff);
}

void wrapper_menuself(pfile pfp, long id, long select)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_menusel(f, id, select);
}

void wrapper_menusel(long id, long select)
{
    ami_menusel(stdout, id, select);
}

void wrapper_numselboxf(pfile pfp, long x1, long y1, long x2, long y2, long l, long u, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_numselbox(f, x1, y1, x2, y2, l, u, id);
}

void wrapper_numselbox(long x1, long y1, long x2, long y2, long l, long u, long id)
{
    ami_numselbox(stdout, x1, y1, x2, y2, l, u, id);
}

void wrapper_numselboxsizf(pfile pfp, long l, long u, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_numselboxsiz(f, l, u, w, h);
}

void wrapper_numselboxsiz(long l, long u, long* w, long* h)
{
    ami_numselboxsiz(stdout, l, u, w, h);
}

void wrapper_poswidgetf(pfile pfp, long id, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_poswidget(f, id, x, y);
}

void wrapper_poswidget(long id, long x, long y)
{
    ami_poswidget(stdout, id, x, y);
}

void wrapper_progbarf(pfile pfp, long x1, long y1, long x2, long y2, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_progbar(f, x1, y1, x2, y2, id);
}

void wrapper_progbar(long x1, long y1, long x2, long y2, long id)
{
    ami_progbar(stdout, x1, y1, x2, y2, id);
}

void wrapper_progbarposf(pfile pfp, long id, long pos)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_progbarpos(f, id, pos);
}

void wrapper_progbarpos(long id, long pos)
{
    ami_progbarpos(stdout, id, pos);
}

void wrapper_progbarsizf(pfile pfp, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_progbarsiz(f, w, h);
}

void wrapper_progbarsiz(long* w, long* h)
{
    ami_progbarsiz(stdout, w, h);
}

void wrapper_putwidgettextf(pfile pfp, long id, string s, int sl)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_putwidgettext(f, id, cstrz(s, sl));
}

void wrapper_putwidgettext(long id, string s, int sl)
{
    ami_putwidgettext(stdout, id, cstrz(s, sl));
}

void wrapper_querycolor(long* r, long* g, long* b)
{
    ami_querycolor(r, g, b);
}

void wrapper_queryopen(string s, int sl)
{
    ami_queryopen(s, sl);
    { int _p = 0; while (_p < sl && s[_p]) _p++; while (_p < sl) s[_p++] = ' '; }
}

void wrapper_querysave(string s, int sl)
{
    ami_querysave(s, sl);
    { int _p = 0; while (_p < sl && s[_p]) _p++; while (_p < sl) s[_p++] = ' '; }
}

void wrapper_radiobuttonf(pfile pfp, long x1, long y1, long x2, long y2,
#if !defined(_WIN32) && !defined(__APPLE__)
    long r9pad, /* SysV only: the string pair straddles slot 6, leaving r9 dead;
                   on win64 the whole pair is stacked and no slot is skipped,
                   and an Apple arm64 machine has eight slots */
#endif
    string s, int sl, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_radiobutton(f, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_radiobutton(long x1, long y1, long x2, long y2, string s, int sl, long id)
{
    ami_radiobutton(stdout, x1, y1, x2, y2, cstrz(s, sl), id);
}

void wrapper_radiobuttonsizf(pfile pfp, string s, int sl, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_radiobuttonsiz(f, cstrz(s, sl), w, h);
}

void wrapper_radiobuttonsiz(string s, int sl, long* w, long* h)
{
    ami_radiobuttonsiz(stdout, cstrz(s, sl), w, h);
}

void wrapper_restabf(pfile pfp, long t)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_restab(f, t);
}

void wrapper_restab(long t)
{
    ami_restab(stdout, t);
}

void wrapper_reversef(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_reverse(f, e);
}

void wrapper_reverse(long e)
{
    ami_reverse(stdout, e);
}

void wrapper_rightf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_right(f);
}

void wrapper_right(void)
{
    ami_right(stdout);
}

void wrapper_scncenf(pfile pfp, long* x, long* y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scncen(f, x, y);
}

void wrapper_scncen(long* x, long* y)
{
    ami_scncen(stdout, x, y);
}

void wrapper_scnsizf(pfile pfp, long* x, long* y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scnsiz(f, x, y);
}

void wrapper_scnsiz(long* x, long* y)
{
    ami_scnsiz(stdout, x, y);
}

void wrapper_scrollf(pfile pfp, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scroll(f, x, y);
}

void wrapper_scroll(long x, long y)
{
    ami_scroll(stdout, x, y);
}

void wrapper_scrollhorizf(pfile pfp, long x1, long y1, long x2, long y2, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scrollhoriz(f, x1, y1, x2, y2, id);
}

void wrapper_scrollhoriz(long x1, long y1, long x2, long y2, long id)
{
    ami_scrollhoriz(stdout, x1, y1, x2, y2, id);
}

void wrapper_scrollhorizsizf(pfile pfp, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scrollhorizsiz(f, w, h);
}

void wrapper_scrollhorizsiz(long* w, long* h)
{
    ami_scrollhorizsiz(stdout, w, h);
}

void wrapper_scrollposf(pfile pfp, long id, long r)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scrollpos(f, id, r);
}

void wrapper_scrollpos(long id, long r)
{
    ami_scrollpos(stdout, id, r);
}

void wrapper_scrollsizf(pfile pfp, long id, long r)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scrollsiz(f, id, r);
}

void wrapper_scrollsiz(long id, long r)
{
    ami_scrollsiz(stdout, id, r);
}

void wrapper_scrollvertf(pfile pfp, long x1, long y1, long x2, long y2, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scrollvert(f, x1, y1, x2, y2, id);
}

void wrapper_scrollvert(long x1, long y1, long x2, long y2, long id)
{
    ami_scrollvert(stdout, x1, y1, x2, y2, id);
}

void wrapper_scrollvertsizf(pfile pfp, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_scrollvertsiz(f, w, h);
}

void wrapper_scrollvertsiz(long* w, long* h)
{
    ami_scrollvertsiz(stdout, w, h);
}

void wrapper_selectf(pfile pfp, long u, long d)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_select(f, u, d);
}

void wrapper_select(long u, long d)
{
    ami_select(stdout, u, d);
}

void wrapper_selectwidgetf(pfile pfp, long id, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_selectwidget(f, id, e);
}

void wrapper_selectwidget(long id, long e)
{
    ami_selectwidget(stdout, id, e);
}

void wrapper_setposf(pfile pfp, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_setpos(f, x, y);
}

void wrapper_setpos(long x, long y)
{
    ami_setpos(stdout, x, y);
}

void wrapper_setsizf(pfile pfp, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_setsiz(f, x, y);
}

void wrapper_setsiz(long x, long y)
{
    ami_setsiz(stdout, x, y);
}

void wrapper_settabf(pfile pfp, long t)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_settab(f, t);
}

void wrapper_settab(long t)
{
    ami_settab(stdout, t);
}

void wrapper_sizablef(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_sizable(f, e);
}

void wrapper_sizable(long e)
{
    ami_sizable(stdout, e);
}

void wrapper_sizbuff(pfile pfp, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_sizbuf(f, x, y);
}

void wrapper_sizbuf(long x, long y)
{
    ami_sizbuf(stdout, x, y);
}

void wrapper_sizwidgetf(pfile pfp, long id, long x, long y)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_sizwidget(f, id, x, y);
}

void wrapper_sizwidget(long id, long x, long y)
{
    ami_sizwidget(stdout, id, x, y);
}

void wrapper_slidehorizf(pfile pfp, long x1, long y1, long x2, long y2, long mark, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_slidehoriz(f, x1, y1, x2, y2, mark, id);
}

void wrapper_slidehoriz(long x1, long y1, long x2, long y2, long mark, long id)
{
    ami_slidehoriz(stdout, x1, y1, x2, y2, mark, id);
}

void wrapper_slidehorizsizf(pfile pfp, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_slidehorizsiz(f, w, h);
}

void wrapper_slidehorizsiz(long* w, long* h)
{
    ami_slidehorizsiz(stdout, w, h);
}

void wrapper_slidevertf(pfile pfp, long x1, long y1, long x2, long y2, long mark, long id)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_slidevert(f, x1, y1, x2, y2, mark, id);
}

void wrapper_slidevert(long x1, long y1, long x2, long y2, long mark, long id)
{
    ami_slidevert(stdout, x1, y1, x2, y2, mark, id);
}

void wrapper_slidevertsizf(pfile pfp, long* w, long* h)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_slidevertsiz(f, w, h);
}

void wrapper_slidevertsiz(long* w, long* h)
{
    ami_slidevertsiz(stdout, w, h);
}

void wrapper_standoutf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_standout(f, e);
}

void wrapper_standout(long e)
{
    ami_standout(stdout, e);
}

void wrapper_strikeoutf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_strikeout(f, e);
}

void wrapper_strikeout(long e)
{
    ami_strikeout(stdout, e);
}

void wrapper_subscriptf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_subscript(f, e);
}

void wrapper_subscript(long e)
{
    ami_subscript(stdout, e);
}

void wrapper_superscriptf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_superscript(f, e);
}

void wrapper_superscript(long e)
{
    ami_superscript(stdout, e);
}

void wrapper_sysbarf(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_sysbar(f, e);
}

void wrapper_sysbar(long e)
{
    ami_sysbar(stdout, e);
}

void wrapper_tabbarclientf(pfile pfp, int tor, long w, long h, long* cw, long* ch, long* ox, long* oy)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_tabbarclient(f, tor, w, h, cw, ch, ox, oy);
}

void wrapper_tabbarclient(int tor, long w, long h, long* cw, long* ch, long* ox, long* oy)
{
    ami_tabbarclient(stdout, tor, w, h, cw, ch, ox, oy);
}

void wrapper_tabself(pfile pfp, long id, long tn)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_tabsel(f, id, tn);
}

void wrapper_tabsel(long id, long tn)
{
    ami_tabsel(stdout, id, tn);
}

void wrapper_timerf(pfile pfp, long i, long t, long r)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_timer(f, i, t, r);
}

void wrapper_timer(long i, long t, long r)
{
    ami_timer(stdout, i, t, r);
}

void wrapper_titlef(pfile pfp, string ts, int tsl)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_title(f, cstrz(ts, tsl));
}

void wrapper_title(string ts, int tsl)
{
    ami_title(stdout, cstrz(ts, tsl));
}

void wrapper_underlinef(pfile pfp, long e)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_underline(f, e);
}

void wrapper_underline(long e)
{
    ami_underline(stdout, e);
}

void wrapper_upf(pfile pfp)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_up(f);
}

void wrapper_up(void)
{
    ami_up(stdout);
}

void wrapper_winclientf(pfile pfp, long cx, long cy, long* wx, long* wy, unsigned char* ms)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_winclient(f, cx, cy, wx, wy, *ms);
}

void wrapper_winclient(long cx, long cy, long* wx, long* wy, unsigned char* ms)
{
    ami_winclient(stdout, cx, cy, wx, wy, *ms);
}

void wrapper_wrtstrf(pfile pfp, string s, int sl)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_wrtstrn(f, s, sl);
}

void wrapper_wrtstr(string s, int sl)
{
    ami_wrtstrn(stdout, s, sl);
}

void wrapper_wrtstrnf(pfile pfp, string s, int sl, long n)
{
    FILE* f = psystem_libcwrfil(pfp);
    ami_wrtstrn(f, cstrz(s, sl), n);
}

void wrapper_wrtstrn(string s, int sl, long n)
{
    ami_wrtstrn(stdout, cstrz(s, sl), n);
}
