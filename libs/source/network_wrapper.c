/* Network wrappers (originally generated, now hand maintained).
 *
 * Compiled against plain glibc stdio (no STDIO_BYPASS): the network
 * library lives in the glibc world. Only the string conversion
 * helpers are shared with the bypass world; they touch no FILE.
 *
 * Types: the Ami API integer is ami_long (localdefs.h), the machine word:
 * long on SysV, long long on 64 bit windows (where plain long is only 32
 * bits). That is the Pascaline integer, so integer parameters and results
 * are ami_long and pass through unconverted. Addresses are Pascaline
 * lcardinal, which is two machine words, and is passed by its address,
 * both as a value and as a variable: lcrd* here. The network addresses
 * are a single word, the low one of the lcardinal, and the high word is
 * ignored as a value, and cleared as a result. The ami IPv4 address type is
 * ami_ulong, and v4 addresses convert through a local of that type.
 */

#include <network.h>

extern char* cstrz(char* s, int l); /* support.o: trim pad + terminate */

/* Pascaline lcardinal, as its low and high words */
typedef struct { unsigned long long lo, hi; } lcrd;

void wrapper_addrnet(char* name, int namel, lcrd* addr)
{
    ami_ulong a; /* ami's v4 address type */

    ami_addrnet(cstrz(name, namel), &a);
    addr->lo = a; addr->hi = 0; /* widen to the Pascaline lcardinal */
}

void wrapper_addrnetv6(char* name, int namel, lcrd* addrh, lcrd* addrl)
{
    ami_addrnetv6(cstrz(name, namel), &addrh->lo, &addrl->lo);
    addrh->hi = 0; addrl->hi = 0;
}

ami_long wrapper_maxmsg(lcrd* addr, ami_long secure)
{
    return ami_maxmsg((ami_ulong)addr->lo, secure);
}

ami_long wrapper_maxmsgv6(lcrd* addrh, lcrd* addrl, ami_long secure)
{
    return ami_maxmsgv6(addrh->lo, addrl->lo, secure);
}

ami_long wrapper_relymsg(lcrd* addr)
{
    return ami_relymsg((ami_ulong)addr->lo);
}

ami_long wrapper_relymsgv6(lcrd* addrh, lcrd* addrl)
{
    return ami_relymsgv6(addrh->lo, addrl->lo);
}

ami_long wrapper_openmsg(lcrd* addr, ami_long port, ami_long secure)
{
    return ami_openmsg((ami_ulong)addr->lo, port, secure);
}

ami_long wrapper_openmsgv6(lcrd* addrh, lcrd* addrl, ami_long port, ami_long secure)
{
    return ami_openmsgv6(addrh->lo, addrl->lo, port, secure);
}

void wrapper_wrmsg(ami_long fn, char* msg, int msgl)
{
    ami_wrmsg(fn, (void*)msg, msgl);
}

ami_long wrapper_rdmsg(ami_long fn, char* msg, int msgl)
{
    return ami_rdmsg(fn, (void*)msg, msgl);
}

ami_long wrapper_rdymsg(ami_long fn, ami_long usec)
{
    return ami_rdymsg(fn, usec);
}

void wrapper_tmomsg(ami_long fn, ami_long usec)
{
    ami_tmomsg(fn, usec);
}

void wrapper_bufmsg(ami_long fn, ami_long len)
{
    ami_bufmsg(fn, len);
}

void wrapper_shutmsg(ami_long fn)
{
    ami_shutmsg(fn);
}

void wrapper_clsmsg(ami_long fn)
{
    ami_clsmsg(fn);
}

ami_long wrapper_waitmsg(ami_long port, ami_long secure)
{
    return ami_waitmsg(port, secure);
}

ami_long wrapper_certmsg(ami_long fn, ami_long which, char* cert, int certl)
{
    ami_long r;

    r = ami_certmsg(fn, which, cert, certl);
    /* the out string is space padded back for Pascaline (this ran after
       the return before, and so never executed) */
    { int _p = 0; while (_p < certl && cert[_p]) _p++;
      while (_p < certl) cert[_p++] = ' '; }
    return r;
}
