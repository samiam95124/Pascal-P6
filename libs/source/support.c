/*******************************************************************************
*                                                                              *
*                  Common Pascaline/C Support for Ami Bindings                 *
*                                                                              *
*                               S. A. FRANCO                                   *
*                                                                              *
* Shared conversions and call mechanisms used by the Pascaline bindings         *
* (services, terminal, graphics, ...): string conversions, and the machinery    *
* to call a Pascaline procedure and build event callback thunks from C. None of *
* this depends on a particular binding's module header, so it is factored here  *
* and linked into each binding's archive. See support.h.              *
*                                                                              *
*******************************************************************************/

#include <string.h>
#include <stdlib.h>
#ifdef _WIN32
#include <windows.h>
#else
#include <sys/mman.h>
#endif
#ifdef __APPLE__
#include <pthread.h> /* pthread_jit_write_protect_np */
#endif
#include <support.h>

/********************************************************************************

String conversions

********************************************************************************/

/* C zero-terminated string (within a buffer of length l) -> heap pstring */
pstring cstr2pstr(char* cs, int l)
{
    pstring ps;
    char*   s;

    l = strnlen(cs, l);
    ps = malloc(sizeof(pstring_header)+l);
    ps->len = l;
    s = (char*)&ps->data;
    strncpy(s, cs, l);

    return (ps);
}

/* pstring -> heap zero-terminated C string */
char* pstr2cstr(pstring ps)
{
    char* cs;

    cs = malloc(ps->len+1);
    memcpy(cs, (char*)&ps->data, ps->len);
    cs[ps->len] = 0;

    return (cs);
}

/* pstring -> (char*, length) referencing the data in place */
void pstr2cstrl(pstring ps, char** s, int* l)
{
    *l = ps->len;
    *s = (char*)&ps->data;
}

/* pstring -> (char*, length) in place (pointer rewritten to the data) */
void cpstrp2cstrl(pstring* ps, int* l)
{
    *l = (*ps)->len;
    *ps = (pstring)&((*ps)->data);
}

/* fill the buffer past the C string with spaces, including the terminator */
void cstr2pad(char* cs, int l)
{
    while (l && *cs) { l--; cs++; }
    while (l) { l--; *cs++ = ' '; }
}

/* remove right space padding from a (string, length) pair by trimming length */
void rempad(char* cs, int* l)
{
    cs += *l-1;
    while (*l && *cs == ' ') { (*l)--; cs--; }
}

/*
 * Counted Pascaline string -> zero-terminated C string.
 *
 * Pascaline passes a string as a (pointer, length) pair that is not terminated;
 * the Ami ami_* APIs take zero-terminated C strings. The Pascaline string is
 * right-padded with spaces, so the trailing pad is trimmed (it is not part of
 * the value) before terminating -- otherwise, e.g., a space-padded file name
 * built by maknam reaches open() with trailing blanks and is not found.
 * A rotating pool of per-thread buffers lets several string arguments of one
 * call coexist.
 */
#define CSTRZBUF 8    /* number of rotating conversion buffers */
#define CSTRZLEN 2048 /* maximum converted string length; covers a full pc
                         build command (pc.pas maxlin), e.g. the static link of
                         a graphics+sound+network interpreter passed via execw */

char* cstrz(char* s, int l)
{
    static __thread char buff[CSTRZBUF][CSTRZLEN];
    static __thread int  nxt = 0;
    char* b;

    b = buff[nxt];
    nxt = (nxt+1)%CSTRZBUF;
    if (l > CSTRZLEN-1) l = CSTRZLEN-1;
    while (l && s[l-1] == ' ') l--; /* trim trailing space padding */
    memcpy(b, s, l);
    b[l] = 0;

    return (b);
}

/********************************************************************************

Call a Pascaline procedure from C

A Pascaline procedure value is a pair (code address, display pointer). The
display is the frame pointer of the lexically enclosing scope; the procedure's
prologue builds its own display from it. To call such a procedure from C we
pass the display, place the single argument in %rdi (Pascaline's first
parameter register under the amd64 SysV convention) and call the code. %rbp is
saved and restored so the C caller is unaffected.

Both generators now take the display in the static chain register, %r10 (the
nest parameter of LLVM built code, the link the AMD64 generator's prologue
copies its display from). pacall loads %rbp as well, for objects built by the
AMD64 generator before it moved to %r10; that goes once no such object is
linked any more.

********************************************************************************/

#if defined(__aarch64__) && defined(__APPLE__)

/* On a Mac the code is LLVM built for an Apple arm64 machine, which takes
   the display as its swiftself parameter, in x20 (see the LLVM code
   generator). x20 is callee saved, so it is preserved for the C caller. A
   Mach-O object names a C symbol with a leading underscore. */
__asm__ (
"    .text\n"
"    .globl _pacall\n"
"_pacall:\n"                /* void pacall(code=x0, display=x1, arg=x2) */
"    stp  x29, x30, [sp, #-32]!\n" /* preserve C frame pointer and link */
"    str  x20, [sp, #16]\n" /* and the register the display travels in */
"    mov  x9, x0\n"         /* x9 = code address */
"    mov  x20, x1\n"        /* x20 = display (static link) */
"    mov  x0, x2\n"         /* x0 = argument (Pascaline param 1) */
"    blr  x9\n"             /* enter the Pascaline procedure */
"    ldr  x20, [sp, #16]\n"
"    ldp  x29, x30, [sp], #32\n" /* restore C frame pointer and link */
"    ret\n"
);

#elif defined(__aarch64__)

/* Under arm64_sysv the display travels in the frame pointer (x29), which the
   callee's prologue stores as its caller frame pointer and pulls the display
   chain from, the same convention as the amd64 %rbp trick. */
__asm__ (
"    .text\n"
"    .globl pacall\n"
"pacall:\n"                 /* void pacall(code=x0, display=x1, arg=x2) */
"    stp  x29, x30, [sp, #-16]!\n" /* preserve C frame pointer and link */
"    mov  x9, x0\n"         /* x9 = code address */
"    mov  x29, x1\n"        /* x29 = display (static link) */
"    mov  x0, x2\n"         /* x0 = argument (Pascaline param 1) */
"    blr  x9\n"             /* enter the Pascaline procedure */
"    ldp  x29, x30, [sp], #16\n" /* restore C frame pointer and link */
"    ret\n"
);

#elif defined(_WIN32)

/* Windows x64: the C caller enters with (code=%rcx, display=%rdx, arg=%r8)
   per the win64 convention, and the Pascaline side uses the same convention
   (parameter 1 in %rcx) with the display carried in %rbp as on SysV. The
   win64 shadow space is allocated for the callee. */
__asm__ (
"    .text\n"
"    .globl pacall\n"
"pacall:\n"                 /* void pacall(code=%rcx, display=%rdx, arg=%r8) */
"    push %rbp\n"           /* preserve C frame pointer */
"    mov  %rcx, %rax\n"     /* %rax = code address */
"    mov  %rdx, %rbp\n"     /* %rbp = display (static link) */
"    mov  %rdx, %r10\n"     /* %r10 = the same, the static chain register */
"    mov  %r8,  %rcx\n"     /* %rcx = argument (Pascaline param 1) */
"    sub  $32, %rsp\n"      /* win64 shadow space */
"    call *%rax\n"          /* enter the Pascaline procedure */
"    add  $32, %rsp\n"
"    pop  %rbp\n"           /* restore C frame pointer */
"    ret\n"
);

#else

__asm__ (
"    .text\n"
"    .globl pacall\n"
"pacall:\n"                 /* void pacall(code=%rdi, display=%rsi, arg=%rdx) */
"    push %rbp\n"           /* preserve C frame pointer */
"    mov  %rdi, %rax\n"     /* %rax = code address */
"    mov  %rsi, %rbp\n"     /* %rbp = display (static link) */
"    mov  %rsi, %r10\n"     /* %r10 = the same, for LLVM built code */
"    mov  %rdx, %rdi\n"     /* %rdi = argument (Pascaline param 1) */
"    call *%rax\n"          /* enter the Pascaline procedure */
"    pop  %rbp\n"           /* restore C frame pointer */
"    ret\n"
);

#endif

/********************************************************************************

Callback thunks

Ami stores a callback as a single C function pointer and calls it later
(deferred). A Pascaline procedure is two words (code, display), so it cannot be
handed over directly. For each installed callback we build a small machine code
thunk that captures (code, display) and the dispatcher address, and presents the
plain C function pointer Ami expects. When Ami calls the thunk, the
thunk tail-calls the dispatcher, which converts arguments and uses pacall() to
enter the Pascaline procedure with the captured display.

The thunks live in a fixed executable pool, so they persist for the life of the
program. The dispatcher is supplied by the caller, because converting the event
record is specific to each binding's module.

********************************************************************************/

#define THUNKSZ 48  /* bytes reserved per thunk */
#define NTHUNK  64  /* number of thunks in the pool */

static unsigned char* thunkpool = 0; /* executable thunk pool */
static int            thunknext = 0; /* next free thunk */

static unsigned char* thunkalloc(void)
{
#ifdef _WIN32
    if (!thunkpool)
        thunkpool = VirtualAlloc(NULL, THUNKSZ*NTHUNK, MEM_COMMIT|MEM_RESERVE,
                                 PAGE_EXECUTE_READWRITE);
#elif defined(__APPLE__)
    /* An Apple arm64 machine gives writable and executable memory only as
       MAP_JIT, which is one or the other at a time, by thread: see the
       write protection calls around the writing of a thunk. */
    if (!thunkpool)
        thunkpool = mmap(0, THUNKSZ*NTHUNK, PROT_READ|PROT_WRITE|PROT_EXEC,
                         MAP_PRIVATE|MAP_ANONYMOUS|MAP_JIT, -1, 0);
#else
    if (!thunkpool)
        thunkpool = mmap(0, THUNKSZ*NTHUNK, PROT_READ|PROT_WRITE|PROT_EXEC,
                         MAP_PRIVATE|MAP_ANONYMOUS, -1, 0);
#endif
    return thunkpool+(thunknext++ % NTHUNK)*THUNKSZ;
}

#if defined(__aarch64__)

/* build a thunk: void thunk(void* arg) -> dispatch(code, display, arg).
   Five instructions and three literals: move the argument up, load the
   captured words from the trailing literal pool, and tail call the
   dispatcher. The instruction cache is flushed over the new code. */
void* mkevtthunk(void* code, void* display, void* dispatch)
{
    unsigned char* t = thunkalloc();
    unsigned int* i = (unsigned int*)t;
    void** lit = (void**)(t+24);

#ifdef __APPLE__
    pthread_jit_write_protect_np(0); /* make the pool writable for this thread */
#endif
    i[0] = 0xaa0003e2;                       /* mov x2, x0     (arg -> arg3)  */
    i[1] = 0x58000000 | (5<<5) | 0;          /* ldr x0, lit[0] (code, arg1)   */
    i[2] = 0x58000000 | (6<<5) | 1;          /* ldr x1, lit[1] (display, arg2)*/
    i[3] = 0x58000000 | (7<<5) | 9;          /* ldr x9, lit[2] (dispatch)     */
    i[4] = 0xd61f0120;                       /* br  x9                        */
    lit[0] = code;
    lit[1] = display;
    lit[2] = dispatch;
#ifdef __APPLE__
    pthread_jit_write_protect_np(1); /* and executable again */
#endif
    __builtin___clear_cache((char*)t, (char*)(t+THUNKSZ));

    return t;
}

#elif defined(_WIN32)

/* emit a movabs of a 64 bit immediate into a register (opcode selects reg) */
static unsigned char* emitimm(unsigned char* p, unsigned char op, void* val)
{
    *p++ = 0x48; *p++ = op;
    memcpy(p, &val, 8);
    return p+8;
}

/* build a thunk: void thunk(void* arg) -> dispatch(code, display, arg).
   Windows x64 convention: the incoming argument is in %rcx and the
   dispatcher takes (code=%rcx, display=%rdx, arg=%r8). */
void* mkevtthunk(void* code, void* display, void* dispatch)
{
    unsigned char* t = thunkalloc();
    unsigned char* p = t;

    *p++ = 0x49; *p++ = 0x89; *p++ = 0xc8;   /* mov  %rcx,%r8   (arg -> arg3) */
    p = emitimm(p, 0xba, display);           /* movabs display,%rdx (arg2)    */
    p = emitimm(p, 0xb9, code);              /* movabs code,%rcx    (arg1)    */
    p = emitimm(p, 0xb8, dispatch);          /* movabs dispatch,%rax          */
    *p++ = 0xff; *p++ = 0xe0;                /* jmp  *%rax                    */

    return t;
}

#else

/* emit a movabs of a 64 bit immediate into a register (opcode selects reg) */
static unsigned char* emitimm(unsigned char* p, unsigned char op, void* val)
{
    *p++ = 0x48; *p++ = op;
    memcpy(p, &val, 8);
    return p+8;
}

/* build a thunk: void thunk(void* arg) -> dispatch(code, display, arg) */
void* mkevtthunk(void* code, void* display, void* dispatch)
{
    unsigned char* t = thunkalloc();
    unsigned char* p = t;

    *p++ = 0x48; *p++ = 0x89; *p++ = 0xfa;   /* mov  %rdi,%rdx  (arg -> arg3)  */
    p = emitimm(p, 0xbe, display);           /* movabs display,%rsi (arg2)    */
    p = emitimm(p, 0xbf, code);              /* movabs code,%rdi    (arg1)    */
    p = emitimm(p, 0xb8, dispatch);          /* movabs dispatch,%rax          */
    *p++ = 0xff; *p++ = 0xe0;                /* jmp  *%rax                    */

    return t;
}

#endif
