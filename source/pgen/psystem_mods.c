/*******************************************************************************
*                                                                              *
*                         MODULE INITIALIZATION CHAIN                          *
*                                                                              *
* Shared by the AMD64 and LLVM targets on linux. Each Pascal object places the *
* address of its entry in the psystem_llvm_mods section; the linker            *
* concatenates the entries in link order, which is the initialization order pc *
* established, and provides the bounds of the section. main calls the first    *
* entry through psystem_llvm_nextmod; each entry runs its initializer, calls   *
* psystem_llvm_nextmod for the modules after it, and runs its finalizer when   *
* that returns, so that the modules nest as they did when each object fell     *
* through the end of its text into the next.                                   *
*                                                                              *
* The section bounds (__start_ and __stop_ of a section named as a C           *
* identifier) are a GNU ld feature, also provided by gold and lld. They are    *
* weak, so a link without any entry resolves to an empty chain.                *
*                                                                              *
* On a Mac the object format is Mach-O, where a section is named by segment    *
* and section (__DATA,__p6_mods, as the LLVM target names it there) and the    *
* linker provides its bounds under the section$start and section$end names,    *
* empty where no object has the section.                                       *
*                                                                              *
*******************************************************************************/

#include <stdio.h>
#include <stdlib.h>

#if defined(__APPLE__)
extern void (*__start_psystem_llvm_mods[])(void)
    __asm__("section$start$__DATA$__p6_mods");
extern void (*__stop_psystem_llvm_mods[])(void)
    __asm__("section$end$__DATA$__p6_mods");
#else
extern void (*__start_psystem_llvm_mods[])(void) __attribute__((weak));
extern void (*__stop_psystem_llvm_mods[])(void) __attribute__((weak));
#endif

static int modidx = 0; /* next entry to call */

/* call the next module in the initialization chain */
void psystem_llvm_nextmod(void)
{
    /* The bounds are read through volatile pointers: they are two symbols
       to the compiler, which may otherwise take them never to be equal and
       drop the test for an empty chain. */
    void (**volatile lo)(void) = __start_psystem_llvm_mods;
    void (**volatile hi)(void) = __stop_psystem_llvm_mods;
    void (*f)(void);

    if (modidx == 0 && lo == hi) {

        /* nothing registered: the program's objects were built by a generator
           that chained the modules by falling through, before the section.
           Without this the program would exit having run nothing. */
        fprintf(stderr, "*** No module in the initialization chain: "
                        "the objects predate it, rebuild them (pc -r)\n");
        exit(1);

    }
    if (&lo[modidx] < hi) {
        f = lo[modidx];
        modidx++;
        f();
    }
}
