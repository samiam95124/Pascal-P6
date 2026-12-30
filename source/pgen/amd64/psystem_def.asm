################################################################################
#
# psystem undefined checking entry stubs.
#
# The entries generated code calls to check, set, clear and copy the defined
# state of locations (see doc/undefined.md and the CHKDEF section of
# psystem.c). They are part of the checking runtime only, psystem_chk.a.
#
# Generated code makes these calls in the middle of evaluating an expression,
# with values in any register. So that it need not arrange for that, the stubs
# take their parameters on the stack, remove them on return, and keep every
# register and the flags as they were. The stack need not be aligned at the
# call.
#
# A check or a set of up to 8 locations, which is nearly all of them, is done
# here on the bitmaps of the runtime (see psystem_defreg in psystem.c), saving
# only the few registers that takes. Anything else, and a check that fails,
# goes to the runtime.
#
# The parameters are pushed in order, and the last pushed is listed first:
#
# psystem_chkdefs - line, module name, length, address
# psystem_setdefs - length, address
# psystem_clrdefs - length, address
# psystem_cpydefs - length, source address, destination address
# psystem_chkrpts - line, module name, pointer
# psystem_extdefs - marker of the module called
#
################################################################################

        .text

# offsets of the parameters from the frame the stubs set up
p1      =       96
p2      =       104
p3      =       112
p4      =       120

#
# save all that the called routine could change, and align the stack
#
        .macro  defsave
        pushfq
        pushq   %rax
        pushq   %rcx
        pushq   %rdx
        pushq   %rsi
        pushq   %rdi
        pushq   %r8
        pushq   %r9
        pushq   %r10
        pushq   %r11
        pushq   %rbp
        movq    %rsp,%rbp
        subq    $256,%rsp
        andq    $0xfffffffffffffff0,%rsp
        movdqa  %xmm0,0(%rsp)
        movdqa  %xmm1,16(%rsp)
        movdqa  %xmm2,32(%rsp)
        movdqa  %xmm3,48(%rsp)
        movdqa  %xmm4,64(%rsp)
        movdqa  %xmm5,80(%rsp)
        movdqa  %xmm6,96(%rsp)
        movdqa  %xmm7,112(%rsp)
        movdqa  %xmm8,128(%rsp)
        movdqa  %xmm9,144(%rsp)
        movdqa  %xmm10,160(%rsp)
        movdqa  %xmm11,176(%rsp)
        movdqa  %xmm12,192(%rsp)
        movdqa  %xmm13,208(%rsp)
        movdqa  %xmm14,224(%rsp)
        movdqa  %xmm15,240(%rsp)
        cld
        .endm

#
# restore, and return removing the given bytes of parameters
#
        .macro  defrest parms
        movdqa  0(%rsp),%xmm0
        movdqa  16(%rsp),%xmm1
        movdqa  32(%rsp),%xmm2
        movdqa  48(%rsp),%xmm3
        movdqa  64(%rsp),%xmm4
        movdqa  80(%rsp),%xmm5
        movdqa  96(%rsp),%xmm6
        movdqa  112(%rsp),%xmm7
        movdqa  128(%rsp),%xmm8
        movdqa  144(%rsp),%xmm9
        movdqa  160(%rsp),%xmm10
        movdqa  176(%rsp),%xmm11
        movdqa  192(%rsp),%xmm12
        movdqa  208(%rsp),%xmm13
        movdqa  224(%rsp),%xmm14
        movdqa  240(%rsp),%xmm15
        movq    %rbp,%rsp
        popq    %rbp
        popq    %r11
        popq    %r10
        popq    %r9
        popq    %r8
        popq    %rdi
        popq    %rsi
        popq    %rdx
        popq    %rcx
        popq    %rax
        popfq
        ret     $\parms
        .endm

#
# The tracked regions of the runtime: the offsets in a region, the length of
# one, and the number of them
#
rgbase  =       0
rgmap   =       16
rgsize  =       24
rglen   =       48
rgnum   =       3

#
# Find the bits of a short run of locations. Expects the address in rax and
# the length in rcx. If the run is longer than 8, goes to the label slow. If
# the address is in no tracked region, goes to the label done. Otherwise
# returns:
#
# rdx - the address of the word of the bitmap the bits lie in
# esi - the mask of the bits, in place in the word
#
# Uses rax and rcx.
#
        .macro  deffind slow, done
        cmpq    $8,%rcx
        ja      \slow
        leaq    psystem_defreg(%rip),%rdx
        movq    $rgnum,%rsi
1:
        subq    rgbase(%rdx),%rax       # find offset in region
        cmpq    rgsize(%rdx),%rax       # within it
        jb      2f                      # yes
        addq    rgbase(%rdx),%rax       # restore address
        addq    $rglen,%rdx             # next region
        decq    %rsi
        jnz     1b
        jmp     \done
2:
        movq    rgmap(%rdx),%rdx        # index bitmap
        movl    $1,%esi                 # make mask of the length
        shll    %cl,%esi
        decl    %esi
        movq    %rax,%rcx               # position mask at the first bit
        andl    $7,%ecx
        shll    %cl,%esi
        shrq    $3,%rax                 # index the word
        addq    %rax,%rdx
        .endm

################################################################################
#
# Check locations defined
#
################################################################################

        .globl  psystem_chkdefs
        .type   psystem_chkdefs, @function
psystem_chkdefs:
        pushfq
        pushq   %rax
        pushq   %rcx
        pushq   %rdx
        pushq   %rsi
        movq    72(%rsp),%rax           # address
        movq    64(%rsp),%rcx           # length
        deffind 8f, 9f
        movzwl  (%rdx),%eax             # get the bits
        andl    %esi,%eax
        cmpl    %esi,%eax               # all set
        jne     8f                      # no, go fail
9:
        popq    %rsi
        popq    %rdx
        popq    %rcx
        popq    %rax
        popfq
        ret     $32
8:
        popq    %rsi
        popq    %rdx
        popq    %rcx
        popq    %rax
        popfq
        defsave
        movq    p4(%rbp),%rdi           # address
        movq    p3(%rbp),%rsi           # length
        movq    p2(%rbp),%rdx           # module name
        movq    p1(%rbp),%rcx           # line
        call    psystem_chkdefl
        defrest 32

################################################################################
#
# Set locations defined
#
################################################################################

        .globl  psystem_setdefs
        .type   psystem_setdefs, @function
psystem_setdefs:
        pushfq
        pushq   %rax
        pushq   %rcx
        pushq   %rdx
        pushq   %rsi
        movq    56(%rsp),%rax           # address
        movq    48(%rsp),%rcx           # length
        deffind 8f, 9f
        orw     %si,(%rdx)              # set the bits
9:
        popq    %rsi
        popq    %rdx
        popq    %rcx
        popq    %rax
        popfq
        ret     $16
8:
        popq    %rsi
        popq    %rdx
        popq    %rcx
        popq    %rax
        popfq
        defsave
        movq    p2(%rbp),%rdi           # address
        movq    p1(%rbp),%rsi           # length
        call    psystem_setdef
        defrest 16

################################################################################
#
# Set locations undefined
#
################################################################################

        .globl  psystem_clrdefs
        .type   psystem_clrdefs, @function
psystem_clrdefs:
        defsave
        movq    p2(%rbp),%rdi           # address
        movq    p1(%rbp),%rsi           # length
        call    psystem_clrdef
        defrest 16

################################################################################
#
# Copy defined state of locations
#
################################################################################

        .globl  psystem_cpydefs
        .type   psystem_cpydefs, @function
psystem_cpydefs:
        defsave
        movq    p3(%rbp),%rdi           # destination address
        movq    p2(%rbp),%rsi           # source address
        movq    p1(%rbp),%rdx           # length
        call    psystem_cpydef
        defrest 24

################################################################################
#
# Check pointer used after dispose
#
################################################################################

        .globl  psystem_chkrpts
        .type   psystem_chkrpts, @function
psystem_chkrpts:
        defsave
        movq    p3(%rbp),%rdi           # pointer
        movq    p2(%rbp),%rsi           # module name
        movq    p1(%rbp),%rdx           # line
        call    psystem_chkrptl
        defrest 24

################################################################################
#
# Set all defined after a call out of the module
#
# The parameter is the marker of the module called, which is zero if it does
# not keep the defined state. If so, all is taken as defined.
#
################################################################################

        .globl  psystem_extdefs
        .type   psystem_extdefs, @function
psystem_extdefs:
        defsave
        cmpq    $0,p1(%rbp)             # module keeps the defined state
        jne     1f                      # yes, nothing to do
        call    psystem_extdef
1:
        defrest 8

        .section .note.GNU-stack,"",@progbits
