#
# Wrapper series for the gcapture module
#
# Name coining only: each entry is a jump from the Pascaline mangled symbol
# to the C wrapper function, as in graphics_wrapper.asm.
#

    .globl  gcapture.capturename$p_vc
    .globl  gcapture.capturelabel$p_vc
    .globl  gcapture.capture$p_fc
    .globl  gcapture.capture$p

    .text

gcapture.capturename$p_vc:
    jmp     wrapper_capturename

gcapture.capturelabel$p_vc:
    jmp     wrapper_capturelabel

gcapture.capture$p_fc:
    jmp     wrapper_capturef

gcapture.capture$p:
    jmp     wrapper_capture
