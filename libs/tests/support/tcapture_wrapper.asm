#
# Wrapper series for the tcapture module
#
# Name coining only: each entry is a jump from the Pascaline mangled symbol
# to the C wrapper function, as in terminal_wrapper.asm.
#

    .globl  tcapture.capturename$p_vc
    .globl  tcapture.capture$p
    .globl  tcapture.capture$p_fc

    .text

tcapture.capturename$p_vc:
    jmp     wrapper_capturename

tcapture.capture$p:
    jmp     wrapper_capture

tcapture.capture$p_fc:
    jmp     wrapper_capturef
