/* SPDX-License-Identifier: GPL-3.0-or-later */
/* A hand-built NeLisp ABI probe.  Ports are installed by the test driver. */
.text
.globl top_level_run
.type top_level_run,@function
top_level_run:
    ret
.size top_level_run, .-top_level_run

.macro port n
    movq freloc_link_table@GOTPCREL(%rip), %r11
    movq (%r11), %r11
    call *8*\n(%r11)
.endm

.macro unlink
    movq current_thread_reloc@GOTPCREL(%rip), %rax
    movq (%rax), %rax
    movq (%rax), %rax
    movq 0x68(%rax), %rdx
    movq 0x20(%rdx), %rcx
    movq %rcx, 0x68(%rax)
.endm

.macro probe name, type
.globl \name
.type \name,@function
\name:
    subq $56, %rsp
    movq %r12, 40(%rsp)
    movq %rdi, 0(%rsp)
    movq %rsi, 8(%rsp)
    movq %rsi, 32(%rsp)           /* Dedicated continuation spill. */
    xorl %edi, %edi
    movq %rsp, %rsi
    port 2                       /* Publish map 0: tag and live word. */
    movq 0(%rsp), %rdi
    movl $\type, %esi
    port 0                       /* push_handler */
    leaq 0x40(%rax), %rdi
    movq $123, %r12
    call _setjmp@PLT
    testl %eax, %eax
    jne .Lland\@
    movq $456, %r12
    movq $0, 8(%rsp)             /* Clobber the handler's live slot. */
    movl $1, %edi
    xorl %esi, %esi
    port 2                       /* Publish map 1: empty. */
    port 3                       /* record_unwind_protect */
    port 1                       /* Call the guarded Lisp code. */
    movq %rax, 16(%rsp)
    movl $2, %edi
    leaq 16(%rsp), %rsi
    port 2                       /* Publish result before unbind. */
    port 4                       /* unbind_n */
    unlink
    jmp .Lreturn\@
.Lland\@:
    cmpq $123, %r12              /* Private longjmp restored r12. */
    jne .Lbad\@
    movq 32(%rsp), %rsi
    movq %rsi, 8(%rsp)
    unlink
    movq 0x18(%rdx), %rax        /* fetch-handler */
    movq %rax, 16(%rsp)
    movl $3, %edi
    leaq 8(%rsp), %rsi
    port 2                       /* Publish restored slot and exit value. */
    port 5                       /* Check identity after GC in landing pad. */
.Lreturn\@:
    movq 16(%rsp), %rax
    movq 40(%rsp), %r12
    addq $56, %rsp
    ret
.Lbad\@:
    ud2
.size \name, .-\name
.endm

probe nc4_condition, 1
probe nc4_catch, 0

.data
.p2align 3
.globl current_thread_reloc
.type current_thread_reloc,@object
.size current_thread_reloc,8
current_thread_reloc: .quad 0
.globl freloc_link_table
.type freloc_link_table,@object
.size freloc_link_table,8
freloc_link_table: .quad 0
.section .note.GNU-stack,"",@progbits
