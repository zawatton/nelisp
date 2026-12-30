.intel_syntax noprefix
.text
nl_win_setjmp:
 mov [rcx],rbx
 mov [rcx+8],rbp
 mov [rcx+16],rsi
 mov [rcx+24],rdi
 mov [rcx+32],r12
 mov [rcx+40],r13
 mov [rcx+48],r14
 mov [rcx+56],r15
 lea rax,[rsp+8]
 mov [rcx+64],rax
 mov rax,[rsp]
 mov [rcx+72],rax
 xor eax,eax
 ret
nl_win_longjmp:
 mov rbx,[rcx]
 mov rbp,[rcx+8]
 mov rsi,[rcx+16]
 mov rdi,[rcx+24]
 mov r12,[rcx+32]
 mov r13,[rcx+40]
 mov r14,[rcx+48]
 mov r15,[rcx+56]
 mov rsp,[rcx+64]
 mov eax,edx
 jmp qword ptr [rcx+72]
nl_win_switch:
 push rbp
 mov rbp,rsp
 push rbx
 push rsi
 push rdi
 push r12
 push r13
 push r14
 push r15
 sub rsp,168
 movaps [rsp],xmm6
 movaps [rsp+16],xmm7
 movaps [rsp+32],xmm8
 movaps [rsp+48],xmm9
 movaps [rsp+64],xmm10
 movaps [rsp+80],xmm11
 movaps [rsp+96],xmm12
 movaps [rsp+112],xmm13
 movaps [rsp+128],xmm14
 movaps [rsp+144],xmm15
 mov r10,[rbp+48]
 mov r12,[rip+STACK_TOP]
 test r12,r12
 jz 2f
 mov r14,[rip+CONTROL]
 test r14,r14
 jz 1f
 cmp r14d,dword ptr gs:[0x48]
 jne 2f
1:
 cmp rsp,[rip+STACK_LOW]
 jb 3f
 cmp rsp,r12
 jb 2f
3:
 mov r13,qword ptr gs:[8]
 mov r14,qword ptr gs:[16]
 mov r15,qword ptr gs:[0x1478]
 mov qword ptr gs:[8],r12
 mov rbx,[rip+STACK_LIMIT]
 mov qword ptr gs:[16],rbx
 mov rbx,[rip+STACK_LOW]
 mov qword ptr gs:[0x1478],rbx
 mov rbx,rsp
 mov rsp,r12
 sub rsp,48
 mov [rsp+32],r10
 call rax
 mov rsp,rbx
 mov qword ptr gs:[8],r13
 mov qword ptr gs:[16],r14
 mov qword ptr gs:[0x1478],r15
 jmp 4f
2:
 sub rsp,48
 mov [rsp+32],r10
 call rax
 add rsp,48
4:
 movaps xmm6,[rsp]
 movaps xmm7,[rsp+16]
 movaps xmm8,[rsp+32]
 movaps xmm9,[rsp+48]
 movaps xmm10,[rsp+64]
 movaps xmm11,[rsp+80]
 movaps xmm12,[rsp+96]
 movaps xmm13,[rsp+112]
 movaps xmm14,[rsp+128]
 movaps xmm15,[rsp+144]
 add rsp,168
 pop r15
 pop r14
 pop r13
 pop r12
 pop rdi
 pop rsi
 pop rbx
 pop rbp
 ret
