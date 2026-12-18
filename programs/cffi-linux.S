/* SysV entry, without a build-time dependency on the distribution's crt objects. */
.text
.globl _start
_start:
    xor %ebp,%ebp
    mov %rdx,%r9
    pop %rsi
    mov %rsp,%rdx
    and $-16,%rsp
    push %rax
    push %rsp
    xor %r8d,%r8d
    xor %ecx,%ecx
    lea main(%rip),%rdi
    call __libc_start_main@PLT
    ud2

main:
    cmp $2,%edi
    jne invalid
    push %rbp
    mov 8(%rsi),%rdi
    mov $2,%esi                       /* RTLD_NOW */
    call dlopen@PLT
    test %rax,%rax
    jz failed
    mov %rax,handle(%rip)
    mov %rsp,original_stack(%rip)
    lea lookup(%rip),%rdi
    lea returned(%rip),%rsi
    mov $0xcf11,%eax
    syscall
    jmp finish
failed:
    call dlerror@PLT
    mov %rax,%rdi
    mov $0xcf12,%eax
    syscall
    ud2
invalid:
    mov $2,%eax
    ret

lookup:
    mov %rdi,%rsi
    mov handle(%rip),%rdi
    jmp dlsym@PLT
returned:
    mov %rax,%rdi
    mov $0xcf10,%eax
    syscall
finish:
    mov original_stack(%rip),%rsp
    xor %edi,%edi
    call exit@PLT
    ud2
.bss
.balign 8
handle: .quad 0
original_stack: .quad 0
.section .note.GNU-stack,"",@progbits
