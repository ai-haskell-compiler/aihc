	.text
	.p2align 4
enter:
	mov r14, [r14 + 8]
body:
	mov r9, [r15]
	mov r11, r14
	mov r14, r15
	mov r15, r11
	test r9, r9
	je .Llir_trap_0
	jmp r9
	.text
	.p2align 4
enter_far:
	mov r14, [r14 + 16]
	.text
	jmp body
	.text
	.p2align 4
last:
	mov r9, [r14]
	test r9, r9
	je .Llir_trap_0
	jmp r9
	.text
	.p2align 4
.Llir_trap_0:
	lea rsi, [rip + .Llir_trap_message_0]
	mov edx, 0x20
	jmp .Llir_trap
	.p2align 4
.Llir_trap:
	mov edi, 0x2
	and rsp, -0x10
	call write
	mov edi, 0x1
	call _exit
	ud2
	.section .rodata
.Llir_trap_message_0:
	.byte 0x69, 0x6e, 0x64, 0x69, 0x72, 0x65, 0x63, 0x74, 0x20, 0x63, 0x61, 0x6c, 0x6c, 0x20, 0x74, 0x6f, 0x20, 0x61, 0x20, 0x6e, 0x6f, 0x6e, 0x2d, 0x66, 0x75, 0x6e, 0x63, 0x74, 0x69, 0x6f, 0x6e, 0xa
	.section .note.GNU-stack
