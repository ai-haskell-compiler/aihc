	.text
	.p2align 4
update:
	mov r9, [r15]
	test r9b, 0x3
	je .Llir_0_1
.Llir_0_2:
	sub rsp, 0x8
	mov rdi, r15
	xor eax, eax
	call slow
	movzx rax, al
	add rsp, 0x8
.Llir_0_3:
	test rax, rax
	jne .Llir_0_4
.Llir_0_5:
	jmp again
.Llir_0_1:
	mov [r15 + 8], 0x1
.Llir_0_4:
	jmp done
	.section .note.GNU-stack
