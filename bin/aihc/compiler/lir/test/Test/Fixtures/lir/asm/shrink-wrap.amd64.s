	.text
	.p2align 4
reserve:
	cmp qword ptr [rbx], 0x0
	je .Llir_0_1
.Llir_0_2:
	jmp next
.Llir_0_1:
	sub rsp, 0x18
	lea rsi, [rsp]
	mov [rsi], r12
	mov rdi, rbx
	xor eax, eax
	call collect
	lea r9, [rsp]
	mov r12, [r9]
	add rsp, 0x18
	jmp .Llir_0_2
	.section .note.GNU-stack
