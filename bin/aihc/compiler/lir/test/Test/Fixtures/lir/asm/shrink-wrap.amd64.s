	.text
	.p2align 4
reserve:
	cmp qword ptr [rbx], 0x0
	je .Llir_0_1
.Llir_0_2:
	jmp next
.Llir_0_1:
	sub rsp, 0x18
	lea r13, [rsp]
	mov [r13], r12
	mov rdi, rbx
	mov rsi, r13
	xor eax, eax
	call collect
	mov r12, [r13]
	add rsp, 0x18
	jmp .Llir_0_2
	.section .note.GNU-stack
