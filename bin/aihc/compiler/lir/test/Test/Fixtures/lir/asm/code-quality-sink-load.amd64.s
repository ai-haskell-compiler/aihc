	.text
	.p2align 4
sink:
	test r12, r12
	jne .Llir_0_1
.Llir_0_2:
	xor eax, eax
	ret
.Llir_0_1:
	mov r9, [rbx + 8]
	mov rbx, [rbx + 16]
	mov rax, r9
	add rax, rbx
	ret
	.text
	.p2align 4
stay:
	mov rax, [rbx + 8]
	test r12, r12
	jne .Llir_1_1
.Llir_1_2:
	ret
.Llir_1_1:
	lea r9, [rax + 1]
	mov rax, r9
	ret
	.section .note.GNU-stack
