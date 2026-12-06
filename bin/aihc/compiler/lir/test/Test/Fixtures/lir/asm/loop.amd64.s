	.text
	.p2align 4
sum:
	xor eax, eax
	jmp .Llir_0_1
.Llir_0_2:
	lea r9, [rdi - 1]
	add rax, rdi
	mov rdi, r9
.Llir_0_1:
	test rdi, rdi
	jne .Llir_0_2
.Llir_0_3:
	ret
	.section .note.GNU-stack
