	.text
	.p2align 4
one:
	cmp rbx, r12
	jl .Llir_0_1
.Llir_0_2:
	mov eax, 0x16
	ret
.Llir_0_1:
	mov eax, 0xb
	ret
	.text
	.p2align 4
zero:
	test rbx, rbx
	jne .Llir_1_1
.Llir_1_2:
	mov eax, 0x16
	ret
.Llir_1_1:
	mov eax, 0xb
	ret
	.section .note.GNU-stack
