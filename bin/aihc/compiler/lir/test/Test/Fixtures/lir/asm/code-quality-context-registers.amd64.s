	.text
	.p2align 4
step:
	sub rsp, 0x8
	lea rdi, [r15 + 1]
	xor eax, eax
	call work
	imul r15, rax
	add rsp, 0x8
	cmp r15, 0x64
	jl .Llir_0_1
.Llir_0_2:
	add r15, -0x64
	jmp next
.Llir_0_1:
	jmp next
	.section .note.GNU-stack
