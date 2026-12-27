	.text
	.p2align 4
main:
	mov r10, 0x2aaaaaaaaaaaaaab
	mov rax, rbx
	imul r10
	mov r8, rax
	mov r9, rdx
	sar r9, 2
	mov r8, rbx
	shr r8, 63
	add r9, r8
	mov r10d, 0x18
	mov r8, r9
	imul r8, r10
	mov r11, rbx
	sub r11, r8
	mov r8, r11
	mov rcx, rbx
	sar rcx, 63
	shr rcx, 63
	add rcx, rbx
	and rcx, -0x2
	mov r11, rbx
	sub r11, rcx
	mov rcx, r11
	mov rax, r9
	mov rdx, r8
	ret
	.section .note.GNU-stack
