	.text
	.p2align 4
pick:
	sub rsp, 0x58
	mov r10d, 0x3
	mov r9, rsi
	imul r9, r10
	test rsi, rsi
	je .Llir_0_1
.Llir_0_2:
	mov rax, r9
	add rax, rsi
	add rsp, 0x58
	ret
.Llir_0_1:
	mov r11, [rdi]
	mov [rsp], r11
	mov r11, [rdi + 8]
	mov [rsp + 8], r11
	mov r11, [rdi + 16]
	mov [rsp + 16], r11
	mov r11, [rdi + 24]
	mov [rsp + 24], r11
	mov r11, [rdi + 32]
	mov [rsp + 32], r11
	mov r11, [rdi + 40]
	mov [rsp + 40], r11
	mov r11, [rdi + 48]
	mov [rsp + 48], r11
	mov r11, [rdi + 56]
	mov [rsp + 56], r11
	mov r11, [rdi + 64]
	mov [rsp + 64], r11
	mov r9, [rdi + 72]
	mov rsi, [rdi + 80]
	mov r8, [rdi + 88]
	mov rcx, [rdi + 96]
	mov rdx, [rdi + 104]
	mov rax, [rdi + 112]
	mov rdi, [rdi + 120]
	add rax, rdi
	add rdx, rax
	add rcx, rdx
	add r8, rcx
	add rsi, r8
	add r9, rsi
	add r9, r11
	mov r11, [rsp + 56]
	add r9, r11
	mov r11, [rsp + 48]
	add r9, r11
	mov r11, [rsp + 40]
	add r9, r11
	mov r11, [rsp + 32]
	add r9, r11
	mov r11, [rsp + 24]
	add r9, r11
	mov r11, [rsp + 16]
	add r9, r11
	mov r11, [rsp + 8]
	add r9, r11
	mov rax, [rsp]
	add rax, r9
	add rsp, 0x58
	ret
	.section .note.GNU-stack
