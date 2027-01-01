	.text
	.p2align 4
update:
	mov r9, [r15]
	mov r8, r9
	and r8, 0x37
	cmp r8, 0x24
	je .Llir_0_2
.Llir_0_1:
	cmp byte ptr [r9 + 36], 0x1
	je .Llir_0_2
.Llir_0_6:
	jmp again
.Llir_0_2:
	mov r9, [r15 + 8]
	mov r9, [r9]
	test r9b, 0x4
	jne .Llir_0_3
.Llir_0_4:
	movzx r9, [r9 + 36]
	test r9, r9
	jne .Llir_0_6
.Llir_0_5:
	jmp done
.Llir_0_3:
	test r9b, 0x3
	jne .Llir_0_6
	jmp .Llir_0_5
	.section .note.GNU-stack
