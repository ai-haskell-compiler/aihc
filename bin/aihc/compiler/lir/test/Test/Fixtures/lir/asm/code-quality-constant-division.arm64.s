	.text
	.p2align 2
_main:
	ldr x17, =0x2aaaaaaaaaaaaaab
	smulh x8, x19, x17
	mul x9, x19, x17
	asr x8, x8, #2
	lsr x9, x19, #63
	add x0, x8, x9
	mov x17, #24
	mul x8, x0, x17
	sub x1, x19, x8
	asr x8, x19, #63
	lsr x8, x8, #63
	add x8, x19, x8
	and x8, x8, #0xfffffffffffffffe
	sub x2, x19, x8
	ret
