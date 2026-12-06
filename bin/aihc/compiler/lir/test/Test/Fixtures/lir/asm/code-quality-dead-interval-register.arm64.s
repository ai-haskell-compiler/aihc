	.text
	.p2align 2
_pick:
	stp x29, x30, [sp, #-16]!
	mov x29, sp
	sub sp, sp, #16
	mov x17, #3
	mul x8, x1, x17
	cbz x1, .Llir_0_1
.Llir_0_2:
	add x0, x8, x1
	mov sp, x29
	ldp x29, x30, [sp], #16
	ret
.Llir_0_1:
	ldp x1, x16, [x0]
	str x16, [sp]
	ldr x16, [x0, #16]
	str x16, [sp, #8]
	ldp x12, x13, [x0, #24]
	ldp x2, x3, [x0, #40]
	ldp x4, x5, [x0, #56]
	ldp x6, x7, [x0, #72]
	ldp x8, x9, [x0, #88]
	ldp x10, x11, [x0, #104]
	ldr x0, [x0, #120]
	add x11, x11, x0
	add x10, x10, x11
	add x9, x9, x10
	add x8, x8, x9
	add x7, x7, x8
	add x6, x6, x7
	add x5, x5, x6
	add x4, x4, x5
	add x3, x3, x4
	add x2, x2, x3
	add x13, x13, x2
	add x12, x12, x13
	add x12, x16, x12
	ldr x16, [sp]
	add x12, x16, x12
	add x0, x1, x12
	mov sp, x29
	ldp x29, x30, [sp], #16
	ret
