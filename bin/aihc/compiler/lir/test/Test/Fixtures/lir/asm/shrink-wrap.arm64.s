	.text
	.p2align 2
_reserve:
	ldr x8, [x19]
	cbz x8, .Llir_0_1
.Llir_0_2:
	b _next
.Llir_0_1:
	stp x29, x30, [sp, #-32]!
	add x1, sp, #16
	str x20, [x1]
	mov x0, x19
	bl _collect
	add x8, sp, #16
	ldr x20, [x8]
	ldp x29, x30, [sp], #32
	b .Llir_0_2
