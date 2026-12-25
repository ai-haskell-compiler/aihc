	.text
	.p2align 2
_sink:
	cbnz x20, .Llir_0_1
.Llir_0_2:
	mov x0, #0
	ret
.Llir_0_1:
	ldp x8, x19, [x19, #8]
	add x0, x8, x19
	ret
	.text
	.p2align 2
_stay:
	ldr x0, [x19, #8]
	cbnz x20, .Llir_1_1
.Llir_1_2:
	ret
.Llir_1_1:
	add x8, x0, #1
	mov x0, x8
	ret
