	.text
	.p2align 2
_update:
	ldr x8, [x23]
	mov x17, #55
	and x9, x8, x17
	cmp x9, #36
	b.eq .Llir_0_2
.Llir_0_1:
	ldrb w8, [x8, #36]
	cmp x8, #1
	b.eq .Llir_0_2
.Llir_0_6:
	b _again
.Llir_0_2:
	ldr x8, [x23, #8]
	ldr x8, [x8]
	tbnz x8, #2, .Llir_0_3
.Llir_0_4:
	ldrb w8, [x8, #36]
	cbnz x8, .Llir_0_6
.Llir_0_5:
	b _done
.Llir_0_3:
	tst x8, #0x3
	b.ne .Llir_0_6
	b .Llir_0_5
