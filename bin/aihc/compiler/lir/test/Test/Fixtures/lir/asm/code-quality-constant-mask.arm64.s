	.text
	.p2align 2
	.globl _read_untagged
_read_untagged:
	ldr x0, [x19, #8]
	ret
