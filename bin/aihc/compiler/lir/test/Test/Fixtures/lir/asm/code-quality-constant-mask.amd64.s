	.text
	.p2align 4
	.globl read_untagged
read_untagged:
	mov rax, [rbx + 8]
	ret
	.section .note.GNU-stack
