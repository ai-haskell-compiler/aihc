# Lir module compiled by Aihc.Wasm.Lir.
	.text
	.functype	aihc_lir_trap (i32, i64) -> ()
	.functype	read_untagged (i32) -> (i64)
	.tabletype	__indirect_function_table, funcref

	.section	.text.read_untagged,"",@
	.type	read_untagged,@function
	.hidden	read_untagged
	.globl	read_untagged
read_untagged:
	.functype	read_untagged (i32) -> (i64)
# entry
# untagged
	local.get	0
	i64.load	8
	return
	end_function

	.no_dead_strip	__indirect_function_table

