# Lir module compiled by Aihc.Wasm.Lir.
	.text
	.functype	aihc_lir_trap (i32, i64) -> ()
	.functype	.Lsink (i32, i32) -> (i64)
	.functype	.Lstay (i32, i32) -> (i64)
	.tabletype	__indirect_function_table, funcref

	.section	.text..Lsink,"",@
	.type	.Lsink,@function
.Lsink:
	.functype	.Lsink (i32, i32) -> (i64)
# entry
	local.get	1
	if
# both
	local.get	0
	i64.load	8
	local.get	0
	i64.load	16
	i64.add
	return
	end_if
# none
	i64.const	0
	return
	end_function

	.section	.text..Lstay,"",@
	.type	.Lstay,@function
.Lstay:
	.functype	.Lstay (i32, i32) -> (i64)
	.local	i64
# entry
	local.get	0
	i64.load	8
	local.set	2
	local.get	1
	if
# one
	local.get	2
	i64.const	1
	i64.add
	return
	end_if
# two
	local.get	2
	return
	end_function

	.no_dead_strip	__indirect_function_table

