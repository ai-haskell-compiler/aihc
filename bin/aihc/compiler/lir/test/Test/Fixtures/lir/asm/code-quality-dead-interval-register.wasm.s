# Lir module compiled by Aihc.Wasm.Lir.
	.text
	.functype	aihc_lir_trap (i32, i64) -> ()
	.functype	.Lpick (i32, i64) -> (i64)
	.tabletype	__indirect_function_table, funcref

	.section	.text..Lpick,"",@
	.type	.Lpick,@function
.Lpick:
	.functype	.Lpick (i32, i64) -> (i64)
	.local	i64
# entry
	local.get	1
	i64.const	3
	i64.mul
	local.set	2
	local.get	1
	i64.const	0
	i64.eq
	if
# wide
	local.get	0
	i64.load	0
	local.get	0
	i64.load	8
	local.get	0
	i64.load	16
	local.get	0
	i64.load	24
	local.get	0
	i64.load	32
	local.get	0
	i64.load	40
	local.get	0
	i64.load	48
	local.get	0
	i64.load	56
	local.get	0
	i64.load	64
	local.get	0
	i64.load	72
	local.get	0
	i64.load	80
	local.get	0
	i64.load	88
	local.get	0
	i64.load	96
	local.get	0
	i64.load	104
	local.get	0
	i64.load	112
	local.get	0
	i64.load	120
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	i64.add
	return
	end_if
# narrow
	local.get	2
	local.get	1
	i64.add
	return
	end_function

	.no_dead_strip	__indirect_function_table

