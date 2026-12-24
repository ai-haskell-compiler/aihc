# Lir module compiled by Aihc.Wasm.Lir.
	.text
	.functype	aihc_lir_trap (i32, i64) -> ()
	.functype	.Lenter (i32, i32, i32, i32, i32) -> ()
	.functype	.Lbody (i32, i32, i32, i32, i32) -> ()
	.functype	.Lenter_far (i32, i32, i32, i32, i32) -> ()
	.functype	.Llast (i32, i32, i32, i32, i32) -> ()
	.tabletype	__indirect_function_table, funcref

	.section	.text..Lenter,"",@
	.type	.Lenter,@function
.Lenter:
	.functype	.Lenter (i32, i32, i32, i32, i32) -> ()
# entry
	local.get	0
	local.get	1
	local.get	2
	local.get	3
	i32.load	8
	local.get	4
	return_call	.Lbody
	end_function

	.section	.text..Lbody,"",@
	.type	.Lbody,@function
.Lbody:
	.functype	.Lbody (i32, i32, i32, i32, i32) -> ()
	.local	i32
# entry
	local.get	4
	i32.load	0
	local.tee	5
	i32.eqz
	if
	i32.const	.Llir_trap_0
	i64.const	31
	call	aihc_lir_trap
	unreachable
	end_if
	local.get	0
	local.get	1
	local.get	2
	local.get	4
	local.get	3
	local.get	5
	return_call_indirect	__indirect_function_table, (i32, i32, i32, i32, i32) -> ()
	end_function

	.section	.text..Lenter_far,"",@
	.type	.Lenter_far,@function
.Lenter_far:
	.functype	.Lenter_far (i32, i32, i32, i32, i32) -> ()
# entry
	local.get	0
	local.get	1
	local.get	2
	local.get	3
	i32.load	16
	local.get	4
	return_call	.Lbody
	end_function

	.section	.text..Llast,"",@
	.type	.Llast,@function
.Llast:
	.functype	.Llast (i32, i32, i32, i32, i32) -> ()
	.local	i32
# entry
	local.get	3
	i32.load	0
	local.tee	5
	i32.eqz
	if
	i32.const	.Llir_trap_0
	i64.const	31
	call	aihc_lir_trap
	unreachable
	end_if
	local.get	0
	local.get	1
	local.get	2
	local.get	3
	local.get	4
	local.get	5
	return_call_indirect	__indirect_function_table, (i32, i32, i32, i32, i32) -> ()
	end_function

	.type	.Llir_trap_0,@object
	.section	.rodata..Llir_trap_0,"",@
.Llir_trap_0:
	.ascii	"indirect call to a non-function"
	.size	.Llir_trap_0, 31

	.no_dead_strip	__indirect_function_table

