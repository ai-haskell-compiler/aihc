# Lir module compiled by Aihc.Wasm.Lir.
	.text
	.functype	aihc_lir_trap (i32, i64) -> ()
	.functype	.Lmain (i64) -> (i64, i64, i64)
	.tabletype	__indirect_function_table, funcref

	.section	.text..Lmain,"",@
	.type	.Lmain,@function
.Lmain:
	.functype	.Lmain (i64) -> (i64, i64, i64)
# entry
	i64.const	24
	i64.eqz
	if
	i32.const	.Llir_trap_0
	i64.const	24
	call	aihc_lir_trap
	unreachable
	end_if
	local.get	0
	i64.const	-9223372036854775808
	i64.eq
	i64.const	24
	i64.const	-1
	i64.eq
	i32.and
	if
	i32.const	.Llir_trap_1
	i64.const	16
	call	aihc_lir_trap
	unreachable
	end_if
	local.get	0
	i64.const	24
	i64.div_s
	i64.const	24
	i64.eqz
	if
	i32.const	.Llir_trap_0
	i64.const	24
	call	aihc_lir_trap
	unreachable
	end_if
	local.get	0
	i64.const	24
	i64.rem_s
	i64.const	2
	i64.eqz
	if
	i32.const	.Llir_trap_0
	i64.const	24
	call	aihc_lir_trap
	unreachable
	end_if
	local.get	0
	i64.const	2
	i64.rem_s
	return
	end_function

	.type	.Llir_trap_0,@object
	.section	.rodata..Llir_trap_0,"",@
.Llir_trap_0:
	.ascii	"integer division by zero"
	.size	.Llir_trap_0, 24

	.type	.Llir_trap_1,@object
	.section	.rodata..Llir_trap_1,"",@
.Llir_trap_1:
	.ascii	"integer overflow"
	.size	.Llir_trap_1, 16

	.no_dead_strip	__indirect_function_table

