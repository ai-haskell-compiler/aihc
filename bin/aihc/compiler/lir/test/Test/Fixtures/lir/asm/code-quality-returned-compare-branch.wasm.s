# Lir module compiled by Aihc.Wasm.Lir.
	.text
	.functype	aihc_lir_trap (i32, i64) -> ()
	.functype	done (i32, i32, i32, i32, i32) -> ()
	.functype	again (i32, i32, i32, i32, i32) -> ()
	.functype	.Lupdate (i32, i32, i32, i32, i32) -> ()
	.tabletype	__indirect_function_table, funcref

	.section	.text..Lupdate,"",@
	.type	.Lupdate,@function
.Lupdate:
	.functype	.Lupdate (i32, i32, i32, i32, i32) -> ()
	.local	i64
	block
	block
# entry
	local.get	4
	i64.load	0
	local.tee	5
	i64.const	55
	i64.and
	i64.const	36
	i64.eq
	if
	br	1
	end_if
# inl0$address
	local.get	5
	i32.wrap_i64
	i32.load8_u	36
	i32.const	1
	i32.eq
	if
	br	1
	end_if
	br	1
	end_block
	block
# ready_check
	local.get	4
	i32.load	8
	i64.load	0
	local.tee	5
	i64.const	4
	i64.and
	i64.const	0
	i64.ne
	if
# inl1$tag_word
	local.get	5
	i64.const	3
	i64.and
	i64.const	0
	i64.eq
	if
	br	2
	end_if
	br	2
	end_if
# inl1$address
	local.get	5
	i32.wrap_i64
	i32.load8_u	36
	i64.extend_i32_u
	i64.const	0
	i64.eq
	if
	br	1
	end_if
	br	1
	end_block
# finished
	local.get	0
	local.get	1
	local.get	2
	local.get	3
	local.get	4
	return_call	done
	end_block
# shared
	local.get	0
	local.get	1
	local.get	2
	local.get	3
	local.get	4
	return_call	again
	end_function

	.no_dead_strip	__indirect_function_table

