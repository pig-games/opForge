	.module arith
	.cpu 68020
	.section entry_code, kind=code
	.pub
answer	.block
	lea answer, a2
	jsr helper
	rts
	.bend
	.endsection

	.section unused_code, kind=code
unused	.block
	jsr helper
	moveq #99, d0
	rts
	.bend
	.endsection

	.priv
	.section helper_code, kind=code
helper	.block
	lea table, a0
	move.l (a0), d0
	lea scratch, a1
	move.l d0, (a1)
	move.l (a1), d1
	rts
	.bend
	.endsection

	.section table_data, kind=data
	.long 17
table	.long 42
	.endsection

	.section scratch_bss, kind=bss
scratch	.res byte, 4
	.endsection

	.output "arith.lib", format=hunklib, sections=entry_code,unused_code,helper_code,table_data,scratch_bss, members=sections
	.endmodule
