; Inline calls through an AmigaOS library's public base and vector.
; @opforge-owner: amigaos.calls
	.module amigaos.calls
	.pub
; The library alias must export base and the requested vector. Reload A6
; for every call. Arguments, results, scratch registers and CCR follow the ABI.
call	.segment library, vector
	movea.l .1.base, a6
	jsr .1..2(a6)
	.endsegment

	.statement LIBCALL long:library "," long:vector
	movea.l .1.base, a6
	jsr .1..2(a6)
	.endstatement
	.endmodule
