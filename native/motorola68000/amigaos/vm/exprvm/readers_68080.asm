; Bounded ExprVM input in the Apollo host. The status write replaces
; MOVZ's long-result flags. MOVEX.W preserves the high half of D1.
; @opforge-owner: opforge.vm.exprvm.readers_68080
	.module opforge.vm.exprvm.readers_68080
	.cpu 68080
LOAD_BYTE	.macro
	movz.b (a4)+, d1
	.endmacro
LOAD_WORD	.macro
	movex.w (a4)+, d1
	.endmacro
LOAD_LONG	.macro
	movex.l (a4)+, d1
	.endmacro
	.include "readers.i"
	.endmodule
