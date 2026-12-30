; Bounded ExprVM input in the ordinary AmigaOS host.
; @opforge-owner: opforge.vm.exprvm.readers
	.module opforge.vm.exprvm.readers
	.cpu 68020
LOAD_BYTE	.macro
	moveq #0, d1
	move.b (a4)+, d1
	.endmacro
LOAD_WORD	.macro
	move.w (a4)+, d1
	ror.w #8, d1
	.endmacro
LOAD_LONG	.macro
	move.l (a4)+, d1
	ror.w #8, d1
	swap d1
	ror.w #8, d1
	.endmacro
	.include "readers.i"
	.endmodule
