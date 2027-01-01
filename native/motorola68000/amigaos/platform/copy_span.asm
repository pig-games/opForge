; Copy exactly 32 disjoint bytes. The caller handles tails and sets flags.
; @opforge-owner: opforge.platform.copy_span
	.module opforge.platform.copy_span
	.cpu 68020
	.pub
.ifdef OPFORGE_NATIVE_68080
	.include "copy_span_68080.i"
.else
replay020	.segment
	.for 8
	move.l (a3)+, (a1)+
	.endfor
	.endsegment
append020	.segment
	.for 8
	move.l (a5)+, (a1)+
	.endfor
	.endsegment
.endif
	.endmodule
