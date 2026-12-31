; Copy exactly 32 disjoint bytes through postincrement operands.
; The caller owns bounds, scalar tails and the next condition-code write.
; @opforge-owner: opforge.platform.copy_span
	.module opforge.platform.copy_span
	.cpu 68020
	.pub
group	.segment source, destination
	.for 8
	move.l (.source)+, (.destination)+
	.endfor
	.endsegment
	.endmodule
