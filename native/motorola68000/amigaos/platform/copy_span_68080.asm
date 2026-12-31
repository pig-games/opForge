; Copy exactly 32 disjoint bytes through postincrement operands.
; The caller owns bounds, scalar tails and the next condition-code write.
; @opforge-owner: opforge.platform.copy_span_68080
	.module opforge.platform.copy_span_68080
	.cpu 68020
	.pub
group	.segment source, destination
	.cpu 68080
	.for 2
	vmove16 (.source)+, (.destination)+
	.endfor
	.cpu 68020
	.endsegment
	.endmodule
