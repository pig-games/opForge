; Opcode source for the Apollo host. Keep both postincrements explicit.
	.module main
	.cpu 68080
	.region instructions, 0, 15
	.section code, kind=code
	.for 2
	vmove16 (a3)+, (a1)+
	.endfor
	.for 2
	vmove16 (a5)+, (a1)+
	.endfor
	.endsection
	.place code in instructions
	.output "moves.bin", format=bin, sections=code
	.endmodule
