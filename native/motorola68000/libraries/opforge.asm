; Static composition of the Native assembler and its public request API.
	.module opforge
	.cpu 68020
	.use opforge.assembler.driver as driver
	.section api_code, kind=code
	.pub
; A0=Request, A1=Result, as in opforge.assembler.api. Tail-call the engine.
assemble	.block
	jmp driver.assemble
	.bend  ; assemble
	.endsection
	.output "build/libopforge.lib", format=hunklib, sections=api_code, code, front_code, data, bss, exports=first
	.endmodule
