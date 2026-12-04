; AmigaOS runtime composition of the Native assembler.
	.module opforge.library.image
	.cpu 68020
	.use amigaos.library.output as libout
	.use opforge.assembler.driver as driver
	.use opforge.library.interface as interface
	.section api_code, kind=code
	.pub
; A6=opened library base, A0=Request, A1=Result. The engine owns the ABI.
assemble	.block
	jmp driver.assemble
	.bend  ; assemble
	.endsection
	.output "opforge.library", format=hunk, sections=api_code, code, data, bss, prepare=libout.resident(version=interface.VERSION, revision=interface.REVISION, vectors={assemble})
	.endmodule
