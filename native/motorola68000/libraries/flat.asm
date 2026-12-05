; Static archive composition for the Native flat output stream.
	.module opforge.flat
	.cpu 68020
	.use opforge.assembler.output.flat as flat
	.section flat_api_code, kind=code
	.pub
; A0=flat.Frame. Both entry points use the shared stream provider ABI.
beginStream	.block
	jmp flat.begin
	.bend  ; beginStream
nextChunk	.block
	jmp flat.next
	.bend  ; nextChunk
	.endsection
	.output "build/opforge-flat.lib", format=hunklib, sections=flat_api_code,flat_stream_code, exports=first
	.endmodule
