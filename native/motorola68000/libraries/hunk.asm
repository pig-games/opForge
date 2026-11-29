; Static archive composition for the Native Hunk services.
	.module opforge.hunk
	.cpu 68020
	.use opforge.assembler.output.hunk_archive as archive
	.use opforge.assembler.output.hunk_link as link
	.use opforge.assembler.output.hunk_stream as stream
	.use opforge.assembler.output.hunk_image as image
	.pub
	.section hunk_archive_code, kind=code
; Entry points share the checked archive Frame ABI.
readArchive	.block
	jmp archive.read
	.bend  ; readArchive
releaseArchive	.block
	jmp archive.release
	.bend  ; releaseArchive
	.endsection
	.section hunk_link_code, kind=code
; Entry points share the linker Frame ABI.
linkImage	.block
	jmp link.build
	.bend  ; linkImage
releaseLink	.block
	jmp link.release
	.bend  ; releaseLink
	.endsection
	.section hunk_image_code, kind=code
validateImage	.block
	jmp image.validate
	.bend  ; validateImage
	.endsection
	.section hunk_stream_code, kind=code
; Entry points share the executable stream Frame ABI.
beginStream	.block
	jmp stream.begin
	.bend  ; beginStream
nextChunk	.block
	jmp stream.next
	.bend  ; nextChunk
	.endsection
	.output "build/opforge-hunk.lib", format=hunklib, sections=hunk_archive_code,hunk_link_code,hunk_stream_code,hunk_image_code,hunk_debug_code,hunk_sort_code,hunk_memory_code,hunk_stream_data, members=sections
	.endmodule
