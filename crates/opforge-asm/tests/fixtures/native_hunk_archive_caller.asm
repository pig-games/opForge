; Link against the archive using only its Hunk stream members.
	.module main
	.cpu 68020
	.linklib "build/opforge-hunk.lib", begin=opforge.hunk.beginStream, next=opforge.hunk.nextChunk
	.section entry, kind=code
start	.block
	lea Stream, a0
	jsr begin
	bne.s bad
	lea Stream, a0
	jsr next
	bne.s bad
	cmpi.l #24, d1
	bne.s bad
	cmpi.l #$3f3, (a0)
	bne.s bad
	moveq #0, d0
	rts
bad
	moveq #20, d0
	rts
	.bend  ; start
	.endsection
	.section data, kind=data
	.align 4
; hunk.Frame points at one executable hunk containing an RTS.
Image	.long Part, 1, 0
Part	.word 1, 0
	.long Payload, 2, 2, 0, 0, 0, 0
Payload	.word $4e75
	.align 4
; hunk_stream.Frame starts with the image, metadata buffer and capacity.
Stream	.long Image, Buffer, 64
	.long 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
	.endsection
	.section bss, kind=bss
Buffer	.res byte, 64
	.endsection
	.output "caller.hunk", format=hunk, sections=entry,data,bss
	.endmodule
