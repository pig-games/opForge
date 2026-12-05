; Render a sparse BIN using the archive and the common file transport.
	.module main
	.cpu 68020
	.use amigaos.exec as exec
	.use opforge.assembler.output.flat as flat
	.use opforge.assembler.output.io as io
	.use opforge.assembler.output.stream_provider as provider
	.linklib "build/opforge-flat.lib", begin=opforge.flat.beginStream, next=opforge.flat.nextChunk
	.section entry, kind=code
start	.block
	movem.l d2/a6, -(sp)
	lea Stream, a0
	move.l #Payload, flat.Frame.Data(a0)
	move.l #PayloadEnd-Payload, flat.Frame.DataBytes(a0)
	move.l #Spans, flat.Frame.Spans(a0)
	move.l #SpansEnd-Spans, flat.Frame.SpanBytes(a0)
	move.l #Buffer, flat.Frame.Buffer(a0)
	move.w #1, flat.Frame.RangeSet(a0)
	move.w #$aa, flat.Frame.Fill(a0)
	move.l #$0ffe, flat.Frame.RangeStart(a0)
	move.l #$1009, flat.Frame.RangeEnd(a0)
	jsr begin  ; zero scratch capacity is an error
	cmpi.l #provider.ERROR, d0
	bne.w bad
	move.l #CHUNK_BYTES, flat.Frame.Capacity(a0)
	moveq #37, d1
	jsr begin
	bne.w bad
	cmpi.l #37, d1
	bne.w bad
	.exec.openLibrary lib="dos", version=36
	tst.l d0
	beq.w bad
	movea.l d0, a6
	lea Write, a0
	move.l #Path, io.Frame.Path(a0)
	move.l #next, io.Frame.Generator(a0)
	move.l #Stream, io.Frame.Context(a0)
	jsr io.write
	move.l d0, d2
	.exec.closeLibrary library=a6
	tst.l d2
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #20, d0
done
	movem.l (sp)+, d2/a6
	rts
	.bend  ; start
	.endsection

CHUNK_BYTES = 3
	.section data, kind=data
	.align 4
Spans
	.long $1000, 0, 3
	.long $1006, 3, 2
SpansEnd
Payload	.byte 1, 2, 3, $5a, $b7
PayloadEnd
Path	.null "Work:flat.bin"
	.endsection
	.section bss, kind=bss
	.align 4
Stream	.res byte, flat.FRAME_BYTES
Write	.res byte, io.FRAME_BYTES
Buffer	.res byte, CHUNK_BYTES
	.endsection
	.output "flat-caller.hunk", format=hunk, sections=entry,code,data,bss
	.endmodule
