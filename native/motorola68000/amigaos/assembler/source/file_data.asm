; Stream a binary asset into packed records or an immutable run-owned snapshot.
; No source handle, path, scratch pointer or source text enters the records.
; @opforge-owner: opforge.assembler.source.file_data

	.module opforge.assembler.source.file_data
	.cpu 68020
	.use amigaos.dos.interface as dos
	.use amigaos.exec as exec
	.use opforge.assembler.source.records as source
	.use opforge.platform.memory as memory
	.use opforge.platform.scratch_file as scratch
	.include "../../debug/memory_telemetry.i"
	.pub
Spool	.struct
Io	.res scratch.CONTEXT_BYTES
Blocks	.res memory.Block.Used+4  ; dense directory of optional Fast RAM blocks
Used	.long ?  ; committed bytes, contiguous and immutable
	.endstruct
SPOOL_BYTES = Spool.Used+4
Frame	.struct
Dos	.long ?
Handle	.long ?  ; borrowed; caller closes on both success and failure
Record	.long ?
PrefixBytes	.long ?  ; normalized label prefix selected by PRVM, zero or five
ByteName	.word ?
Reserved	.word ?
Callback	.long ?
Context	.long ?
Directory	.long ?  ; borrowed existing directory when Spool is nonzero
Spool	.long ?  ; optional, owned by acquisition through output
	.endstruct
FRAME_BYTES = Frame.Spool+4
IO_BYTES = 16384
	.priv
State	.struct
Prefix	.res 12  ; nine possible header/label bytes; keep stack storage aligned
Record	.res 256
Buffer	.res IO_BYTES
	.endstruct
STATE_BYTES = State.Buffer+IO_BYTES
BLOCK_BYTES = memory.Block.Used+4
; The high word selects a block, the low word a byte.
CHUNK_BYTES = 65536
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=Spool, A1=buffer, D1=absolute offset, D2=positive byte count.
; D0/CCR=status. On success A1 is a read-only span of exactly D2 bytes
; for immediate consumption. It may alias committed spool storage. Other
; registers preserved. Never expose a partial append.
read	.block
	tst.l d1
	bmi.w bad
	tst.l d2
	ble.w bad
	move.l d1, d0
	add.l d2, d0
	bvs.w bad
	cmp.l Spool.Used(a0), d0
	bhi.w bad
	tst.l Spool.Blocks+memory.Block.Used(a0)
	bne.w readResident
	move.l a0, -(sp)
	lea Spool.Io(a0), a0
	jsr scratch.read
	movea.l (sp)+, a0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; read

; A0=Spool. Release this run's snapshot. All registers kept;
; CCR unspecified. Safe with no file or a failed acquisition.
finish	.block
	clr.l Spool.Used(a0)
	bsr.w releaseBlocks
	move.l a0, -(sp)
	lea Spool.Io(a0), a0
	jsr scratch.cleanup
	movea.l (sp)+, a0
	rts
	.bend  ; finish

; A0=Frame with an open asset and PRVM-validated source record. Callback receives
; A0=packed record, D0=bytes, A1=Context, returns D0/CCR=status; preserves others.
; Spooling publishes one .byte extent at EOF. Otherwise publish inline chunks.
; Empty assets publish a label-only record if labeled, otherwise no record.
; D0/CCR=status; preserves other registers. Owns one temporary STATE_BYTES block;
; only its small allocation descriptor and saved registers occupy the stack.
stream	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	suba.l #BLOCK_BYTES, sp
	movea.l sp, a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	move.l #STATE_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	movea.l memory.Block.Pointer(a0), a5
	move.l Frame.PrefixBytes(a6), d7
	beq.w prefixReady
	cmpi.l #5, d7
	bne.w bad
prefixReady
	movea.l Frame.Record(a6), a0
	lea State.Prefix(a5), a1
	move.l d7, d0
	addq.l #4, d0
copyPrefix
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyPrefix
	moveq #0, d6  ; spooled byte count or nonempty inline marker
readBlock
	lea State.Buffer(a5), a4
	move.l #IO_BYTES, d3
	movea.l Frame.Spool(a6), a3
	cmpa.w #0, a3
	beq.w readReady
	tst.l Spool.Io+scratch.Context.File(a3)
	bne.w readReady
	bsr.w prepareRead
	bne.w bad
readReady
	movea.l Frame.Dos(a6), a0
	move.l a6, -(sp)
	movea.l a0, a6
	movea.l (sp), a0
	move.l Frame.Handle(a0), d1
	move.l a4, d2
	.MEMORY_INPUT_READ
	.dos.read
	movea.l (sp)+, a6
	tst.l d0
	bmi.w bad
	beq.w eof
	cmp.l d3, d0
	bhi.w bad
	move.l d0, d5
	tst.l Frame.Spool(a6)
	beq.w inline
	tst.l Spool.Blocks+memory.Block.Used(a3)
	beq.w disk
	add.l d5, d6
	bvs.w bad
	move.l Spool.Used(a3), d0
	add.l d6, d0
	bvs.w bad
	bra.w readBlock
disk
	bsr.w appendExtent
	bne.w bad
	bra.w readBlock
inline
	moveq #1, d6
chunk
	move.l #source.MAX_LINE-source.BINARY_BYTES_RECORD_BYTES, d4
	sub.l d7, d4
	cmp.l d5, d4
	bls.w sizeReady
	move.l d5, d4
sizeReady
	bsr.w beginRecord
	move.b d4, (a3)+
	move.l d4, d0
payload
	move.b (a4)+, (a3)+
	subq.l #1, d0
	bne.w payload
	move.l d4, d0
	add.l d7, d0
	addi.l #source.BINARY_BYTES_RECORD_BYTES, d0
	bsr.w publish
	bne.w bad
	moveq #0, d7  ; the label is defined only by the first data record
	sub.l d4, d5
	bne.w chunk
	bra.w readBlock
eof
	tst.l d6
	beq.w empty
	tst.l Frame.Spool(a6)
	beq.w good
	bsr.w beginRecord
	movea.l Frame.Spool(a6), a4
	clr.b (a3)+
	move.l Spool.Used(a4), (a3)+
	move.l d6, (a3)+
	move.l a3, d0
	lea State.Record(a5), a0
	sub.l a0, d0
	bsr.w publish
	bne.w bad
	add.l d6, Spool.Used(a4)
	bra.w good
empty
	tst.l d7
	beq.w good
	lea State.Prefix(a5), a0
	lea State.Record(a5), a1
	moveq #8, d0
emptyLabel
	move.b (a0)+, (a1)+
	dbra d0, emptyLabel
	andi.b #source.FLAG_INDENT, State.Record+1(a5)
	moveq #9, d0
	bsr.w publish
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movea.l sp, a0
	jsr memory.release
	adda.l #BLOCK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; stream
	.priv
; A3=Spool, D6=uncommitted bytes. Read directly into optional Fast RAM.
; Leave room for an equally large output above the shared allocator reserve.
; A miss at a block boundary moves the prefix to disk exactly once. The
; original A4/D3 buffer and count remain valid for the bounded disk path.
; D0/CCR=status, A0-A2/D1-D2 scratch.
prepareRead	.block
	move.l Spool.Used(a3), d1
	add.l d6, d1
	move.l d1, d2
	swap d2
	mulu.w #BLOCK_BYTES, d2
	lea Spool.Blocks(a3), a2
	cmp.l memory.Block.Used(a2), d2
	blo.w resident
	jsr memory.optionalFastBytes
	cmpi.l #2*CHUNK_BYTES, d0
	blo.w spill
	movea.l a2, a0
	move.l d2, d0
	addi.l #BLOCK_BYTES, d0
	jsr memory.reserve
	bne.w spill
	movea.l memory.Block.Pointer(a2), a0
	adda.l d2, a0
	move.l #CHUNK_BYTES, d0
	add.l d0, d1
	jsr memory.tryOptionalFast
	bne.w spill
	addi.l #BLOCK_BYTES, memory.Block.Used(a2)
	moveq #0, d1
resident
	movea.l memory.Block.Pointer(a2), a0
	movea.l memory.Block.Pointer(a0, d2.l), a4
	andi.l #CHUNK_BYTES-1, d1
	adda.l d1, a4
	move.l #CHUNK_BYTES, d3
	sub.l d1, d3
	moveq #0, d0
	rts
spill
	tst.l d2
	beq.w empty
	bsr.w openScratch
	bne.w done
	movea.l Spool.Blocks+memory.Block.Pointer(a3), a2
	moveq #0, d1
	move.l #CHUNK_BYTES, d2
next
	movea.l memory.Block.Pointer(a2), a1
	jsr scratch.write
	bne.w done
	adda.w #BLOCK_BYTES, a2
	add.l d2, d1
	move.l Spool.Used(a3), d0
	add.l d6, d0
	cmp.l d0, d1
	blo.w next
	movea.l a3, a0
	bsr.w releaseBlocks
empty
	moveq #0, d0
done
	rts
	.bend  ; prepareRead

; After range validation, borrow a contiguous slice until the next read.
; Keep a split request as one emission by copying both pieces into scratch.
readResident	.block
	movem.l d1-d4/a0/a2-a3/a6, -(sp)
	movea.l Spool.Blocks+memory.Block.Pointer(a0), a2
	movea.l a1, a3
	move.l d1, d3
	swap d1
	mulu.w #BLOCK_BYTES, d1
	adda.l d1, a2
	andi.l #CHUNK_BYTES-1, d3
	move.l #CHUNK_BYTES, d4
	sub.l d3, d4
	cmp.l d2, d4
	blo.w split
	movea.l memory.Block.Pointer(a2), a1
	adda.l d3, a1
	bra.w done
split
	move.l a1, -(sp)
next
	movea.l memory.Block.Pointer(a2), a0
	adda.l d3, a0
	movea.l a3, a1
	move.l #CHUNK_BYTES, d4
	sub.l d3, d4
	cmp.l d2, d4
	bls.w copy
	move.l d2, d4
copy
	move.l d4, d0
	.exec.copyMem
	moveq #0, d3
	adda.w #BLOCK_BYTES, a2
	adda.l d4, a3
	sub.l d4, d2
	bne.w next
	movea.l (sp)+, a1
done
	movem.l (sp)+, d1-d4/a0/a2-a3/a6
	moveq #0, d0
	rts
	.bend  ; readResident

; A0=Spool. All registers preserved. Repeated cleanup is harmless.
releaseBlocks	.block
	movem.l d0/a0-a1, -(sp)
	lea Spool.Blocks(a0), a1
	move.l memory.Block.Used(a1), d0
	beq.w directory
	movea.l memory.Block.Pointer(a1), a0
next
	jsr memory.release
	adda.w #BLOCK_BYTES, a0
	subi.l #BLOCK_BYTES, d0
	bne.w next
directory
	movea.l a1, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; releaseBlocks

; A3=Spool, A6=Frame. A0=scratch context, D0/CCR=status. A1-A2 scratch.
openScratch	.block
	lea Spool.Io(a3), a0
	movea.l Frame.Dos(a6), a1
	movea.l Frame.Directory(a6), a2
	jmp scratch.configure
	.bend  ; openScratch

; A6=Frame, A3=Spool, A4/D5=input, D6=uncommitted bytes in this asset.
; D6 advances on success, D1-D2/A0-A2 scratch. D0/CCR=status.
appendExtent	.block
	lea Spool.Io(a3), a0
	tst.l scratch.Context.File(a0)
	bne.w ready
	bsr.w openScratch
	bne.w done
ready
	move.l Spool.Used(a3), d1
	add.l d6, d1
	bvs.w bad
	move.l d1, d0
	add.l d5, d0
	bvs.w bad
	movea.l a4, a1
	move.l d5, d2
	jsr scratch.write
	bne.w done
	add.l d5, d6
	moveq #0, d0
done
	rts
bad
	moveq #1, d0
	rts
	.bend  ; appendExtent

; D7=remaining label prefix bytes. A3 returns the length field of the
; binary token. A0/D0/CCR scratch. Scope was resolved before acquisition.
beginRecord	.block
	lea State.Record(a5), a3
	lea State.Prefix(a5), a0
	move.l d7, d0
	addq.l #source.RECORD_HEADER_BYTES, d0
header
	move.b (a0)+, (a3)+
	subq.l #1, d0
	bne.w header
	andi.b #source.FLAG_INDENT, State.Record+1(a5)
	move.b #7, (a3)+
	move.b #0, (a3)+
	move.w Frame.ByteName(a6), (a3)+
	clr.b (a3)+
	move.b #source.TOKEN_BINARY_BYTES, (a3)+
	rts
	.bend  ; beginRecord

; D0=complete record bytes; assigns the bounded length byte before publication.
publish	.block
	move.l d0, d1
	subq.l #1, d1
	move.b d1, State.Record(a5)
	lea State.Record(a5), a0
	movea.l Frame.Context(a6), a1
	movea.l Frame.Callback(a6), a2
	jsr (a2)
	tst.l d0
	rts
	.bend  ; publish
	.endsection
	.endmodule
