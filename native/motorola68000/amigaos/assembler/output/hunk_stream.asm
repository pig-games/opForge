; Bounded Hunk metadata with borrowed payloads.
; @opforge-owner: opforge.assembler.output.hunk_stream
	.module opforge.assembler.output.hunk_stream
	.cpu 68020
	.use opforge.assembler.output.hunk_image as hunk
	.use opforge.assembler.output.stream_provider as provider
	.pub
Frame	.struct
Source	.long ?  ; hunk.Frame; source records stay stable until END
Buffer	.long ?  ; caller-owned, even address; overwritten by the next call
Capacity	.long ?  ; at least MIN_CAPACITY; no allocation by this module
State	.long ?
Segment	.long ?
Index	.long ?
Target	.long ?
Cursor	.long ?
Remaining	.long ?
Emitted	.long ?
Expected	.long ?
LibraryIndex	.long ?  ; zero selects executable streaming
LibraryBytes	.long ?
LibraryBodyBytes	.long ?
Unit	.long ?  ; cursor over immutable Name rows, zero outside object output
ReadPayload	.long ?  ; optional chunk reader installed after begin
ReadContext	.long ?
	.endstruct
FRAME_BYTES = Frame.ReadContext+4
Name	.struct
Text	.long ?
Length	.long ?
	.endstruct
NAME_BYTES = Name.Length+4
MIN_CAPACITY = 64
ITEM = provider.ITEM
END = provider.END
ERROR = provider.ERROR
	.priv
STATE_HEADER = 1
STATE_SEGMENT = 2
STATE_PAYLOAD = 3
STATE_PADDING = 4
STATE_RELOCATIONS = 5
STATE_GROUP = 6
STATE_OFFSETS = 7
STATE_SEGMENT_END = 8
STATE_DONE = 9
STATE_FAILED = 10
STATE_DEBUG = 11
STATE_DEBUG_PAYLOAD = 12
STATE_LIBRARY_INDEX = 13
	.pub
.ifdef OPFORGE_LINK_HUNK_SERVICES
	.priv
	.linklib "../../opforge-hunk.lib", beginFromArchive=opforge.assembler.output.hunk_stream.begin
	.linklib "../../opforge-hunk.lib", beginUnitFromArchive=opforge.assembler.output.hunk_stream.beginUnit
	.linklib "../../opforge-hunk.lib", beginLibraryFromArchive=opforge.assembler.output.hunk_stream.beginLibrary
	.linklib "../../opforge-hunk.lib", nextFromArchive=opforge.assembler.output.hunk_stream.next
	.section code, kind=code
	.pub
; The dispatch entries form one public veneer table with ordinary fragment addresses.
begin
	jmp beginFromArchive
beginLibrary
	jmp beginLibraryFromArchive
beginUnit
	jmp beginUnitFromArchive
next
	jmp nextFromArchive
	.endsection
.else
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_stream_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=Frame. D0/CCR=0 success, ERROR failure; other registers preserved.
; Validate and measure the complete source before resetting iteration.
; Caller owns the frame/buffer and all source records and payloads until END.
; Buffer must not alias either frame, the parts, fixups, debug blocks or payloads. All input
; fields and borrowed bytes remain stable until END. Each begin clears the reader.
; Before the first next, the caller may set ReadPayload and ReadContext.
; Between items, the caller can redirect Buffer to another even range.
; Keep Capacity at least as large as the size validated by begin.
; Reader inputs are A1=Buffer, A2=opaque Part.Data, A3=ReadContext,
; D1=part-relative offset and D2=maximum bytes. Return D0/CCR=status
; and D1=1..D2 bytes on success. Preserve D2-D7 and A1-A6.
begin	.block
	clr.l Frame.Unit(a0)
	clr.l Frame.LibraryIndex(a0)
	bra.w beginCommon
	.bend  ; begin

; A0=Frame, A1=borrowed preencoded HUNK_INDEX (tag and length included),
; D1=byte count. Other registers preserved; D0/CCR=0 or ERROR.
; Index contents are caller-validated and remain stable until END.
beginLibrary	.block
	clr.l Frame.Unit(a0)
	cmpa.l #0, a1
	beq.w invalidIndex
	move.l a1, Frame.LibraryIndex(a0)
	move.l d1, Frame.LibraryBytes(a0)
	bra.w beginCommon
invalidIndex
	move.l #STATE_FAILED, Frame.State(a0)
	moveq #ERROR, d0
	rts
	.bend  ; beginLibrary

; A0=Frame, A1=one borrowed name per part. The caller emits HUNK_UNIT.
; All names, payloads and EXT blocks remain stable until END.
beginUnit	.block
	clr.l Frame.LibraryIndex(a0)
	move.l a1, Frame.Unit(a0)
	beq.w invalidUnit
	bra.w beginCommon
invalidUnit
	move.l #STATE_FAILED, Frame.State(a0)
	moveq #ERROR, d0
	rts
	.bend  ; beginUnit
	.priv
beginCommon	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	move.l #STATE_FAILED, Frame.State(a4)
	clr.l Frame.Emitted(a4)
	clr.l Frame.Expected(a4)
	clr.l Frame.ReadPayload(a4)
	clr.l Frame.ReadContext(a4)
	move.l Frame.Buffer(a4), d0
	beq.w bad
	btst #0, d0
	bne.w bad
	move.l Frame.Capacity(a4), d1
	cmpi.l #MIN_CAPACITY, d1
	blo.w bad
	cmpi.l #$7ffffffc, d1
	bhi.w bad
	add.l d1, d0
	bcs.w bad
	move.l Frame.Source(a4), d0
	beq.w bad
	btst #0, d0
	bne.w bad
	movea.l d0, a0
	tst.l Frame.Unit(a4)
	bne.w object
	tst.l Frame.LibraryIndex(a4)
	beq.w executable
	move.l Frame.LibraryIndex(a4), d0
	btst #0, d0
	bne.w bad
	move.l Frame.LibraryBytes(a4), d1
	cmpi.l #8, d1
	blo.w bad
	cmpi.l #$7ffffffc, d1
	bhi.w bad
	move.l d1, d2
	andi.l #3, d2
	bne.w bad
	add.l d1, d0
	bcs.w bad
	movea.l Frame.LibraryIndex(a4), a1
	cmpi.l #hunk.HUNK_INDEX, (a1)
	bne.w bad
	subq.l #8, d1
	lsr.l #2, d1
	cmp.l 4(a1), d1
	bne.w bad
	jsr hunk.validateLibrary
	bra.w validated
executable
	jsr hunk.validate
validated
	tst.l d0
	bne.w bad
	movea.l Frame.Source(a4), a0
	move.l hunk.Frame.Used(a0), d1
	tst.l Frame.LibraryIndex(a4)
	beq.w headerCapacity
	move.l d1, Frame.LibraryBodyBytes(a4)
	addq.l #8, d1
	bcs.w bad
	add.l Frame.LibraryBytes(a4), d1
	bcs.w bad
	bra.w expected
headerCapacity
	move.l hunk.Frame.Count(a0), d0
	lsl.l #2, d0
	addi.l #20, d0
	cmp.l Frame.Capacity(a4), d0
	bhi.w bad
	bra.w expected
object
	jsr hunk.validateUnit
	bne.w bad
	move.l hunk.Frame.Used(a0), d1
	move.l hunk.Frame.Count(a0), d2
	movea.l Frame.Unit(a4), a1
checkName
	tst.l Name.Text(a1)
	beq.w bad
	move.l Name.Length(a1), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	addi.l #11, d0
	andi.l #$fffffffc, d0
	add.l d0, d1
	bcs.w bad
	addq.l #8, d0  ; kind and length share the same metadata chunk
	cmp.l Frame.Capacity(a4), d0
	bhi.w bad
	adda.w #NAME_BYTES, a1
	subq.l #1, d2
	bne.w checkName
expected
	move.l d1, Frame.Expected(a4)
	move.l hunk.Frame.Segments(a0), Frame.Segment(a4)
	clr.l Frame.Index(a4)
	move.l #STATE_HEADER, Frame.State(a4)
	tst.l Frame.Unit(a4)
	beq.w ready
	move.l #STATE_SEGMENT, Frame.State(a4)
ready
	moveq #0, d0
	bra.w done
bad
	moveq #ERROR, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; beginCommon
	.pub

; Generator ABI: A0=Frame; D0/CCR=ITEM, END or ERROR. ITEM returns A0=data,
; D1=nonzero bytes, valid until the next call. Other registers preserved.
; Metadata is even-addressed in Buffer, payload is returned directly, and
; 0..3 padding bytes are returned separately. Prevalidated debug blocks are borrowed
; after relocations and before END. No payload-sized allocation/copy.
; Repeated END is allowed. Any error latches STATE_FAILED until a successful begin.
next	.block
	movem.l d2-d7/a1-a6, -(sp)
	movea.l a0, a4
	movea.l Frame.Source(a4), a5
	movea.l Frame.Segment(a4), a6
	movea.l Frame.Buffer(a4), a3
dispatch
	move.l Frame.State(a4), d0
	cmpi.l #STATE_LIBRARY_INDEX, d0
	beq.w libraryIndex
	cmpi.l #STATE_HEADER, d0
	beq.w header
	cmpi.l #STATE_SEGMENT, d0
	beq.w segment
	cmpi.l #STATE_PAYLOAD, d0
	beq.w payload
	cmpi.l #STATE_PADDING, d0
	beq.w padding
	cmpi.l #STATE_RELOCATIONS, d0
	beq.w relocations
	cmpi.l #STATE_GROUP, d0
	beq.w group
	cmpi.l #STATE_OFFSETS, d0
	beq.w offsets
	cmpi.l #STATE_DEBUG, d0
	beq.w auxiliary
	cmpi.l #STATE_DEBUG_PAYLOAD, d0
	beq.w auxiliaryPayload
	cmpi.l #STATE_SEGMENT_END, d0
	beq.w segmentEnd
	cmpi.l #STATE_DONE, d0
	beq.w finish
	bra.w bad
header
	tst.l Frame.LibraryIndex(a4)
	beq.w executableHeader
	move.l #hunk.HUNK_LIB, (a3)+
	move.l Frame.LibraryBodyBytes(a4), d0
	lsr.l #2, d0
	move.l d0, (a3)+
	move.l #STATE_SEGMENT, Frame.State(a4)
	bra.w metadata
executableHeader
	move.l #hunk.HUNK_HEADER, (a3)+
	clr.l (a3)+
	move.l hunk.Frame.Count(a5), d2
	move.l d2, (a3)+
	clr.l (a3)+
	subq.l #1, d2
	move.l d2, (a3)+
	movea.l a6, a1
table
	move.l hunk.Part.Size(a1), d0
	addq.l #3, d0
	lsr.l #2, d0
	moveq #0, d1
	move.w hunk.Part.Reserved(a1), d1
	lsl.l #8, d1
	lsl.l #8, d1
	or.l d1, d0
	move.l d0, (a3)+
	adda.l #hunk.SEGMENT_BYTES, a1
	dbra d2, table
	move.l #STATE_SEGMENT, Frame.State(a4)
	bra.w metadata
segment
	tst.l Frame.Unit(a4)
	beq.w segmentKind
	movea.l Frame.Unit(a4), a1
	movea.l Name.Text(a1), a0
	move.l Name.Length(a1), d1
	addq.l #NAME_BYTES, Frame.Unit(a4)
	move.l #1000, (a3)+  ; HUNK_NAME
	move.l d1, d2
	addq.l #3, d2
	lsr.l #2, d2
	move.l d2, (a3)+
	lsl.l #2, d2
	clr.l -4(a3, d2.l)
nameByte
	move.b (a0)+, (a3)+
	subq.l #1, d2
	subq.l #1, d1
	bne.w nameByte
	adda.l d2, a3
segmentKind
	moveq #0, d0
	move.w hunk.Part.Kind(a6), d0
	addi.l #hunk.HUNK_CODE-1, d0
	tst.l Frame.Unit(a4)
	bne.w withMemory
	tst.l Frame.LibraryIndex(a4)
	beq.w kindReady
withMemory
	swap d0
	move.w hunk.Part.Reserved(a6), d0
	swap d0
kindReady
	move.l d0, (a3)+
	move.l #STATE_RELOCATIONS, Frame.State(a4)
	move.l hunk.Part.Size(a6), d0
	cmpi.w #3, hunk.Part.Kind(a6)
	beq.w segmentSize
	move.l hunk.Part.Data(a6), Frame.Cursor(a4)
	move.l hunk.Part.Used(a6), d0
	move.l d0, Frame.Remaining(a4)
	move.l #STATE_PAYLOAD, Frame.State(a4)
segmentSize
	addq.l #3, d0
	lsr.l #2, d0
	move.l d0, (a3)+
	bra.w metadata
payload
	tst.l Frame.Remaining(a4)
	beq.w padding
	move.l Frame.ReadPayload(a4), d0
	beq.w resident
	; A reader treats Part.Data as opaque. It fills Buffer and returns
	; 1..min(remaining,capacity) bytes, preserving D2-D7 and A1-A6.
	movea.l d0, a0
	movea.l Frame.Buffer(a4), a1
	movea.l hunk.Part.Data(a6), a2
	move.l hunk.Part.Used(a6), d1
	sub.l Frame.Remaining(a4), d1
	move.l Frame.Remaining(a4), d2
	cmp.l Frame.Capacity(a4), d2
	bls.w read
	move.l Frame.Capacity(a4), d2
read
	movea.l Frame.ReadContext(a4), a3
	jsr (a0)
	bne.w bad
	tst.l d1
	ble.w bad
	cmp.l d2, d1
	bhi.w bad
	movea.l a1, a0
	bra.w consume
resident
	movea.l Frame.Cursor(a4), a0
	move.l Frame.Remaining(a4), d1
	cmpi.l #$7ffffffc, d1
	bls.w payloadChunk
	move.l #$7ffffffc, d1  ; DOS transport takes positive signed lengths
payloadChunk
	add.l d1, Frame.Cursor(a4)
	bcs.w bad
consume
	sub.l d1, Frame.Remaining(a4)
	bne.w yieldItem
	move.l #STATE_PADDING, Frame.State(a4)
	bra.w yieldItem
padding
	move.l #STATE_RELOCATIONS, Frame.State(a4)
	move.l hunk.Part.Used(a6), d1
	neg.l d1
	andi.l #3, d1
	beq.w dispatch
	lea Zeros, a0
	tst.l Frame.Unit(a4)
	beq.w yieldItem
	cmpi.w #1, hunk.Part.Kind(a6)
	bne.w yieldItem
	cmpi.l #2, d1
	bne.w yieldItem
	lea CodePad, a0
	bra.w yieldItem
relocations
	tst.l hunk.Part.FixupCount(a6)
	beq.w auxiliary
	move.l #hunk.HUNK_RELOC32, (a3)+
	clr.l Frame.Target(a4)
	move.l #STATE_GROUP, Frame.State(a4)
	bra.w metadata
group
	move.l Frame.Target(a4), d3
	cmp.l hunk.Frame.Count(a5), d3
	bhs.w groupsDone
	movea.l hunk.Part.Fixups(a6), a1
	move.l hunk.Part.FixupCount(a6), d4
	moveq #0, d0
countTarget
	cmp.l hunk.Reloc.Target(a1), d3
	bne.w countNext
	addq.l #1, d0
countNext
	adda.l #hunk.FIXUP_BYTES, a1
	subq.l #1, d4
	bne.w countTarget
	addq.l #1, Frame.Target(a4)
	tst.l d0
	beq.w group
	move.l d0, (a3)+
	move.l d3, (a3)+
	move.l hunk.Part.Fixups(a6), Frame.Cursor(a4)
	move.l hunk.Part.FixupCount(a6), Frame.Remaining(a4)
	move.l #STATE_OFFSETS, Frame.State(a4)
	bra.w metadata
offsets
	move.l Frame.Target(a4), d3
	subq.l #1, d3
	movea.l Frame.Cursor(a4), a1
	move.l Frame.Remaining(a4), d4
	move.l Frame.Capacity(a4), d5
	andi.l #$fffffffc, d5
	add.l a3, d5
offsetScan
	cmp.l hunk.Reloc.Target(a1), d3
	bne.w offsetNext
	move.l hunk.Reloc.Offset(a1), (a3)+
offsetNext
	adda.l #hunk.FIXUP_BYTES, a1
	subq.l #1, d4
	beq.w offsetsDone
	cmp.l a3, d5
	bhi.w offsetScan
	move.l a1, Frame.Cursor(a4)
	move.l d4, Frame.Remaining(a4)
	bra.w metadata
offsetsDone
	move.l #STATE_GROUP, Frame.State(a4)
	cmpa.l Frame.Buffer(a4), a3
	beq.w dispatch  ; all matches may have appeared in the previous full chunk
	bra.w metadata
groupsDone
	clr.l (a3)+
	move.l #STATE_DEBUG, Frame.State(a4)
	bra.w metadata
auxiliary
	move.l hunk.Part.DebugBytes(a6), d1
	beq.w segmentEnd
	move.l d1, Frame.Remaining(a4)
	move.l hunk.Part.DebugData(a6), Frame.Cursor(a4)
	move.l #STATE_DEBUG_PAYLOAD, Frame.State(a4)
auxiliaryPayload
	movea.l Frame.Cursor(a4), a0
	move.l Frame.Remaining(a4), d1
	cmpi.l #$7ffffffc, d1
	bls.w auxiliaryChunk
	move.l #$7ffffffc, d1
auxiliaryChunk
	add.l d1, Frame.Cursor(a4)
	bcs.w bad
	sub.l d1, Frame.Remaining(a4)
	bne.w yieldItem
	move.l #STATE_SEGMENT_END, Frame.State(a4)
	bra.w yieldItem
segmentEnd
	move.l #hunk.HUNK_END, (a3)+
	addq.l #1, Frame.Index(a4)
	adda.l #hunk.SEGMENT_BYTES, a6
	move.l a6, Frame.Segment(a4)
	move.l #STATE_SEGMENT, Frame.State(a4)
	move.l Frame.Index(a4), d0
	cmp.l hunk.Frame.Count(a5), d0
	blo.w metadata
	move.l #STATE_DONE, Frame.State(a4)
	tst.l Frame.LibraryIndex(a4)
	beq.w metadata
	move.l #STATE_LIBRARY_INDEX, Frame.State(a4)
	bra.w metadata
libraryIndex
	movea.l Frame.LibraryIndex(a4), a0
	move.l Frame.LibraryBytes(a4), d1
	move.l #STATE_DONE, Frame.State(a4)
	bra.w yieldItem
metadata
	movea.l Frame.Buffer(a4), a0
	move.l a3, d1
	sub.l a0, d1
yieldItem
	tst.l d1
	ble.w bad
	move.l Frame.Emitted(a4), d0
	add.l d1, d0
	bcs.w bad
	cmp.l Frame.Expected(a4), d0
	bhi.w bad
	move.l d0, Frame.Emitted(a4)
	moveq #ITEM, d0
	bra.w done
finish
	move.l Frame.Emitted(a4), d0
	cmp.l Frame.Expected(a4), d0
	bne.w bad
	moveq #END, d0
	moveq #0, d1
	bra.w done
bad
	move.l #STATE_FAILED, Frame.State(a4)
	moveq #ERROR, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
	.bend  ; next
	.endsection
	.priv
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_stream_data, kind=data
.else
	.section data, kind=data
.endif
Zeros	.long 0
CodePad	.word $4e71
	.endsection
.endif
	.endmodule
