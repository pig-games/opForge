; Checked archive decoding; payloads and names borrow the input bytes.
; @opforge-owner: opforge.assembler.output.hunk_archive
	.module opforge.assembler.output.hunk_archive
	.cpu 68020
	.use opforge.platform.memory as memory
	.pub
Frame	.struct
Data	.long ?
Bytes	.long ?
Units	.res 12
Parts	.res 12
Records	.res 12
.endstruct
FRAME_BYTES = 44
Unit	.struct
Name	.long ?
NameBytes	.long ?
FirstPart	.long ?
Count	.long ?
.endstruct
UNIT_BYTES = 16
Part	.struct
Unit	.long ?
Name	.long ?
NameBytes	.long ?
Kind	.long ?
Memory	.long ?
Data	.long ?
Size	.long ?
FirstRecord	.long ?
RecordCount	.long ?
.endstruct
PART_BYTES = 36
Record	.struct
Kind	.long ?
Part	.long ?
Name	.long ?
NameBytes	.long ?
Value	.long ?
Target	.long ?
.endstruct
RECORD_BYTES = 24
DEF = 1
SYMBOL = 2
REF = 3
RELOC = 4
	.priv
Context	.struct
Frame	.long ?
Cursor	.long ?
End	.long ?
Body	.long ?
Index	.long ?
IndexEnd	.long ?
Pool	.long ?
PoolEnd	.long ?
Indexed	.long ?
Unit	.long ?
Part	.long ?
PartIndex	.long ?
UnitCount	.long ?
PartCount	.long ?
RecordCount	.long ?
Sections	.long ?
Name	.long ?
NameBytes	.long ?
Type	.long ?
Count	.long ?
Target	.long ?
Refs	.long ?
RefsStart	.long ?
Record	.res RECORD_BYTES
.endstruct
CONTEXT_BYTES = Context.Record+RECORD_BYTES
	.pub
.ifdef OPFORGE_LINK_HUNK_SERVICES
; The executable entry installs the linked addresses before entering the CLI.
; This interface can still be compiled as an OFM for source preparation.
	.section bss, kind=bss
ReadTarget	.res long, 1
ReleaseTarget	.res long, 1
	.endsection
	.section code, kind=code
read	.block
	move.l ReadTarget, -(sp)
	rts
	.bend  ; read

release	.block
	move.l ReleaseTarget, -(sp)
	rts
	.bend  ; release
	.endsection
.else
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_archive_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=Frame, with three zero-initialized/reusable Blocks. All bytes stay stable
; until release. D0/CCR=0 success, 1 invalid/allocation failure; others preserved.
; Failure clears all Used fields. Inputs require even addressing; no payload copy.
read	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -CONTEXT_BYTES(sp), sp
	movea.l sp, a6
	move.l a0, Context.Frame(a6)
	clr.l Frame.Units+memory.Block.Used(a0)
	clr.l Frame.Parts+memory.Block.Used(a0)
	clr.l Frame.Records+memory.Block.Used(a0)
	clr.l Context.Indexed(a6)
	clr.l Context.UnitCount(a6)
	clr.l Context.PartCount(a6)
	clr.l Context.RecordCount(a6)
	move.l Frame.Data(a0), d0
	beq.w bad
	btst #0, d0
	bne.w bad
	move.l d0, Context.Cursor(a6)
	move.l Frame.Bytes(a0), d1
	cmpi.l #8, d1
	blo.w bad
	add.l d1, d0
	bcs.w bad
	move.l d0, Context.End(a6)
	bsr.w longword
	bne.w bad
	cmpi.l #$3e7, d1
	beq.w classicStart
	cmpi.l #$3fa, d1
	bne.w bad
	moveq #1, d0
	move.l d0, Context.Indexed(a6)
	bsr.w longword
	bne.w bad
	bsr.w words
	bne.w bad
	move.l a1, Context.Body(a6)
	move.l Context.Cursor(a6), Context.Index(a6)
	bsr.w longword
	bne.w bad
	cmpi.l #$3fb, d1
	bne.w bad
	bsr.w longword
	bne.w bad
	bsr.w words
	bne.w bad
	move.l Context.Cursor(a6), d0
	cmp.l Context.End(a6), d0
	bne.w bad
	move.l d0, Context.IndexEnd(a6)
	move.l a1, Context.Index(a6)
	bsr.w indexWord
	bne.w bad
	tst.l d1
	beq.w bad
	btst #0, d1
	bne.w bad
	move.l Context.Index(a6), d0
	move.l d0, Context.Pool(a6)
	add.l d1, d0
	bcs.w bad
	cmp.l Context.IndexEnd(a6), d0
	bhi.w bad
	move.l d0, Context.PoolEnd(a6)
	move.l d0, Context.Index(a6)
	move.l Context.Body(a6), Context.Cursor(a6)
	; The body ends immediately before HUNK_INDEX and its size word.
	movea.l Context.Frame(a6), a0
	movea.l Frame.Data(a0), a0
	move.l 4(a0), d0
	lsl.l #2, d0
	add.l Context.Body(a6), d0
	move.l d0, Context.End(a6)
indexedUnit
	move.l Context.IndexEnd(a6), d0
	sub.l Context.Index(a6), d0
	cmpi.l #2, d0
	bls.w indexedDone
	bsr.w indexName
	bne.w bad
	tst.l d2
	beq.w bad
	bsr.w newUnit
	bne.w bad
	bsr.w indexWord
	bne.w bad
	lsl.l #2, d1
	add.l Context.Body(a6), d1
	cmp.l Context.Cursor(a6), d1
	bne.w bad
	bsr.w indexWord
	bne.w bad
	tst.l d1
	beq.w bad
	move.l d1, Context.Sections(a6)
indexedPart
	bsr.w indexName
	bne.w bad
	bsr.w newPart
	bne.w bad
	bsr.w indexWord
	bne.w bad
	lsl.l #2, d1
	move.l d1, Part.Size(a4)
	bsr.w indexWord
	bne.w bad
	move.l d1, d3
	andi.l #$3fff, d1
	subi.l #$3e8, d1
	cmpi.l #1, d1
	blo.w bad
	cmpi.l #3, d1
	bhi.w bad
	move.l d1, Part.Kind(a4)
	lsr.l #8, d3
	lsr.l #6, d3
	cmpi.l #3, d3
	beq.w bad
	move.l d3, Part.Memory(a4)
	bsr.w parseSection
	bne.w bad
	; Body exports are forbidden for indexed archives.
	moveq #DEF, d3
	bsr.w countKind
	tst.l d4
	bne.w bad
	bsr.w indexWord
	bne.w bad
	move.l d1, Context.Refs(a6)
	move.l d1, Context.Count(a6)
	move.l Context.Index(a6), Context.RefsStart(a6)
indexRefs
	tst.l Context.Count(a6)
	beq.w refsDone
	bsr.w indexName
	bne.w bad
	tst.l d2
	beq.w bad
	bsr.w checkIndexDuplicate
	bne.w bad
	; Require every index name to occur in this section's body references.
	moveq #REF, d3
	bsr.w findName
	bne.w bad
	subq.l #1, Context.Count(a6)
	bra.w indexRefs
refsDone
	; Compare unique body reference names against index cardinality.
	bsr.w uniqueReferences
	cmp.l Context.Refs(a6), d4
	bne.w bad
	bsr.w indexWord
	bne.w bad
	move.l d1, Context.Count(a6)
indexDefs
	tst.l Context.Count(a6)
	beq.w indexedPartDone
	bsr.w indexName
	bne.w bad
	tst.l d2
	beq.w bad
	move.l a1, Context.Record+Record.Name(a6)
	move.l d2, Context.Record+Record.NameBytes(a6)
	bsr.w indexWord
	bne.w bad
	move.l d1, Context.Record+Record.Value(a6)
	cmp.l Part.Size(a4), d1
	bhi.w bad
	bsr.w indexWord
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	move.l #DEF, Context.Record+Record.Kind(a6)
	bsr.w addRecord
	bne.w bad
	subq.l #1, Context.Count(a6)
	bra.w indexDefs
indexedPartDone
	subq.l #1, Context.Sections(a6)
	bne.w indexedPart
	bsr.w validateUnit
	bne.w bad
	bra.w indexedUnit
indexedDone
	tst.l d0
	beq.w indexPaddingDone
	cmpi.l #2, d0
	bne.w bad
	bsr.w indexWord
	bne.w bad
	tst.l d1
	bne.w bad
indexPaddingDone
	move.l Context.Cursor(a6), d0
	cmp.l Context.End(a6), d0
	bne.w bad
	bra.w success
classicStart
	subq.l #4, Context.Cursor(a6)
classicUnit
	bsr.w longword
	bne.w bad
	cmpi.l #$3e7, d1
	bne.w bad
	bsr.w longword
	bne.w bad
	bsr.w name
	bne.w bad
	bsr.w newUnit
	bne.w bad
classicPart
	move.l Context.Cursor(a6), d0
	cmp.l Context.End(a6), d0
	beq.w classicUnitDone
	bsr.w longword
	bne.w bad
	cmpi.l #$3e7, d1
	beq.w nextClassicUnit
	move.l d1, d5
	suba.l a1, a1
	moveq #0, d2
	cmpi.l #$3e8, d5
	bne.w classicUnnamed
	bsr.w longword
	bne.w bad
	bsr.w name
	bne.w bad
	bsr.w longword
	bne.w bad
	move.l d1, d5
classicUnnamed
	bsr.w newPart
	bne.w bad
	subq.l #4, Context.Cursor(a6)
	bsr.w parseSection
	bne.w bad
	bra.w classicPart
nextClassicUnit
	subq.l #4, Context.Cursor(a6)
classicUnitDone
	bsr.w validateUnit
	bne.w bad
	move.l Context.Cursor(a6), d0
	cmp.l Context.End(a6), d0
	bne.w classicUnit
success
	movea.l Context.Frame(a6), a0
	tst.l Frame.Units+memory.Block.Used(a0)
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	movea.l Context.Frame(a6), a0
	clr.l Frame.Units+memory.Block.Used(a0)
	clr.l Frame.Parts+memory.Block.Used(a0)
	clr.l Frame.Records+memory.Block.Used(a0)
	moveq #1, d0
done
	lea CONTEXT_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; read

; Release owned descriptor storage; borrowed input is untouched. Preserves all
; registers except D0; D0/CCR=0. Frame Blocks become zero-initialized.
release	.block
	movem.l a0, -(sp)
	lea Frame.Units(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea 12(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea 12(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, a0
	moveq #0, d0
	rts
	.bend  ; release
	.priv
; A6=context. Read one bounded body longword into D1.
longword	.block
	movea.l Context.Cursor(a6), a2
	move.l Context.End(a6), d0
	sub.l a2, d0
	cmpi.l #4, d0
	blo.w bad
	move.l (a2)+, d1
	move.l a2, Context.Cursor(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; longword
indexWord	.block
	movea.l Context.Index(a6), a2
	move.l Context.IndexEnd(a6), d0
	sub.l a2, d0
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d1
	move.w (a2)+, d1
	move.l a2, Context.Index(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; indexWord
; D1=longword count; A1=borrowed bytes, D2=byte count.
words	.block
	cmpi.l #$3fffffff, d1
	bhi.w bad
	move.l d1, d2
	lsl.l #2, d2
	movea.l Context.Cursor(a6), a1
	move.l Context.End(a6), d0
	sub.l a1, d0
	cmp.l d0, d2
	bhi.w bad
	add.l d2, Context.Cursor(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; words
; Hunk padded name, D1=words; A1=name,D2=length. Validate zero padding.
name	.block
	bsr.w words
	bne.w done
	movea.l a1, a2
	move.l d2, d0
	moveq #0, d2
scan
	tst.l d0
	beq.w good
	subq.l #1, d0
	tst.b (a2)+
	beq.w padding
	addq.l #1, d2
	bra.w scan
padding
	tst.l d0
	beq.w good
	subq.l #1, d0
	tst.b (a2)+
	bne.w bad
	bra.w padding
good
	bsr.w utf8
	bra.w done
bad
	moveq #1, d0
done
	rts
	.bend  ; name
indexName	.block
	bsr.w indexWord
	bne.w done
	move.l Context.PoolEnd(a6), d0
	sub.l Context.Pool(a6), d0
	cmp.l d0, d1
	bhs.w bad
	movea.l Context.Pool(a6), a1
	adda.l d1, a1
	cmpa.l Context.PoolEnd(a6), a1
	bhs.w bad
	tst.l d1
	beq.w boundary
	tst.b -1(a1)
	bne.w bad
boundary
	movea.l a1, a2
	moveq #0, d2
scan
	cmpa.l Context.PoolEnd(a6), a2
	bhs.w bad
	tst.b (a2)+
	beq.w good
	addq.l #1, d2
	bra.w scan
good
	bsr.w utf8
	bra.w done
bad
	moveq #1, d0
done
	rts
	.bend  ; indexName
; Append descriptor, A0=Block,D0=size. A3=new zeroed record; clobber D0/D1.
append	.block
	move.l memory.Block.Used(a0), d1
	add.l d1, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a3
	adda.l d1, a3
	; Caller publishes Used after filling its descriptor.
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	rts
	.bend  ; append
newUnit	.block
	move.l a1, Context.Name(a6)
	move.l d2, Context.NameBytes(a6)
	movea.l Context.Frame(a6), a0
	lea Frame.Units(a0), a0
	moveq #UNIT_BYTES, d0
	bsr.w append
	bne.w done
	move.l a3, Context.Unit(a6)
	move.l Context.Name(a6), Unit.Name(a3)
	move.l Context.NameBytes(a6), Unit.NameBytes(a3)
	movea.l Context.Frame(a6), a0
	move.l Context.PartCount(a6), d0
	move.l d0, Unit.FirstPart(a3)
	clr.l Unit.Count(a3)
	addi.l #UNIT_BYTES, Frame.Units+memory.Block.Used(a0)
	addq.l #1, Context.UnitCount(a6)
	moveq #0, d0
done
	rts
	.bend  ; newUnit
newPart	.block
	move.l a1, Context.Name(a6)
	move.l d2, Context.NameBytes(a6)
	movea.l Context.Frame(a6), a0
	lea Frame.Parts(a0), a0
	moveq #PART_BYTES, d0
	bsr.w append
	bne.w done
	movea.l a3, a4
	move.l a4, Context.Part(a6)
	move.l Context.PartCount(a6), d0
	addq.l #1, Context.PartCount(a6)
	move.l d0, Context.PartIndex(a6)
	addi.l #PART_BYTES, memory.Block.Used(a0)
	movea.l Context.Frame(a6), a0
	move.l Context.UnitCount(a6), d0
	subq.l #1, d0
	move.l d0, Part.Unit(a4)
	move.l Context.Name(a6), Part.Name(a4)
	move.l Context.NameBytes(a6), Part.NameBytes(a4)
	clr.l Part.Kind(a4)
	clr.l Part.Memory(a4)
	clr.l Part.Data(a4)
	clr.l Part.Size(a4)
	move.l Context.RecordCount(a6), d0
	move.l d0, Part.FirstRecord(a4)
	clr.l Part.RecordCount(a4)
	movea.l Context.Unit(a6), a3
	addq.l #1, Unit.Count(a3)
	moveq #0, d0
done
	rts
	.bend  ; newPart
; Scratch Context.Record appended to current section. Clears unused target.
addRecord	.block
	movea.l Context.Frame(a6), a0
	lea Frame.Records(a0), a0
	moveq #RECORD_BYTES, d0
	bsr.w append
	bne.w done
	lea Context.Record(a6), a1
	move.l (a1)+, (a3)+
	move.l Context.PartIndex(a6), (a3)+
	move.l Record.Name-4(a1), (a3)+
	move.l Record.NameBytes-4(a1), (a3)+
	move.l Record.Value-4(a1), (a3)+
	move.l Record.Target-4(a1), (a3)+
	addi.l #RECORD_BYTES, memory.Block.Used(a0)
	addq.l #1, Context.RecordCount(a6)
	addq.l #1, Part.RecordCount(a4)
	moveq #0, d0
done
	rts
	.bend  ; addRecord
; Parse one complete section at Cursor. A4=current Part. Indexed metadata
; must agree with the body's kind/memory/size. No HUNK_DEBUG representation.
parseSection	.block
	bsr.w longword
	bne.w done
	move.l d1, d3
	andi.l #$3fffffff, d1
	subi.l #$3e8, d1
	cmpi.l #1, d1
	blo.w bad
	cmpi.l #3, d1
	bhi.w bad
	tst.l Context.Indexed(a6)
	beq.w setKind
	cmp.l Part.Kind(a4), d1
	bne.w bad
setKind
	move.l d1, Part.Kind(a4)
	rol.l #2, d3
	andi.l #3, d3
	cmpi.l #3, d3
	beq.w bad
	tst.l Context.Indexed(a6)
	beq.w setMemory
	cmp.l Part.Memory(a4), d3
	bne.w bad
setMemory
	move.l d3, Part.Memory(a4)
	bsr.w longword
	bne.w done
	cmpi.l #$3fffffff, d1
	bhi.w bad
	move.l d1, d2
	lsl.l #2, d2
	tst.l Context.Indexed(a6)
	beq.w setSize
	cmp.l Part.Size(a4), d2
	bne.w bad
setSize
	move.l d2, Part.Size(a4)
	cmpi.l #3, Part.Kind(a4)
	beq.w records
	bsr.w words
	bne.w done
	move.l a1, Part.Data(a4)
records
	bsr.w longword
	bne.w done
	cmpi.l #$3f2, d1
	beq.w good
	cmpi.l #$3ec, d1
	beq.w relocations
	cmpi.l #$3ef, d1
	beq.w externals
	cmpi.l #$3f0, d1
	beq.w symbols
	bra.w bad
relocations
	bsr.w longword
	bne.w done
	tst.l d1
	beq.w records
	move.l d1, d7
	bsr.w longword
	bne.w done
	move.l d1, Context.Record+Record.Target(a6)
	move.l #RELOC, Context.Record+Record.Kind(a6)
	clr.l Context.Record+Record.Name(a6)
	clr.l Context.Record+Record.NameBytes(a6)
relocation
	bsr.w longword
	bne.w done
	bsr.w fixup
	bne.w done
	bsr.w addRecord
	bne.w done
	subq.l #1, d7
	bne.w relocation
	bra.w relocations
externals
	bsr.w longword
	bne.w done
	tst.l d1
	beq.w records
	move.l d1, d6
	lsr.l #8, d6
	lsr.l #8, d6
	lsr.l #8, d6
	andi.l #$ffffff, d1
	bsr.w name
	bne.w done
	tst.l d2
	beq.w bad
	move.l a1, Context.Record+Record.Name(a6)
	move.l d2, Context.Record+Record.NameBytes(a6)
	clr.l Context.Record+Record.Target(a6)
	cmpi.l #1, d6
	beq.w definition
	cmpi.l #129, d6
	bne.w bad
	move.l #REF, Context.Record+Record.Kind(a6)
	bsr.w longword
	bne.w done
	tst.l d1
	beq.w bad
	move.l d1, d7
reference
	bsr.w longword
	bne.w done
	btst #0, d1  ; the linker patches external addends as aligned longwords
	bne.w bad
	bsr.w fixup
	bne.w done
	bsr.w addRecord
	bne.w done
	subq.l #1, d7
	bne.w reference
	bra.w externals
definition
	move.l #DEF, Context.Record+Record.Kind(a6)
	bsr.w longword
	bne.w done
	cmp.l Part.Size(a4), d1
	bhi.w bad
	move.l d1, Context.Record+Record.Value(a6)
	bsr.w addRecord
	bne.w done
	bra.w externals
symbols
	bsr.w longword
	bne.w done
	tst.l d1
	beq.w records
	bsr.w name
	bne.w done
	tst.l d2
	beq.w bad
	move.l a1, Context.Record+Record.Name(a6)
	move.l d2, Context.Record+Record.NameBytes(a6)
	move.l #SYMBOL, Context.Record+Record.Kind(a6)
	clr.l Context.Record+Record.Target(a6)
	bsr.w longword
	bne.w done
	cmp.l Part.Size(a4), d1
	bhi.w bad
	move.l d1, Context.Record+Record.Value(a6)
	bsr.w addRecord
	bne.w done
	bra.w symbols
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	rts
	.bend  ; parseSection

; D1=fixup offset, A4=current Part. Store checked offset in scratch record.
fixup	.block
	cmpi.l #3, Part.Kind(a4)
	beq.w bad
	move.l d1, d0
	addq.l #4, d0
	bcs.w bad
	cmp.l Part.Size(a4), d0
	bhi.w bad
	move.l d1, Context.Record+Record.Value(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; fixup

; A4=part; return A2=first Record,D4=count; clobbers D0/A0.
partRecords	.block
	movea.l Context.Frame(a6), a0
	movea.l Frame.Records+memory.Block.Pointer(a0), a2
	move.l Part.FirstRecord(a4), d0
	mulu.l #RECORD_BYTES, d0
	adda.l d0, a2
	move.l Part.RecordCount(a4), d4
	rts
	.bend  ; partRecords
; D3=kind, count current section records in D4; preserves D1-D3/A1/A4.
countKind	.block
	bsr.w partRecords
	move.l d4, d0
	moveq #0, d4
next
	tst.l d0
	beq.w done
	cmp.l Record.Kind(a2), d3
	bne.w skip
	addq.l #1, d4
skip
	adda.l #RECORD_BYTES, a2
	subq.l #1, d0
	bra.w next
done
	rts
	.bend  ; countKind
; Exact name compare A1/D2 against A3 record; D0/CCR zero iff equal.
equalName	.block
	move.l d1, -(sp)
	move.l a0, -(sp)
	cmp.l Record.NameBytes(a3), d2
	bne.w different
	movea.l Record.Name(a3), a0
	move.l d2, d1
loop
	tst.l d1
	beq.w equal
	subq.l #1, d1
	move.b 0(a1, d1.l), d0
	cmp.b 0(a0, d1.l), d0
	bne.w different
	bra.w loop
equal
	moveq #0, d0
	bra.w done
different
	moveq #1, d0
done
	movea.l (sp)+, a0
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; equalName
; D3=kind,A1/D2=name. Return 0 iff this part has a matching record.
findName	.block
	bsr.w partRecords
next
	tst.l d4
	beq.w bad
	cmp.l Record.Kind(a2), d3
	bne.w skip
	movea.l a2, a3
	bsr.w equalName
	beq.w done
skip
	adda.l #RECORD_BYTES, a2
	subq.l #1, d4
	bra.w next
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; findName
; Count unique REF names for this part. Clobbers D0-D5/A0-A3.
uniqueReferences	.block
	bsr.w partRecords
	move.l d4, d5
	moveq #0, d4
next
	tst.l d5
	beq.w done
	cmpi.l #REF, Record.Kind(a2)
	bne.w skip
	movea.l Record.Name(a2), a1
	move.l Record.NameBytes(a2), d2
	movea.l Context.Frame(a6), a0
	movea.l Frame.Records+memory.Block.Pointer(a0), a3
	move.l Part.FirstRecord(a4), d0
	mulu.l #RECORD_BYTES, d0
	adda.l d0, a3
prior
	cmpa.l a2, a3
	beq.w unique
	cmpi.l #REF, Record.Kind(a3)
	bne.w priorNext
	bsr.w equalName
	beq.w skip
priorNext
	adda.l #RECORD_BYTES, a3
	bra.w prior
unique
	addq.l #1, d4
skip
	adda.l #RECORD_BYTES, a2
	subq.l #1, d5
	bra.w next
done
	rts
	.bend  ; uniqueReferences
; Validate current nonempty unit: relocation targets, distinct definitions and
; non-overlapping fixups (including references), across all section records.
validateUnit	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l Context.Unit(a6), a5
	tst.l Unit.Count(a5)
	beq.w bad
	movea.l Context.Frame(a6), a0
	movea.l Frame.Parts+memory.Block.Pointer(a0), a4
	move.l Unit.FirstPart(a5), d0
	mulu.l #PART_BYTES, d0
	adda.l d0, a4
	move.l Unit.Count(a5), d7
part
	bsr.w partRecords
	move.l d4, d6
record
	tst.l d6
	beq.w nextPart
	move.l Record.Kind(a2), d3
	cmpi.l #RELOC, d3
	bne.w checkOverlap
	move.l Record.Target(a2), d0
	cmp.l Unit.Count(a5), d0
	bhs.w bad
checkOverlap
	cmpi.l #REF, d3
	blo.w checkDefinition
	movea.l a2, a3
	move.l d6, d5
nextFixup
	adda.l #RECORD_BYTES, a3
	subq.l #1, d5
	beq.w advance
	cmpi.l #REF, Record.Kind(a3)
	blo.w nextFixup
	move.l Record.Value(a2), d0
	sub.l Record.Value(a3), d0
	bpl.w positive
	neg.l d0
positive
	cmpi.l #4, d0
	blo.w bad
	bra.w nextFixup
checkDefinition
	cmpi.l #DEF, d3
	bne.w advance
	movea.l Record.Name(a2), a1
	move.l Record.NameBytes(a2), d2
	movea.l Context.Frame(a6), a0
	movea.l Frame.Parts+memory.Block.Pointer(a0), a3
	move.l Unit.FirstPart(a5), d0
	mulu.l #PART_BYTES, d0
	adda.l d0, a3
	move.l Part.FirstRecord(a3), d0
	mulu.l #RECORD_BYTES, d0
	movea.l Frame.Records+memory.Block.Pointer(a0), a3
	adda.l d0, a3
priorDefinition
	cmpa.l a2, a3
	beq.w advance
	cmpi.l #DEF, Record.Kind(a3)
	bne.w priorNext
	bsr.w equalName
	beq.w bad
priorNext
	adda.l #RECORD_BYTES, a3
	bra.w priorDefinition
advance
	adda.l #RECORD_BYTES, a2
	subq.l #1, d6
	bra.w record
nextPart
	adda.l #PART_BYTES, a4
	subq.l #1, d7
	bne.w part
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; validateUnit
; Index references are a set: reject repeated names even at distinct pool offsets.
checkIndexDuplicate	.block
	movem.l d1-d5/a0-a3, -(sp)
	move.l a1, Context.Record+Record.Name(a6)
	move.l d2, Context.Record+Record.NameBytes(a6)
	move.l Context.Index(a6), d5
	move.l Context.RefsStart(a6), Context.Index(a6)
next
	move.l Context.Index(a6), d0
	addq.l #2, d0
	cmp.l d5, d0
	beq.w good
	bsr.w indexName
	bne.w bad
	lea Context.Record(a6), a3
	bsr.w equalName
	beq.w bad
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d5, Context.Index(a6)
	movem.l (sp)+, d1-d5/a0-a3
	tst.l d0
	rts
	.bend  ; checkIndexDuplicate

; A1/D2=byte string. RFC 3629 validation, including overlong encodings,
; surrogate codepoints and the U+10FFFF ceiling. Preserves all except D0/CCR.
utf8	.block
	movem.l d1-d5/a2, -(sp)
	movea.l a1, a2
	move.l d2, d5
next
	tst.l d5
	beq.w good
	subq.l #1, d5
	moveq #0, d1
	move.b (a2)+, d1
	cmpi.l #$80, d1
	blo.w next
	cmpi.l #$c2, d1
	blo.w bad
	moveq #1, d3
	move.l #$80, d4
	cmpi.l #$e0, d1
	blo.w sequence
	moveq #2, d3
	cmpi.l #$f0, d1
	blo.w three
	cmpi.l #$f4, d1
	bhi.w bad
	moveq #3, d3
	cmpi.l #$f0, d1
	bne.w fourUpper
	move.l #$90, d4
fourUpper
	cmpi.l #$f4, d1
	bne.w sequence
	move.l #$8f, d1
	bra.w constrained
three
	cmpi.l #$e0, d1
	bne.w threeUpper
	move.l #$a0, d4
threeUpper
	cmpi.l #$ed, d1
	bne.w sequence
	move.l #$9f, d1
	bra.w constrained
sequence
	move.l #$bf, d1
constrained
	cmp.l d5, d3
	bhi.w bad
	moveq #0, d0
	move.b (a2), d0
	cmp.l d4, d0
	blo.w bad
	cmp.l d1, d0
	bhi.w bad
continuation
	moveq #0, d0
	move.b (a2)+, d0
	cmpi.l #$80, d0
	blo.w bad
	cmpi.l #$bf, d0
	bhi.w bad
	subq.l #1, d5
	subq.l #1, d3
	bne.w continuation
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a2
	tst.l d0
	rts
	.bend  ; utf8
	.endsection
.endif
	.endmodule
