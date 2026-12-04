; On-demand indexed-library selection and absolute Hunk relocation adaptation.
; @opforge-owner: opforge.assembler.output.hunk_link
	.module opforge.assembler.output.hunk_link
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.hunk_image as hunk
	.use opforge.assembler.output.hunk_archive as archive
	.use opforge.assembler.output.hunk_debug as symbols
	.pub
Reference	.struct
Part	.long ?
Offset	.long ?
Name	.long ?
NameBytes	.long ?
	.endstruct
REFERENCE_BYTES = Reference.NameBytes+4
Frame	.struct
Source	.long ?
References	.long ?
ReferenceCount	.long ?
Archives	.long ?  ; ordered array of archive.Frame pointers
ArchiveCount	.long ?
Result	.res hunk.Frame.Used+4
Parts	.res 12
Payload	.res 12
Fixups	.res 12
Debug	.res 12
Rows	.res 12
Members	.res 12
ErrorName	.long ?
ErrorNameBytes	.long ?
Candidate	.long ?
Current	.long ?
PartIndex	.long ?
MissingName	.long ?
MissingNameBytes	.long ?
	.endstruct
FRAME_BYTES = Frame.MissingNameBytes+4
OK = 0
INVALID = 1
UNRESOLVED = 2
DUPLICATE = 3
	.priv
Member	.struct
Archive	.long ?
Unit	.long ?  ; borrowed archive.Unit pointer
First	.long ?  ; final output ordinal, -1 before selection
	.endstruct
MEMBER_BYTES = Member.First+4
	.pub
.ifdef OPFORGE_LINK_HUNK_SERVICES
	.priv
	.linklib "../../opforge-hunk.lib", buildFromArchive=opforge.assembler.output.hunk_link.build
	.linklib "../../opforge-hunk.lib", releaseFromArchive=opforge.assembler.output.hunk_link.release
	.section code, kind=code
	.pub
; The dispatch entries form one public veneer table with ordinary fragment addresses.
build
	jmp buildFromArchive
release
	jmp releaseFromArchive
	.endsection
.else
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_link_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=zero-initialized Frame with borrowed Source, References and Archives.
; D0/CCR=OK, INVALID, UNRESOLVED or DUPLICATE; other registers preserved.
; Result and its owned backing blocks remain valid until release/build.
; Input records/bytes must remain stable throughout build and output streaming.
; Failure clears Result.Count; ErrorName identifies unresolved/duplicate names.
build	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	clr.l Frame.Result+hunk.Frame.Count(a6)
	clr.l Frame.ErrorName(a6)
	clr.l Frame.ErrorNameBytes(a6)
	lea Frame.Parts(a6), a0
	move.l #hunk.MAX_SEGMENTS*hunk.SEGMENT_BYTES, d0
	jsr memory.reserve
	bne.w invalidInput
	movea.l Frame.Source(a6), a0
	jsr hunk.validate
	bne.w invalidInput
	movea.l Frame.Source(a6), a0
	move.l hunk.Frame.Count(a0), Frame.Result+hunk.Frame.Count(a6)
	clr.l Frame.Members+memory.Block.Used(a6)
	clr.l Frame.Payload+memory.Block.Used(a6)
	clr.l Frame.Fixups+memory.Block.Used(a6)
	clr.l Frame.Debug+memory.Block.Used(a6)
	clr.l Frame.Rows+memory.Block.Used(a6)
	movea.l Frame.Archives(a6), a4
	move.l Frame.ArchiveCount(a6), d7
archives
	tst.l d7
	beq.w select
	movea.l (a4)+, a5
	movea.l archive.Frame.Units+memory.Block.Pointer(a5), a3
	move.l archive.Frame.Units+memory.Block.Used(a5), d6
units
	tst.l d6
	beq.w nextArchive
	lea Frame.Members(a6), a0
	move.l memory.Block.Used(a0), d0
	addi.l #MEMBER_BYTES, d0
	jsr memory.reserve
	bne.w invalidInput
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l a5, Member.Archive(a1)
	move.l a3, Member.Unit(a1)
	move.l #-1, Member.First(a1)
	addi.l #MEMBER_BYTES, memory.Block.Used(a0)
	adda.l #archive.UNIT_BYTES, a3
	subi.l #archive.UNIT_BYTES, d6
	bra.w units
nextArchive
	subq.l #1, d7
	bra.w archives
select
	clr.l Frame.MissingName(a6)
	clr.l Frame.Candidate(a6)
	; Every unresolved reference contributes its earliest provider. Choose the
	; minimum provider ordinal over the complete needed set, as the Rust linker.
	movea.l Frame.References(a6), a3
	move.l Frame.ReferenceCount(a6), d7
projectNeeds
	tst.l d7
	beq.w memberNeeds
	movea.l Frame.Source(a6), a0
	move.l Reference.Part(a3), d0
	cmp.l hunk.Frame.Count(a0), d0
	bhs.w invalidInput
	movea.l Reference.Name(a3), a0
	move.l Reference.NameBytes(a3), d0
	bsr.w need
	bne.w failed
	adda.l #REFERENCE_BYTES, a3
	subq.l #1, d7
	bra.w projectNeeds
memberNeeds
	movea.l Frame.Members+memory.Block.Pointer(a6), a4
	move.l Frame.Members+memory.Block.Used(a6), d7
memberNeedLoop
	tst.l d7
	beq.w choose
	tst.l Member.First(a4)
	bmi.w nextNeedMember
	movea.l Member.Archive(a4), a5
	movea.l Member.Unit(a4), a2
	bsr.w memberRecords
referenceLoop
	tst.l d6
	beq.w nextNeedMember
	cmpi.l #archive.REF, archive.Record.Kind(a3)
	bne.w nextReference
	movea.l archive.Record.Name(a3), a0
	move.l archive.Record.NameBytes(a3), d0
	bsr.w need
	bne.w failed
nextReference
	adda.l #archive.RECORD_BYTES, a3
	subq.l #1, d6
	bra.w referenceLoop
nextNeedMember
	adda.l #MEMBER_BYTES, a4
	subi.l #MEMBER_BYTES, d7
	bra.w memberNeedLoop
choose
	movea.l Frame.Candidate(a6), a4
	move.l a4, d0
	bne.w selectCandidate
	tst.l Frame.MissingName(a6)
	beq.w prepare
	move.l Frame.MissingName(a6), Frame.ErrorName(a6)
	move.l Frame.MissingNameBytes(a6), Frame.ErrorNameBytes(a6)
	moveq #UNRESOLVED, d0
	bra.w failed
selectCandidate
	movea.l Member.Archive(a4), a5
	movea.l Member.Unit(a4), a2
	bsr.w memberRecords
definitionLoop
	tst.l d6
	beq.w include
	cmpi.l #archive.DEF, archive.Record.Kind(a3)
	bne.w nextDefinition
	movea.l archive.Record.Name(a3), a0
	move.l archive.Record.NameBytes(a3), d0
	move.l a0, Frame.ErrorName(a6)
	move.l d0, Frame.ErrorNameBytes(a6)
	bsr.w definition
	tst.l d0
	beq.w duplicateDefinition
nextDefinition
	adda.l #archive.RECORD_BYTES, a3
	subq.l #1, d6
	bra.w definitionLoop
include
	move.l Frame.Result+hunk.Frame.Count(a6), d0
	move.l d0, Member.First(a4)
	add.l archive.Unit.Count(a2), d0
	cmpi.l #hunk.MAX_SEGMENTS, d0
	bhi.w invalidInput
	move.l d0, Frame.Result+hunk.Frame.Count(a6)
	bra.w select
prepare
	; Reserve complete arenas before publishing pointers into them.
	movea.l Frame.Source(a6), a0
	movea.l hunk.Frame.Segments(a0), a3
	move.l hunk.Frame.Count(a0), d7
	moveq #0, d4
	moveq #0, d5
sourceMeasure
	add.l hunk.Part.Used(a3), d4
	bcs.w invalidInput
	move.l hunk.Part.FixupCount(a3), d0
	lsl.l #3, d0
	add.l d0, d5
	bcs.w invalidInput
	adda.l #hunk.SEGMENT_BYTES, a3
	subq.l #1, d7
	bne.w sourceMeasure
	move.l Frame.ReferenceCount(a6), d0
	lsl.l #3, d0
	add.l d0, d5
	bcs.w invalidInput
	movea.l Frame.Members+memory.Block.Pointer(a6), a4
	move.l Frame.Members+memory.Block.Used(a6), d7
measureMember
	tst.l d7
	beq.w reserve
	tst.l Member.First(a4)
	bmi.w measuredMember
	movea.l Member.Archive(a4), a5
	movea.l Member.Unit(a4), a2
	bsr.w memberParts
measurePart
	tst.l d6
	beq.w measuredMember
	cmpi.l #3, archive.Part.Kind(a3)
	beq.w measureRecords
	add.l archive.Part.Size(a3), d4
	bcs.w invalidInput
measureRecords
	move.l archive.Part.RecordCount(a3), d0
	lsl.l #3, d0  ; upper bound, also includes symbol records
	add.l d0, d5
	bcs.w invalidInput
	adda.l #archive.PART_BYTES, a3
	subq.l #1, d6
	bra.w measurePart
measuredMember
	adda.l #MEMBER_BYTES, a4
	subi.l #MEMBER_BYTES, d7
	bra.w measureMember
reserve
	lea Frame.Payload(a6), a0
	move.l d4, d0
	jsr memory.reserve
	bne.w invalidInput
	lea Frame.Fixups(a6), a0
	move.l d5, d0
	jsr memory.reserve
	bne.w invalidInput
	movea.l Frame.Source(a6), a0
	movea.l hunk.Frame.Segments(a0), a3
	move.l hunk.Frame.Count(a0), d7
	movea.l Frame.Parts+memory.Block.Pointer(a6), a4
	clr.l Frame.PartIndex(a6)
copySource
	movea.l a4, a1
	movea.l a3, a0
	moveq #hunk.SEGMENT_BYTES/4-1, d0
copyPart
	move.l (a0)+, (a1)+
	dbra d0, copyPart
	bsr.w ownPart
	bne.w invalidInput
	movea.l Frame.References(a6), a2
	move.l Frame.ReferenceCount(a6), d6
sourceReferences
	tst.l d6
	beq.w sourceDone
	move.l Reference.Part(a2), d0
	cmp.l Frame.PartIndex(a6), d0
	bne.w sourceReferenceNext
	movea.l Reference.Name(a2), a0
	move.l Reference.NameBytes(a2), d0
	bsr.w definition
	bne.w invalidInput
	move.l Reference.Offset(a2), d0
	bsr.w relocate
	bne.w invalidInput
sourceReferenceNext
	adda.l #REFERENCE_BYTES, a2
	subq.l #1, d6
	bra.w sourceReferences
sourceDone
	addq.l #1, Frame.PartIndex(a6)
	adda.l #hunk.SEGMENT_BYTES, a3
	adda.l #hunk.SEGMENT_BYTES, a4
	subq.l #1, d7
	bne.w copySource
	movea.l Frame.Members+memory.Block.Pointer(a6), a5
	move.l Frame.Members+memory.Block.Used(a6), d7
outputMember
	tst.l d7
	beq.w finish
	tst.l Member.First(a5)
	bmi.w outputMemberNext
	move.l a5, Frame.Current(a6)
	move.l Member.First(a5), Frame.PartIndex(a6)
	movea.l Member.Archive(a5), a0
	movea.l Member.Unit(a5), a2
	movea.l a0, a5
	bsr.w memberParts
outputPart
	tst.l d6
	beq.w outputMemberDone
	move.l Frame.PartIndex(a6), d0
	mulu.w #hunk.SEGMENT_BYTES, d0
	movea.l Frame.Parts+memory.Block.Pointer(a6), a4
	adda.l d0, a4
	movea.l a4, a0
	moveq #hunk.SEGMENT_BYTES/4-1, d0
clearPart
	clr.l (a0)+
	dbra d0, clearPart
	move.l archive.Part.Kind(a3), d0
	move.w d0, hunk.Part.Kind(a4)
	move.l archive.Part.Memory(a3), d0
	cmpi.l #1, d0
	bne.w notChip
	move.l #$4000, d0
	bra.w memoryReady
notChip
	cmpi.l #2, d0
	bne.w memoryReady
	move.l #$8000, d0
memoryReady
	move.w d0, hunk.Part.Reserved(a4)
	move.l archive.Part.Size(a3), hunk.Part.Size(a4)
	cmpi.l #3, archive.Part.Kind(a3)
	beq.w partEmpty
	move.l archive.Part.Size(a3), hunk.Part.Used(a4)
	move.l archive.Part.Data(a3), hunk.Part.Data(a4)
partEmpty
	bsr.w ownPart
	bne.w invalidInput
	movea.l archive.Frame.Records+memory.Block.Pointer(a5), a2
	move.l archive.Part.FirstRecord(a3), d0
	mulu.w #archive.RECORD_BYTES, d0
	adda.l d0, a2
	move.l archive.Part.RecordCount(a3), d5
outputRecord
	tst.l d5
	beq.w encodePartSymbols
	move.l archive.Record.Kind(a2), d0
	cmpi.l #archive.RELOC, d0
	beq.w localRelocation
	cmpi.l #archive.REF, d0
	beq.w externalRelocation
	; Reader symbols are exact names. Definitions override a symbol of the
	; same name, matching BTreeMap::extend in the reference linker.
	bsr.w symbolRow
	bne.w invalidInput
	bra.w recordNext
localRelocation
	movea.l Frame.Current(a6), a0
	move.l Member.First(a0), d1
	add.l archive.Record.Target(a2), d1
	move.l archive.Record.Value(a2), d0
	bsr.w relocate.local
	bra.w relocationStatus
externalRelocation
	movea.l archive.Record.Name(a2), a0
	move.l archive.Record.NameBytes(a2), d0
	bsr.w definition
	bne.w invalidInput
	move.l archive.Record.Value(a2), d0
	bsr.w relocate
relocationStatus
	bne.w invalidInput
recordNext
	adda.l #archive.RECORD_BYTES, a2
	subq.l #1, d5
	bra.w outputRecord
encodePartSymbols
	move.l Frame.Debug+memory.Block.Used(a6), hunk.Part.DebugData(a4)
	lea Frame.Rows(a6), a0
	lea Frame.Debug(a6), a1
	move.l Frame.PartIndex(a6), d0
	moveq #$22, d1
	jsr symbols.encode
	bne.w invalidInput
	move.l Frame.Debug+memory.Block.Used(a6), d0
	sub.l hunk.Part.DebugData(a4), d0
	move.l d0, hunk.Part.DebugBytes(a4)
	addq.l #1, Frame.PartIndex(a6)
	adda.l #archive.PART_BYTES, a3
	subq.l #1, d6
	bra.w outputPart
outputMemberDone
	movea.l Frame.Current(a6), a5
outputMemberNext
	adda.l #MEMBER_BYTES, a5
	subi.l #MEMBER_BYTES, d7
	bra.w outputMember
finish
	movea.l Frame.Source(a6), a0
	move.l hunk.Frame.Count(a0), d0
	mulu.w #hunk.SEGMENT_BYTES, d0
	movea.l Frame.Parts+memory.Block.Pointer(a6), a4
	adda.l d0, a4
	move.l Frame.Result+hunk.Frame.Count(a6), d7
	sub.l hunk.Frame.Count(a0), d7
resolveSymbolOffsets
	tst.l d7
	beq.w validate
	tst.l hunk.Part.DebugBytes(a4)
	beq.w nextSymbolPart
	move.l Frame.Debug+memory.Block.Pointer(a6), d0
	add.l d0, hunk.Part.DebugData(a4)
nextSymbolPart
	adda.l #hunk.SEGMENT_BYTES, a4
	subq.l #1, d7
	bra.w resolveSymbolOffsets
validate
	move.l Frame.Parts+memory.Block.Pointer(a6), Frame.Result+hunk.Frame.Segments(a6)
	lea Frame.Result(a6), a0
	jsr hunk.validate
	bne.w invalidInput
	clr.l Frame.ErrorName(a6)
	clr.l Frame.ErrorNameBytes(a6)
	moveq #OK, d0
	bra.w done
invalidInput
	moveq #INVALID, d0
	bra.w failed
duplicateDefinition
	moveq #DUPLICATE, d0
failed
	clr.l Frame.Result+hunk.Frame.Count(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; build

; A0=Frame. Release owned storage; borrowed inputs remain owned by caller.
; D0/CCR=0; other registers preserved. Safe on a zeroed or released frame.
release	.block
	movem.l a0/a1/d1, -(sp)
	movea.l a0, a1
	lea Frame.Parts(a1), a0
	moveq #5, d1
next
	jsr memory.release
	clr.l memory.Block.Used(a0)
	adda.l #12, a0
	dbra d1, next
	clr.l Frame.Result+hunk.Frame.Count(a1)
	clr.l Frame.Result+hunk.Frame.Segments(a1)
	clr.l Frame.Result+hunk.Frame.Used(a1)
	moveq #0, d0
	movem.l (sp)+, a0/a1/d1
	rts
	.bend  ; release
	.priv
; A5=archive,A2=unit. A3=first part,D6=count.
memberParts	.block
	movea.l archive.Frame.Parts+memory.Block.Pointer(a5), a3
	move.l archive.Unit.FirstPart(a2), d0
	mulu.w #archive.PART_BYTES, d0
	adda.l d0, a3
	move.l archive.Unit.Count(a2), d6
	rts
	.bend  ; memberParts
; A5=archive,A2=unit. A3=first record,D6=count across all unit parts.
memberRecords	.block
	bsr.w memberParts
	move.l d6, d1
	movea.l a3, a0
	moveq #0, d6
sum
	add.l archive.Part.RecordCount(a0), d6
	adda.l #archive.PART_BYTES, a0
	subq.l #1, d1
	bne.w sum
	move.l archive.Part.FirstRecord(a3), d0
	mulu.w #archive.RECORD_BYTES, d0
	movea.l archive.Frame.Records+memory.Block.Pointer(a5), a3
	adda.l d0, a3
	rts
	.bend  ; memberRecords
; Exact borrowed byte-string comparison. A0/D0 and A1/D1 names/lengths.
; D0/CCR=0 equal,1 unequal. Other registers preserved.
equal	.block
	movem.l d1/a0-a1, -(sp)
	cmp.l d0, d1
	bne.w no
	tst.l d0
	beq.w no
loop
	cmpm.b (a0)+, (a1)+
	bne.w no
	subq.l #1, d1
	bne.w loop
	moveq #0, d0
	bra.w done
no
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; equal
; A0/D0 and A1/D1 byte strings. D0=-1/0/1 lexical order.
; Other registers preserved; CCR reflects D0.
nameOrder	.block
	movem.l d1-d4/a0-a1, -(sp)
	move.l d0, d2
next
	tst.l d2
	beq.w firstEnd
	tst.l d1
	beq.w greater
	moveq #0, d3
	moveq #0, d4
	move.b (a0)+, d3
	move.b (a1)+, d4
	cmp.l d4, d3
	blo.w less
	bhi.w greater
	subq.l #1, d2
	subq.l #1, d1
	bra.w next
firstEnd
	tst.l d1
	bne.w less
	moveq #0, d0
	bra.w done
less
	moveq #-1, d0
	bra.w done
greater
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a1
	tst.l d0
	rts
	.bend  ; nameOrder
; A0/D0=name. D0/CCR=0 found,1 absent; D1=global part,D2=value.
; Other registers preserved. Search selected members in selection order.
definition	.block
	movem.l d3-d7/a0-a5, -(sp)
	move.l d0, d4
	movea.l a0, a1
	movea.l Frame.Members+memory.Block.Pointer(a6), a4
	move.l Frame.Members+memory.Block.Used(a6), d7
member
	tst.l d7
	beq.w absent
	tst.l Member.First(a4)
	bmi.w nextMember
	movea.l Member.Archive(a4), a5
	movea.l Member.Unit(a4), a2
	; memberRecords clobbers A0/D1, so preserve the queried name in A1/D4.
	bsr.w memberRecords
record
	tst.l d6
	beq.w nextMember
	cmpi.l #archive.DEF, archive.Record.Kind(a3)
	bne.w nextRecord
	movea.l a1, a0
	move.l d4, d0
	movem.l d1/a1, -(sp)
	movea.l archive.Record.Name(a3), a1
	move.l archive.Record.NameBytes(a3), d1
	bsr.w equal
	movem.l (sp)+, d1/a1
	beq.w found
nextRecord
	adda.l #archive.RECORD_BYTES, a3
	subq.l #1, d6
	bra.w record
nextMember
	adda.l #MEMBER_BYTES, a4
	subi.l #MEMBER_BYTES, d7
	bra.w member
found
	move.l archive.Record.Part(a3), d1
	sub.l archive.Unit.FirstPart(a2), d1
	add.l Member.First(a4), d1
	move.l archive.Record.Value(a3), d2
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a5
	tst.l d0
	rts
	.bend  ; definition
; Register query as needed; choose earliest archive/member provider.
; A0/D0=name, A6=Frame. D0/CCR=status, all other registers preserved.
need	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l a0, Frame.ErrorName(a6)
	move.l d0, Frame.ErrorNameBytes(a6)
	move.l d0, d4
	movea.l a0, a1
	bsr.w definition
	beq.w good
	movea.l Frame.Members+memory.Block.Pointer(a6), a4
	move.l Frame.Members+memory.Block.Used(a6), d7
member
	tst.l d7
	beq.w missingProvider
	movea.l Member.Archive(a4), a5
	movea.l Member.Unit(a4), a2
	bsr.w memberRecords
record
	tst.l d6
	beq.w nextMember
	cmpi.l #archive.DEF, archive.Record.Kind(a3)
	bne.w nextRecord
	movea.l a1, a0
	move.l d4, d0
	move.l a1, -(sp)
	movea.l archive.Record.Name(a3), a1
	move.l archive.Record.NameBytes(a3), d1
	bsr.w equal
	movea.l (sp)+, a1
	beq.w provider
nextRecord
	adda.l #archive.RECORD_BYTES, a3
	subq.l #1, d6
	bra.w record
nextMember
	adda.l #MEMBER_BYTES, a4
	subi.l #MEMBER_BYTES, d7
	bra.w member
provider
	move.l Frame.Candidate(a6), d0
	beq.w choose
	cmp.l a4, d0
	bls.w good
choose
	move.l a4, Frame.Candidate(a6)
good
	moveq #0, d0
	bra.w done
missingProvider
	move.l Frame.MissingName(a6), d0
	beq.w missing
	movea.l Frame.ErrorName(a6), a0
	move.l Frame.ErrorNameBytes(a6), d0
	movea.l Frame.MissingName(a6), a1
	move.l Frame.MissingNameBytes(a6), d1
	bsr.w nameOrder
	tst.l d0
	bpl.w good
missing
	move.l Frame.ErrorName(a6), Frame.MissingName(a6)
	move.l Frame.ErrorNameBytes(a6), Frame.MissingNameBytes(a6)
	bra.w good
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; need
; A4=output Part. Copy initialized bytes and existing relocations into arenas.
; Other registers preserved, D0/CCR=status.
ownPart	.block
	movem.l d1-d4/a0-a3, -(sp)
	movea.l Frame.Payload+memory.Block.Pointer(a6), a1
	adda.l Frame.Payload+memory.Block.Used(a6), a1
	movea.l hunk.Part.Data(a4), a0
	move.l hunk.Part.Used(a4), d1
	beq.w fixups
	move.l a1, hunk.Part.Data(a4)
	add.l d1, Frame.Payload+memory.Block.Used(a6)
copy
	tst.l d1
	beq.w fixups
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bra.w copy
fixups
	movea.l Frame.Fixups+memory.Block.Pointer(a6), a1
	adda.l Frame.Fixups+memory.Block.Used(a6), a1
	movea.l hunk.Part.Fixups(a4), a0
	move.l a1, hunk.Part.Fixups(a4)
	move.l hunk.Part.FixupCount(a4), d1
	move.l d1, d0
	lsl.l #3, d0
	add.l d0, Frame.Fixups+memory.Block.Used(a6)
copyFixup
	tst.l d1
	beq.w done
	move.l (a0)+, (a1)+
	move.l (a0)+, (a1)+
	subq.l #1, d1
	bra.w copyFixup
done
	moveq #0, d0
	movem.l (sp)+, d1-d4/a0-a3
	rts
	.bend  ; ownPart
; A4=part,D0=offset,D1=global target,D2=definition value. Patch big-endian
; addend with wrapping addition; insert fixup by offset for hunk validation.
; The local entry forwards a bounded archive relocation with its addend intact.
; Other registers preserved; D0/CCR=status.
relocate	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l d0, d3
	btst #0, d0
	bne.w bad
	addq.l #4, d0
	bcs.w bad
	cmp.l hunk.Part.Used(a4), d0
	bhi.w bad
	movea.l hunk.Part.Data(a4), a0
	adda.l d3, a0
	add.l d2, (a0)
	bra.w insertFixup
local
	movem.l d1-d7/a0-a3, -(sp)
	move.l d0, d3
insertFixup
	movea.l hunk.Part.Fixups(a4), a0
	move.l hunk.Part.FixupCount(a4), d4
	movea.l a0, a1
	move.l d4, d0
	lsl.l #3, d0
	adda.l d0, a1
insert
	tst.l d4
	beq.w store
	lea -hunk.FIXUP_BYTES(a1), a3
	cmp.l hunk.Reloc.Offset(a3), d3
	beq.w bad
	bhi.w store
	move.l hunk.Reloc.Offset(a3), hunk.Reloc.Offset(a1)
	move.l hunk.Reloc.Target(a3), hunk.Reloc.Target(a1)
	movea.l a3, a1
	subq.l #1, d4
	bra.w insert
store
	move.l d1, hunk.Reloc.Target(a1)
	move.l d3, hunk.Reloc.Offset(a1)
	addq.l #1, hunk.Part.FixupCount(a4)
	addi.l #hunk.FIXUP_BYTES, Frame.Fixups+memory.Block.Used(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; relocate
; Append one library symbol row, suppressing SYMBOL entries overridden by DEF.
; A2=record,A3=archive part,A5=archive. Other registers preserved; D0=status.
symbolRow	.block
	movem.l d1-d7/a0-a4, -(sp)
	cmpi.l #archive.SYMBOL, archive.Record.Kind(a2)
	bne.w append
	movea.l archive.Frame.Records+memory.Block.Pointer(a5), a4
	move.l archive.Part.FirstRecord(a3), d0
	mulu.w #archive.RECORD_BYTES, d0
	adda.l d0, a4
	move.l archive.Part.RecordCount(a3), d7
scan
	tst.l d7
	beq.w append
	cmpi.l #archive.DEF, archive.Record.Kind(a4)
	beq.w compare
	cmpa.l a2, a4
	bhs.w next
	cmpi.l #archive.SYMBOL, archive.Record.Kind(a4)
	bne.w next
compare
	movea.l archive.Record.Name(a2), a0
	move.l archive.Record.NameBytes(a2), d0
	movea.l archive.Record.Name(a4), a1
	move.l archive.Record.NameBytes(a4), d1
	bsr.w equal
	beq.w good
next
	adda.l #archive.RECORD_BYTES, a4
	subq.l #1, d7
	bra.w scan
append
	lea Frame.Rows(a6), a0
	movea.l archive.Record.Name(a2), a1
	move.l Frame.PartIndex(a6), d0
	move.l archive.Record.NameBytes(a2), d1
	moveq #0, d2
	move.l archive.Record.Value(a2), d3
	jsr symbols.append
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; symbolRow
	.endsection
.endif
	.endmodule
