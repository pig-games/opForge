; Package acquisition owns external storage and borrows embedded image bytes.
; @opforge-owner: opforge.packages.loader
	.module opforge.packages.loader
	.cpu 68020
	.use amigaos.dos.interface as dos
	.use opforge.packages.catalog as catalog
	.use opforge.packages.format as package
	.use opforge.packages.names as names
	.use opforge.platform.digest as digest
	.use opforge.packages.validation as validation
	.use opforge.platform.memory as memory
	.include "../debug/memory_telemetry.i"
PATH_BYTES = 256
COMMON_MAGIC = $42434d31; BCM1
COMMON_FILE_HEADER_BYTES = 16
ARCHIVE_MAGIC = $42464132; BFA2
ARCHIVE_RECORD_BYTES = 8; header and index rows are each eight bytes
	.pub
OK = 0
INVALID_PACKAGE = 1
NO_PACKAGE = 2
UNKNOWN_CPU = 3
IO_ERROR = 4
Frame	.struct
Data	.long ?
Bytes	.long ?
Handle	.long ?
DosBase	.long ?
Path	.long ?
Catalog	.long ?
CatalogBytes	.long ?
Cpu	.long ?
Dialect	.long ?
Root	.long ?
Expected	.long ?
AllowTrailing	.word ?
Reserved	.word ?
Storage	.long ?  ; zero external, one borrowed embedded image
Common	.long ?
OwnedPointer	.long ?
OwnedCapacity	.long ?
OwnedUsed	.long ?
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
ReadCalls	.long ?
.endif
.endif
End	.byte ?
	.endstruct
FRAME_BYTES = Frame.End
	.priv
Common	.struct
Link	.long ?
Owners	.long ?
Capacity	.long ?
Bytes	.long ?
DigestFirst	.long ?
DigestSecond	.long ?
PathFirst	.long ?
PathSecond	.long ?
Payload	.byte ?
	.endstruct
	.pub
	.section code, kind=code
; A0=zero-initialized Frame. Cpu requests catalog lookup; otherwise Path is an
; explicit package file. DosBase must be open. D0/CCR=status; other registers
; preserved. On success Data/Bytes are readable until release. A manifest caller
; may set AllowTrailing and take Handle, positioned just beyond the package.
acquire	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	.MEMORY_COUNTER_CLEAR Frame.ReadCalls(a5)
	clr.l Frame.Expected(a5)
	clr.l Frame.Storage(a5)
	clr.l Frame.Common(a5)
	moveq #-1, d7  ; direct capsule file unless an archive index is selected
	move.l Frame.DosBase(a5), d0
	beq.w invalid
	move.l Frame.Cpu(a5), d0
	beq.w file
	movea.l Frame.Catalog(a5), a0
	move.l Frame.CatalogBytes(a5), d0
	movea.l Frame.Cpu(a5), a1
	movea.l Frame.Dialect(a5), a2
	jsr catalog.find
	bne.w unknown
	movea.l Frame.Catalog(a5), a4
	move.l catalog.Entry.Key(a1), d0
	lea 0(a4, d0.l), a0
	move.l a0, Frame.Expected(a5)
	move.l catalog.Entry.PayloadBytes(a1), d0
	beq.w external
	move.l d0, Frame.Bytes(a5)
	move.l catalog.Entry.Payload(a1), d1
	lea 0(a4, d1.l), a0
	move.l a0, Frame.Data(a5)
	move.l #1, Frame.Storage(a5)
	bra.w validate
external
	move.l catalog.Entry.Family(a1), d0
	lea 0(a4, d0.l), a2
	move.l catalog.Entry.Cpu(a1), d0
	lea 0(a4, d0.l), a3
	moveq #0, d6
	move.w catalog.Entry.ArchiveCount(a1), d6
	moveq #0, d7
	move.w catalog.Entry.ArchiveIndex(a1), d7
	movea.l Frame.Root(a5), a0
	move.l a0, d0
	beq.w invalid
	lea Path, a1
	move.w #PATH_BYTES-1, d2
rootLoop
	move.b (a0)+, d0
	beq.w separator
	tst.w d2
	beq.w invalid
	move.b d0, (a1)+
	subq.w #1, d2
	bra.w rootLoop
separator
	cmpi.w #PATH_BYTES-1, d2  ; an empty root consumed no bytes
	beq.w invalid
	cmpi.b #':', -1(a1)
	beq.w familyName
	cmpi.b #'/', -1(a1)
	beq.w familyName
	tst.w d2
	beq.w invalid
	move.b #'/', (a1)+
	subq.w #1, d2
familyName
	movea.l a2, a0
	bsr.w appendComponent
	bne.w invalid
	tst.w d2
	beq.w invalid
	move.b #'/', (a1)+
	subq.w #1, d2
	move.l a1, CommonFileStart
	movea.l a3, a0
	bsr.w appendComponent
	bne.w invalid
	cmpi.w #4, d2
	blo.w invalid
	move.l #$2e6f706e, (a1)+  ; .opn
	clr.b (a1)
	move.l #Path, Frame.Path(a5)
file
	move.l Frame.Path(a5), d1
	beq.w invalid
	movea.l Frame.DosBase(a5), a6
	.dos.open accessMode=#dos.MODE_OLD_FILE
	tst.l d0
	beq.w missing
	move.l d0, Frame.Handle(a5)
	tst.l d7
	bmi.w capsuleHeader
	bsr.w selectArchiveCapsule
	bne.w done
capsuleHeader
	move.l #Header, d2
	move.l #package.HEADER_BYTES, d3
	bsr.w readExact
	bne.w ioFailure
	lea Header, a4
	cmpi.l #package.MAGIC, package.Header.Magic(a4)
	bne.w invalid
	move.l package.Header.Bytes(a4), d0
	cmpi.l #package.HEADER_BYTES, d0
	blo.w invalid
	cmpi.l #package.CAPSULE_LIMIT, d0
	bhi.w invalid
	tst.l d7
	bmi.w capsuleSize
	cmp.l Frame.Bytes(a5), d0
	bne.w invalid
capsuleSize
	move.l d0, Frame.Bytes(a5)
	tst.l d7
	bmi.w reserveCapsule
	addq.l #package.CAPSULE_SHARED_PREFIX, d0
reserveCapsule
	lea Frame.OwnedPointer(a5), a0
	move.l d0, d1
	addq.l #7, d1
	andi.l #$fffffff8, d1
	jsr memory.reserveBounded
	bne.w ioFailure
	movea.l Frame.OwnedPointer(a5), a1
	tst.l d7
	bmi.w capsuleReady
	adda.w #package.CAPSULE_SHARED_PREFIX, a1
capsuleReady
	move.l a1, Frame.Data(a5)
	lea Header, a0
	move.l #package.HEADER_BYTES, d0
copyHeader
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyHeader
	move.l a1, d2
	move.l Frame.Bytes(a5), d3
	subi.l #package.HEADER_BYTES, d3
	bsr.w readExact
	bne.w ioFailure
	move.l Frame.Bytes(a5), Frame.OwnedUsed(a5)
	tst.l d7
	bpl.w closeCapsule  ; family length was checked against the file extent
	tst.w Frame.AllowTrailing(a5)
	bne.w validate
	move.l Frame.Handle(a5), d1
	move.l #EndByte, d2
	moveq #1, d3
	.MEMORY_COUNTER_INC Frame.ReadCalls(a5)
	.dos.read
	tst.l d0
	bne.w invalid
closeCapsule
	bsr.w close
	tst.l d0
	beq.w ioFailure
	tst.l d7
	bmi.w validate
	bsr.w acquireCommon
	bne.w done
validate
	movea.l Frame.Data(a5), a0
	move.l Frame.Bytes(a5), d0
	movea.l Frame.Expected(a5), a1
	move.l Frame.Common(a5), d1
	beq.w validateRaw
	movea.l d1, a2
	move.l Common.Bytes(a2), d1
	lea Common.Payload(a2), a2
	jsr validation.validateWithCommon
	bra.w validationStatus
validateRaw
	jsr validation.validate
validationStatus
	tst.l d0
	bne.w invalid
	moveq #OK, d0
	bra.w done
invalid
	moveq #INVALID_PACKAGE, d0
	bra.w done
missing
	moveq #NO_PACKAGE, d0
	bra.w done
unknown
	moveq #UNKNOWN_CPU, d0
	bra.w done
ioFailure
	moveq #IO_ERROR, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; acquire

; A0=Frame,A1=initial validated capsule,D0=canonical name ID. Use the
; ordinary catalog and acquisition path. The capture reader and all reached
; packages share exact tokenizer bytes and one numeric name domain.
; D0/CCR=status. The caller releases the frame on failure.
acquireCpu	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #PATH_BYTES, sp
	movea.l a0, a5
	movea.l a1, a4
	move.w d0, d7
	movea.l a4, a0
	jsr names.begin
	move.l package.Header.DictionaryCount(a4), d6
find
	tst.l d6
	beq.w invalid
	jsr names.next
	moveq #0, d1
	move.w package.DictionaryEntry.Length(a2), d1
	btst #package.DICTIONARY_CPU_ARGUMENT_BIT, package.DictionaryEntry.Roles(a2)
	beq.w next
	cmp.w package.DictionaryEntry.Name(a2), d7
	beq.w found
next
	subq.l #1, d6
	bra.w find
found
	tst.l d1
	beq.w invalid
	cmpi.l #PATH_BYTES, d1
	bhs.w invalid
	lea package.DICTIONARY_ENTRY_BYTES(a2), a0
	movea.l sp, a1
copyCpu
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w copyCpu
	clr.b (a1)
	move.l sp, Frame.Cpu(a5)
	movea.l a5, a0
	jsr acquire
	clr.l Frame.Cpu(a5)
	tst.l d0
	bne.w done
	movea.l Frame.Data(a5), a3
	cmp.w package.Header.CpuName(a3), d7
	bne.w invalid
	.for field in {package.Header.NameDomain, package.Header.NameDomainLow, package.Header.DictionaryCapacity, package.Header.TokenizerBytes}
	move.l field(a4), d1
	cmp.l field(a3), d1
	bne.w invalid
	.endfor
	move.w package.Header.NameCount(a4), d1
	cmp.w package.Header.NameCount(a3), d1
	bne.w invalid
	move.l package.Header.TokenizerBytes(a4), d1
	movea.l a4, a0
	adda.l package.Header.Tokenizer(a4), a0
	movea.l a3, a1
	adda.l package.Header.Tokenizer(a3), a1
tokenizer
	tst.l d1
	beq.w good
	cmpm.b (a0)+, (a1)+
	bne.w invalid
	subq.l #1, d1
	bra.w tokenizer
good
	moveq #OK, d0
	bra.w done
invalid
	moveq #INVALID_PACKAGE, d0
done
	adda.w #PATH_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; acquireCpu

; A0=acquired Frame,A1=destination Block. Release the lexical package after
; copying its relocatable execution prefix. D0/CCR=status, other registers kept.
retainRuntime	.block
	movem.l d1-d2/a0-a3, -(sp)
	movea.l a0, a3
	movea.l Frame.Data(a3), a2
	move.l package.Header.RuntimeBytes(a2), d2
	move.l d2, d0
	movea.l a1, a0
	cmpi.l #package.CAPSULE_LIMIT, d0
	bhi.w tooLarge
	move.l d0, d1
	addq.l #7, d1
	andi.l #$fffffff8, d1
	jsr memory.reserveBounded
	bne.w done
	move.l d2, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l a1, a0
	move.l d2, d1
copy
	move.b (a2)+, (a1)+
	subq.l #1, d1
	bne.w copy
	move.l d2, package.Header.Bytes(a0)
	clr.l package.Header.Dictionary(a0)
	clr.l package.Header.DictionaryCount(a0)
	clr.l package.Header.Tokenizer(a0)
	clr.l package.Header.TokenizerBytes(a0)
	movea.l a3, a0
	bsr.w release
	moveq #OK, d0
	bra.w done
tooLarge
	moveq #INVALID_PACKAGE, d0
done
	movem.l (sp)+, d1-d2/a0-a3
	tst.l d0
	rts
	.bend  ; retainRuntime

; A0=Frame. Close retained handle, release only owned allocation, clear result.
; Preserves all registers; CCR unspecified. Safe after failed acquire.
release	.block
	movem.l d0-d2/a0-a1/a5-a6, -(sp)
	movea.l a0, a5
	bsr.w close
	bsr.w releaseCommon
	lea Frame.OwnedPointer(a5), a0
	jsr memory.release
	clr.l Frame.OwnedUsed(a5)
	clr.l Frame.Data(a5)
	clr.l Frame.Bytes(a5)
	clr.l Frame.Storage(a5)
	movem.l (sp)+, d0-d2/a0-a1/a5-a6
	rts
	.bend  ; release
	.priv
; A0=validated NUL component, A1=path cursor, D2=remaining capacity.
; A0/A1/D2 advance. D0/CCR=status.
appendComponent	.block
next
	move.b (a0)+, d0
	beq.w done
	tst.w d2
	beq.w full
	move.b d0, (a1)+
	subq.w #1, d2
	bra.w next
full
	moveq #1, d0
done
	tst.b d0
	rts
	.bend  ; appendComponent

; A5=Frame, D6=archive target count, D7=zero-based selected index. Validate
; the bounded dialect directory and leave the handle at the selected capsule.
; On success Frame.Bytes is its checked length. D0/CCR=status.
selectArchiveCapsule	.block
	movem.l d1-d7/a6, -(sp)
	move.l #ArchiveRecord, d2
	moveq #ARCHIVE_RECORD_BYTES, d3
	bsr.w readExact
	bne.w ioFailure
	cmpi.l #ARCHIVE_MAGIC, ArchiveRecord
	bne.w invalid
	cmp.w ArchiveRecord+4, d6
	bne.w invalid
	tst.w ArchiveRecord+6
	bne.w invalid
	move.l d6, d5
	addq.l #1, d5
	lsl.l #3, d5  ; first payload immediately follows the index
indexLoop
	move.l #ArchiveRecord, d2
	moveq #ARCHIVE_RECORD_BYTES, d3
	bsr.w readExact
	bne.w ioFailure
	cmp.l ArchiveRecord, d5
	bne.w invalid
	move.l ArchiveRecord+4, d0
	cmpi.l #package.HEADER_BYTES, d0
	blo.w invalid
	cmpi.l #package.CAPSULE_LIMIT-package.CAPSULE_SHARED_PREFIX, d0
	bhi.w invalid
	tst.l d7
	bne.w nextEntry
	move.l d5, d4
	move.l d0, Frame.Bytes(a5)
nextEntry
	add.l d0, d5
	bmi.w invalid  ; DOS Seek uses a signed position
	subq.l #1, d7
	subq.l #1, d6
	bne.w indexLoop
	movea.l Frame.DosBase(a5), a6
	move.l Frame.Handle(a5), d1
	moveq #0, d2
	moveq #dos.SEEK_END, d3
	.dos.seek
	tst.l d0
	bmi.w ioFailure
	move.l Frame.Handle(a5), d1
	move.l d4, d2
	moveq #dos.SEEK_START, d3
	.dos.seek
	tst.l d0
	bmi.w ioFailure
	cmp.l d5, d0  ; Seek returns the position before seeking
	bne.w invalid
	moveq #OK, d0
	bra.w done
invalid
	moveq #INVALID_PACKAGE, d0
	bra.w done
ioFailure
	moveq #IO_ERROR, d0
done
	movem.l (sp)+, d1-d7/a6
	tst.l d0
	rts
	.bend  ; selectArchiveCapsule

CommonFile
	.byte "common.opn", 0
	.align 2

; A5=Frame with an acquired compact capsule. Attach a validated family lease.
; D0/CCR=status. Preserve other registers, including the capsule and DOS base.
acquireCommon	.block
	movem.l d1-d7/a0-a4/a6, -(sp)
	movea.l Frame.Data(a5), a4
	move.l package.Header.Dictionary(a4), d0
	bpl.w rejected
	andi.l #package.DICTIONARY_OFFSET_MASK, d0
	btst #0, d0
	bne.w rejected
	cmpi.l #package.HEADER_BYTES, d0
	blo.w rejected
	move.l Frame.Bytes(a5), d1
	subi.l #package.SHARED_DICTIONARY_BYTES, d1
	cmp.l d1, d0
	bhi.w rejected
	lea 0(a4, d0.l), a4
	move.l package.SharedDictionary.CommonBytes(a4), d7
	cmpi.l #package.DICTIONARY_REFERENCE_LIMIT, d7
	bhi.w rejected
	btst #0, d7
	bne.w rejected
	lea CommonFile, a0
	movea.l CommonFileStart, a1
	lea Path+PATH_BYTES-1, a2
	move.l a2, d2
	sub.l a1, d2
	bsr.w appendComponent
	bne.w rejected
	clr.b (a1)
	lea Path, a0
	move.l a1, d0
	sub.l a0, d0
	jsr digest.bytes
	move.l d1, d5
	move.l d2, d6
	movea.l CommonList, a3
find
	move.l a3, d0
	beq.w open
	cmp.l Common.PathFirst(a3), d5
	bne.w advance
	cmp.l Common.PathSecond(a3), d6
	bne.w advance
	cmp.l Common.Bytes(a3), d7
	bne.w advance
	move.l package.SharedDictionary.DigestFirst(a4), d0
	cmp.l Common.DigestFirst(a3), d0
	bne.w advance
	move.l package.SharedDictionary.DigestSecond(a4), d0
	cmp.l Common.DigestSecond(a3), d0
	beq.w attach
advance
	movea.l Common.Link(a3), a3
	bra.w find
open
	move.l #Path, d1
	move.l #dos.MODE_OLD_FILE, d2
	movea.l Frame.DosBase(a5), a6
	.dos.open
	tst.l d0
	beq.w missing
	move.l d0, Frame.Handle(a5)
	move.l #Header, d2
	moveq #COMMON_FILE_HEADER_BYTES, d3
	bsr.w readExact
	bne.w readFailure
	cmpi.l #COMMON_MAGIC, Header
	bne.w rejected
	cmp.l Header+4, d7
	bne.w rejected
	move.l package.SharedDictionary.DigestFirst(a4), d0
	cmp.l Header+8, d0
	bne.w rejected
	move.l package.SharedDictionary.DigestSecond(a4), d0
	cmp.l Header+12, d0
	bne.w rejected
	move.l d7, d0
	addi.l #Common.Payload, d0
	lea CommonWork, a0
	jsr memory.reserveExact
	bne.w readFailure
	movea.l CommonWork+memory.Block.Pointer, a3
	lea Common.Payload(a3), a0
	move.l a0, d2
	move.l d7, d3
	bsr.w readExact
	bne.w allocatedFailure
	move.l Frame.Handle(a5), d1
	move.l #EndByte, d2
	moveq #1, d3
	.MEMORY_COUNTER_INC Frame.ReadCalls(a5)
	.dos.read
	tst.l d0
	bne.w allocatedRejected
	bsr.w close
	tst.l d0
	beq.w allocatedFailure
	lea Common.Payload(a3), a0
	move.l d7, d0
	jsr digest.bytes
	cmp.l package.SharedDictionary.DigestFirst(a4), d1
	bne.w allocatedRejected
	cmp.l package.SharedDictionary.DigestSecond(a4), d2
	bne.w allocatedRejected
	move.l CommonList, Common.Link(a3)
	clr.l Common.Owners(a3)
	move.l CommonWork+memory.Block.Capacity, Common.Capacity(a3)
	move.l d7, Common.Bytes(a3)
	move.l d1, Common.DigestFirst(a3)
	move.l d2, Common.DigestSecond(a3)
	move.l d5, Common.PathFirst(a3)
	move.l d6, Common.PathSecond(a3)
	move.l a3, CommonList
	clr.l CommonWork+memory.Block.Pointer
	clr.l CommonWork+memory.Block.Capacity
attach
	addq.l #1, Common.Owners(a3)
	move.l a3, Frame.Common(a5)
	lea Common.Payload(a3), a0
	movea.l Frame.Data(a5), a1
	move.l a0, package.CAPSULE_COMMON_POINTER(a1)
	moveq #OK, d0
	bra.w done
allocatedFailure
	lea CommonWork, a0
	jsr memory.release
readFailure
	moveq #IO_ERROR, d0
	bra.w done
allocatedRejected
	lea CommonWork, a0
	jsr memory.release
rejected
	moveq #INVALID_PACKAGE, d0
	bra.w done
missing
	moveq #NO_PACKAGE, d0
done
	movem.l (sp)+, d1-d7/a0-a4/a6
	tst.l d0
	rts
	.bend  ; acquireCommon

; A5=Frame. Release the dictionary after its final preparation lease.
releaseCommon	.block
	move.l Frame.Common(a5), d0
	beq.w done
	clr.l Frame.Common(a5)
	movea.l d0, a0
	subq.l #1, Common.Owners(a0)
	bne.w done
	lea CommonList, a1
find
	cmp.l (a1), d0
	beq.w unlink
	movea.l (a1), a1  ; Common.Link is the first member
	bra.w find
unlink
	move.l Common.Link(a0), (a1)
	move.l a0, CommonWork+memory.Block.Pointer
	move.l Common.Capacity(a0), CommonWork+memory.Block.Capacity
	lea CommonWork, a0
	jsr memory.release
done
	rts
	.bend  ; releaseCommon

; A5=Frame,D2=destination,D3=bytes. D0/CCR=status; preserves other registers.
readExact	.block
	movem.l d1-d4/a6, -(sp)
	movea.l Frame.DosBase(a5), a6
loop
	tst.l d3
	beq.w good
	move.l d3, d4
	move.l Frame.Handle(a5), d1
	.MEMORY_COUNTER_INC Frame.ReadCalls(a5)
	.dos.read
	tst.l d0
	ble.w bad
	cmp.l d4, d0
	bhi.w bad
	add.l d0, d2
	sub.l d0, d3
	bra.w loop
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a6
	tst.l d0
	rts
	.bend  ; readExact
; A5=Frame. D0/D1/A6 clobbered, CCR unspecified.
close	.block
	move.l Frame.Handle(a5), d1
	beq.w done
	clr.l Frame.Handle(a5)
	movea.l Frame.DosBase(a5), a6
	.dos.close
done
	rts
	.bend  ; close
	.endsection
	.section bss, kind=bss
	.align 4
Header	.res byte, package.HEADER_BYTES
ArchiveRecord	.res byte, ARCHIVE_RECORD_BYTES
Path	.res byte, PATH_BYTES
	.align 4
CommonFileStart	.res long, 1
CommonList	.res long, 1
CommonWork	.res byte, memory.Block.Used+4
EndByte	.res byte, 1
	.endsection
	.endmodule
