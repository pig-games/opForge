; Request-owned images, mutable placements, and public address bindings.
; @opforge-owner: opforge.assembler.modules.registry
; Disk ownership retains linker metadata, eligible interface blocks and one
; final emission image.
	.module opforge.assembler.modules.registry
	.cpu 68020
	.include "../../debug/memory_telemetry.i"
	.include "../../debug/capture_telemetry.i"
	.use opforge.assembler.modules.object_store as io
	.use opforge.platform.memory as memory
	.use opforge.assembler.modules.image as image
	.use opforge.assembler.modules.assembly_interface as interface
	.pub
State	.struct
Modules	.res memory.Block.Used+4
Placements	.res memory.Block.Used+4
Addresses	.res memory.Block.Used+4
Configured	.long ?
Cached	.long ?  ; module ID plus one, zero means no valid image
Cache	.res memory.Block.Used+4
Io	.res io.CONTEXT_BYTES
ImportTargets	.res memory.Block.Used+4  ; optional interface resolver table
Providers	.res memory.Block.Used+4  ; dependency ordinal to current registry ID
InterfaceBytes	.long ?  ; rounded retained interface bytes across this registry
	.endstruct
STATE_BYTES = State.InterfaceBytes+4
Module	.struct
Image	.res memory.Block.Used+4  ; resident or not-yet-stored full image owner
Metadata	.res memory.Block.Used+4  ; Used is the linker prefix; an aligned OFMA can follow
ImageBytes	.long ?  ; full serialized extent, independent of Metadata.Used
Stored	.long ?
PlacementStart	.long ?  ; byte offset into State.Placements
Count	.long ?
Binding	.long ?  ; actual lexical module identity for root eligibility
ProviderStart	.long ?  ; byte offset into State.Providers
ProviderCount	.long ?
Sections	.res image.SECTION_LIMIT*4  ; object-local declared section to global concrete slot
FileName	.res io.NAME_BYTES  ; bounded component; no duplicate qualified-name pool
	.endstruct
MODULE_BYTES = Module.FileName+io.NAME_BYTES
Placement	.struct
Base	.long ?
Section	.long ?  ; global zero-based section, $ffffffff until mapped
Known	.long ?
Live	.long ?  ; selection belongs to this fragment, not a source identity
	.endstruct
PLACEMENT_BYTES = Placement.Live+4
Address	.struct
Module	.long ?
Fragment	.long ?
Offset	.long ?
Symbol	.long ?
	.endstruct
ADDRESS_BYTES = Address.Symbol+4
OK = 0
INVALID = 1
UNMAPPED = $ffffffff
STORED = 1
; Existing progress schema: reads/writes/cache hits, then byte counts.
PROGRESS_STORE_IO = 451
PROGRESS_STORE_BYTES = 452
PROGRESS_IMPORT_TARGETS = 459
	.priv
INTERFACE_BUDGET = 65536
FAST_INTERFACE_BUDGET = 3*memory.LIMIT
	.pub
	.section code, kind=code
; A0=zero Registry,A1=DOS base,A2=exact object directory path.
; D0/CCR=status; all other registers preserved. Configure before any add.
; Reuses the object directory; completed .ofm files survive release.
; Unconfigured registries retain resident image ownership.
configure	.block
	movem.l a0/a3, -(sp)
	movea.l a0, a3
	tst.l State.Modules+memory.Block.Used(a3)
	bne.w bad
	tst.l State.Configured(a3)
	bne.w bad
	lea State.Io(a3), a0
	jsr io.configure
	bne.w done
	move.l #1, State.Configured(a3)
	.MEMORY_COUNTER_CLEAR DiskReads
	.MEMORY_COUNTER_CLEAR DiskReadBytes
	.MEMORY_COUNTER_CLEAR DiskWrites
	.MEMORY_COUNTER_CLEAR DiskWriteBytes
	.MEMORY_COUNTER_CLEAR ImportTargetHits
	.MEMORY_COUNTER_CLEAR ImportTargetMisses
	.MEMORY_COUNTER_CLEAR CacheHits
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, a0/a3
	tst.l d0
	rts
	.bend  ; configure

; A0=zero/live Registry,A1=owned immutable image Block. Disk also requires
; A2=qualified module spelling,D2=positive spelling bytes<=255. D0/CCR=status;
; success D1=module ID (zero based), consumes A1's complete owner descriptor.
; Disk mode copies linker metadata and eligible interfaces, retaining the full
; image owner until store.
; No IO occurs here; pending borrows serve immutable publication construction.
; Other registers preserved. Validate and reserve every table before committing
; Used lengths; failure leaves caller image ownership and registry rows intact.
; Buffer capacity may grow on failure. New placements are unknown/unmapped.
add	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #io.NAME_BYTES, sp
	movea.l a0, a6
	movea.l a1, a5
	move.l memory.Block.Used(a5), d0
	cmp.l memory.Block.Capacity(a5), d0
	bhi.w bad
	movea.l memory.Block.Pointer(a5), a0
	jsr image.validate
	bne.w bad
	movea.l memory.Block.Pointer(a5), a4
	move.l image.Header.BlockCount(a4), d5
	cmpi.l #memory.LIMIT/PLACEMENT_BYTES, d5
	bhi.w bad
	move.l State.Modules+memory.Block.Used(a6), d7
	move.l d7, d0
	move.l #MODULE_BYTES, d1
	divu.l d1, d0
	cmpi.l #65535, d0
	bhi.w bad
	move.l d0, d4
	tst.l State.Configured(a6)
	beq.w nameReady
	movea.l a2, a1
	movea.l sp, a2
	move.l d4, d1
	jsr io.makeName
	bne.w bad
nameReady
	move.l d7, d0
	addi.l #MODULE_BYTES, d0
	bcs.w bad
	lea State.Modules(a6), a0
	jsr memory.reserve
	bne.w bad
	move.l State.Placements+memory.Block.Used(a6), d6
	move.l d5, d0
	mulu.l #PLACEMENT_BYTES, d0
	add.l d6, d0
	bcs.w bad
	lea State.Placements(a6), a0
	jsr memory.reserve
	bne.w bad
	; Prepare an unpublished row. No fallible work follows metadata copying.
	movea.l State.Modules+memory.Block.Pointer(a6), a3
	adda.l d7, a3
	lea Module.Metadata(a3), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	clr.l Module.Stored(a3)
	clr.l Module.Binding(a3)
	clr.l Module.ProviderCount(a3)
	lea Module.Sections(a3), a1
	moveq #image.SECTION_LIMIT-1, d0
clearSections
	clr.l (a1)+
	dbra d0, clearSections
	tst.l State.Configured(a6)
	beq.w storageReady
	move.l memory.Block.Used(a5), d0
	cmpi.l #memory.LIMIT, d0
	bhi.w bad
	bsr.w retainMetadata
	bne.w bad
storageReady
	movea.l State.Placements+memory.Block.Pointer(a6), a0
	adda.l d6, a0
	move.l d5, d0
clear
	tst.l d0
	beq.w publish
	clr.l Placement.Base(a0)
	move.l #UNMAPPED, Placement.Section(a0)
	clr.l Placement.Known(a0)
	move.l #1, Placement.Live(a0)
	adda.w #PLACEMENT_BYTES, a0
	subq.l #1, d0
	bra.w clear
publish
	movea.l State.Modules+memory.Block.Pointer(a6), a0
	adda.l d7, a0
	move.l memory.Block.Pointer(a5), Module.Image+memory.Block.Pointer(a0)
	move.l memory.Block.Capacity(a5), Module.Image+memory.Block.Capacity(a0)
	move.l memory.Block.Used(a5), Module.Image+memory.Block.Used(a0)
	move.l memory.Block.Used(a5), Module.ImageBytes(a0)
	move.l d6, Module.PlacementStart(a0)
	move.l d5, Module.Count(a0)
	lea Module.FileName(a0), a1
	movea.l sp, a2
	moveq #io.NAME_BYTES/4-1, d0
	tst.l State.Configured(a6)
	beq.w clearName
copyName
	move.l (a2)+, (a1)+
	dbra d0, copyName
	bra.w namePublished
clearName
	clr.l (a1)+
	dbra d0, clearName
namePublished
	mulu.l #PLACEMENT_BYTES, d5
	add.l d5, State.Placements+memory.Block.Used(a6)
	addi.l #MODULE_BYTES, State.Modules+memory.Block.Used(a6)
	clr.l memory.Block.Pointer(a5)
	clr.l memory.Block.Capacity(a5)
	clr.l memory.Block.Used(a5)
	move.l d4, d1
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	adda.w #io.NAME_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; add

; A0=Registry,D1=module. A1=stable complete OFMA or null when using the
; bounded range reader. D0/CCR=status; others preserved. The registry owns
; the block through release, including after publication frees the image.
retainedInterface	.block
	movem.l a4/a6, -(sp)
	suba.l a1, a1
	movea.l a0, a6
	bsr.w moduleRow
	bne.w done
	move.l Module.Metadata+memory.Block.Used(a4), d0
	addq.l #7, d0
	andi.l #$fffffff8, d0
	cmp.l Module.Metadata+memory.Block.Capacity(a4), d0
	bhs.w absent
	movea.l Module.Metadata+memory.Block.Pointer(a4), a1
	adda.l d0, a1
absent
	moveq #OK, d0
done
	movem.l (sp)+, a4/a6
	tst.l d0
	rts
	.bend  ; retainedInterface

; A0=Registry,D1=module,A1=qualified spelling,D2=positive bytes<=255.
; D0/CCR=status; other registers preserved. Assign exact current-build object
; identity without disk configuration or allocation. Existing identical names
; are idempotent; conflicting names and unnamed stored rows reject unchanged.
name	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #io.NAME_BYTES, sp
	movea.l a0, a6
	bsr.w moduleRow
	bne.w bad
	movea.l sp, a2
	jsr io.makeName
	bne.w bad
	lea Module.FileName(a4), a0
	tst.b (a0)
	beq.w unnamed
	movea.l sp, a1
	moveq #io.NAME_BYTES-1, d0
compare
	cmpm.b (a0)+, (a1)+
	bne.w bad
	dbra d0, compare
	bra.w good
unnamed
	tst.l Module.Stored(a4)
	bne.w bad
	movea.l sp, a1
	moveq #io.NAME_BYTES/4-1, d0
copy
	move.l (a1)+, (a0)+
	dbra d0, copy
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	adda.w #io.NAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; name

; A0=Registry,D1=pending module,A1=prepared provider-ID Block. Copy the
; object-local directory before storing its image. D0/CCR=status; others kept.
installProviders	.block
	movem.l d1-d4/a0-a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w bad
	tst.l Module.ProviderCount(a4)
	bne.w bad
	movea.l Module.Image+memory.Block.Pointer(a4), a3
	tst.l Module.Stored(a4)
	bne.w bad
	move.l image.Header.Semantics(a3), d2
	beq.w empty
	adda.l d2, a3
	move.l interface.Header.DependencyCount(a3), d2
	lsl.l #2, d2
	bra.w sized
empty
	moveq #0, d2
sized
	cmp.l memory.Block.Used(a1), d2
	bne.w bad
	tst.l d2
	beq.w good
	movea.l memory.Block.Pointer(a1), a2
	lea State.Providers(a6), a0
	move.l memory.Block.Used(a0), d3
	move.l d3, d0
	add.l d2, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	move.l d2, d4
copy
	move.l (a2)+, d0
	cmp.l d1, d0
	bhs.w bad
	move.l d0, (a1)+
	subq.l #4, d4
	bne.w copy
	move.l d3, Module.ProviderStart(a4)
	add.l d2, memory.Block.Used(a0)
	lsr.l #2, d2
	move.l d2, Module.ProviderCount(a4)
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d4/a0-a4/a6
	tst.l d0
	rts
	.bend  ; installProviders

; A0=Registry,D1=consumer,D2=object-local dependency ordinal. D1=provider ID
; on success. D0/CCR=status; others preserved.
dependencyProvider	.block
	movem.l a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w done
	cmp.l Module.ProviderCount(a4), d2
	bhs.w bad
	movea.l State.Providers+memory.Block.Pointer(a6), a6
	adda.l Module.ProviderStart(a4), a6
	move.l d2, d0
	lsl.l #2, d0
	move.l 0(a6, d0.l), d1
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, a4/a6
	tst.l d0
	rts
	.bend  ; dependencyProvider

; Borrow resident linker directory without acquiring payload.
; A0=Registry,D1=module -> A1=metadata,A2=module row; D0/CCR=status.
; Other registers preserved. Borrows expire on registry mutation/release.
directory	.block
	movem.l a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w done
	movea.l a4, a2
	movea.l Module.Image+memory.Block.Pointer(a4), a1
	tst.l State.Configured(a6)
	beq.w good
	movea.l Module.Metadata+memory.Block.Pointer(a4), a1
good
	moveq #0, d0
done
	movem.l (sp)+, a4/a6
	tst.l d0
	rts
	.bend  ; directory

; A0=Registry,D1=global section -> D0/CCR=0 if no private image declares it.
; Include unplaced sections so a positive result is independent of liveness.
sectionUnshared	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l d1, d7
	move.l State.Modules+memory.Block.Used(a0), d6
	move.l #MODULE_BYTES, d0
	divu.l d0, d6
	moveq #0, d5
module
	cmp.l d6, d5
	bhs.w unshared
	move.l d5, d1
	bsr.w directory
	bne.w done
	move.l image.Header.SectionCount(a1), d4
	lea Module.Sections(a2), a3
section
	tst.l d4
	beq.w nextModule
	cmp.l (a3)+, d7
	beq.w shared
	subq.l #1, d4
	bra.w section
nextModule
	addq.l #1, d5
	bra.w module
unshared
	moveq #0, d0
	bra.w done
shared
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; sectionUnshared

; A0=Registry,D1=module,D2=fragment -> D1=global section,D2=kind,
; D3=declaration alignment. D0/CCR=status; others preserved. No payload IO.
section	.block
	movem.l d4/a0-a4, -(sp)
	move.l d2, d4
	bsr.w directory
	bne.w done
	movea.l a2, a4
	movea.l a1, a0
	move.l d4, d1
	jsr image.descriptorValidated
	bne.w done
	moveq #0, d2
	move.b image.Block.Kind(a1), d2
	moveq #0, d4
	move.b image.Block.Section(a1), d4
	cmp.l image.Header.SectionCount(a0), d4
	bhs.w bad
	move.l d4, d1
	lsl.l #2, d1
	move.l Module.Sections(a4, d1.l), d1
	mulu.l #image.SECTION_BYTES, d4
	adda.l image.Header.Sections(a0), a0
	adda.l d4, a0
	move.l image.Section.Align(a0), d3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d4/a0-a4
	tst.l d0
	rts
	.bend  ; section

; A0=Registry,D1=module ID,D2=fragment ID. Success A1=metadata header,
; A2=descriptor,A3=Placement. D0/CCR=status; other registers preserved.
; No IO. Disk A1 is only Metadata.Used readable bytes, not a full image;
; header/descriptor offsets remain relative to the original full image.
; Metadata/resident image borrows expire on removal/release only. Placement
; borrows expire on any registry table mutation. Failure outputs unspecified.
locate	.block
	movem.l d1-d7/a0/a4-a6, -(sp)
	movea.l a0, a6
	move.l d2, d5
	bsr.w moduleRow
	bne.w bad
	movea.l Module.Image+memory.Block.Pointer(a4), a5
	tst.l State.Configured(a6)
	beq.w metadataReady
	movea.l Module.Metadata+memory.Block.Pointer(a4), a5
metadataReady
	movea.l a5, a0
	move.l d5, d1
	jsr image.descriptorValidated
	bne.w bad
	movea.l a1, a2
	move.l a2, d0
	sub.l a5, d0
	sub.l image.Header.Blocks(a5), d0
	moveq #image.BLOCK_BYTES, d1
	divu.l d1, d0
	cmp.l Module.Count(a4), d0
	bhs.w bad
	mulu.l #PLACEMENT_BYTES, d0
	add.l Module.PlacementStart(a4), d0
	bcs.w bad
	move.l d0, d1
	addi.l #PLACEMENT_BYTES, d1
	bcs.w bad
	cmp.l State.Placements+memory.Block.Used(a6), d1
	bhi.w bad
	movea.l State.Placements+memory.Block.Pointer(a6), a3
	adda.l d0, a3
	movea.l a5, a1
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0/a4-a6
	tst.l d0
	rts
	.bend  ; locate

; A0=Registry,D1=module ID. D0/CCR=status,A1=borrowed full image.
; Other registers preserved. No IO; disk borrow expires on successful store,
; removal or release. Resident borrow survives store. Failure A1 unspecified.
pending	.block
	movem.l a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w done
	movea.l Module.Image+memory.Block.Pointer(a4), a1
	move.l a1, d0
	beq.w bad
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, a4/a6
	tst.l d0
	rts
	.bend  ; pending

; A0=Registry,A1=exact immutable object filename,D2=bytes<=30.
; D0/CCR=status,D1=module ID on success; others preserved. This catalogue
; identity is scoped to the current configured build, not a persistent-cache key.
findObject	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	tst.l d2
	beq.w bad
	cmpi.l #io.FILE_NAME_LIMIT, d2
	bhi.w bad
	move.l a1, d0
	beq.w bad
	add.l d2, d0
	bcs.w bad
	movea.l State.Modules+memory.Block.Pointer(a6), a4
	move.l State.Modules+memory.Block.Used(a6), d7
	moveq #0, d1
row
	tst.l d7
	beq.w bad
	lea Module.FileName(a4), a2
	movea.l a5, a3
	move.l d2, d6
character
	cmpm.b (a2)+, (a3)+
	bne.w next
	subq.l #1, d6
	bne.w character
	tst.b (a2)
	beq.w found
next
	adda.w #MODULE_BYTES, a4
	subi.l #MODULE_BYTES, d7
	addq.l #1, d1
	bra.w row
found
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; findObject

; A0=Registry,D1=module,D2=object offset,D3=positive bytes,A1=output.
; D0/CCR=status; others preserved. Copies bounded interface/header bytes without
; acquiring the final-emission cache or changing payload-read counters. Stored
; ranges inside retained validated metadata need no disk read.
readRange	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a3
	move.l a1, d0
	beq.w bad
	add.l d3, d0
	bcs.w bad
	tst.l d3
	ble.w bad
	move.l d2, d5
	move.l d3, d6
	bsr.w moduleRow
	bne.w done
	move.l d5, d0
	add.l d6, d0
	bcs.w bad
	cmp.l Module.ImageBytes(a4), d0
	bhi.w bad
	movea.l Module.Image+memory.Block.Pointer(a4), a2
	move.l a2, d7
	beq.w disk
	adda.l d5, a2
copy
	move.b (a2)+, (a3)+
	subq.l #1, d6
	bne.w copy
	moveq #OK, d0
	bra.w done
disk
	tst.l Module.Stored(a4)
	beq.w bad
	; D0 retains the checked object-relative end of the requested range.
	cmp.l Module.Metadata+memory.Block.Used(a4), d0
	bhi.w readDisk
	movea.l Module.Metadata+memory.Block.Pointer(a4), a2
	move.l a2, d0
	beq.w bad
	adda.l d5, a2
	bra.w copy
readDisk
	lea State.Io(a6), a0
	movea.l a3, a1
	lea Module.FileName(a4), a2
	move.l d6, d2
	move.l d5, d3
	move.l Module.ImageBytes(a4), d4
	jsr io.readRange
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; readRange

; A0=Registry,D1=module ID. D0/CCR=status; other registers preserved.
; Disk mode publishes one exact immutable object then frees the pending image.
; Failure retains the pending owner. Repeated store and resident store are no-ops.
store	.block
	movem.l d1-d2/a0-a2/a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w done
	tst.l State.Configured(a6)
	beq.w good
	tst.l Module.Stored(a4)
	bne.w good
	movea.l Module.Image+memory.Block.Pointer(a4), a1
	move.l a1, d0
	beq.w bad
	move.l Module.ImageBytes(a4), d2
	lea State.Io(a6), a0
	lea Module.FileName(a4), a2
	jsr io.store
	bne.w done
	.MEMORY_COUNTER_INC DiskWrites
	.MEMORY_COUNTER_ADD DiskWriteBytes, d2
	move.l #STORED, Module.Stored(a4)
	lea Module.Image(a4), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d2/a0-a2/a4/a6
	tst.l d0
	rts
	.bend  ; store

; A0=Registry,D1=module,A2=exact generated filename already validated/written
; by the persistent cache in this registry's directory. D0/CCR=status; others
; preserved. No IO. Retire the pending owner without rewriting the same image.
; Rollback leaves this shared cache file intact. Resident mode retains its owner.
adoptStored	.block
	movem.l d1-d3/a0-a2/a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w done
	tst.l State.Configured(a6)
	beq.w good
	tst.l Module.Stored(a4)
	bne.w good
	lea Module.FileName(a4), a1
	moveq #io.NAME_BYTES-1, d2
compare
	cmpm.b (a1)+, (a2)+
	bne.w bad
	tst.b -1(a1)
	beq.w adopted
	dbra d2, compare
	bra.w bad
adopted
	move.l #STORED, Module.Stored(a4)
	lea Module.Image(a4), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d3/a0-a2/a4/a6
	tst.l d0
	rts
	.bend  ; adoptStored

; A0=Registry,D1=module ID. D0/CCR=status,A1=full validated image.
; Other registers preserved. Disk requires a stored object. Only this routine
; reads payload. Same-module acquisition preserves the borrow; switching modules
; or release expires it. Metadata-only locate never expires this borrow.
; Fresh reads validate the full image and match its exact retained metadata.
acquireEmit	.block
	movem.l d1-d4/a0/a2/a4/a6, -(sp)
	movea.l a0, a6
	bsr.w moduleRow
	bne.w bad
	tst.l State.Configured(a6)
	beq.w resident
	tst.l Module.Stored(a4)
	beq.w bad
	move.l d1, d3
	addq.l #1, d3
	cmp.l State.Cached(a6), d3
	bne.w load
	.MEMORY_COUNTER_INC CacheHits
	bra.w cached
load
	clr.l State.Cached(a6)
	lea State.Cache(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	move.l Module.ImageBytes(a4), d2
	beq.w bad
	cmpi.l #memory.LIMIT, d2
	bhi.w bad
	move.l d2, d0
	jsr memory.reserveExact
	bne.w bad
	lea State.Io(a6), a0
	movea.l State.Cache+memory.Block.Pointer(a6), a1
	lea Module.FileName(a4), a2
	jsr io.read
	bne.w failedRead
	.MEMORY_COUNTER_INC DiskReads
	.MEMORY_COUNTER_ADD DiskReadBytes, d2
	movea.l a1, a0
	move.l d2, d0
	jsr image.validate
	bne.w failedRead
	movea.l Module.Metadata+memory.Block.Pointer(a4), a2
	move.l Module.Metadata+memory.Block.Used(a4), d4
compareMetadata
	cmpm.b (a1)+, (a2)+
	bne.w failedRead
	subq.l #1, d4
	bne.w compareMetadata
	move.l d2, State.Cache+memory.Block.Used(a6)
	move.l d3, State.Cached(a6)
cached
	movea.l State.Cache+memory.Block.Pointer(a6), a1
	bra.w good
failedRead
	lea State.Cache(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	bra.w bad
resident
	movea.l Module.Image+memory.Block.Pointer(a4), a1
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d4/a0/a2/a4/a6
	tst.l d0
	rts
	.bend  ; acquireEmit

; A0=Registry,D1=module,D2=fragment,D3=offset,D4=global source symbol u16.
; D0/CCR=status; other registers preserved. Bounded one-past labels are legal
; for every section kind. Identical repeated bindings are idempotent; a symbol
; already bound elsewhere rejects. Failure publishes no address row.
bindAddress	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	cmpi.l #65535, d4
	bhi.w bad
	bsr.w locate
	bne.w bad
	cmp.l image.Block.Extent(a2), d3
	bhi.w bad
	move.l State.Addresses+memory.Block.Used(a6), d7
	moveq #0, d6
	movea.l State.Addresses+memory.Block.Pointer(a6), a4
next
	cmp.l d7, d6
	bhs.w append
	cmp.l Address.Symbol(a4), d4
	beq.w existing
	adda.w #ADDRESS_BYTES, a4
	addi.l #ADDRESS_BYTES, d6
	bra.w next
existing
	cmp.l Address.Module(a4), d1
	bne.w bad
	cmp.l Address.Fragment(a4), d2
	bne.w bad
	cmp.l Address.Offset(a4), d3
	bne.w bad
	bra.w good
append
	move.l d7, d0
	addi.l #ADDRESS_BYTES, d0
	bcs.w bad
	lea State.Addresses(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l State.Addresses+memory.Block.Pointer(a6), a4
	adda.l d7, a4
	move.l d1, Address.Module(a4)
	move.l d2, Address.Fragment(a4)
	move.l d3, Address.Offset(a4)
	move.l d4, Address.Symbol(a4)
	addi.l #ADDRESS_BYTES, State.Addresses+memory.Block.Used(a6)
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; bindAddress

; A0=Registry. D0/CCR=status; other registers preserved. Idempotently releases
; every image/metadata owner and mutable table, leaving a zero State.
; Reports object-store unfinished-file cleanup failures after freeing memory.
; Completed object files and their inspectable directory remain on disk.
release	.block
	movem.l d1-d2/a0-a2, -(sp)
	movea.l a0, a2
	moveq #0, d2
next
	cmp.l State.Modules+memory.Block.Used(a2), d2
	bhs.w tables
	movea.l State.Modules+memory.Block.Pointer(a2), a0
	adda.l d2, a0
	movea.l a0, a1
	lea Module.Image(a1), a0
	jsr memory.release
	lea Module.Metadata(a1), a0
	jsr memory.release
	addi.l #MODULE_BYTES, d2
	bra.w next
tables
	lea State.ImportTargets(a2), a0
	jsr memory.release
	lea State.Providers(a2), a0
	jsr memory.release
	lea State.Cache(a2), a0
	jsr memory.release
	lea State.Io(a2), a0
	jsr io.cleanup
	lea State.Modules(a2), a0
	jsr memory.release
	lea State.Placements(a2), a0
	jsr memory.release
	lea State.Addresses(a2), a0
	jsr memory.release
	movea.l a2, a0
	move.w #STATE_BYTES/4-1, d1
clear
	clr.l (a0)+
	dbra d1, clear
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; release
	.priv
; A0=empty Metadata, A4=validated image, A6=registry. Copy the linker prefix.
; Retain a complete OFMA in the same allocation when the byte budget permits.
; Allocation pressure falls back to the mandatory prefix. The full image was
; already read or compiled, so retaining the block does not need a file read.
retainMetadata	.block
	movem.l d1-d4/a1-a2, -(sp)
	move.l image.Header.Payload(a4), d2
	move.l d2, d3
	addq.l #7, d3
	andi.l #$fffffff8, d3
	move.l image.Header.SemanticsBytes(a4), d4
	beq.w prefix
	move.l d4, d0
	addq.l #7, d0
	andi.l #$fffffff8, d0
	move.l State.InterfaceBytes(a6), d1
	add.l d0, d1
	cmpi.l #FAST_INTERFACE_BUDGET, d1
	bhi.w prefix
	add.l d3, d0
	cmpi.l #memory.LIMIT, d0
	bhi.w prefix
	cmpi.l #INTERFACE_BUDGET, d1
	bhi.w fast
	.CAPTURE_GROW_BEGIN
	jsr memory.tryOptional
	.CAPTURE_GROW_END
	bra.w allocated
fast
	move.l d1, -(sp)
	moveq #0, d1
	.CAPTURE_GROW_BEGIN
	jsr memory.tryOptionalFast
	.CAPTURE_GROW_END
	move.l (sp)+, d1
	tst.l d0
allocated
	bne.w prefix
	move.l d1, State.InterfaceBytes(a6)
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	movea.l a4, a2
	adda.l image.Header.Semantics(a4), a2
	move.l d4, d1
	bsr.w copyBytes
	bra.w copyPrefix
prefix
	move.l d2, d0
	jsr memory.reserveExact
	bne.w done
copyPrefix
	move.l d2, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l a4, a2
	move.l d2, d1
	bsr.w copyBytes
	moveq #OK, d0
done
	movem.l (sp)+, d1-d4/a1-a2
	tst.l d0
	rts
	.bend  ; retainMetadata

; A2=source, A1=destination, D1=positive byte count.
copyBytes	.block
next
	move.b (a2)+, (a1)+
	subq.l #1, d1
	bne.w next
	rts
	.bend  ; copyBytes

; A6=Registry,D1=module ID. D0/CCR=status,A4=Module row; D1 preserved.
moduleRow	.block
	cmpi.l #65535, d1
	bhi.w bad
	move.l d1, d0
	mulu.l #MODULE_BYTES, d0
	move.l d0, -(sp)
	addi.l #MODULE_BYTES, d0
	bcs.w stackedBad
	cmp.l State.Modules+memory.Block.Used(a6), d0
	bhi.w stackedBad
	movea.l State.Modules+memory.Block.Pointer(a6), a4
	move.l (sp)+, d0
	adda.l d0, a4
	moveq #OK, d0
	rts
stackedBad
	addq.l #4, sp
bad
	moveq #INVALID, d0
	rts
	.bend  ; moduleRow
	.endsection
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
	.pub
	.section bss, kind=bss
DiskReads	.res byte, 4
DiskReadBytes	.res byte, 4
DiskWrites	.res byte, 4
DiskWriteBytes	.res byte, 4
CacheHits	.res byte, 4
ImportTargetHits	.res byte, 4
ImportTargetMisses	.res byte, 4
	.endsection
.endif
.endif
	.endmodule
