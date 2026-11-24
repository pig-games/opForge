; Bounded leases over immutable stored module assembly interfaces.
; @opforge-owner: opforge.assembler.modules.interface_store
	.module opforge.assembler.modules.interface_store
	.cpu 68020
	.include "../../debug/hotspot_telemetry.i"
	.include "../../debug/memory_telemetry.i"
	.use opforge.assembler.modules.registry as registry
	.use opforge.assembler.modules.image as image
	.use opforge.assembler.modules.assembly_interface as interface
	.use opforge.assembler.modules.semantic_exports as values
	.use opforge.assembler.values.values as descriptors
	.use opforge.assembler.modules.template_format as templates
	.use opforge.platform.memory as memory
	.pub
WINDOW_BYTES = 65536
State	.struct
Registry	.long ?
Module	.long ?
Block	.long ?  ; complete interface borrowed from the registry, or zero
Offset	.long ?  ; object-relative OFMA start
Bytes	.long ?
Directory	.res interface.HEADER_BYTES
Window	.res memory.Block.Used+4
Start	.long ?  ; OFMA-relative cached range
	.endstruct
STATE_BYTES = State.Start+4
OK = 0
INVALID = 1
NOT_FOUND = 2
	.section code, kind=code
	.pub
; A0=zero/live State,A1=Registry,D1=module. D0/CCR=status; others preserved.
; Checks the flat directory of a retained module block or bounded range.
; A failed selection invalidates the prior selection and all outstanding leases.
; Re-selecting the same immutable registry object retains its cached page. The
; caller must release this reader before registry removal or object mutation.
select	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -image.HEADER_BYTES(sp), sp
	movea.l a0, a6
	tst.l State.Bytes(a6)
	beq.w selecting
	cmpa.l State.Registry(a6), a1
	bne.w selecting
	cmp.l State.Module(a6), d1
	beq.w good
selecting
	clr.l State.Bytes(a6)
	clr.l State.Block(a6)
	clr.l State.Window+memory.Block.Used(a6)
	move.l a1, State.Registry(a6)
	move.l d1, State.Module(a6)
	movea.l a1, a0
	movea.l sp, a1
	moveq #0, d2
	moveq #image.HEADER_BYTES, d3
	jsr registry.readRange
	bne.w bad
	movea.l sp, a5
	cmpi.l #image.MAGIC, image.Header.Magic(a5)
	bne.w bad
	move.l image.Header.Bytes(a5), d7
	cmpi.l #image.HEADER_BYTES, d7
	blo.w bad
	cmpi.l #memory.LIMIT, d7
	bhi.w bad
	move.l image.Header.Semantics(a5), d2
	cmpi.l #image.HEADER_BYTES, d2
	blo.w bad
	move.l d2, State.Offset(a6)
	move.l image.Header.SemanticsBytes(a5), d6
	cmpi.l #interface.HEADER_BYTES, d6
	blo.w bad
	move.l d2, d0
	add.l d6, d0
	bcs.w bad
	cmp.l d7, d0
	bne.w bad
	; The retained block has the same reader and validation contract as a range.
	movea.l State.Registry(a6), a0
	jsr registry.retainedInterface
	bne.w bad
	move.l a1, State.Block(a6)
	move.l d6, State.Bytes(a6)
	movea.l a6, a0
	moveq #0, d2
	moveq #interface.HEADER_BYTES, d3
	bsr.w read
	bne.w bad
	movea.l a1, a0
	move.l d6, d0
	jsr interface.validateHeader
	bne.w bad
	lea State.Directory(a6), a2
	moveq #interface.HEADER_BYTES/4-1, d0
copyDirectory
	move.l (a1)+, (a2)+
	dbra d0, copyDirectory
good
	moveq #OK, d0
	bra.w done
bad
	clr.l State.Bytes(a6)
	clr.l State.Block(a6)
	clr.l State.Window+memory.Block.Used(a6)
	moveq #INVALID, d0
done
	lea image.HEADER_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; select

; A0=selected State,D2=OFMA-relative offset,D3=positive bytes<=WINDOW_BYTES.
; D0/CCR=status,A1=immutable lease. Others preserved. Every read/select/release
; may invalidate a lease; callers copy records before another reader operation.
; Disk-backed ranges read at most 64 KiB using a bounded window.
read	.block
	movem.l d1-d7/a0/a2-a6, -(sp)
	movea.l a0, a6
	tst.l State.Bytes(a6)
	beq.w bad
	tst.l d3
	ble.w bad
	cmpi.l #WINDOW_BYTES, d3
	bhi.w bad
	move.l d2, d4
	add.l d3, d4
	bcs.w bad
	cmp.l State.Bytes(a6), d4
	bhi.w bad
	move.l State.Block(a6), d0
	beq.w window
	movea.l d0, a1
	adda.l d2, a1
	bra.w good
window
	cmp.l State.Start(a6), d2
	blo.w fill
	move.l State.Start(a6), d0
	add.l State.Window+memory.Block.Used(a6), d0
	cmp.l d0, d4
	bls.w borrowed
fill
	move.l d2, d7
	clr.l State.Window+memory.Block.Used(a6)
	move.l d2, d5
	andi.l #$ffff0000, d5
	move.l d5, d0
	addi.l #WINDOW_BYTES, d0
	cmp.l d0, d4
	bls.w pageReady
	move.l d2, d5
pageReady
	move.l State.Bytes(a6), d6
	sub.l d5, d6
	cmpi.l #WINDOW_BYTES, d6
	bls.w sized
	move.l #WINDOW_BYTES, d6
sized
	lea State.Window(a6), a0
	move.l #WINDOW_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	movea.l State.Registry(a6), a0
	movea.l State.Window+memory.Block.Pointer(a6), a1
	move.l State.Module(a6), d1
	move.l d5, d2
	add.l State.Offset(a6), d2
	bcs.w bad
	move.l d6, d3
	jsr registry.readRange
	bne.w bad
	move.l d5, State.Start(a6)
	move.l d6, State.Window+memory.Block.Used(a6)
	move.l d7, d2
borrowed
	movea.l State.Window+memory.Block.Pointer(a6), a1
	sub.l State.Start(a6), d2
	adda.l d2, a1
good
	moveq #OK, d0
	bra.w done
bad
	suba.l a1, a1
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; read

; A0=State,D1=module-local entity ID. D0/CCR=status,A1=leased export row.
; Other registers preserved. Entity rows are scanned in bounded cached batches.
valueRow	.block
	movem.l d1-d7/a0/a2, -(sp)
	movea.l a0, a2
	move.l State.Directory+interface.Header.ExportCount(a2), d7
	move.l State.Directory+interface.Header.Exports(a2), d2
next
	tst.l d7
	beq.w missing
	moveq #values.EXPORT_BYTES, d3
	bsr.w read
	bne.w done
	cmp.l values.Export.Id(a1), d1
	beq.w done
	addi.l #values.EXPORT_BYTES, d2
	subq.l #1, d7
	bra.w next
missing
	suba.l a1, a1
	moveq #NOT_FOUND, d0
done
	movem.l (sp)+, d1-d7/a0/a2
	tst.l d0
	rts
	.bend  ; valueRow

; A0=selected State,D1=provider-local entity,A2=caller-owned Export storage.
; D0/CCR=OK/INVALID/NOT_FOUND,A1=complete descriptor lease,D2=bytes; other
; registers preserved. Scalar/fragment rows return null/0. Forwarded routes are
; not values. Failure clears the row and both descriptor outputs, including I/O.
; The row snapshot survives every reader operation; the descriptor lease expires
; on any reader operation. Caller storage must be aligned and outside this reader.
; Checks row/descriptor agreement and bounded extent; values.copyRecord retains
; responsibility for validating descriptor cells before destination publication.
acquireValue	.block
	movem.l d1/d3-d7/a0/a2-a6, -(sp)
	lea -values.EXPORT_BYTES(sp), sp
	movea.l a0, a6
	movea.l a2, a4
	movea.l sp, a5
	move.l a4, d0
	beq.w invalidOutput
	btst #0, d0
	bne.w invalidOutput
	addi.l #values.EXPORT_BYTES, d0
	bcs.w invalidOutput
	tst.l State.Bytes(a6)
	beq.w bad
	cmpi.l #65535, d1
	bhi.w bad
	bsr.w valueRow
	cmpi.l #NOT_FOUND, d0
	beq.w missing
	tst.l d0
	bne.w bad
	movea.l a5, a2
	moveq #values.EXPORT_BYTES/4-1, d0
snapshot
	move.l (a1)+, (a2)+
	dbra d0, snapshot
	move.l values.Export.NameBytes(a5), d3
	beq.w privateName
	cmpi.l #values.NAME_LIMIT, d3
	bhi.w bad
	move.l values.Export.Name(a5), d2
	cmp.l State.Directory+interface.Header.Names(a6), d2
	blo.w bad
	add.l d3, d2
	bcs.w bad
	move.l State.Directory+interface.Header.Names(a6), d0
	add.l State.Directory+interface.Header.NameBytes(a6), d0
	bcs.w bad
	cmp.l d0, d2
	bhi.w bad
	bra.w kind
privateName
	tst.l values.Export.Name(a5)
	bne.w bad
kind
	move.l values.Export.Kind(a5), d4
	beq.w scalar
	cmpi.l #values.FRAGMENT_ADDRESS, d4
	beq.w fragment
	cmpi.l #descriptors.STRUCT_LITERAL, d4
	bhi.w bad
	tst.l values.Export.High(a5)
	bne.w bad
	tst.l values.Export.Provenance(a5)
	bne.w bad
	move.l values.Export.Low(a5), d7
	move.l d7, d0
	andi.l #7, d0
	bne.w bad
	move.l d7, d2
	moveq #descriptors.HEADER_BYTES, d3
	movea.l a6, a0
	bsr.w valueRecord
	bne.w bad
	cmp.l descriptors.Record.Kind(a1), d4
	bne.w bad
	jsr descriptors.descriptorBytes
	bne.w bad
	move.l d2, d6
	cmpi.l #WINDOW_BYTES, d6
	bhi.w bad
	move.l d7, d2
	move.l d6, d3
	bsr.w valueRecord
	bne.w bad
	move.l d6, d2
	bra.w publish
scalar
	cmpi.l #descriptors.MAX_SECTION_ID, values.Export.Provenance(a5)
	bhi.w bad
	tst.l values.Export.Provenance(a5)
	beq.w noRecord
	tst.l values.Export.High(a5)
	bne.w bad
	bra.w noRecord
fragment
	tst.l values.Export.Provenance(a5)
	bne.w bad
	tst.l values.Export.High(a5)
	beq.w bad
	cmpi.l #65535, values.Export.High(a5)
	bhi.w bad
	cmpi.l #memory.LIMIT, values.Export.Low(a5)
	bhi.w bad
noRecord
	suba.l a1, a1
	moveq #0, d2
publish
	movea.l a5, a0
	movea.l a4, a2
	moveq #values.EXPORT_BYTES/4-1, d0
copy
	move.l (a0)+, (a2)+
	dbra d0, copy
	moveq #OK, d0
	bra.w done
missing
	moveq #NOT_FOUND, d4
	bra.w clear
bad
	moveq #INVALID, d4
clear
	movea.l a4, a2
	moveq #values.EXPORT_BYTES/4-1, d0
clearRow
	clr.l (a2)+
	dbra d0, clearRow
	move.l d4, d0
	bra.w clearOutputs
invalidOutput
	moveq #INVALID, d0
clearOutputs
	suba.l a1, a1
	moveq #0, d2
done
	lea values.EXPORT_BYTES(sp), sp
	movem.l (sp)+, d1/d3-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; acquireValue

; A0=State,D1=zero-based imported target ordinal. D0/CCR=status,
; A1=leased Import row. Other registers preserved. IDs are provider-local.
importRow	.block
	movem.l d2-d3, -(sp)
	cmp.l State.Directory+interface.Header.ImportCount(a0), d1
	bhs.w missing
	move.l d1, d2
	mulu.l #interface.IMPORT_BYTES, d2
	add.l State.Directory+interface.Header.Imports(a0), d2
	moveq #interface.IMPORT_BYTES, d3
	bsr.w read
	bne.w done
	move.l interface.Import.Dependency(a1), d2
	cmp.l State.Directory+interface.Header.DependencyCount(a0), d2
	bhs.w bad
	cmpi.l #65535, interface.Import.Entity(a1)
	bhi.w bad
	bra.w done
missing
	moveq #NOT_FOUND, d0
	bra.w clear
bad
	moveq #INVALID, d0
clear
	suba.l a1, a1
done
	movem.l (sp)+, d2-d3
	tst.l d0
	rts
	.bend  ; importRow

; A0=State,D1=zero-based dependency ordinal. D0/CCR=status,A1=leased
; exact current-build object filename,D1=bytes. Other registers preserved.
dependencyName	.block
	movem.l d2-d4, -(sp)
	cmp.l State.Directory+interface.Header.DependencyCount(a0), d1
	bhs.w missing
	move.l d1, d2
	mulu.l #interface.DEPENDENCY_BYTES, d2
	add.l State.Directory+interface.Header.Dependencies(a0), d2
	moveq #interface.DEPENDENCY_BYTES, d3
	bsr.w read
	bne.w done
	move.l interface.Dependency.Name(a1), d2
	move.l interface.Dependency.NameBytes(a1), d3
	beq.w bad
	cmpi.l #30, d3
	bhi.w bad
	cmp.l State.Directory+interface.Header.Names(a0), d2
	blo.w bad
	move.l d2, d4
	add.l d3, d4
	bcs.w bad
	move.l State.Directory+interface.Header.Names(a0), d1
	add.l State.Directory+interface.Header.NameBytes(a0), d1
	cmp.l d1, d4
	bhi.w bad
	bsr.w read
	bne.w done
	move.l d3, d1
	bra.w done
missing
	moveq #NOT_FOUND, d0
	bra.w clear
bad
	moveq #INVALID, d0
clear
	suba.l a1, a1
done
	movem.l (sp)+, d2-d4
	tst.l d0
	rts
	.bend  ; dependencyName

; A0=State,D1=module-local member ID. D0/CCR=status,A1=leased member row.
; Other registers preserved; shares the same bounded page cache as valueRow.
memberRow	.block
	movem.l d1-d7/a0/a2, -(sp)
	movea.l a0, a2
	move.l State.Directory+interface.Header.MemberCount(a2), d7
	move.l State.Directory+interface.Header.Members(a2), d2
next
	tst.l d7
	beq.w missing
	moveq #values.MEMBER_BYTES, d3
	bsr.w read
	bne.w done
	cmp.l values.Member.Id(a1), d1
	beq.w done
	addi.l #values.MEMBER_BYTES, d2
	subq.l #1, d7
	bra.w next
missing
	suba.l a1, a1
	moveq #NOT_FOUND, d0
done
	movem.l (sp)+, d1-d7/a0/a2
	tst.l d0
	rts
	.bend  ; memberRow

; A0=State,A1=spelling,D1=positive bytes<=255. D0/CCR=status;
; D1=entity ID on success, other registers preserved. ASCII folded exact public
; spelling comparison. A bare spelling also matches a qualified row's leaf;
; multiple matching entities reject as ambiguous. Nameless closure rows stay private.
lookupName	.block
	movem.l d2-d7/a0-a6, -(sp)
	subq.l #8, sp
	movea.l a0, a6
	movea.l a1, a5
	move.l d1, d6
	beq.w bad
	cmpi.l #255, d6
	bhi.w bad
	move.l a1, d0
	beq.w bad
	add.l d6, d0
	bcs.w bad
	clr.l (sp)
	clr.l 4(sp)
	moveq #0, d5
	movea.l a5, a2
	move.l d6, d0
input
	cmpi.b #'.', (a2)+
	bne.w inputNext
	moveq #1, d5
inputNext
	subq.l #1, d0
	bne.w input
	move.l State.Directory+interface.Header.ExportCount(a6), d7
	move.l State.Directory+interface.Header.Exports(a6), d4
row
	tst.l d7
	beq.w finished
	.HOTSPOT_COUNT HOTSPOT_EXPORT_NAME_ROWS, #1
	move.l d4, d2
	moveq #values.EXPORT_BYTES, d3
	bsr.w read
	bne.w bad
	move.l values.Export.NameBytes(a1), d3
	beq.w next
	cmpi.l #255, d3
	bhi.w bad
	move.l values.Export.Id(a1), d1
	move.l values.Export.Name(a1), d2
	cmp.l State.Directory+interface.Header.Names(a6), d2
	blo.w bad
	move.l d2, d0
	add.l d3, d0
	bcs.w bad
	move.l State.Directory+interface.Header.Names(a6), d2
	add.l State.Directory+interface.Header.NameBytes(a6), d2
	bcs.w bad
	cmp.l d2, d0
	bhi.w bad
	move.l values.Export.Name(a1), d2
	bsr.w read
	bne.w bad
	movea.l a1, a2
	tst.l d5
	bne.w compare
	; Select the final dot-delimited component for a bare query.
	move.l d3, d0
	movea.l a1, a3
leaf
	cmpi.b #'.', (a3)+
	bne.w leafNext
	movea.l a3, a2
	move.l d0, d3
	subq.l #1, d3
leafNext
	subq.l #1, d0
	bne.w leaf
compare
	cmp.l d6, d3
	bne.w next
	movea.l a5, a3
	move.l d6, d3
character
	moveq #0, d0
	move.b (a2)+, d0
	bsr.w folded
	move.l d0, d2
	moveq #0, d0
	move.b (a3)+, d0
	bsr.w folded
	cmp.b d2, d0
	bne.w next
	subq.l #1, d3
	bne.w character
	tst.l (sp)
	beq.w found
	cmp.l 4(sp), d1
	bne.w bad
	bra.w next
found
	move.l #1, (sp)
	move.l d1, 4(sp)
next
	addi.l #values.EXPORT_BYTES, d4
	subq.l #1, d7
	bra.w row
finished
	tst.l (sp)
	beq.w missing
	move.l 4(sp), d1
	moveq #OK, d0
	bra.w done
missing
	moveq #NOT_FOUND, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	addq.l #8, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
folded
	cmpi.b #'A', d0
	blo.w unchanged
	cmpi.b #'Z', d0
	bhi.w unchanged
	addi.b #'a'-'A', d0
unchanged
	rts
	.bend  ; lookupName

; A0=State,D1=zero-based template row ordinal. Same lease/status as read.
templateRow	.block
	movem.l d2-d3, -(sp)
	cmp.l State.Directory+interface.Header.TemplateCount(a0), d1
	bhs.w missing
	move.l d1, d2
	mulu.l #templates.ROW_BYTES, d2
	add.l State.Directory+interface.Header.Templates(a0), d2
	moveq #templates.ROW_BYTES, d3
	bsr.w read
	bra.w done
missing
	suba.l a1, a1
	moveq #NOT_FOUND, d0
done
	movem.l (sp)+, d2-d3
	tst.l d0
	rts
	.bend  ; templateRow

; A0=State,D1=zero-based output symbol ordinal. Same lease/status as read.
; This directory never widens value lookup or import eligibility.
symbolRow	.block
	movem.l d2-d3, -(sp)
	cmp.l State.Directory+interface.Header.SymbolCount(a0), d1
	bhs.w missing
	move.l d1, d2
	mulu.l #interface.SYMBOL_BYTES, d2
	add.l State.Directory+interface.Header.Symbols(a0), d2
	bcs.w bad
	moveq #interface.SYMBOL_BYTES, d3
	bsr.w read
	bra.w done
missing
	suba.l a1, a1
	moveq #NOT_FOUND, d0
	bra.w done
bad
	suba.l a1, a1
	moveq #INVALID, d0
done
	movem.l (sp)+, d2-d3
	tst.l d0
	rts
	.bend  ; symbolRow

; A0=State,D1=symbol ordinal. D0/CCR=status,A1=spelling lease,D1=bytes.
; Other registers preserved. Reading the name invalidates any prior row lease.
symbolName	.block
	movem.l d2-d4, -(sp)
	bsr.w symbolRow
	bne.w done
	move.l interface.Symbol.Name(a1), d2
	move.l interface.Symbol.NameBytes(a1), d3
	beq.w bad
	cmpi.l #255, d3
	bhi.w bad
	cmp.l State.Directory+interface.Header.Names(a0), d2
	blo.w bad
	move.l d2, d4
	add.l d3, d4
	bcs.w bad
	move.l State.Directory+interface.Header.Names(a0), d1
	add.l State.Directory+interface.Header.NameBytes(a0), d1
	cmp.l d1, d4
	bhi.w bad
	bsr.w read
	bne.w done
	move.l d3, d1
	bra.w done
bad
	suba.l a1, a1
	moveq #INVALID, d0
done
	movem.l (sp)+, d2-d4
	tst.l d0
	rts
	.bend  ; symbolName

; A0=State,D2=data-relative offset,D3=capsule bytes<=WINDOW_BYTES.
; D0/CCR=status,A1=lease; others preserved. Closed-body validation belongs to templates.
templateData	.block
	movem.l d2/d4, -(sp)
	move.l d2, d4
	add.l d3, d4
	bcs.w bad
	cmp.l State.Directory+interface.Header.DataBytes(a0), d4
	bhi.w bad
	add.l State.Directory+interface.Header.Data(a0), d2
	bcs.w bad
	bsr.w read
	bra.w done
bad
	suba.l a1, a1
	moveq #INVALID, d0
done
	movem.l (sp)+, d2/d4
	tst.l d0
	rts
	.bend  ; templateData

; A0=State,D2=arena-relative offset,D3=record bytes<=WINDOW_BYTES.
; D0/CCR=status,A1=lease; others preserved. Record decoding belongs to values.
valueRecord	.block
	movem.l d2/d4, -(sp)
	move.l d2, d4
	add.l d3, d4
	bcs.w bad
	cmp.l State.Directory+interface.Header.ArenaBytes(a0), d4
	bhi.w bad
	add.l State.Directory+interface.Header.Arena(a0), d2
	bcs.w bad
	bsr.w read
	bra.w done
bad
	suba.l a1, a1
	moveq #INVALID, d0
done
	movem.l (sp)+, d2/d4
	tst.l d0
	rts
	.bend  ; valueRecord

; A0=State. D0/CCR=OK; others preserved. Releases the sole cache owner.
release	.block
	movem.l d1/a0-a1, -(sp)
	movea.l a0, a1
	lea State.Window(a0), a0
	jsr memory.release
	movea.l a1, a0
	moveq #STATE_BYTES/4-1, d1
clear
	clr.l (a0)+
	dbra d1, clear
	moveq #OK, d0
	movem.l (sp)+, d1/a0-a1
	rts
	.bend  ; release
	.priv
; Registry-local immutable identities. Zero Consumer means an unused slot.
ImportTarget	.struct
Consumer	.long ?  ; module ordinal plus one
Ordinal	.long ?
Provider	.long ?
Fragment	.long ?
Offset	.long ?
	.endstruct
TARGET_BYTES = ImportTarget.Offset+4
TARGET_SLOTS = 512

	.pub
; A0=registry,A3=caller-owned zero/live reader,D1=consumer,D2=import.
; D1=provider,D2=fragment,D3=offset,D0/CCR=status; others preserved.
; The registry owns successful resolutions until release. Callers obtain current
; placement separately and retire their readers. Failed lookups are retried.
resolveImport	.block
	movem.l d4-d6/a0-a2, -(sp)
	move.l d1, d4
	move.l d2, d5
	movea.l a0, a2
	lea registry.State.ImportTargets(a2), a0
	tst.l memory.Block.Pointer(a0)
	bne.w ready
	move.l #TARGET_SLOTS*TARGET_BYTES, d0
	jsr memory.reserveExact
	bne.w uncached
ready
	move.l d4, d6
	mulu.l #31, d6
	add.l d5, d6
	andi.l #TARGET_SLOTS-1, d6
	mulu.l #TARGET_BYTES, d6
	movea.l memory.Block.Pointer(a0), a1
	adda.l d6, a1
	addq.l #1, d4
	beq.w uncached  ; an invalid ordinal cannot match an empty slot
	cmp.l ImportTarget.Consumer(a1), d4
	bne.w fill
	cmp.l ImportTarget.Ordinal(a1), d5
	bne.w fill
	.MEMORY_COUNTER_INC registry.ImportTargetHits
	movem.l ImportTarget.Provider(a1), d1-d3
	moveq #0, d0
	bra.w done
fill
	movea.l a2, a0
	bsr.w resolveUncached
	bne.w done
	move.l d4, ImportTarget.Consumer(a1)
	move.l d5, ImportTarget.Ordinal(a1)
	movem.l d1-d3, ImportTarget.Provider(a1)
	bra.w done
uncached
	movea.l a2, a0
	bsr.w resolveUncached
done
	movem.l (sp)+, d4-d6/a0-a2
	tst.l d0
	rts
	.bend  ; resolveImport

	.priv
resolveUncached	.block
	.MEMORY_COUNTER_INC registry.ImportTargetMisses
	movem.l d4-d6/a0-a5, -(sp)
	movea.l a0, a4
	movea.l a3, a5
	move.l d2, d4
	movea.l a5, a0
	movea.l a4, a1
	bsr.w select
	bne.w bad
	move.l d4, d1
	bsr.w importRow
	bne.w bad
	move.l interface.Import.Entity(a1), d5
	move.l interface.Import.Dependency(a1), d1
	bsr.w dependencyName
	bne.w bad
	move.l d1, d2
	movea.l a4, a0
	jsr registry.findObject
	bne.w bad
	move.l d5, d2
	movea.l a5, a0
	movea.l a4, a1
	bsr.w resolveEntity
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d4-d6/a0-a5
	tst.l d0
	rts
	.bend  ; resolveUncached

	.pub
; A0=caller-owned reader,A1=registry,D1=provider,D2=export entity.
; Resolve forwarding and certify its address fragment/extent. Result as above.
; D0/CCR=status; other registers preserved. A module-count bound rejects cycles.
resolveEntity	.block
	movem.l d4-d7/a0-a6, -(sp)
	movea.l a1, a4
	movea.l a0, a5
	move.l d2, d5
	move.l registry.State.Modules+memory.Block.Used(a4), d7
	move.l #registry.MODULE_BYTES, d0
	divu.l d0, d7
next
	tst.l d7
	beq.w bad
	subq.l #1, d7
	move.l d1, d6
	movea.l a5, a0
	movea.l a4, a1
	bsr.w select
	bne.w bad
	move.l d5, d1
	bsr.w valueRow
	bne.w bad
	cmpi.l #values.FORWARDED_ENTITY, values.Export.Kind(a1)
	bne.w address
	move.l values.Export.High(a1), d5
	move.l values.Export.Low(a1), d1
	bsr.w dependencyName
	bne.w bad
	move.l d1, d2
	movea.l a4, a0
	jsr registry.findObject
	bne.w bad
	bra.w next
address
	cmpi.l #values.FRAGMENT_ADDRESS, values.Export.Kind(a1)
	bne.w bad
	move.l values.Export.High(a1), d2
	move.l values.Export.Low(a1), d4
	move.l d6, d1
	movea.l a4, a0
	jsr registry.locate
	bne.w bad
	cmp.l image.Block.Extent(a2), d4
	bhi.w bad
	move.l d4, d3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d4-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolveEntity
	.endsection
	.endmodule
