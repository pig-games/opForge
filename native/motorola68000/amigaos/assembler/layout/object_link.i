; Private placement/link routines; layout.assembly owns their state/lifecycle.
; Place/link one selected fragment from the current engine Frame.
; D0=OBJECT_PLACE/OBJECT_EMIT,D1=module,D2=fragment. D0/CCR=status;
; success D1=alignment,D2=initialized bytes,D3=extent,A1=payload on emit.
; Other registers preserved. Only final emission acquires payload ownership.
objectFragment	.block
	movem.l d4-d7/a0/a2-a6, -(sp)
	move.l d0, d7
	cmpi.l #OBJECT_EMIT, d7
	bhi.w bad
	move.l d1, ObjectState+ObjectLink.Module
	move.l d2, ObjectState+ObjectLink.Fragment
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Registry(a0), a0
	jsr moduleRegistry.locate
	bne.w bad
	move.l a2, ObjectState+ObjectLink.Descriptor
	move.l a3, ObjectState+ObjectLink.Placement
	move.l d2, ObjectPatch+moduleImage.LinkFrame.BlockId
	tst.l d7
	beq.w describe
	movea.l Session+session.State.Frame, a4
	movea.l Frame.Context(a4), a5
	movea.l Frame.Sections(a4), a6
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a6)
	bne.w bad
	move.l pkg.Context.Pc(a5), moduleRegistry.Placement.Base(a3)
	moveq #0, d0
	move.w sections.State.HunkCurrent(a6), d0
	move.l d0, moduleRegistry.Placement.Section(a3)
	move.l #1, moduleRegistry.Placement.Known(a3)
	bsr.w objectAddresses
	bne.w bad
	cmpi.l #OBJECT_EMIT, d7
	bne.w describe
	movea.l ObjectState+ObjectLink.Descriptor, a2
	move.l moduleImage.Block.Bytes(a2), d0
	beq.w describe  ; BSS/empty fragments have no payload or patch recipes
	lea ObjectBuffer, a0
	jsr memory.reserve
	bne.w bad
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Registry(a0), a0
	move.l ObjectState+ObjectLink.Module, d1
	jsr moduleRegistry.acquireEmit
	bne.w bad
	move.l a1, ObjectPatch+moduleImage.LinkFrame.Image
	move.l moduleImage.Header.Bytes(a1), ObjectPatch+moduleImage.LinkFrame.ImageBytes
	movea.l ObjectState+ObjectLink.Placement, a3
	move.l moduleRegistry.Placement.Base(a3), ObjectPatch+moduleImage.LinkFrame.Base
	move.l ObjectBuffer+memory.Block.Pointer, ObjectPatch+moduleImage.LinkFrame.Output
	move.l ObjectBuffer+memory.Block.Capacity, ObjectPatch+moduleImage.LinkFrame.Capacity
	move.l #objectResolve, ObjectPatch+moduleImage.LinkFrame.Resolve
	move.l #objectApplyPatch, ObjectPatch+moduleImage.LinkFrame.Patch
	move.l #ObjectState, ObjectPatch+moduleImage.LinkFrame.Context
	; linkValidated borrows image rows across callbacks. objectResolve reads provider
	; interfaces and metadata only; it cannot replace the final payload cache.
	lea ObjectPatch, a0
	jsr moduleImage.linkValidated
	bne.w bad
	tst.w SectionState+sections.State.HunkSelected
	bne.w relocations
	tst.w SectionState+sections.State.FlatRequested
	beq.w payloadReady
relocations
	bsr.w objectRelocations
	bne.w bad
payloadReady
	movea.l ObjectBuffer+memory.Block.Pointer, a1
	bra.w result
describe
	suba.l a1, a1
result
	movea.l ObjectState+ObjectLink.Descriptor, a2
	move.l moduleImage.Block.Alignment(a2), d1
	move.l moduleImage.Block.Bytes(a2), d2
	move.l moduleImage.Block.Extent(a2), d3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d4-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; objectFragment

; Free only this session's reusable link storage, never the borrowed moduleRegistry.
; D0/CCR=0; other registers preserved. Idempotent after partial failure.
releaseObjects	.block
	movem.l d0-d1/a0, -(sp)
	lea ObjectBuffer, a0
	jsr memory.release
	lea ObjectReader, a0
	jsr moduleInterfaceStore.release
	lea ObjectState, a0
	moveq #OBJECT_LINK_BYTES/4-1, d1
clear
	clr.l (a0)+
	dbra d1, clear
	lea ObjectPatch, a0
	moveq #moduleImage.LINK_FRAME_BYTES/4-1, d1
clearLink
	clr.l (a0)+
	dbra d1, clearLink
	movem.l (sp)+, d0-d1/a0
	rts
	.bend  ; releaseObjects

; D1=opaque objectTarget. D0=status,D1=absolute value,D2=zero-based section.
; Missing forward placement remains a zero address during pass one; strict
; final emission requires every referenced whole objectFragment to have been placed.
; Local targets always use the active module, preserving its disk-cache borrow.
; Cross-module references resolve provider-local entities from stored interfaces;
; they never acquire another module payload or read installed global values.
objectTarget	.block
	movem.l d3-d6/a0-a5, -(sp)
	move.l d1, d6
	movea.l Session+session.State.Frame, a4
	movea.l Frame.Context(a4), a5
	btst #31, d1
	bne.w external
	move.l d1, d2
	move.l ObjectState+ObjectLink.Module, d1
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Registry(a0), a0
	jsr moduleRegistry.locate
	bne.w bad
	tst.l moduleRegistry.Placement.Known(a3)
	bne.w localKnown
	cmpi.w #1, pkg.Context.Pass(a5)
	bne.w bad
localKnown
	move.l moduleRegistry.Placement.Base(a3), d1
	move.l moduleRegistry.Placement.Section(a3), d2
	bra.w good
external
	move.l d1, d2
	andi.l #moduleImage.LIBRARY_TARGET_MASK, d2
	cmpi.l #moduleImage.LIBRARY_TARGET, d2
	beq.w library
	andi.l #$7fffffff, d1
	bsr.w objectImportedTarget
	bne.w bad
	bra.w good
library
	moveq #0, d2
	move.w d1, d2
	add.l ObjectState+ObjectLink.LibraryBase, d2
	addi.l #source.LINKLIB_FIRST_TARGET, d2
	moveq #0, d1  ; the final archive linker owns this address
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d6/a0-a5
	tst.l d0
	rts
	.bend  ; objectTarget

; D1=zero-based import ordinal. D0/CCR=status,D1=address,D2=section.
; Other registers preserved. Follow module-qualified forwarding through one
; bounded interface reader. A module-count limit rejects malformed alias cycles.
objectImportedTarget	.block
	movem.l d3-d5/a0-a3, -(sp)
	move.l d1, d2
	move.l ObjectState+ObjectLink.Module, d1
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Registry(a0), a0
	lea ObjectReader, a3
	jsr moduleInterfaceStore.resolveImport
	bne.w bad
	move.l d3, d5
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Registry(a0), a0
	jsr moduleRegistry.locate
	bne.w bad
	cmp.l moduleImage.Block.Extent(a2), d5
	bhi.w bad
	tst.l moduleRegistry.Placement.Known(a3)
	bne.w known
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Context(a0), a0
	cmpi.w #1, pkg.Context.Pass(a0)
	bne.w bad
known
	move.l moduleRegistry.Placement.Base(a3), d1
	add.l d5, d1
	bcs.w bad
	move.l moduleRegistry.Placement.Section(a3), d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d5/a0-a3
	tst.l d0
	rts
	.bend  ; objectImportedTarget

; Patch resolver. D2 identifies the opaque patch program. Hunk long fields
; encode offsets within the target section; VM branch recipes use addresses
; within the same global section so loader movement preserves their result.
objectResolve	.block
	movem.l d2-d4/a0-a2, -(sp)
	move.l d2, d4
	bsr.w objectTarget
	bne.w done
	cmpi.l #moduleImage.PROGRAM_ABSOLUTE, d4
	beq.w absolute
	movea.l ObjectState+ObjectLink.Placement, a0
	cmp.l moduleRegistry.Placement.Section(a0), d2
	bne.w bad
	bra.w done
absolute
	move.l d1, d3
	move.l d2, d1
	addq.l #1, d1
	movea.l Session+session.State.Frame, a2
	movea.l Frame.Context(a2), a2
	jsr hunkrefs.sectionBase
	bne.w done
	sub.l d1, d3
	move.l d3, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a0-a2
	tst.l d0
	rts
	.bend  ; objectResolve

; Package-owned instruction patch execution, preserving its exact recipe ABI.
objectApplyPatch	.block
	move.l a0, -(sp)
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Context(a0), a0
	movea.l pkg.Context.Package(a0), a0
	jsr encoding.patchPosition
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; objectApplyPatch

; Refresh public numeric labels; private lexical IDs never enter global cells.
; D0/CCR=status, other registers preserved.
objectAddresses	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Registry(a0), a0
	move.l moduleRegistry.State.Addresses+memory.Block.Used(a0), d7
	movea.l moduleRegistry.State.Addresses+memory.Block.Pointer(a0), a6
	movea.l Session+session.State.Frame, a4
	movea.l Frame.Context(a4), a5
	movea.l ObjectState+ObjectLink.Placement, a3
next
	tst.l d7
	beq.w good
	move.l moduleRegistry.Address.Module(a6), d0
	cmp.l ObjectState+ObjectLink.Module, d0
	bne.w advance
	move.l moduleRegistry.Address.Fragment(a6), d0
	cmp.l ObjectState+ObjectLink.Fragment, d0
	bne.w advance
	move.l moduleRegistry.Address.Symbol(a6), d1
	cmp.l pkg.Context.Count(a5), d1
	bhs.w bad
	move.l moduleRegistry.Placement.Base(a3), d2
	add.l moduleRegistry.Address.Offset(a6), d2
	bcs.w bad
	movea.l pkg.Context.Values(a5), a1
	move.l d1, d0
	lsl.l #3, d0
	move.l d2, exprvm.Value.Low(a1, d0.l)
	clr.l exprvm.Value.High(a1, d0.l)
	movea.l pkg.Context.Defined(a5), a1
	move.b #1, 0(a1, d1.l)
	movea.l pkg.Context.SectionIds(a5), a1
	move.l moduleRegistry.Placement.Section(a3), d0
	addq.l #1, d0
	move.b d0, 0(a1, d1.l)
advance
	adda.w #moduleRegistry.ADDRESS_BYTES, a6
	subi.l #moduleRegistry.ADDRESS_BYTES, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; objectAddresses

; Absolute fields have the same section/offset callback as shared DATA and
; instruction emission. Relative recipe programs emit no Hunk relocation.
; Forward the linked addend and any external global source identity. Internal
; Fragment targets have no invented source symbol and retain NO_BASE.
objectRelocations	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l ObjectPatch+moduleImage.LinkFrame.Image, a6
	move.l moduleImage.Header.RelocCount(a6), d7
	movea.l a6, a5
	adda.l moduleImage.Header.Relocs(a6), a5
next
	tst.l d7
	beq.w good
	move.l moduleImage.Reloc.Block(a5), d0
	cmp.l ObjectState+ObjectLink.Fragment, d0
	bne.w advance
	cmpi.l #moduleImage.PROGRAM_ABSOLUTE, moduleImage.Reloc.Program(a5)
	bne.w advance
	move.l moduleImage.Reloc.Target(a5), d1
	bsr.w objectTarget
	bne.w bad
	move.l d2, d6
	movea.l ObjectState+ObjectLink.Placement, a3
	move.l moduleRegistry.Placement.Base(a3), d5
	move.l moduleRegistry.Placement.Section(a3), d1
	addq.l #1, d1
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Context(a0), a2
	jsr hunkrefs.sectionBase
	bne.w bad
	sub.l d1, d5
	bcs.w bad
	add.l moduleImage.Reloc.Offset(a5), d5
	bcs.w bad
	move.l moduleRegistry.Placement.Section(a3), d0
	move.l d6, d1
	move.l d5, d2
	movea.l ObjectBuffer+memory.Block.Pointer, a1
	move.l moduleImage.Reloc.Offset(a5), d4
	move.l 0(a1, d4.l), d4
	move.l #hunkrefs.NO_BASE, d3
relocationReady
	moveq #0, d5  ; stored object absolute fields are big endian
	tst.w SectionState+sections.State.HunkSelected
	bne.w objectFlagsReady
	bset #OUTPUT_RELOC_FLAT_ONLY_BIT, d5
objectFlagsReady
	movea.l Frame.AddReloc(a0), a1
	cmpa.w #0, a1
	beq.w bad
	jsr (a1)
	bne.w bad
advance
	adda.w #moduleImage.RELOC_BYTES, a5
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; objectRelocations
