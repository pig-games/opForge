; Object nodes extend the existing u16 whole-owner work queue. Edges remain in
; immutable relocation rows; no copied reference lists or lexical wrappers.
ObjectNode	.struct
Module	.long ?
Owner	.long ?
Live	.long ?
	.endstruct
OBJECT_NODE_BYTES = ObjectNode.Live+4

; Build distinct nonzero owners, retaining the existing ambiguity sentinel cap.
; No objects exist for ordinary frontend-only component calls (Registry=0).
buildObjectNodes	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.l ObjectNodes+memory.Block.Used
	movea.l Registry, a6
	cmpa.w #0, a6
	beq.w allocate
	move.l registry.State.Modules+memory.Block.Used(a6), d7
	move.l #registry.MODULE_BYTES, d0
	divu.l d0, d7
	moveq #0, d6
module
	cmp.l d7, d6
	bhs.w allocate
	movea.l a6, a0
	move.l d6, d1
	jsr registry.directory
	bne.w bad
	move.l image.Header.BlockCount(a1), d5
	movea.l a1, a4
	adda.l image.Header.Blocks(a1), a4
fragment
	tst.l d5
	beq.w nextModule
	movea.l a6, a0
	move.l d6, d1
	move.l image.Block.Id(a4), d2
	jsr registry.locate
	bne.w bad
	clr.l registry.Placement.Live(a3)
	move.l image.Block.Owner(a4), d2
	beq.w mandatory
	move.l d6, d1
	bsr.w findObject
	beq.w nextFragment
	moveq #0, d0
	move.w Count, d0
	cmpi.l #scopes.AMBIGUOUS_BINDING_OWNER-1, d0
	bhs.w bad
	lea ObjectNodes, a0
	move.l memory.Block.Used(a0), d4
	move.l d4, d0
	addi.l #OBJECT_NODE_BYTES, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d4, a1
	move.l d6, ObjectNode.Module(a1)
	move.l d2, ObjectNode.Owner(a1)
	clr.l ObjectNode.Live(a1)
	addi.l #OBJECT_NODE_BYTES, memory.Block.Used(a0)
	addq.w #1, Count
	bra.w nextFragment
mandatory
	move.l #1, registry.Placement.Live(a3)
nextFragment
	adda.w #image.BLOCK_BYTES, a4
	subq.l #1, d5
	bra.w fragment
nextModule
	addq.l #1, d6
	bra.w module
allocate
	moveq #0, d0
	move.w Count, d0
	add.l d0, d0
	lea SelectionQueue, a0
	jsr memory.reserveExact
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; buildObjectNodes

; D1=module,D2=nonzero local owner -> D3=object node index (without sources).
; D0/CCR=status; other registers preserved.
findObject	.block
	movem.l d4/a0, -(sp)
	moveq #0, d3
	move.l ObjectNodes+memory.Block.Used, d4
	movea.l ObjectNodes+memory.Block.Pointer, a0
next
	tst.l d4
	beq.w absent
	cmp.l ObjectNode.Module(a0), d1
	bne.w advance
	cmp.l ObjectNode.Owner(a0), d2
	beq.w found
advance
	adda.w #OBJECT_NODE_BYTES, a0
	subi.l #OBJECT_NODE_BYTES, d4
	addq.l #1, d3
	bra.w next
found
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d4/a0
	tst.l d0
	rts
	.bend  ; findObject

; Seed actual root-expression addresses before existing provider/proxy aliases.
objectAddresses	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Registry, a6
	cmpa.w #0, a6
	beq.w good
	movea.l registry.State.Addresses+memory.Block.Pointer(a6), a4
	move.l registry.State.Addresses+memory.Block.Used(a6), d6
next
	tst.l d6
	beq.w roots
	movea.l a6, a0
	move.l registry.Address.Module(a4), d1
	move.l registry.Address.Fragment(a4), d2
	jsr registry.locate
	bne.w bad
	move.l image.Block.Owner(a2), d2
	beq.w advance
	bsr.w findObject
	bne.w bad
	moveq #0, d7
	move.w SourceCount, d7
	add.l d3, d7
	move.l registry.Address.Symbol(a4), d0
	bsr.w saveOwner
	bne.w bad
advance
	adda.w #registry.ADDRESS_BYTES, a4
	subi.l #registry.ADDRESS_BYTES, d6
	bra.w next
roots
	movea.l ObjectNodes+memory.Block.Pointer, a4
	move.l ObjectNodes+memory.Block.Used, d6
	moveq #0, d5
root
	tst.l d6
	beq.w good
	move.l ObjectNode.Module(a4), d1
	movea.l a6, a0
	jsr registry.directory
	bne.w bad
	move.l registry.Module.Binding(a2), d3
	beq.w advanceRoot
	subq.l #1, d3
	move.l d3, d0
	add.l d0, d0
	movea.l Scope, a0
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a0), a0
	move.w 0(a0, d0.l), d0
	andi.w #modules.ENTRY_FILE, d0
	beq.w advanceRoot
	movea.l Scope, a0
	lea layout.IMPORT_STATE(a0), a0
	moveq #0, d2
	move.w imports.COUNT(a0), d2
	movea.l imports.ITEMS_POINTER(a0), a1
imported
	tst.w d2
	beq.w live
	cmp.w imports.Item.Target(a1), d3
	beq.w advanceRoot
	adda.w #imports.ITEM_BYTES, a1
	subq.w #1, d2
	bra.w imported
live
	move.l d5, d0
	bsr.w markObject
	bne.w bad
advanceRoot
	adda.w #OBJECT_NODE_BYTES, a4
	subi.l #OBJECT_NODE_BYTES, d6
	addq.l #1, d5
	bra.w root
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

; D0=object node index. Mark its real fragment placements, enqueue once.
markObject	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	mulu.l #OBJECT_NODE_BYTES, d0
	movea.l ObjectNodes+memory.Block.Pointer, a4
	adda.l d0, a4
	tst.l ObjectNode.Live(a4)
	bne.w good
	move.l #1, ObjectNode.Live(a4)
	move.l ObjectNode.Module(a4), d6
	move.l ObjectNode.Owner(a4), d5
	movea.l Registry, a0
	move.l d6, d1
	jsr registry.directory
	bne.w bad
	move.l image.Header.BlockCount(a1), d4
	movea.l a1, a4
	adda.l image.Header.Blocks(a1), a4
next
	tst.l d4
	beq.w queue
	cmp.l image.Block.Owner(a4), d5
	bne.w advance
	movea.l Registry, a0
	move.l d6, d1
	move.l image.Block.Id(a4), d2
	jsr registry.locate
	bne.w bad
	move.l #1, registry.Placement.Live(a3)
advance
	adda.w #image.BLOCK_BYTES, a4
	subq.l #1, d4
	bra.w next
queue
	move.l d7, d0
	add.w SourceCount, d0
	bsr.w enqueue
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; markObject

; D1=module,D2=owner (zero is mandatory). Follow relocation identities directly.
objectEdges	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d1, d7
	move.l d2, d6
	movea.l Registry, a0
	jsr registry.directory
	bne.w bad
	movea.l a1, a4
	move.l image.Header.RelocCount(a4), d5
	movea.l a4, a5
	adda.l image.Header.Relocs(a4), a5
next
	tst.l d5
	beq.w good
	movea.l a4, a0
	move.l image.Reloc.Block(a5), d1
	jsr image.descriptorValidated
	bne.w bad
	cmp.l image.Block.Owner(a1), d6
	bne.w advance
	move.l image.Reloc.Target(a5), d2
	bmi.w imported
	move.l d7, d1
	bra.w target
imported
	move.l d2, d0
	andi.l #image.LIBRARY_TARGET_MASK, d0
	cmpi.l #image.LIBRARY_TARGET, d0
	beq.w advance  ; archive member reachability is owned by Hunk linking
	andi.l #$7fffffff, d2
	move.l d7, d1
	movea.l Registry, a0
	lea ObjectReader, a3
	jsr interfaceStore.resolveImport
	bne.w bad
target
	movea.l Registry, a0
	jsr registry.locate
	bne.w bad
	move.l image.Block.Owner(a2), d2
	beq.w advance
	bsr.w findObject
	bne.w bad
	move.l d3, d0
	bsr.w markObject
	bne.w bad
advance
	adda.w #image.RELOC_BYTES, a5
	subq.l #1, d5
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
	.bend  ; objectEdges
