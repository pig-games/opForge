; Module spans own ranges of the prepared store; global identities remain a
; build-local bridge. Complete each global phase over bounded pages before the
; next phase. No page pointer escapes a callback or survives a view transition.
; Included in driver so source acquisition and output share one owner.
completeRootRecords	.block
	movem.l a0-a2/a5, -(sp)
	tst.l CaptureDirectory
	beq.w begin
	lea PreparedStore, a0
	jsr pages.seal
	bne.w done
	movea.l a0, a1
	lea PreparedView, a0
	jsr views.initStore
	bne.w done
begin
	lea Front, a0
	jsr frontend.completeBegin
	bne.w done
	lea completeObjectLayouts, a5
	bsr.w visitRootRecords
	bne.w done
	lea Front, a0
	jsr frontend.completeLayoutsEnd
	bne.w done
	lea frontend.completeOutputs, a5
	bsr.w visitRootRecords
	bne.w done
	lea Front, a0
	jsr frontend.completeBindings
	bne.w done
	lea frontend.completeRecords, a5
	bsr.w visitRootRecords
	bne.w done
	lea Front, a0
	jsr frontend.completeEnd
done
	movem.l (sp)+, a0-a2/a5
	tst.l d0
	rts
	.bend  ; completeRootRecords

; A5=fixed completion phase. Resident and stored roots use the same phases.
; D0/CCR=status; each phase owns any mutation of its ordinary source records.
visitRootRecords	.block
	tst.l CaptureDirectory
	bne.w visitPreparedPages
	lea Front, a0
	movea.l Records+memory.Block.Pointer, a1
	move.l Records+memory.Block.Used, d0
	jmp (a5)
	.bend  ; visitRootRecords

ROOT_SECTION_BYTES = (source.CONCRETE_SECTION_BYTES+3)&$fffffffc
; A0=Front,A1=mutable complete batch,D0=bytes. D0/CCR=status; others kept.
; Forward ordinary runs through their shared frontend owner before consuming an
; object. Immutable descriptors contribute section history at that exact point;
; stack controls are a synchronous facet, never another prepared record stream.
completeObjectLayouts	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l a1, a3
	move.l a1, d1
	add.l d0, d1
	bcs.w bad
	movea.l d1, a5
next
	cmpa.l a5, a4
	beq.w finish
	bhi.w bad
	move.l a5, d0
	sub.l a4, d0
	cmpi.l #source.RECORD_HEADER_BYTES, d0
	blo.w bad
	moveq #0, d7
	move.b source.RecordHeader.Length(a4), d7
	addq.l #1, d7
	cmpi.l #source.RECORD_HEADER_BYTES, d7
	blo.w bad
	cmp.l d0, d7
	bhi.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a4)
	beq.w ordinary
	cmpi.l #source.LayoutRecord.Opcode+1, d7
	blo.w bad
	cmpi.b #moduleRecords.OP_OBJECT, source.LayoutRecord.Opcode(a4)
	bne.w ordinary
	bsr.w flushRootLayouts
	bne.w bad
	movea.l a6, a0
	movea.l a4, a1
	move.l d7, d0
	bsr.w completeObjectSections
	bne.w bad
	adda.l d7, a4
	movea.l a4, a3
	bra.w next
ordinary
	adda.l d7, a4
	bra.w next
finish
	bsr.w flushRootLayouts
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; completeObjectLayouts

; A3..A4=ordinary run,A6=Front. D0/CCR=status; A0/A1 scratch.
flushRootLayouts	.block
	move.l a4, d0
	sub.l a3, d0
	beq.w done
	movea.l a6, a0
	movea.l a3, a1
	jsr frontend.completeLayouts
done
	tst.l d0
	rts
	.bend  ; flushRootLayouts

; A0=Front,A1=occurrence,D0=bytes. D0/CCR=status; others preserved.
; Adjacent descriptor sections share one open. Empty declaration-only sections
; retain their name binding, without manufacturing a runtime declaration.
completeObjectSections	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #ROOT_SECTION_BYTES, sp
	movea.l a0, a6
	moveq #0, d4
	move.w source.RecordHeader.Line(a1), d4
	movea.l a1, a0
	jsr moduleRecords.objectView
	bne.w bad
	move.l d1, d6
	lea PrivateRegistry, a0
	jsr moduleRegistry.directory
	bne.w bad
	move.l moduleRegistry.Module.Binding(a2), d0
	cmpi.l #65535, d0
	bhs.w bad
	addq.l #1, d0
	move.w d0, source.ConcreteSection.Owner(sp)
	move.l moduleImage.Header.BlockCount(a1), d7
	movea.l a1, a4
	adda.l moduleImage.Header.Blocks(a1), a4
	moveq #-1, d5
next
	tst.l d7
	beq.w finish
	lea PrivateRegistry, a0
	move.l d6, d1
	move.l moduleImage.Block.Id(a4), d2
	jsr moduleRegistry.section
	bne.w bad
	cmp.l d5, d1
	beq.w sameSection
	cmpi.l #-1, d5
	beq.w open
	movea.l a6, a0
	movea.l sp, a1
	bsr.w closeRootObjectSection
	bne.w bad
open
	move.l d1, d5
	movea.l sp, a1
	move.b #source.CONCRETE_SECTION_BYTES-1, source.RecordHeader.Length(a1)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a1)
	move.w d4, source.RecordHeader.Line(a1)
	move.b #sections.CONTROL_SECTION, source.LayoutRecord.Opcode(a1)
	move.b d2, source.ConcreteSection.Kind(a1)
	move.b d1, source.ConcreteSection.Slot(a1)
	move.l d3, source.ConcreteSection.Alignment(a1)
	movea.l a6, a0
	moveq #source.CONCRETE_SECTION_BYTES, d0
	jsr frontend.completeLayouts
	bne.w bad
	bra.w advance
sameSection
	moveq #0, d0
	move.b source.ConcreteSection.Kind(sp), d0
	cmp.l d2, d0
	bne.w bad
	cmp.l source.ConcreteSection.Alignment(sp), d3
	bne.w bad
advance
	adda.w #moduleImage.BLOCK_BYTES, a4
	subq.l #1, d7
	bra.w next
finish
	cmpi.l #-1, d5
	beq.w good
	movea.l a6, a0
	movea.l sp, a1
	bsr.w closeRootObjectSection
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.l #ROOT_SECTION_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; completeObjectSections

; A0=Front,A1=stack control with the occurrence's provenance line retained.
; D0/CCR=status; other registers preserved by shared frontend completion.
closeRootObjectSection	.block
	move.b #source.LayoutRecord.Opcode, source.RecordHeader.Length(a1)
	move.b #sections.CONTROL_END_SECTION, source.LayoutRecord.Opcode(a1)
	moveq #source.LayoutRecord.Opcode+1, d0
	jsr frontend.completeLayouts
	rts
	.bend  ; closeRootObjectSection

; A5=frontend batch callback (A0Frame,A1page,D0bytes). Each physical page
; ends between records. Edits preserve extents and are persisted before eviction.
; D0/CCR=status; other registers preserved. No leases remain on return.
visitPreparedPages	.block
	movem.l d1-d3/a0-a2, -(sp)
	moveq #0, d1
next
	lea PreparedView, a0
	jsr views.seek
	cmpi.l #2, d0
	beq.w good
	tst.l d0
	bne.w done
	move.l d2, d3
	move.l d2, d0
	lea Front, a0
	jsr (a5)
	bne.w done
	lea PreparedView, a0
	jsr views.changed
	bne.w done
	add.l d3, d1
	bra.w next
good
	moveq #0, d0
done
	move.l d0, -(sp)
	lea PreparedView, a0
	jsr views.finish
	move.l (sp)+, d1
	bne.w failed
	tst.l d0
	bne.w failed
	lea PreparedStore, a0
	jsr pages.seal
	bra.w exit
failed
	moveq #1, d0
exit
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; visitPreparedPages

; Index the published store directly. Retire names at the same frontier as
; frontend.indexBlocks. The numeric index
; has independent ownership and survives release of the frontend scratch.
indexPreparedStore	.block
	movem.l d1-d2/a0-a5, -(sp)
	movea.l Front+frontend.Frame.Scratch, a2
	adda.l #frontend.SCOPE_STATE, a2
	lea layout.LEXICAL_STATE(a2), a0
	jsr lexical.retireNames
	lea scopes.INDEX(a2), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l layout.State.ArenaUsed(a2)
	lea PreparedView, a0
	lea PreparedIndex, a1
	move.l Records+memory.Block.Used, d0
	jsr blocks.indexView
	bne.w done
	move.l d1, PreparedCount
	tst.l GraphMode
	beq.w good
	move.w #STEP_SELECT, PrepStep
	movea.l PreparedIndex+memory.Block.Pointer, a1
	movea.l Front+frontend.Frame.Package, a4
	move.l Records+memory.Block.Used, d0
	lea PrivateRegistry, a5
	jsr blocks.selectView
	bne.w done
	.MEMORY_PROGRESS DosBase, #PROGRESS_BLOCK_WORK, blocks.QueueAdds, blocks.Scanned, blocks.Marks
good
	moveq #0, d0
done
	move.l d0, -(sp)
	lea PreparedView, a0
	jsr views.finish
	move.l (sp)+, d1
	beq.w exit
	moveq #1, d0
exit
	movem.l (sp)+, d1-d2/a0-a5
	tst.l d0
	rts
	.bend  ; indexPreparedStore

; Frontend/template/lexical scratch has already retired. Reconstruct exactly one
; contiguous execution stream, then apply retained whole-block reachability.
; The assembly engine keeps its existing no-growth frontier and record format.
materializePreparedStore	.block
	movem.l d1-d4/a0-a2, -(sp)
	lea Records, a0
	move.l memory.Block.Used(a0), d3
	move.l d3, d0
	; Used is a logical extent until this first allocation, not a live prefix.
	clr.l memory.Block.Used(a0)
	move.l #RECORD_LIMIT, d1
	jsr memory.reserveBounded
	move.l d0, d4
	move.l d3, memory.Block.Used(a0)
	tst.l d4
	bne.w done
	movea.l memory.Block.Pointer(a0), a2
	moveq #0, d1
next
	lea PreparedView, a0
	jsr views.seek
	cmpi.l #2, d0
	beq.w copied
	tst.l d0
	bne.w done
	move.l d2, d4
	movea.l a1, a0
	movea.l a2, a1
	move.l d2, d0
	bsr.w copy
	adda.l d4, a2
	add.l d4, d1
	bra.w next
copied
	lea PreparedView, a0
	jsr views.finish
	bne.w done
	tst.l SourceSelectionPending
	bne.w cleanupStore
	tst.l GraphMode
	beq.w releaseStore
	move.l PreparedCount, d1
	beq.w releaseStore
	movea.l Records+memory.Block.Pointer, a0
	move.l Records+memory.Block.Used, d0
	movea.l PreparedIndex+memory.Block.Pointer, a1
	jsr blocks.applySelection
	bne.w done
releaseStore
	lea PreparedIndex, a0
	jsr blocks.release
cleanupStore
	lea PreparedStore, a0
	jsr pages.cleanup
	moveq #0, d0
done
	movem.l (sp)+, d1-d4/a0-a2
	tst.l d0
	rts
	.bend  ; materializePreparedStore
