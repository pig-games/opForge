; Source selection spans lexical capture, one discovery sizing session, and a
; fresh final assembly. Numeric owners survive; frontend views do not.

; Capture the logical graph before retiring names. Resident and stored records
; share PreparedIndex and the same borrowed view. D0/CCR=status; others kept.
captureLogicalSelection	.block
	movem.l d1-d7/a0-a6, -(sp)
	tst.l CaptureDirectory
	bne.w viewReady
	lea PreparedView, a0
	movea.l Records+memory.Block.Pointer, a1
	move.l Records+memory.Block.Used, d0
	jsr views.initBuffer
	bne.w done
viewReady
	lea PreparedView, a0
	lea PreparedIndex, a1
	move.l Records+memory.Block.Used, d0
	jsr blocks.indexView
	bne.w finishView
	move.l d1, PreparedCount
	movea.l Front+frontend.Frame.Scratch, a1
	adda.l #frontend.SCOPE_STATE, a1
	lea scopes.SECTION_STATE(a1), a0
	lea SectionClaims, a2
	lea PreparedView, a3
	jsr sectionSelection.capture
	bne.w finishView
	lea SelectionOrigins, a3
	move.l ModuleStarts+memory.Block.Pointer, blocks.ModuleOrigins.Starts(a3)
	move.l ModuleOwners+memory.Block.Pointer, blocks.ModuleOrigins.Owners(a3)
	move.l ModuleStarts+memory.Block.Used, d0
	lsr.l #2, d0
	move.l d0, blocks.ModuleOrigins.Count(a3)
	add.l d0, d0
	cmp.l ModuleOwners+memory.Block.Used, d0
	bne.w bad
	move.l SectionClaims+sectionClaims.State.Logical, blocks.ModuleOrigins.LogicalMask(a3)
	lea SectionClaims+sectionClaims.State.Folded, a0
	lea blocks.ModuleOrigins.FoldedSlots(a3), a1
	moveq #source.SECTION_CAPACITY-1, d0
copyFolded
	move.b (a0)+, (a1)+
	dbra d0, copyFolded
	lea PreparedView, a0
	move.l Records+memory.Block.Used, d0
	movea.l PreparedIndex+memory.Block.Pointer, a1
	move.l PreparedCount, d1
	movea.l Front+frontend.Frame.Scratch, a2
	adda.l #frontend.SCOPE_STATE, a2
	movea.l Front+frontend.Frame.Package, a4
	lea PrivateRegistry, a5
	jsr blocks.captureView
	bne.w finishView
	move.l #1, SourceSelectionPending
	bra.w finishView
bad
	moveq #1, d0
finishView
	move.l d0, -(sp)
	lea PreparedView, a0
	jsr views.finish
	or.l (sp)+, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureLogicalSelection

; Mutate only owned numeric section controls, after source materialization.
; D0/CCR=status; other registers preserved.
prepareSelectionDiscovery	.block
	movem.l a0-a1, -(sp)
	movea.l Records+memory.Block.Pointer, a0
	move.l Records+memory.Block.Used, d0
	movea.l PreparedIndex+memory.Block.Pointer, a1
	jsr blocks.prepareDiscovery
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; prepareSelectionDiscovery

; Work already has the final session's original seeds, parameters and bindings.
; Measure once, select while declaration activity is live, release all execution
; owners, then apply numeric decisions before a new ordinary assembly session.
; D0/CCR=status; other registers preserved. No discovery output is allocated.
resolveLogicalSelection	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea Work, a0
	move.l #1, assembly.Frame.PendingSourceSelection(a0)
	move.l #observeSelectionDeclaration, assembly.Frame.DeclarationObserver(a0)
	clr.l assembly.Frame.Allocate(a0)
sizing
	jsr assembly.beginSizing
	bne.w restore
	move.l assembly.Frame.RecordBytes(a0), d0
	moveq #0, d1
	jsr assembly.advance
	bne.w releaseSession
	jsr assembly.finishSizing
	bne.w releaseSession
	lea PreparedView, a0
	movea.l Records+memory.Block.Pointer, a1
	move.l Records+memory.Block.Used, d0
	jsr views.initBuffer
	bne.w releaseSession
	movea.l PreparedIndex+memory.Block.Pointer, a0
	lea ValueOwner, a1
	lea SectionClaims, a2
	lea sectionClaims.claim, a3
	lea PreparedView, a4
	jsr blocks.resolve
	move.l d0, -(sp)
	lea PreparedView, a0
	jsr views.finish
	or.l (sp)+, d0
releaseSession
	move.l d0, -(sp)
	lea Work, a0
	jsr assembly.release
	or.l (sp)+, d0
	beq.w project
	bsr.w admitLayoutCpu
	beq.w sizing
	bra.w restore
project
	movea.l PreparedIndex+memory.Block.Pointer, a1
	lea blocks.Scratch.Destinations(a1), a1
	lea SectionClaims, a0
	jsr sectionClaims.project
	bne.w restore
	movea.l PreparedIndex+memory.Block.Pointer, a1
	movea.l Records+memory.Block.Pointer, a0
	move.l Records+memory.Block.Used, d0
	move.l PreparedCount, d1
	jsr blocks.applySelection
	bne.w restore
	clr.l SourceSelectionPending
	lea PreparedIndex, a0
	jsr blocks.release
	lea SectionClaims, a0
	jsr sectionClaims.release
restore
	lea Work, a0
	clr.l assembly.Frame.PendingSourceSelection(a0)
	clr.l assembly.Frame.DeclarationObserver(a0)
	move.l #allocateOutput, assembly.Frame.Allocate(a0)
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolveLogicalSelection

; Assembly owns traversal epochs and successful label execution; block selection
; owns the retained numeric observation. A0=Frame, D0..D3=observer event ABI.
; D0/CCR=status; other registers preserved.
observeSelectionDeclaration	.block
	move.l a0, -(sp)
	movea.l PreparedIndex+memory.Block.Pointer, a0
	jsr blocks.observeDeclarations
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; observeSelectionDeclaration
