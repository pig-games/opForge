; Private reached-symbol facet of the block index. Storage inclusion remains
; Span.Live; only a popped canonical address participates in section claims.
Unit	.struct
Owner	.word ?
Module	.word ?
Slot	.word ?  ; last complete discovery sweep: zero-based address slot, $ff scalar/ambient
Flags	.word ?
Next	.word ?  ; pending stack link, identity index+1
Importer	.word ?
Rank	.word ?
	.endstruct
UNIT_BYTES = Unit.Rank+2
UNIT_DECLARED = 1
UNIT_DEFERRED = 2
UNIT_SEEN = 4
SLOT_NONE = $ff
Facts	.struct
Base	.long ?
Count	.long ?
Ranks	.long ?  ; offsets relative to this Facts header
RankCount	.long ?
Imported	.long ?
Bitmap	.long ?
Origins	.long ?
OriginCount	.long ?
Boundaries	.long ?
BoundaryBytes	.long ?
Registry	.long ?
ObjectCount	.word ?
ObjectHead	.word ?
ObjectTail	.word ?
Reserved	.word ?
Observed	.long ?
LogicalMask	.long ?
FoldedSlots	.res source.SECTION_CAPACITY
	.endstruct
FACTS_BYTES = Facts.FoldedSlots+source.SECTION_CAPACITY
	.pub
; Capture numeric declaration, module, section and spelling-order facts before
; lexical retirement. A0=view,D0=bytes,A1=index,D1=spans,A2=scope,A3=ModuleOrigins,
; A4=package,A5=compiled registry. D0/CCR=status; other registers preserved.
; The index owns all retained allocations. The caller must release on failure.
captureView	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l a1, SelectedIndex
	move.l a0, View
	move.l d0, EndRecords
	move.l a2, Scope
	move.l a5, Registry
	movea.l a3, a6
	cmp.l Scratch.Bytes(a1), d0
	bne.w bad
	cmp.l Scratch.Count(a1), d1
	bne.w bad
	tst.l Scratch.SelectionPending(a1)
	bne.w bad
	tst.l Scratch.Facts+memory.Block.Pointer(a1)
	bne.w bad
	move.w d1, SourceCount
	move.w d1, Count
	move.l Scratch.WorkspaceOffset(a1), WorkspaceOffset
	lea HEADER_BYTES(a1), a0
	move.l a0, Spans
	clr.w Head
	clr.w Tail
	move.w #2, ReferenceMode
	clr.w ProvenanceActive
	move.l a4, -(sp)
	movea.l Scope, a0
	lea layout.LEXICAL_STATE(a0), a1
	moveq #0, d0
	moveq #0, d1
	move.w layout.State.Base(a0), d0
	move.w layout.State.Count(a0), d1
	adda.l #scopes.BINDING_PLANS, a0
	jsr plans.needsProvenance
	movea.l (sp)+, a3
	bne.w bad
	tst.l d2
	beq.w certificateReady
	move.w #1, ProvenanceActive
	lea Provenance, a0
	movea.l View, a1
	move.l EndRecords, d0
	movea.l Scope, a2
	jsr provenance.prepareView
	bne.w bad
	movea.l Scope, a0
	adda.l #scopes.BINDING_PLANS, a0
	lea Provenance, a1
	jsr plans.seal
	bne.w bad
certificateReady
	bsr.w buildObjectNodes
	bne.w bad
	bsr.w indexOwners
	bne.w bad
	movea.l Scope, a0
	moveq #0, d7
	move.w layout.State.Count(a0), d7
	move.l d7, d0
	mulu.w #UNIT_BYTES+3, d0  ; units, rank words and imported bytes
	addi.l #FACTS_BYTES, d0
	move.l d7, d1
	addq.l #7, d1
	lsr.l #3, d1
	add.l d1, d0
	addq.l #1, d0
	andi.l #$fffffffe, d0
	move.l d0, d6
	move.l ModuleOrigins.Count(a6), d1
	cmpi.l #LIMIT, d1
	bhi.w bad
	mulu.w #6, d1
	add.l d1, d0
	bcs.w bad
	add.l Provenance+provenance.State.Boundaries+memory.Block.Used, d0
	bcs.w bad
	move.l d0, d5
	movea.l SelectedIndex, a0
	adda.l #Scratch.Facts, a0
	jsr memory.reserveExact
	bne.w bad
	move.l d5, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a5
	move.l a5, SelectionFacts
	move.l d5, d0
	lsr.l #1, d0
	subq.l #1, d0
	movea.l a5, a0
clearFacts
	clr.w (a0)+
	subq.l #1, d0
	bpl.w clearFacts
	move.l d7, Facts.Count(a5)
	movea.l Scope, a0
	moveq #0, d0
	move.w layout.State.Base(a0), d0
	move.l d0, Facts.Base(a5)
	move.l d7, d0
	mulu.w #UNIT_BYTES, d0
	addi.l #FACTS_BYTES, d0
	move.l d0, Facts.Ranks(a5)
	move.l d7, d1
	add.l d1, d1
	add.l d1, d0
	move.l d0, Facts.Imported(a5)
	add.l d7, d0
	move.l d0, Facts.Bitmap(a5)
	move.l d6, Facts.Origins(a5)
	move.l ModuleOrigins.Count(a6), Facts.OriginCount(a5)
	move.l ModuleOrigins.LogicalMask(a6), Facts.LogicalMask(a5)
	lea ModuleOrigins.FoldedSlots(a6), a0
	lea Facts.FoldedSlots(a5), a1
	moveq #source.SECTION_CAPACITY-1, d0
copyFolded
	move.b (a0)+, (a1)+
	dbra d0, copyFolded
	move.l Registry, Facts.Registry(a5)
	move.w Count, Facts.ObjectCount(a5)
	move.w Head, Facts.ObjectHead(a5)
	move.w Tail, Facts.ObjectTail(a5)
	lea 0(a5, d6.l), a2
	movea.l ModuleOrigins.Starts(a6), a0
	movea.l ModuleOrigins.Owners(a6), a1
	move.l ModuleOrigins.Count(a6), d1
copyOrigins
	tst.l d1
	beq.w copyBoundaries
	move.l (a0)+, (a2)+
	move.w (a1)+, (a2)+
	subq.l #1, d1
	bra.w copyOrigins
copyBoundaries
	move.l a2, d0
	sub.l a5, d0
	move.l d0, Facts.Boundaries(a5)
	move.l Provenance+provenance.State.Boundaries+memory.Block.Used, d1
	move.l d1, Facts.BoundaryBytes(a5)
	movea.l Provenance+provenance.State.Boundaries+memory.Block.Pointer, a0
copyBoundary
	tst.l d1
	beq.w imported
	move.w (a0)+, (a2)+
	subq.l #2, d1
	bra.w copyBoundary
imported
	movea.l Scope, a0
	lea layout.IMPORT_STATE(a0), a0
	moveq #0, d1
	move.w imports.COUNT(a0), d1
	movea.l imports.ITEMS_POINTER(a0), a1
	movea.l a5, a2
	adda.l Facts.Imported(a5), a2
importItem
	tst.l d1
	beq.w units
	moveq #0, d0
	move.w imports.Item.Target(a1), d0
	cmp.l d7, d0
	bhs.w bad
	move.b #1, 0(a2, d0.l)
	adda.w #imports.ITEM_BYTES, a1
	subq.l #1, d1
	bra.w importItem
units
	moveq #0, d7
unit
	cmp.l Facts.Count(a5), d7
	bhs.w declarations
	move.l d7, d0
	bsr.w unitAt
	move.w #SLOT_NONE, Unit.Slot(a1)
	movea.l Scope, a0
	movea.l layout.MODULE_STATE+modules.OWNERS_POINTER(a0), a0
	move.l d7, d0
	add.l d0, d0
	move.w 0(a0, d0.l), Unit.Module(a1)
	movea.l Owners+memory.Block.Pointer, a0
	move.w 0(a0, d0.l), Unit.Owner(a1)
	beq.w ownerFlagsReady
	ori.w #UNIT_DECLARED, Unit.Flags(a1)
ownerFlagsReady
	movea.l Scope, a0
	lea layout.LEXICAL_STATE(a0), a0
	move.l d7, d0
	lea NameRow, a1
	jsr lexical.readEntry
	bne.w bad
	move.l d7, d0
	bsr.w unitAt
	move.w NameRow+bindingRecords.Entry.Flags, d0
	andi.w #bindingRecords.BINDING_PROXY, d0
	beq.w unitNext
	ori.w #UNIT_DEFERRED, Unit.Flags(a1)
unitNext
	addq.l #1, d7
	bra.w unit
declarations
	moveq #0, d0
	movea.l d0, a4
captureLine
	cmpa.l EndRecords, a4
	beq.w sort
	move.l a4, d0
	bsr.w record
	bne.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	bne.w layoutDeclaration
	cmpi.w #source.DECLARATION_HEADER_BYTES, d6
	blo.w nextLine
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, source.DeclarationRecord.Name+source.NameToken.Kind(a0)
	bhi.w nextLine
	moveq #0, d3
	move.b source.DeclarationRecord.Marker(a0), d3
	cmpi.b #source.TOKEN_LABEL_DECLARATION, d3
	beq.w declaration
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, d3
	beq.w declaration
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, d3
	beq.w declaration
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, d3
	beq.w declaration
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, d3
	bne.w nextLine
declaration
	moveq #0, d0
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d0
	sub.l Facts.Base(a5), d0
	bcs.w nextLine
	cmp.l Facts.Count(a5), d0
	bhs.w bad
	bsr.w unitAt
	ori.w #UNIT_DECLARED, Unit.Flags(a1)
	bra.w nextLine
layoutDeclaration
	cmpi.w #source.LayoutRecord.Opcode+1, d6
	blo.w nextLine
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a0)
	bne.w nextLine
	movea.l a0, a1
	adda.l d6, a1
	jsr payloads.outputLabel
	bne.w bad
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	sub.l Facts.Base(a5), d0
	bcs.w nextLine
	cmp.l Facts.Count(a5), d0
	bhs.w bad
	bsr.w unitAt
	ori.w #UNIT_DECLARED, Unit.Flags(a1)
nextLine
	adda.l d6, a4
	bra.w captureLine
sort
	bsr.w rankUnits
	bne.w bad
	movea.l SelectedIndex, a1
	lea Scratch.Objects(a1), a0
	lea ObjectNodes, a2
	bsr.w transferBlock
	lea Scratch.Queue(a1), a0
	lea SelectionQueue, a2
	bsr.w transferBlock
	move.l #1, Scratch.SelectionPending(a1)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, -(sp)
	lea Provenance, a0
	jsr provenance.release
	lea Owners, a0
	jsr memory.release
	lea ObjectNodes, a0
	jsr memory.release
	lea SelectionQueue, a0
	jsr memory.release
	lea ObjectReader, a0
	jsr interfaceStore.release
	clr.w ReferenceMode
	clr.l Scope
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureView
	.priv
; Move a memory owner from A2 to A0, leaving the source empty.
transferBlock	.block
	movem.l d0-d1/a0/a2, -(sp)
	moveq #memory.Block.Used/2+1, d1
copy
	move.w (a2), (a0)+
	clr.w (a2)+
	dbra d1, copy
	movem.l (sp)+, d0-d1/a0/a2
	rts
	.bend  ; transferBlock
; D0=zero-based source identity -> A1=Unit. Other registers preserved.
unitAt	.block
	move.l d0, -(sp)
	mulu.w #UNIT_BYTES, d0
	movea.l SelectionFacts, a1
	lea FACTS_BYTES(a1, d0.l), a1
	move.l (sp)+, d0
	rts
	.bend  ; unitAt
; A0=record,D6=width. Track exact source slots, independent of destinations.
; D0/CCR=status; other registers preserved.
trackSection	.block
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	beq.w good
	cmpi.w #source.LayoutRecord.Opcode+1, d6
	blo.w bad
	cmpi.b #source.LAYOUT_SECTION_END, source.LayoutRecord.Opcode(a0)
	beq.w endSection
	cmpi.b #source.LAYOUT_LOGICAL_SECTION, source.LayoutRecord.Opcode(a0)
	beq.w openSection
	cmpi.b #source.LAYOUT_CONCRETE_SECTION, source.LayoutRecord.Opcode(a0)
	bne.w good
openSection
	cmpi.w #source.CONCRETE_SECTION_BYTES, d6
	blo.w bad
	move.w #0, CurrentSlot
	move.b source.ConcreteSection.Slot(a0), CurrentSlot+1
	cmpi.w #source.SECTION_CAPACITY, CurrentSlot
	bhs.w bad
	bra.w good
endSection
	move.w #SLOT_NONE, CurrentSlot
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; trackSection
; Canonical spelling ranks use an in-place heap: bounded O(n log n) comparisons
; and the same rank array later consumed by the bitmap/pending frontier.
rankUnits	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l SelectionFacts, a5
	movea.l a5, a4
	adda.l Facts.Ranks(a5), a4
	moveq #0, d7
identity
	cmp.l Facts.Count(a5), d7
	bhs.w build
	move.l d7, d0
	bsr.w unitAt
	move.w Unit.Flags(a1), d0
	andi.w #UNIT_DECLARED, d0
	beq.w next
	move.l Facts.RankCount(a5), d0
	add.l d0, d0
	move.w d7, 0(a4, d0.l)
	addq.l #1, Facts.RankCount(a5)
next
	addq.l #1, d7
	bra.w identity
build
	move.l Facts.RankCount(a5), d5
	move.l d5, d6
	lsr.l #1, d6
heap
	tst.l d6
	beq.w extract
	subq.l #1, d6
	move.l d6, d4
	bsr.w siftRank
	bne.w bad
	bra.w heap
extract
	cmpi.l #1, d5
	bls.w publish
	subq.l #1, d5
	move.l d5, d0
	add.l d0, d0
	move.w (a4), d1
	move.w 0(a4, d0.l), (a4)
	move.w d1, 0(a4, d0.l)
	moveq #0, d4
	bsr.w siftRank
	bne.w bad
	bra.w extract
publish
	moveq #0, d7
rank
	cmp.l Facts.RankCount(a5), d7
	bhs.w good
	move.l d7, d0
	add.l d0, d0
	moveq #0, d1
	move.w 0(a4, d0.l), d1
	move.l d1, d0
	bsr.w unitAt
	move.w d7, Unit.Rank(a1)
	addq.l #1, d7
	bra.w rank
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; rankUnits
; A4=rank words,D4=root,D5=exclusive heap bound. D0/CCR=status; others kept.
siftRank	.block
	movem.l d1-d7/a0-a3, -(sp)
node
	move.l d4, d6
	add.l d6, d6
	addq.l #1, d6
	cmp.l d5, d6
	bhs.w good
	move.l d6, d7
	addq.l #1, d7
	cmp.l d5, d7
	bhs.w childReady
	move.l d6, d0
	move.l d7, d1
	bsr.w compareRanks
	tst.l d1
	bne.w bad
	tst.l d0
	bpl.w childReady
	move.l d7, d6
childReady
	move.l d4, d0
	move.l d6, d1
	bsr.w compareRanks
	tst.l d1
	bne.w bad
	tst.l d0
	bpl.w good
	move.l d4, d0
	add.l d0, d0
	move.l d6, d1
	add.l d1, d1
	move.w 0(a4, d0.l), d2
	move.w 0(a4, d1.l), d3
	move.w d3, 0(a4, d0.l)
	move.w d2, 0(a4, d1.l)
	move.l d6, d4
	bra.w node
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; siftRank
; D0/D1=rank indices,A4=rank array. D0=-1/0/1 comparison,D1=status.
compareRanks	.block
	movem.l d2-d7/a0-a6, -(sp)
	add.l d0, d0
	add.l d1, d1
	moveq #0, d4
	moveq #0, d5
	move.w 0(a4, d0.l), d4
	move.w 0(a4, d1.l), d5
	move.l d4, d0
	lea NameLeft, a2
	bsr.w copyRankName
	bne.w bad
	move.l d5, d0
	lea NameRight, a2
	bsr.w copyRankName
	bne.w bad
	lea NameLeft, a0
	lea NameRight, a1
compare
	moveq #0, d0
	moveq #0, d1
	move.b (a0)+, d0
	move.b (a1)+, d1
	bsr.w foldRankByte
	exg d0, d1
	bsr.w foldRankByte
	exg d0, d1
	cmp.b d1, d0
	blo.w less
	bhi.w greater
	tst.b d0
	bne.w compare
	move.l d4, d0
	bsr.w unitAt
	move.w Unit.Module(a1), d2
	move.l d5, d0
	bsr.w unitAt
	cmp.w Unit.Module(a1), d2
	blo.w less
	bhi.w greater
	cmp.l d5, d4
	blo.w less
	bhi.w greater
	moveq #0, d0
	bra.w good
less
	moveq #-1, d0
	bra.w good
greater
	moveq #1, d0
good
	moveq #0, d1
	bra.w done
bad
	moveq #0, d0
	moveq #1, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; compareRanks
foldRankByte	.block
	cmpi.b #'a', d0
	blo.w done
	cmpi.b #'z', d0
	bhi.w done
	subi.b #32, d0
done
	rts
	.bend  ; foldRankByte
; D0=identity index,A2=NAME_BYTES output. D0/CCR=status; others kept.
copyRankName	.block
	movem.l d1/a0-a2, -(sp)
	movea.l Scope, a0
	lea layout.LEXICAL_STATE(a0), a0
	lea NameRow, a1
	jsr lexical.readEntry
	bne.w done
	move.l NameRow+bindingRecords.Entry.Name, d0
	moveq #0, d1
	move.w NameRow+bindingRecords.Entry.Length, d1
	movea.l a2, a1
	jsr lexical.copyName
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; copyRankName
	.pub
; Resolve final declaration candidates after discovery sizing converges, while
; its values.Owner declaration-activity hook remains attached.
; A0=index,A1=values.Owner,A2=claim context,A3=claim callback,A4=record view.
; Claim: A0=context,D1=importer,D2=provider,
; D3=exact source slot -> D0/CCR=status; other registers preserved.
; D0/CCR=status; other registers preserved. No lexical owner is consulted.
resolve	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l a0, SelectedIndex
	move.l a1, SelectedValues
	move.l a2, ClaimContext
	move.l a3, ClaimCallback
	move.l a4, View
	tst.l Scratch.SelectionPending(a0)
	beq.w bad
	movea.l Scratch.Facts+memory.Block.Pointer(a0), a5
	move.l a5, SelectionFacts
	cmpa.w #0, a5
	beq.w bad
	tst.l Facts.Observed(a5)
	beq.w bad
	move.l Scratch.Bytes(a0), EndRecords
	move.l Scratch.Count(a0), d0
	move.w d0, SourceCount
	move.w Facts.ObjectCount(a5), Count
	move.w Facts.ObjectHead(a5), Head
	move.w Facts.ObjectTail(a5), Tail
	move.l Facts.Registry(a5), Registry
	movea.l SelectedIndex, a0
	lea HEADER_BYTES(a0), a1
	move.l a1, Spans
	movea.l a0, a2
	lea ObjectNodes, a0
	lea Scratch.Objects(a2), a2
	bsr.w copyBlock
	movea.l SelectedIndex, a2
	lea SelectionQueue, a0
	lea Scratch.Queue(a2), a2
	bsr.w copyBlock
	clr.w PendingUnit
	move.w #1, ReferenceMode
	; Reset only storage marks; discovery emitted every span. Compiled-object
	; placements retain the existing opaque selection already captured.
	moveq #0, d7
clearSpan
	cmp.w SourceCount, d7
	bhs.w roots
	move.l d7, d0
	mulu.w #SPAN_BYTES, d0
	movea.l Spans, a0
	clr.w Span.Live(a0, d0.l)
	addq.w #1, d7
	bra.w clearSpan
roots
	move.w #0, SelectionScan
	bsr.w scanReachedRecords
	bne.w bad
	moveq #0, d0
	bsr.w pushRanks
	bne.w bad
pop
	moveq #0, d0
	move.w PendingUnit, d0
	beq.w objectQueue
	subq.l #1, d0
	move.w d0, SelectedUnit
	bsr.w unitAt
	move.w Unit.Next(a1), PendingUnit
	move.w Unit.Flags(a1), d1
	andi.w #UNIT_SEEN, d1
	bne.w pop
	ori.w #UNIT_SEEN, Unit.Flags(a1)
	move.w Unit.Importer(a1), SelectedImporter
	move.w Unit.Module(a1), SelectedProvider
	move.w Unit.Owner(a1), d0
	beq.w address
	subq.w #1, d0
	cmp.w SourceCount, d0
	bhs.w objectUnit
	move.l d0, d1
	mulu.w #SPAN_BYTES, d1
	movea.l Spans, a2
	lea 0(a2, d1.l), a2
	move.w #1, Span.Live(a2)
	; The declaration-to-entry edge retains a containing block without making
	; every declaration in its storage reachable.
	moveq #0, d0
	move.w Span.Entry(a2), d0
	move.w SelectedImporter, CurrentImporter
	move.w SelectedProvider, CurrentProvider
	bsr.w reachedReference
	bne.w bad
	bra.w address
objectUnit
	sub.w SourceCount, d0
	bsr.w markObject
	bne.w bad
address
	moveq #0, d0
	move.w SelectedUnit, d0
	bsr.w unitAt
	moveq #0, d3
	move.w Unit.Slot(a1), d3
	cmpi.w #source.SECTION_CAPACITY, d3
	bhs.w children
	movea.l ClaimContext, a0
	moveq #0, d1
	moveq #0, d2
	move.w SelectedImporter, d1
	move.w SelectedProvider, d2
	movea.l ClaimCallback, a2
	jsr (a2)
	bne.w bad
children
	move.w #1, SelectionScan
	bsr.w scanReachedRecords
	bne.w bad
	moveq #1, d0
	bsr.w pushRanks
	bne.w bad
	bra.w pop
objectQueue
	moveq #0, d7
	move.w Head, d7
	cmp.w Tail, d7
	bhs.w good
	addq.w #1, Head
	add.l d7, d7
	movea.l SelectionQueue+memory.Block.Pointer, a0
	moveq #0, d0
	move.w 0(a0, d7.l), d0
	sub.w SourceCount, d0
	bcs.w bad
	mulu.w #OBJECT_NODE_BYTES, d0
	movea.l ObjectNodes+memory.Block.Pointer, a0
	move.l ObjectNode.Module(a0, d0.l), d1
	move.l ObjectNode.Owner(a0, d0.l), d2
	bsr.w objectEdges
	bne.w bad
	bra.w objectQueue
good
	movea.l SelectedIndex, a0
	clr.l Scratch.SelectionPending(a0)
	move.l #1, Scratch.SelectionReady(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, -(sp)
	; Only aliases of retained allocations were installed in these globals.
	lea ObjectNodes, a0
	bsr.w clearBlock
	lea SelectionQueue, a0
	bsr.w clearBlock
	lea ObjectReader, a0
	jsr interfaceStore.release
	clr.w ReferenceMode
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolve
	.priv
copyBlock	.block
	movem.l d0/a0/a2, -(sp)
	moveq #memory.Block.Used/2+1, d0
copy
	move.w (a2)+, (a0)+
	dbra d0, copy
	movem.l (sp)+, d0/a0/a2
	rts
	.bend  ; copyBlock
clearBlock	.block
	movem.l d0/a0, -(sp)
	moveq #memory.Block.Used/2+1, d0
clear
	clr.w (a0)+
	dbra d0, clear
	movem.l (sp)+, d0/a0
	rts
	.bend  ; clearBlock
; D0=full source identity. Resolve only deferred binding proxies through the
; shared executed-candidate owner; direct canonical IDs remain direct edges.
; Collect one rank bit and latest importer, without marking storage or claims.
reachedReference	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l SelectionFacts, a5
	sub.l Facts.Base(a5), d0
	bcs.w good
	cmp.l Facts.Count(a5), d0
	bhs.w good
	bsr.w unitAt
	move.w Unit.Flags(a1), d1
	andi.w #UNIT_DEFERRED, d1
	beq.w canonical
	move.l d0, d1
	add.l Facts.Base(a5), d1
	movea.l SelectedValues, a0
	move.l values.Owner.Count(a0), d2
	move.l d2, d0
	jsr bindings.selectedCandidate
	bne.w bad
	move.l d1, d0
	sub.l Facts.Base(a5), d0
	bcs.w bad
	cmp.l Facts.Count(a5), d0
	bhs.w bad
	bsr.w unitAt
canonical
	move.w Unit.Flags(a1), d1
	andi.w #UNIT_SEEN, d1
	bne.w good
	move.w Unit.Flags(a1), d1
	andi.w #UNIT_DECLARED, d1
	bne.w collect
	moveq #0, d1
	move.w Unit.Owner(a1), d1
	beq.w good
	subq.w #1, d1
	cmp.w SourceCount, d1
	blo.w good
collect
	move.w CurrentImporter, d2
	move.w Unit.Module(a1), d1
	cmp.w CurrentProvider, d1
	beq.w importerReady
	move.w CurrentProvider, d2
importerReady
	tst.w SelectionScan
	bne.w storeImporter
	; Module binding acquisition currently supplies the root registration rank.
	; Keep its later importer for equal canonical root names, independently of
	; physical source declaration order; integrated registration probes guard it.
	cmp.w Unit.Importer(a1), d2
	bhs.w storeImporter
	move.w Unit.Importer(a1), d2
storeImporter
	move.w d2, Unit.Importer(a1)
	moveq #0, d0
	move.w Unit.Rank(a1), d0
	move.l d0, d1
	lsr.l #3, d1
	andi.w #7, d0
	movea.l a5, a0
	adda.l Facts.Bitmap(a5), a0
	adda.l d1, a0
	bset d0, (a0)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; reachedReference
; D0=zero for ascending root push, one for descending child push.
; Move an already pending unit to the top, matching effective stack order with
; deduplication at pop while bounding storage to one intrusive link per unit.
pushRanks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d6
	movea.l SelectionFacts, a5
	move.l Facts.RankCount(a5), d7
	tst.l d6
	bne.w descending
	moveq #0, d7
ascending
	cmp.l Facts.RankCount(a5), d7
	bhs.w good
	bsr.w pushRank
	bne.w bad
	addq.l #1, d7
	bra.w ascending
descending
	tst.l d7
	beq.w good
	subq.l #1, d7
	bsr.w pushRank
	bne.w bad
	bra.w descending
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; pushRanks
; D7=rank. D0/CCR=status; other registers preserved.
pushRank	.block
	movem.l d1-d5/a0-a4, -(sp)
	move.l d7, d0
	move.l d0, d1
	lsr.l #3, d1
	andi.w #7, d0
	movea.l a5, a0
	adda.l Facts.Bitmap(a5), a0
	adda.l d1, a0
	bclr d0, (a0)
	beq.w good
	move.l d7, d0
	add.l d0, d0
	movea.l a5, a0
	adda.l Facts.Ranks(a5), a0
	moveq #0, d4
	move.w 0(a0, d0.l), d4
	move.l d4, d0
	bsr.w unitAt
	movea.l a1, a4
	addq.w #1, d4
	lea PendingUnit, a3
	move.l Facts.Count(a5), d5
search
	moveq #0, d0
	move.w (a3), d0
	beq.w push
	cmp.w d4, d0
	beq.w remove
	subq.l #1, d0
	bsr.w unitAt
	lea Unit.Next(a1), a3
	subq.l #1, d5
	bne.w search
	moveq #1, d0
	bra.w done
remove
	move.w Unit.Next(a4), (a3)
push
	move.w PendingUnit, Unit.Next(a4)
	move.w d4, PendingUnit
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d5/a0-a4
	tst.l d0
	rts
	.bend  ; pushRank
; Rescan immutable numeric records for root or selected-unit operands. Section
; and owner cursors advance in source order; there is no retained adjacency list.
scanReachedRecords	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l SelectionFacts, a5
	moveq #0, d0
	movea.l d0, a4
	move.w #SLOT_NONE, CurrentSlot
	moveq #0, d7
line
	cmpa.l EndRecords, a4
	beq.w good
	move.l a4, d0
	bsr.w record
	bne.w bad
	bsr.w trackSection
	bne.w bad
	bsr.w recordOrigin
	bne.w bad
	clr.w CurrentOwner
owner
	cmp.w SourceCount, d7
	bhs.w ownerReady
	move.l d7, d0
	mulu.w #SPAN_BYTES, d0
	movea.l Spans, a2
	adda.l d0, a2
	tst.w Span.Parent(a2)
	bne.w nextOwner
	move.l a4, d0
	cmp.l Span.Start(a2), d0
	blo.w ownerReady
	cmp.l Span.End(a2), d0
	bhs.w nextOwner
	move.w d7, CurrentOwner
	addq.w #1, CurrentOwner
	bra.w ownerReady
nextOwner
	addq.w #1, d7
	bra.w owner
ownerReady
	move.l a0, -(sp)
	move.l a4, d0
	bsr.w capturedActivity
	movea.l (sp)+, a0
	cmpi.l #provenance.INACTIVE, d0
	beq.w next
	tst.w SelectionScan
	bne.w child
	; Every operand in a nonimported provider is a root. An imported provider's
	; unowned concrete content is emitted directly and contributes root edges.
	moveq #0, d0
	move.w CurrentProvider, d0
	beq.w root
	subq.l #1, d0
	cmp.l Facts.Count(a5), d0
	bhs.w bad
	movea.l a5, a1
	adda.l Facts.Imported(a5), a1
	tst.b 0(a1, d0.l)
	beq.w root
	tst.w CurrentOwner
	bne.w next
	moveq #0, d0
	move.w CurrentSlot, d0
	cmpi.w #source.SECTION_CAPACITY, d0
	bhs.w root
	move.l Facts.LogicalMask(a5), d1
	btst d0, d1
	bne.w next
root
	; Nonimported blocks retain storage even if no named address is reached.
	tst.w CurrentOwner
	beq.w operands
	moveq #0, d0
	move.w CurrentOwner, d0
	subq.l #1, d0
	mulu.w #SPAN_BYTES, d0
	movea.l Spans, a1
	move.w #1, Span.Live(a1, d0.l)
	bra.w operands
child
	moveq #0, d0
	move.w SelectedUnit, d0
	bsr.w unitAt
	; A whole block entry follows its operands. An inner symbol first follows
	; the explicit edge to that entry rather than reaching sibling names.
	moveq #0, d0
	move.w Unit.Owner(a1), d0
	beq.w unowned
	cmp.w CurrentOwner, d0
	bne.w unowned
	subq.l #1, d0
	cmp.w SourceCount, d0
	bhs.w unowned
	mulu.w #SPAN_BYTES, d0
	movea.l Spans, a2
	moveq #0, d1
	move.w SelectedUnit, d1
	add.l Facts.Base(a5), d1
	cmp.w Span.Entry(a2, d0.l), d1
	beq.w childOperands
unowned
	tst.w CurrentOwner
	bne.w ownDeclaration
	move.w CurrentProvider, d0
	cmp.w SelectedProvider, d0
	bne.w ownDeclaration
	moveq #0, d0
	move.w Unit.Slot(a1), d0
	cmpi.w #source.SECTION_CAPACITY, d0
	bhs.w ownDeclaration
	moveq #0, d1
	move.w CurrentSlot, d1
	cmpi.w #source.SECTION_CAPACITY, d1
	bhs.w ownDeclaration
	lea Facts.FoldedSlots(a5), a2
	move.b 0(a2, d0.l), d0
	cmp.b 0(a2, d1.l), d0
	beq.w childOperands
ownDeclaration
	; Scalar initializers outside named storage still carry operand edges.
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	bne.w next
	cmpi.w #source.DECLARATION_HEADER_BYTES, d6
	blo.w next
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, source.DeclarationRecord.Name+source.NameToken.Kind(a0)
	bhi.w next
	moveq #0, d0
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d0
	sub.l Facts.Base(a5), d0
	cmp.w SelectedUnit, d0
	bne.w next
childOperands
	move.w SelectedImporter, CurrentImporter
	move.w SelectedProvider, CurrentProvider
operands
	bsr.w reachedRecord
	bne.w bad
next
	adda.l d6, a4
	bra.w line
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; scanReachedRecords
; A4=logical offset -> CurrentProvider/Importer. A0 remains a leased record.
recordOrigin	.block
	movem.l d1-d3/a1, -(sp)
	clr.w CurrentProvider
	clr.w CurrentImporter
	movea.l SelectionFacts, a1
	move.l Facts.OriginCount(a1), d1
	adda.l Facts.Origins(a1), a1
origin
	tst.l d1
	beq.w good
	move.l a4, d2
	cmp.l (a1), d2
	blo.w good
	move.w 4(a1), CurrentProvider
	move.w 4(a1), CurrentImporter
	addq.l #6, a1
	subq.l #1, d1
	bra.w origin
good
	moveq #0, d0
	movem.l (sp)+, d1-d3/a1
	rts
	.bend  ; recordOrigin
; D0=offset -> D0=activity. Numeric boundary bytes survive lexical retirement.
capturedActivity	.block
	movem.l d1-d5/a1, -(sp)
	move.l d0, d5
	movea.l SelectionFacts, a1
	move.l Facts.BoundaryBytes(a1), d2
	lsr.l #3, d2
	adda.l Facts.Boundaries(a1), a1
	moveq #0, d1
	moveq #provenance.ACTIVE, d0
search
	cmp.l d2, d1
	bhs.w done
	move.l d1, d3
	add.l d2, d3
	lsr.l #1, d3
	move.l d3, d4
	lsl.l #3, d4
	cmp.l provenance.Boundary.Offset(a1, d4.l), d5
	blo.w earlier
	moveq #0, d0
	move.w provenance.Boundary.Activity(a1, d4.l), d0
	move.l d3, d1
	addq.l #1, d1
	bra.w search
earlier
	move.l d3, d2
	bra.w search
done
	movem.l (sp)+, d1-d5/a1
	rts
	.bend  ; capturedActivity
; A0=leased record,D6=width. Follow operand names, excluding the leading
; declaration's defining name. The shared packed token walker owns payloads.
reachedRecord	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a1
	adda.l d6, a1
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	bne.w layoutRecord
	moveq #0, d3
	move.b source.RecordHeader.Flags(a0), d3
	cmpi.w #source.DECLARATION_HEADER_BYTES, d6
	blo.w ordinary
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, source.DeclarationRecord.Name+source.NameToken.Kind(a0)
	bhi.w ordinary
	moveq #0, d0
	move.b source.DeclarationRecord.Marker(a0), d0
	cmpi.b #source.TOKEN_LABEL_DECLARATION, d0
	beq.w declaration
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, d0
	beq.w declaration
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, d0
	beq.w declaration
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, d0
	beq.w declaration
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, d0
	bne.w ordinary
declaration
	; Preserve the marker itself: schema seeds and other typed trailers are
	; still decoded by the same reference walker as all other operands.
	adda.w #source.NAME_TOKEN_BYTES, a0
ordinary
	adda.w #source.RECORD_HEADER_BYTES, a0
	bsr.w references
	bra.w done
layoutRecord
	cmpi.w #source.LayoutRecord.Opcode+1, d6
	blo.w badRecord
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a0)
	bne.w expressionOutput
	jsr payloads.outputLabel
	bne.w done
	movea.l a2, a0
expressionOutput
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a0)
	bne.w objectRecord
	jsr payloads.outputExpressions
	bne.w done
	moveq #0, d3
	bsr.w references
	bra.w done
objectRecord
	cmpi.w #compiled.OBJECT_BYTES, d6
	bne.w good
	cmpi.b #compiled.OP_OBJECT, source.LayoutRecord.Opcode(a0)
	bne.w good
	move.l d6, d0
	jsr compiled.objectView
	bne.w done
	moveq #0, d2
	bsr.w objectEdges
	bra.w done
badRecord
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; reachedRecord
	.pub
; A0=contiguous records,D0=bytes,A1=index. Clear logical destinations for the
; discovery sizing session without changing source ownership or omission.
; D0/CCR=status; other registers preserved.
prepareDiscovery	.block
	movem.l d1/a0-a2, -(sp)
	moveq #0, d1
	bsr.w rewriteDestinations
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; prepareDiscovery
	.priv
; Shared complete-record walk. D1=0 discovery sentinel, nonzero final header.
; A0=records,D0=bytes,A1=index. D0/CCR=status; other registers preserved.
rewriteDestinations	.block
	movem.l d1-d7/a0-a6, -(sp)
	cmp.l Scratch.Bytes(a1), d0
	bne.w bad
	movea.l a1, a5
	movea.l a0, a4
	move.l a0, d2
	add.l d0, d2
	bcs.w bad
	movea.l d2, a6
line
	cmpa.l a6, a4
	beq.w good
	bhi.w bad
	move.l a6, d0
	sub.l a4, d0
	cmpi.l #source.RECORD_HEADER_BYTES, d0
	blo.w bad
	moveq #0, d6
	move.b source.RecordHeader.Length(a4), d6
	addq.l #1, d6
	cmpi.l #source.RECORD_HEADER_BYTES, d6
	blo.w bad
	cmp.l d0, d6
	bhi.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a4)
	beq.w next
	cmpi.w #source.LayoutRecord.Opcode+1, d6
	blo.w bad
	cmpi.b #source.LAYOUT_LOGICAL_SECTION, source.LayoutRecord.Opcode(a4)
	bne.w next
	cmpi.w #source.LOGICAL_SECTION_BYTES, d6
	bne.w bad
	moveq #0, d0
	move.b source.ConcreteSection.Slot(a4), d0
	cmpi.l #source.SECTION_CAPACITY, d0
	bhs.w bad
	move.b #source.LAYOUT_UNMAPPED_DESTINATION, source.LogicalSection.Destination(a4)
	tst.l d1
	beq.w next
	move.b Scratch.Destinations(a5, d0.l), source.LogicalSection.Destination(a4)
next
	adda.l d6, a4
	bra.w line
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; rewriteDestinations
	.pub
; Observe the existing assembly declaration lifecycle into the captured numeric
; facet. A0=index,D0=0 begin sweep or1 successfully finalized address label;
; D1=canonical ID,D2=record offset,D3=exact source slot+1 (zero ambient).
; D0/CCR=status; other registers preserved. A complete discovery sweep is the
; authority: inactive or superseded source declarations never create claims.
observeDeclarations	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Scratch.Facts+memory.Block.Pointer(a0), a5
	cmpa.w #0, a5
	beq.w bad
	tst.l d0
	beq.w beginSweep
	cmpi.l #1, d0
	bne.w bad
	cmpi.l #source.SECTION_CAPACITY, d3
	bhi.w bad
	sub.l Facts.Base(a5), d1
	bcs.w good
	cmp.l Facts.Count(a5), d1
	bhs.w bad
	mulu.w #UNIT_BYTES, d1
	lea FACTS_BYTES(a5, d1.l), a1
	ori.w #UNIT_DECLARED, Unit.Flags(a1)
	; The same canonical label can execute in a different conditional block.
	; Locate its actual outer storage owner from the finalized record offset.
	clr.w Unit.Owner(a1)
	moveq #0, d4
	move.l Scratch.Count(a0), d5
ownerSearch
	cmp.l d5, d4
	bhs.w ownerFound
	move.l d4, d6
	add.l d5, d6
	lsr.l #1, d6
	move.l d6, d7
	mulu.w #SPAN_BYTES, d7
	lea HEADER_BYTES(a0, d7.l), a2
	cmp.l Span.Start(a2), d2
	blo.w ownerEarlier
	move.l d6, d4
	addq.l #1, d4
	bra.w ownerSearch
ownerEarlier
	move.l d6, d5
	bra.w ownerSearch
ownerFound
	tst.l d4
	beq.w addressSlot
	subq.l #1, d4
ownerParent
	move.l d4, d7
	mulu.w #SPAN_BYTES, d7
	lea HEADER_BYTES(a0, d7.l), a2
	cmp.l Span.End(a2), d2
	bhs.w ownerExpired
	tst.w Span.Parent(a2)
	beq.w ownerPublish
ownerExpired
	moveq #0, d4
	move.w Span.Parent(a2), d4
	beq.w addressSlot
	subq.l #1, d4
	bra.w ownerParent
ownerPublish
	addq.w #1, d4
	move.w d4, Unit.Owner(a1)
addressSlot
	move.w #SLOT_NONE, Unit.Slot(a1)
	tst.l d3
	beq.w good
	subq.l #1, d3
	move.w d3, Unit.Slot(a1)
	bra.w good
beginSweep
	move.l #1, Facts.Observed(a5)
	move.l Facts.Count(a5), d1
	lea FACTS_BYTES(a5), a1
clear
	tst.l d1
	beq.w good
	move.w #SLOT_NONE, Unit.Slot(a1)
	adda.w #UNIT_BYTES, a1
	subq.l #1, d1
	bra.w clear
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observeDeclarations
	.priv
