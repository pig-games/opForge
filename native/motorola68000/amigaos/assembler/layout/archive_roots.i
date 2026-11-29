; Public address declarations in selected Hunk archive sections are roots.
; Seed the ordinary block queue by numeric binding after indexing its owners.
archiveRoots	.block
	movea.l Scope, a0
	lea scopes.SECTION_STATE(a0), a1
	btst #sections.HUNK_LIBRARY_ROOTS_BIT, sections.State.GeometryRequests+1(a1)
	beq.w noArchive
	movem.l d1-d7/a0-a6, -(sp)
	move.l sections.State.Selected(a1), d7
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a0), a5
	moveq #0, d0
	movea.l d0, a4
	move.w #SLOT_NONE, CurrentSlot
line
	cmpa.l EndRecords, a4
	beq.w complete
	move.l a4, d0
	bsr.w record
	bne.w done
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	beq.w address
	bsr.w trackSection
	bne.w done
	bra.w advance
address
	moveq #0, d0
	move.w CurrentSlot, d0
	cmpi.w #SLOT_NONE, d0
	beq.w advance
	btst d0, d7
	beq.w advance
	cmpi.w #source.DECLARATION_HEADER_BYTES, d6
	blo.w advance
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, source.DeclarationRecord.Name+source.NameToken.Kind(a0)
	bhi.w advance
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.DeclarationRecord.Marker(a0)
	bne.w advance
	moveq #0, d3
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d3
	movea.l Scope, a1
	move.l d3, d1
	sub.w layout.State.Base(a1), d1
	bcs.w advance
	cmp.w layout.State.Count(a1), d1
	bhs.w advance
	add.l d1, d1
	move.w 0(a5, d1.l), d0
	andi.w #modules.PUBLIC, d0
	beq.w advance
	move.l a4, d0
	lea Provenance, a0
	jsr provenance.activity
	cmpi.l #provenance.INACTIVE, d0
	beq.w advance
	move.l d3, d0
	bsr.w mark
	bne.w done
advance
	adda.w d6, a4
	bra.w line
complete
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
noArchive
	moveq #0, d0
	rts
	.bend  ; archiveRoots
