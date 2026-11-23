; @opforge-owner: opforge.assembler.source.replay
RuntimeVisit	.struct
Rows	.long ?
Slice	.long ?
New	.long ?
Ordinal	.long ?
	.endstruct
RUNTIME_VISIT_BYTES = RuntimeVisit.Ordinal+4

; A0=frontend,D0=1 for a nested invocation. A generated spelling
; limitation must never change source execution. Later synthetic starts are
; ambiguous when any earlier acquired runtime expansion cannot be represented.
reserveRuntimeListing	.block
	movem.l d0-d7/a0-a6, -(sp)
	move.l d0, d7
	movea.l a0, a5
	movea.l frontend.Frame.SourceContext(a5), a6
	movea.l State.Listing(a6), a4
	moveq #0, d4
	tst.l State.AuthoredTail(a6)
	bne.w runtime
	tst.w frontend.Frame.SourceOwned(a5)
	beq.w invocation
runtime
	tst.l listing.State.UnknownExpansion(a4)
	bne.w done
	moveq #1, d4
invocation
	jsr frontend.listingInvocation
	bne.w unsupported
	move.l a1, d6
	move.l d1, d5
	tst.l d7
	beq.w physical
	tst.l d4
	beq.w nested
	move.l d4, -(sp)
	bsr.w appendGeneratedAuthoredContext
	move.l (sp)+, d4
	tst.l d0
	bne.w unknown
nested
	jsr frontend.listingRecord
	movea.l a4, a0
	jsr listing.generatedSite
	bne.w unsupported
	bra.w site
physical
	move.l State.Slice(a6), d1
	move.l State.Cursor+Cursor.Offset(a6), d2
	tst.l d1
	beq.w site
	move.l State.Line(a6), d2
site
	movea.l a4, a0
	move.l d5, d3
	tst.l d4
	bne.w open
	bset #listing.AUTHORED_SLICE_BIT, d3
open
	jsr listing.openSlice
	bne.w unsupported
	tst.l d4
	bne.w visit
	movea.l d6, a1
	jsr frontend.setListingInvocation
	bra.w done
visit
	suba.w #RUNTIME_VISIT_BYTES, sp
	movea.l sp, a3
	move.l a4, RuntimeVisit.Rows(a3)
	move.l d1, RuntimeVisit.Slice(a3)
	move.l d2, RuntimeVisit.New(a3)
	clr.l RuntimeVisit.Ordinal(a3)
	movea.l a5, a0
	lea visitRuntimeListing, a2
	jsr frontend.visitListingInvocation
	bne.w visited
	movea.l a4, a0
	move.l RuntimeVisit.Slice(a3), d1
	jsr listing.sliceCount
	cmp.l RuntimeVisit.Ordinal(a3), d0
	bne.w mismatch
	movea.l d6, a1
	jsr frontend.setListingInvocation
	moveq #0, d0
	bra.w visited
mismatch
	moveq #1, d0
visited
	adda.w #RUNTIME_VISIT_BYTES, sp
	tst.l d0
	beq.w done
unknown
	move.l #1, listing.State.UnknownExpansion(a4)
	bra.w done
unsupported
	tst.l d4
	bne.w unknown
done
	movem.l (sp)+, d0-d7/a0-a6
	rts
	.bend  ; reserveRuntimeListing

; A0=RuntimeVisit,A1=text,D0=bytes,D1=body key; visitor contract.
visitRuntimeListing	.block
	movem.l d1-d5/a0, -(sp)
	addq.l #1, RuntimeVisit.Ordinal(a0)
	move.l d1, d2
	move.l RuntimeVisit.Slice(a0), d1
	move.l RuntimeVisit.Ordinal(a0), d4
	move.l RuntimeVisit.New(a0), d3
	movea.l RuntimeVisit.Rows(a0), a0
	tst.l d3
	beq.w compare
	jsr listing.appendGenerated
	bra.w done
compare
	jsr listing.sliceContext
	tst.l d4
	beq.w bad
	move.l d4, d1
	jsr listing.matchGenerated
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0
	tst.l d0
	rts
	.bend  ; visitRuntimeListing

; A6=replay. Record the zero-visit authored spellings before the current
; invocation advances. Source control already sought past the extent.
appendSkippedGeneratedContext	.block
	move.l State.Control+control.State.SkippedGeneratedEnd(a6), d0
	beq.w done
	movem.l d1-d4/a0-a4, -(sp)
	move.l d0, d4
	clr.l State.Control+control.State.SkippedGeneratedEnd(a6)
	movea.l State.Listing(a6), a4
	move.l a4, d0
	beq.w restore
	movea.l State.Front(a6), a0
	jsr frontend.listingRecord
	movea.l a4, a0
	jsr listing.authoredOccurrence
	beq.w restore
	movea.l State.Front(a6), a0
	moveq #0, d0
	move.w frontend.Frame.SourceIteration(a0), d0
	movem.l d0-d1/a4, -(sp)
	movea.l sp, a3
	move.l State.Control+control.State.SkippedGeneratedStart(a6), d1
	move.l d4, d2
	lea visitSkippedGeneratedContext, a2
	jsr frontend.visitListingExtent
	lea 12(sp), sp
restore
	movem.l (sp)+, d1-d4/a0-a4
done
	tst.l d0
	rts
	.bend  ; appendSkippedGeneratedContext

; A0=visitor context,A1=text,D0=bytes,D1=stable body key.
visitSkippedGeneratedContext	.block
	movem.l d1-d4/a0, -(sp)
	move.l d1, d2
	move.l (a0), d3
	move.l 4(a0), d1
	movea.l 8(a0), a0
	jsr listing.appendAuthoredGenerated
	movem.l (sp)+, d1-d4/a0
	tst.l d0
	rts
	.bend  ; visitSkippedGeneratedContext
