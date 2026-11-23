; Listing-only spelling follows the template cursor. Physical source and the
; previous generated row are borrowed only until the invocation is queued.

; A6=session,A4=invocation. Snapshot the caller's display origin and indent.
; D0/CCR=status; other registers preserved.
saveListingCall	.block
	movem.l d1-d3/a0-a2, -(sp)
	move.l State.ListingLine(a6), d0
	beq.w bad
	move.l d0, CallFrame.ListingLine(a4)
	tst.w CallFrame.CallLabelPresent(a4)
	beq.w indentation
	tst.l CALL_NAME_BYTES(a4)
	beq.w bad
indentation
	movea.l State.ListingSource(a6), a1
	move.l State.ListingBytes(a6), d0
	bsr.w indentBytes
	cmpi.l #fragments.LINE_LIMIT, d1
	bhi.w bad
	lea State.Indents(a6), a2
	move.l memory.Block.Used(a2), d2
	move.l d2, d3
	tst.l d1
	beq.w ready
	bsr.w appendBytes
	bne.w bad
ready
	move.l d2, CallFrame.IndentStart(a4)
	move.l d3, CallFrame.IndentEnd(a4)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; saveListingCall

; A0=session,A4=definition,A6=invocation,D1=plan. Optional recipes keep the
; numeric instruction path. Ask the ordinary fragment binder for spelling only.
; D0/CCR=status; other registers preserved.
renderListingBody	.block
	movem.l d1/a0/a2-a4, -(sp)
	movea.l State.FragmentLine(a0), a3
	movea.l State.ParserContext(a0), a0
	movea.l a4, a2
	movea.l a6, a4
	moveq #FRAGMENT_DISPLAY, d0
	jsr (a3)
	movem.l (sp)+, d1/a0/a2-a4
	tst.l d0
	rts
	.bend  ; renderListingBody

; A0=session,A1=scope keyword,A6=invocation,D0=keyword length.
; The scope opener uses the exact label if present. The closer uses indentation.
; D0-D3/A0-A3 scratch.
renderListingBoundary	.block
	tst.l State.ListingBuffer(a0)
	beq.w done
	movea.l a1, a3
	move.l d0, d3
	movea.l State.ListingBuffer(a0), a2
	move.l a2, State.ListingSource(a0)
	move.l CallFrame.ListingLine(a6), State.ListingLine(a0)
	cmpi.w #5, d3
	bne.w indent
	tst.w CallFrame.CallLabelPresent(a6)
	beq.w indent
	move.l CALL_NAME_BYTES(a6), d1
	lea CALL_NAME_TEXT(a6), a1
	bsr.w copyNameBytes
	move.b #' ', (a2)+
	bra.w keyword
indent
	move.l CallFrame.IndentStart(a6), d2
	move.l CallFrame.IndentEnd(a6), d1
	sub.l d2, d1
	beq.w keyword
	movea.l State.Indents+memory.Block.Pointer(a0), a1
	adda.l d2, a1
	bsr.w copyNameBytes
keyword
	move.b #'.', (a2)+
	movea.l a3, a1
	move.l d3, d1
	bsr.w copyNameBytes
	move.l a2, d0
	sub.l State.ListingSource(a0), d0
	move.l d0, State.ListingBytes(a0)
done
	rts
	.bend  ; renderListingBoundary

; A1=bounded spelling,D0=bytes. D1=leading whitespace bytes; others preserved.
indentBytes	.block
	move.l d2, -(sp)
	moveq #0, d1
scan
	cmp.l d0, d1
	bhs.w done
	move.b 0(a1,d1.l), d2
	cmpi.b #' ', d2
	beq.w whitespace
	cmpi.b #9, d2
	blo.w done
	cmpi.b #13, d2
	bhi.w done
whitespace
	addq.l #1, d1
	bra.w scan
done
	move.l (sp)+, d2
	rts
	.bend  ; indentBytes

	.pub
; A1/D0=body spelling with LISTING_LABEL_BYTES of prefix space,A4=call.
; A1/D0=the caller label and trimmed body; other registers preserved.
segmentSpelling	.block
	movem.l d1/a2, -(sp)
	bsr.w indentBytes
	adda.l d1, a1
	sub.l d1, d0
	beq.w prefix
	move.b #' ', -(a1)
	addq.l #1, d0
prefix
	move.l CALL_NAME_BYTES(a4), d1
	suba.l d1, a1
	add.l d1, d0
	movea.l a1, a2
	move.l a1, -(sp)
	lea CALL_NAME_TEXT(a4), a1
	bsr.w copyNameBytes
	movea.l (sp)+, a1
	movem.l (sp)+, d1/a2
	rts
	.bend  ; segmentSpelling
	.priv
