; Exact slot rows own geometry identity; ordinary origin IDs remain separate.
; Included inside prepare.sections.

; A0/exact bytes,D0=length,A4=State. D0/status; others preserved.
stashExact	.block
	movem.l d1-d2/a0-a1, -(sp)
	cmpi.l #1, d0
	blo.w bad
	cmpi.l #geometryNames.NAME_BYTES, d0
	bhi.w bad
	move.l d0, NAME_LENGTH(a4)
	move.l d0, d1
	lea NAME_TEXT(a4), a1
next
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; stashExact

; A2=name token,A3=record end,A4=State,A6=scope. A1/D2=exact spelling.
; Physical source uses its selected lexical borrow; explicit numeric input
; without that borrow supplies an authoritative dictionary spelling instead.
literalOccurrence	.block
	movem.l d1/d3-d5/a0, -(sp)
	movea.l State.OutputLexical(a4), a0
	move.l a0, d0
	beq.w dictionary
	suba.w #syntaxView.FRAME_BYTES, sp
	movea.l sp, a1
	move.l outputMetadata.Lexical.Tokens(a0), syntaxView.Frame.Tokens(a1)
	move.l outputMetadata.Lexical.TokenCount(a0), syntaxView.Frame.Count(a1)
	move.l outputMetadata.Lexical.Lexemes(a0), syntaxView.Frame.Lexemes(a1)
	move.l outputMetadata.Lexical.LexemeBytes(a0), syntaxView.Frame.LexemeBytes(a1)
	move.l outputMetadata.Lexical.Source(a0), syntaxView.Frame.Source(a1)
	move.l outputMetadata.Lexical.SourceBytes(a0), syntaxView.Frame.SourceBytes(a1)
	move.l outputMetadata.Lexical.SpellingStart(a0), syntaxView.Frame.SpellingStart(a1)
	clr.l syntaxView.Frame.First(a1)
	move.l outputMetadata.Lexical.TokenCount(a0), syntaxView.Frame.Last(a1)
	move.l outputMetadata.Lexical.PackedMap(a0), syntaxView.Frame.Map(a1)
	move.l outputMetadata.Lexical.Bytes(a0), d3
	sub.l outputMetadata.Lexical.PackedBias(a0), d3
	bcs.w borrowedBad
	move.l d3, syntaxView.Frame.Used(a1)
	move.l a2, d0
	sub.l a3, d0
	add.l d3, d0
	move.l d0, d1
	addq.l #source.NAME_TOKEN_BYTES, d1
	movea.l a1, a0
	jsr syntaxView.lookupRaw
	tst.l d0
	bne.w borrowedBad
	move.l d1, d2
	adda.w #syntaxView.FRAME_BYTES, sp
	bra.w good
borrowedBad
	adda.w #syntaxView.FRAME_BYTES, sp
	moveq #1, d0
	bra.w done
dictionary
	bsr.w spelling
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1/d3-d5/a0
	tst.l d0
	rts
	.bend  ; literalOccurrence

; D1=ordinary OriginId,D2=domain0 section/1 region,A4=State.
; Last exact name is private dispatch scratch. D0=slot or-1; others preserved.
internExact	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l d1, d6
	move.l d2, d7
	cmpi.l #1, d7
	bhi.w bad
	lea State.SlotCount(a4), a3
	lea SLOT_NAMES(a4), a2
	moveq #source.SECTION_CAPACITY, d2
	tst.l d7
	beq.w selected
	lea State.RegionCount(a4), a3
	lea REGION_NAMES(a4), a2
	moveq #source.REGION_CAPACITY, d2
selected
	move.l d7, d3
	mulu.w #geometryNames.REGION_ROWS, d3
	moveq #0, d5
	moveq #0, d4
	move.w (a3), d4
	cmp.l d2, d4
	bhi.w bad
	movea.l NAME_OWNER(a4), a0
	move.l a0, d0
	beq.w bad
next
	cmp.l d4, d5
	bhs.w append
	move.l d5, d0
	mulu.w #geometryNames.ROW_BYTES, d0
	add.l d3, d0
	lea NAME_ROWS(a4), a1
	adda.l d0, a1
	move.l a2, -(sp)
	lea NAME_TEXT(a4), a2
	move.l NAME_LENGTH(a4), d0
	jsr geometryNames.equal
	movea.l (sp)+, a2
	cmpi.l #geometryNames.RESULT_INVALID, d0
	beq.w bad
	tst.l d0
	beq.w found
	addq.l #1, d5
	bra.w next
append
	tst.w State.LookupOnly(a4)
	bne.w bad
	cmp.l d2, d5
	bhs.w bad
	move.l NAME_USED(a4), d0
	lea NAME_TEXT(a4), a1
	move.l NAME_LENGTH(a4), d1
	jsr geometryNames.append
	bne.w bad
	move.l d5, d0
	mulu.w #geometryNames.ROW_BYTES, d0
	add.l d3, d0
	lea NAME_ROWS(a4), a1
	adda.l d0, a1
	move.l NAME_USED(a4), geometryNames.Row.Offset(a1)
	move.w NAME_LENGTH+2(a4), geometryNames.Row.Bytes(a1)
	clr.w geometryNames.Row.Reserved(a1)
	move.l NAME_LENGTH(a4), d0
	add.l d0, NAME_USED(a4)
	move.l d5, d0
	add.l d0, d0
	move.w d6, 0(a2, d0.l)
	addq.w #1, (a3)
found
	move.l d5, d0
	bra.w done
bad
	moveq #-1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; internExact

; A0=staged State,A1=real State. No allocation/failure; publish logical prefix
; and truncate any abandoned initialized tail only after all validation succeeds.
publishNamesState	.block
	movem.l d0-d1/a0-a2, -(sp)
	movea.l a1, a2
	move.w #SNAPSHOT_BYTES/4-1, d0
copy
	move.l (a0)+, (a1)+
	dbra d0, copy
	movea.l NAME_OWNER(a2), a0
	move.l NAME_USED(a2), memory.Block.Used(a0)
	movem.l (sp)+, d0-d1/a0-a2
	rts
	.bend  ; publishNamesState

; Output metadata binder over a staged section owner. A0/D0=exact text,
; A1=scope,A2=staged State. D0/status,D1=geometry reference; others preserved.
bindOutputName	.block
	movem.l d2-d3/a0-a6, -(sp)
	movea.l a2, a4
	movea.l a1, a6
	bsr.w stashExact
	bne.w bad
	movea.l State.NameBinder(a4), a3
	move.l a3, d0
	beq.w bad
	lea NAME_TEXT(a4), a0
	move.l NAME_LENGTH(a4), d0
	jsr (a3)
	bne.w bad
	bsr.w slot
	bmi.w bad
	move.l d0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a0-a6
	tst.l d0
	rts
	.bend  ; bindOutputName

	.pub
; A0=State,A1=exact name,D0=bytes,D1=ordinary origin. D0/status,D1=slot;
; others preserved. Reserve a reference without declaring a runtime section.
bindReference	.block
	movem.l d2-d3/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a1, a0
	bsr.w stashExact
	bne.w bad
	bsr.w slot
	bmi.w bad
	move.l d0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a0-a6
	tst.l d0
	rts
	.bend  ; bindReference

; A0=State,D0=section slot,A1=destination,D1=capacity.
; D0/status,D1=exact bytes; other registers preserved. No terminator is written.
copySlotName	.block
	movem.l d2/a0-a2, -(sp)
	cmp.w State.SlotCount(a0), d0
	bhs.w bad
	movea.l a1, a2
	lsl.l #3, d0
	lea NAME_ROWS(a0), a1
	adda.l d0, a1
	movea.l NAME_OWNER(a0), a0
	move.l d1, d0
	jsr geometryNames.copy
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2/a0-a2
	tst.l d0
	rts
	.bend  ; copySlotName
	.priv
