; Part of opforge.assembler.symbols.scopes; not an independent module.
; Name composition, hashed lexical lookup and shared directive keyword lookup.
; Keep compose/lookup register contracts together; lookup returns its bucket on a miss.

; A0/D0=name, D3=scope index+1. Returns folded lookup input A2/D6, leaf
; offset D7 and D5=explicitly qualified. D0/CCR=0 ready,1 invalid,
; COMPOSE_OVERFLOW when only owner qualification exceeds the name bound; that
; result retains the bare A2/D6 spelling with D7=0.
; Clobbers D0-D2/A0-A1/A3; keeps D3/D4.
COMPOSE_OVERFLOW = 2
compose	.block
	movea.l a0, a2
	move.l d0, d6
	moveq #0, d7
	moveq #0, d5
	tst.l d0
	beq.w bad
	cmpi.l #layout.NAME_BYTES-1, d0
	bhi.w bad
	tst.w layout.State.BindingNamespace(a6)
	bne.w ready  ; encoding spelling has no lexical/member qualification
scan
	cmpi.b #'.', (a0)+
	beq.w qualified
	subq.l #1, d0
	bne.w scan
	bra.w composeOwner
qualified
	moveq #1, d5
ready
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; compose

; A2/D6=bounded suffix outside Name0,D3=owner index+1. Prefix with
; that owner's complete spelling even if the suffix is dotted.
; Same results as compose, with D5 preserved.
composeOwner	.block
	moveq #0, d7
	tst.w d3
	beq.w ready
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d7
	move.w records.Entry.Length(a3), d7
	addq.w #1, d7
	move.l d6, d0
	add.l d7, d0
	cmpi.l #layout.NAME_BYTES-1, d0
	bhi.w overflow
	.VIEW_NAME a6, a3, a0, ViewFrame.Name0, a6, bad
	lea BUFFER(a6), a1
	move.l d7, d1
	subq.w #1, d1
prefix
	move.b (a0)+, (a1)+
	subq.w #1, d1
	bne.w prefix
	move.b #'.', (a1)+
	movea.l a2, a0
	move.l d6, d1
leaf
	move.b (a0)+, (a1)+
	subq.w #1, d1
	bne.w leaf
	lea BUFFER(a6), a2
	add.l d7, d6
ready
	moveq #0, d0
	rts
overflow
	moveq #0, d7
	moveq #COMPOSE_OVERFLOW, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; composeOwner

; A2/D6=lookup bytes. D0/CCR=found status, A3=entry; D4=bucket (even on miss).
; Clobbers D0-D2/A0-A1/A3; preserves other registers.
lookup	.block
	suba.w #layout.NAME_BYTES, sp
	.HOTSPOT_ENTER #HOTSPOT_SCOPE_LOOKUP
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_HASH_BYTES, d6
	.HOTSPOT_ENTER #HOTSPOT_LOOKUP_HASH
	movea.l a2, a0
	move.l d6, d0
	moveq #0, d4
hash
	moveq #0, d1
	move.b (a0)+, d1
	bsr.w fold
	move.l d4, d2
	lsl.l #5, d4
	add.l d2, d4
	add.l d1, d4
	subq.l #1, d0
	bne.w hash
	.HOTSPOT_LEAVE #HOTSPOT_LOOKUP_HASH
	and.l layout.State.BucketMask(a6), d4
	move.l d4, d0
	add.w d0, d0
	movea.l layout.BUCKETS_POINTER(a6), a0
	moveq #0, d2
	move.w 0(a0, d0.w), d2
	.HOTSPOT_ENTER #HOTSPOT_LOOKUP_CHAIN
chain
	tst.w d2
	beq.w missing
	subq.w #1, d2
	.VIEW_READ a6, d2, a3, ViewFrame.Entry3, a6, missing
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_CHAIN_PROBES, #1
	moveq #0, d0
	btst #records.ENCODING_NAME_HIGH_BIT, records.Entry.Flags(a3)
	beq.w namespaceReady
	moveq #1, d0
namespaceReady
	.HOTSPOT_COUNT_IF_NE_WORD layout.State.BindingNamespace(a6), d0, HOTSPOT_LOOKUP_NAMESPACE_REJECTS, #1
	cmp.w layout.State.BindingNamespace(a6), d0
	bne.w next
	.HOTSPOT_COUNT_IF_NE_WORD records.Entry.Length(a3), d6, HOTSPOT_LOOKUP_LENGTH_REJECTS, #1
	cmp.w records.Entry.Length(a3), d6
	bne.w next
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_NAME_COMPARES, #1
	movem.l d0-d1/a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	move.l records.Entry.Name(a3), d0
	moveq #0, d1
	move.w records.Entry.Length(a3), d1
	lea VIEW_RESULT(sp), a1
	jsr lexical.copyName
	movem.l (sp)+, d0-d1/a0-a1
	bne.w missing
	movea.l sp, a1
	movea.l a2, a0
	move.l d6, d0
compare
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_COMPARE_BYTES, #1
	moveq #0, d1
	move.b (a0)+, d1
	bsr.w fold
	move.w d1, d2
	move.b (a1)+, d1
	bsr.w fold
	cmp.b d1, d2
	bne.w next
	subq.l #1, d0
	bne.w compare
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_HITS, #1
	.HOTSPOT_LEAVE #HOTSPOT_LOOKUP_CHAIN
	adda.w #layout.NAME_BYTES, sp
	moveq #0, d0
	.HOTSPOT_LEAVE #HOTSPOT_SCOPE_LOOKUP
	rts
next
	move.l View.Index-View.Entry(a3), d0
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.bucket
	bne.w missing
	bra.w chain
missing
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_MISSES, #1
	.HOTSPOT_LEAVE #HOTSPOT_LOOKUP_CHAIN
	adda.w #layout.NAME_BYTES, sp
	moveq #1, d0
	.HOTSPOT_LEAVE #HOTSPOT_SCOPE_LOOKUP
	rts
	.bend  ; lookup

; D1=ASCII byte, fold uppercase letters only. Other registers preserved.
fold	.block
	cmpi.b #'A', d1
	blo.w done
	cmpi.b #'Z', d1
	bhi.w done
	addi.b #32, d1
done
	rts
	.bend  ; fold

; D0=numeric directive ID. Returns D0=KEY_* code, zero for other directives.
; A6=state; preserves other registers. Package .end is supplied by caller.
keyword	.block
	movem.l d1-d4/a0-a3, -(sp)
	.VIEW_ENTER a6
	cmp.w layout.State.EndDirective(a6), d0
	beq.w end
	moveq #0, d2
	move.w d0, d2
	sub.w layout.State.Base(a6), d0
	bcs.w packageName
	cmp.w layout.State.Count(a6), d0
	bhs.w none
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, none
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, none
	moveq #0, d4
	move.w records.Entry.Length(a3), d4
	bra.w leaf
packageName
	; A contextual package head can also name a shared source directive.
	; Classify its package spelling witness like a source-bound identity;
	; metadata processing has already consumed heads in its active context.
	movea.l layout.State.Package(a6), a0
	move.l a0, d0
	beq.w none
	move.l d2, d0
	jsr package_names.spelling
	bne.w none
	movea.l a1, a0
	move.l d1, d4
leaf
	movea.l a0, a1
	move.l d4, d0
leafScan
	cmpi.b #'.', (a1)+
	bne.w leafNext
	movea.l a1, a0
	move.l d0, d4
	subq.w #1, d4
leafNext
	subq.w #1, d0
	bne.w leafScan
	bsr.w matchKeyword
	bra.w done
end
	moveq #KEY_END, d0
	bra.w done
none
	moveq #0, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d4/a0-a3
	rts
	.bend  ; keyword

; A0=directive leaf,D4=bytes. Match the shared directive table without binding.
; D0=KEY_* or zero; D1-D3/A1-A3 scratch. CCR unspecified.
matchKeyword	.block
	lea Words, a2
word
	moveq #0, d3
	move.b (a2)+, d3
	beq.w none
	moveq #0, d2
	move.b (a2)+, d2
	cmp.w d4, d2
	bne.w skip
	movea.l a0, a1
	move.l d2, d0
character
	moveq #0, d1
	move.b (a1)+, d1
	bsr.w fold
	cmp.b (a2)+, d1
	bne.w mismatch
	subq.w #1, d0
	bne.w character
	move.l d3, d0
	bra.w done
mismatch
	subq.w #1, d0
	adda.w d0, a2
	bra.w next
skip
	adda.w d2, a2
next
	bra.w word
none
	moveq #0, d0
done
	rts
	.bend  ; matchKeyword

