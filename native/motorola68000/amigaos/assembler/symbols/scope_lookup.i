; Part of opforge.assembler.symbols.scopes; not an independent module.
; Name composition, component-path lookup and shared directive keyword lookup.

; A0/D0=name, D3=scope index+1. Returns folded lookup input A2/D6, leaf
; offset D7 and D5=explicitly qualified. D0/CCR=0 ready,1 invalid,
; COMPOSE_OVERFLOW when only owner qualification exceeds the name bound; that
; result retains the bare A2/D6 spelling with D7=0.
; Clobbers D0-D2/A0-A1/A3; keeps D3/D4.
COMPOSE_OVERFLOW = 2
compose	.block
	bsr.w spellingShape
	bne.w done
	tst.w layout.State.BindingNamespace(a6)
	bne.w ready
	tst.l d5
	beq.w owner
ready
	moveq #0, d0
done
	rts
owner
	bra.w composeOwner
	.bend  ; compose

; A0/D0=spelling. A2/D6=source bytes, D5=has a dot, D7=zero.
spellingShape	.block
	movea.l a0, a2
	move.l d0, d6
	moveq #0, d7
	moveq #0, d5
	tst.l d0
	beq.w bad
	cmpi.l #layout.NAME_BYTES-1, d0
	bhi.w bad
	tst.w layout.State.BindingNamespace(a6)
	bne.w ready
scan
	cmpi.b #'.', (a0)+
	beq.w qualified
	subq.l #1, d0
	bne.w scan
	bra.w ready
qualified
	moveq #1, d5
ready
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; spellingShape

; Set up binding of original source bytes below a known owner. D4=owner
; path or zero, and D7=prefix bytes. Construct the spelling only on a miss.
prepareName	.block
	moveq #0, d4
	bsr.w spellingShape
	bne.w done
	tst.w layout.State.BindingNamespace(a6)
	bne.w ready
	tst.l d5
	bne.w ready
	tst.w d3
	beq.w ready
	; Published owner spellings are immutable until lexical retirement.
	; Reuse only the prefix. Resolve each suffix against live bindings.
	lea layout.LEXICAL_STATE(a6), a0
	cmp.w lexical.State.PrefixOwner(a0), d3
	bne.w readOwner
	move.w lexical.State.PrefixLength(a0), d7
	move.l lexical.State.PrefixPath(a0), d4
	bra.w checkLength
readOwner
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w records.Entry.Length(a3), d7
	addq.w #1, d7
checkLength
	move.l d6, d0
	add.l d7, d0
	cmpi.l #layout.NAME_BYTES-1, d0
	bhi.w overflow
	tst.l d4
	bne.w ready
	move.l records.Entry.Name(a3), d0
	jsr lexical.namePath
	bne.w bad
	move.l d1, d4
	move.w d3, lexical.State.PrefixOwner(a0)
	move.w d7, lexical.State.PrefixLength(a0)
	move.l d4, lexical.State.PrefixPath(a0)
ready
	moveq #0, d0
done
	rts
overflow
	moveq #0, d4
	moveq #0, d7
	moveq #COMPOSE_OVERFLOW, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; prepareName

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

; A2/D6=lookup bytes. D0/CCR=found status,A3=entry,D4=resolved path or zero.
; Clobbers D0-D2/A0-A1/A3; preserves other registers.
lookup	.block
	moveq #0, d4
	moveq #0, d2
	bra.w lookupPath
	.bend  ; lookup

; D4=known owner. Check the same two word limits as reserveIdentities
; before interning a path. Existing bindings remain usable at capacity.
resolveName	.block
	moveq #0, d2
	move.w layout.State.Count(a6), d0
	cmpi.w #LIMIT, d0
	beq.w lookupPath
	add.w layout.State.Base(a6), d0
	bcs.w lookupPath
	moveq #1, d2
	bra.w lookupPath
	.bend  ; resolveName

; D2=allow path insertion. A miss can have a path with no binding in this namespace.
lookupPath	.block
	.HOTSPOT_ENTER #HOTSPOT_SCOPE_LOOKUP
	lea layout.LEXICAL_STATE(a6), a0
	movea.l a2, a1
	move.l d6, d0
	moveq #0, d1
	move.w layout.State.BindingNamespace(a6), d1
	jsr lexical.findBindingBelow
	move.l d2, d4
	tst.l d0
	bne.w missing
	tst.w d1
	beq.w missing
	subq.w #1, d1
	.VIEW_READ a6, d1, a3, ViewFrame.Entry3, a6, missing
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_HITS, #1
	moveq #0, d0
	bra.w done
missing
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_MISSES, #1
	moveq #1, d0
done
	.HOTSPOT_LEAVE #HOTSPOT_SCOPE_LOOKUP
	rts
	.bend  ; lookupPath

; A4=reference spelling entry,D3=ancestor index+1 (zero for root).
; D0/CCR=0 hit and A3=entry, 1 absent, 2 invalid. Preserve D3/A4/D7.
lookupAncestor	.block
	movem.l d4-d7/a4, -(sp)
	moveq #-1, d1
	tst.w d3
	beq.w relative
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.l records.Entry.Name(a3), d1
relative
	moveq #0, d2
	move.w records.Entry.Length(a4), d2
	sub.w records.Entry.Leaf(a4), d2
	bls.w bad
	move.l records.Entry.Name(a4), d0
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.findAncestor
	beq.w binding
	cmpi.l #2, d0
	bne.w bad
	; Canonical metadata may supply a dotted suffix without an explicit token.
	.VIEW_NAME a6, a4, a0, ViewFrame.Name1, a6, bad
	moveq #0, d0
	move.w records.Entry.Leaf(a4), d0
	adda.l d0, a0
	move.l d2, d0
	bsr.w compose
	cmpi.l #COMPOSE_OVERFLOW, d0
	beq.w missing
	tst.l d0
	bne.w bad
	bsr.w lookup
	bra.w done
binding
	tst.w d1
	beq.w missing
	subq.w #1, d1
	.VIEW_READ a6, d1, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d0
	bra.w done
missing
	moveq #1, d0
	bra.w done
bad
	moveq #2, d0
done
	movem.l (sp)+, d4-d7/a4
	rts
	.bend  ; lookupAncestor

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
	cmp.w layout.State.EndDirective(a6), d0
	beq.w end
	cmp.w layout.State.Base(a6), d0
	blo.w packageName
	sub.w layout.State.Base(a6), d0
	cmp.w layout.State.Count(a6), d0
	bhs.w none
	movem.l d1-d4/a0-a3, -(sp)
	.VIEW_ENTER a6
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, unavailable
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, unavailable
	moveq #0, d4
	move.w records.Entry.Length(a3), d4
	bsr.w leaf
	bra.w done
unavailable
	moveq #0, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d4/a0-a3
	rts
end
	moveq #KEY_END, d0
	rts
none
	moveq #0, d0
	rts
packageName
	; Only a validated package witness is immutable until the next attachment.
	; Remember its shared role (including zero), never a pointer or a failed read.
	cmp.w PACKAGE_ID(a6), d0
	bne.w resolve
	moveq #0, d0
	move.w PACKAGE_ROLE(a6), d0
	rts
resolve
	tst.l layout.State.Package(a6)
	beq.w none
	movem.l d1-d5/a0-a3, -(sp)
	movea.l layout.State.Package(a6), a0
	andi.l #$ffff, d0
	move.l d0, d5
	jsr package_names.spelling
	bne.w missing
	movea.l a1, a0
	move.l d1, d4
	bsr.w leaf
	move.w d0, PACKAGE_ROLE(a6)
	move.w d5, PACKAGE_ID(a6)
	bra.w resolved
missing
	moveq #0, d0
resolved
	movem.l (sp)+, d1-d5/a0-a3
	rts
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
	bra.w matchKeyword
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

