; One CLI invocation borrows its immutable definition arguments here. Both
; physical source acquisition and conditional preparation see the same view.
; @opforge-owner: opforge.assembler.source.defines
	.module opforge.assembler.source.defines
	.cpu 68020
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=borrowed NUL-separated argument bytes, D0=extent (zero releases view).
; All registers preserved. Arguments have already been decoded by the caller.
configure	.block
	move.l a0, Arguments
	move.l d0, ArgumentBytes
	bne.w ready
	clr.l Arguments
ready
	rts
	.bend  ; configure

; D0/CCR=nonzero for a nonempty view. Other registers preserved.
enabled	.block
	move.l ArgumentBytes, d0
	rts
	.bend  ; enabled

; A0/D0=authored name/bytes. D0/CCR=1 found, 0 absent. If found, A1/D1
; identify the borrowed replacement, which may be empty. Last definition wins.
; Other registers preserved. Comparison folds ASCII letters only.
lookup	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l d0, d7
	moveq #0, d0
	moveq #0, d1
	tst.l d7
	beq.w done
	move.l ArgumentBytes, d6
	beq.w done
	movea.l Arguments, a2
	lea 0(a2, d6.l), a3
next
	cmpa.l a3, a2
	beq.w done
	movea.l a2, a4
scanKey
	move.b (a2)+, d2
	beq.w defaultValue
	cmpi.b #'=', d2
	bne.w scanKey
	movea.l a2, a6
scanValue
	tst.b (a2)+
	bne.w scanValue
	move.l a2, d4
	sub.l a6, d4
	subq.l #1, d4
	bra.w compareKey
defaultValue
	lea DefaultText, a6
	moveq #1, d4
compareKey
	move.l a2, d3
	tst.b d2
	beq.w keyEnd
	move.l a6, d3
keyEnd
	sub.l a4, d3
	subq.l #1, d3
	cmp.l d7, d3
	bne.w next
	movea.l a0, a5
compareByte
	move.b (a4)+, d5
	move.b (a5)+, d6
	cmp.b d5, d6
	beq.w matchedByte
	andi.b #$df, d5
	andi.b #$df, d6
	cmpi.b #'A', d5
	blo.w next
	cmpi.b #'Z', d5
	bhi.w next
	cmp.b d5, d6
	bne.w next
matchedByte
	subq.l #1, d3
	bne.w compareByte
	movea.l a6, a1
	move.l d4, d1
	moveq #1, d0
	bra.w next
done
	movem.l (sp)+, d2-d7/a2-a6
	tst.l d0
	rts
	.bend  ; lookup

; A0/D0=physical spelling/bytes, A1/D1=disjoint output/capacity. D0/CCR=status,
; D1=output bytes, D2=1 if any whole name was expanded. Other registers kept.
; A replacement is text for the ordinary tokenizer and is copied once.
expand	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a2
	lea 0(a2, d0.l), a3
	movea.l a1, a4
	movea.l a1, a5
	lea 0(a4, d1.l), a6
	moveq #0, d6  ; enclosing quote byte
	moveq #0, d7
next
	cmpa.l a3, a2
	beq.w ready
	move.b (a2), d5
	tst.b d6
	bne.w quoted
	cmpi.b #';', d5
	beq.w comment
	cmpi.b #34, d5
	beq.w openQuote
	cmpi.b #39, d5
	beq.w openQuote
	move.b d5, d0
	bsr.w identifierStart
	beq.w name
	bra.w one
openQuote
	move.b d5, d6
	bra.w one
quoted
	cmp.b d6, d5
	bne.w escaped
	clr.b d6
	bra.w one
escaped
	cmpi.b #92, d5
	bne.w one
	movea.l a2, a0
	addq.l #1, a2
	cmpa.l a3, a2
	beq.w extent
	addq.l #1, a2
	bra.w extent
one
	movea.l a2, a0
	addq.l #1, a2
	bra.w extent
comment
	movea.l a2, a0
	movea.l a3, a2
	bra.w extent
name
	movea.l a2, a0
	addq.l #1, a2
nameTail
	cmpa.l a3, a2
	beq.w replace
	move.b (a2), d5
	cmpi.b #'.', d5
	beq.w nameByte
	cmpi.b #'$', d5
	beq.w nameByte
	move.b d5, d0
	subi.b #'0', d0
	cmpi.b #9, d0
	bls.w nameByte
	move.b d5, d0
	bsr.w identifierStart
	bne.w replace
nameByte
	addq.l #1, a2
	bra.w nameTail
replace
	move.l a2, d0
	sub.l a0, d0
	jsr lookup
	beq.w extent
	movea.l a1, a0
	moveq #1, d7
	bra.w append
extent
	move.l a2, d1
	sub.l a0, d1
append
	move.l a6, d0
	sub.l a4, d0
	cmp.l d1, d0
	blo.w overflow
	tst.l d1
	beq.w next
copy
	move.b (a0)+, (a4)+
	subq.l #1, d1
	bne.w copy
	bra.w next
ready
	move.l a4, d1
	sub.l a5, d1
	move.l d7, d2
	moveq #0, d0
	bra.w done
overflow
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; expand

	.priv
; D0.b=byte. Z means it can start a preprocessor identifier.
identifierStart	.block
	cmpi.b #'_', d0
	beq.w yes
	andi.b #$df, d0
	subi.b #'A', d0
	cmpi.b #'Z'-'A', d0
	bls.w yes
	moveq #1, d0
	rts
yes
	moveq #0, d0
	rts
	.bend  ; identifierStart

	.endsection
	.section data, kind=data
DefaultText	.byte "1"
	.endsection
	.section bss, kind=bss
Arguments	.res long, 1
ArgumentBytes	.res long, 1
	.endsection
	.endmodule
