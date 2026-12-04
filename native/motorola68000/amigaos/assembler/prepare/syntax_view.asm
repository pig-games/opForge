; Borrowed lexical syntax projected without binding or numeric interpretation.
; @opforge-owner: opforge.assembler.prepare.syntax_view
	.module opforge.assembler.prepare.syntax_view
	.cpu 68020
	.use opforge.assembler.source.records as source
	.use opforge.vm.tkvm.abi as tokens
	.use opforge.vm.tkvm.runtime as tokenizer
	.pub
TOKEN_LIMIT = tokenizer.TOKEN_BUFFER_CAPACITY
Frame	.struct
Tokens	.long ?
Count	.long ?
Lexemes	.long ?
LexemeBytes	.long ?
First	.long ?
Last	.long ?
Packed	.long ?
Capacity	.long ?
Map	.long ?
MapCapacity	.long ?
Used	.long ?
Source	.long ?
SourceBytes	.long ?
SpellingStart	.long ?
.endstruct
FRAME_BYTES = Frame.SpellingStart+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=Frame. D0/CCR=status; other registers preserved. Used publishes only on
; success. Map has one u16 packed offset per original token boundary. Names
; retain lexical kind with dummy ordinal IDs; numbers use dummy zero values.
pack	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.Used(a5)
	move.l Frame.Count(a5), d0
	cmpi.l #TOKEN_LIMIT, d0
	bhi.w bad
	move.l Frame.Tokens(a5), d1
	beq.w bad
	btst #0, d1
	bne.w bad
	mulu.w #source.TOKEN_BYTES, d0
	add.l d1, d0
	bcs.w bad
	move.l Frame.Count(a5), d0
	move.l Frame.First(a5), d7
	move.l Frame.Last(a5), d6
	cmp.l d0, d6
	bhi.w bad
	cmp.l d6, d7
	bhs.w bad
	move.l d6, d0
	sub.l d7, d0
	addq.l #1, d0
	cmp.l Frame.MapCapacity(a5), d0
	bhi.w bad
	movea.l Frame.Map(a5), a6
	move.l a6, d0
	beq.w bad
	btst #0, d0
	bne.w bad
	movea.l Frame.Packed(a5), a3
	move.l a3, d0
	beq.w bad
	move.l Frame.Capacity(a5), d1
	cmpi.l #source.MAX_LINE, d1
	bhi.w bad
	add.l d1, d0
	bcs.w bad
	movea.l d0, a4
next
	cmp.l d6, d7
	beq.w complete
	move.l a3, d0
	sub.l Frame.Packed(a5), d0
	move.w d0, (a6)+
	move.l d7, d0
	mulu.w #source.TOKEN_BYTES, d0
	movea.l Frame.Tokens(a5), a0
	adda.l d0, a0
	moveq #0, d4
	move.w source.Token.Kind(a0), d4
	cmpi.w #tokens.KIND_STRING, d4
	bhi.w punctuation
	cmpi.w #tokens.KIND_NUMBER, d4
	beq.w number
	cmpi.w #tokens.KIND_STRING, d4
	beq.w string
	moveq #source.NAME_TOKEN_BYTES, d1
	bsr.w room
	bne.w bad
	move.b d4, (a3)+
	move.w d7, (a3)+
	clr.b (a3)+
	bra.w advanced
number
	moveq #source.NUMBER_BYTES, d1
	bsr.w room
	bne.w bad
	move.b #tokens.KIND_NUMBER, (a3)+
	clr.l (a3)+
	bra.w advanced
string
	bsr.w lexeme
	bne.w bad
	cmpi.l #255, d1
	bhi.w bad
	move.l d1, d5
	addq.l #2, d1
	bsr.w room
	bne.w bad
	move.b #tokens.KIND_STRING, (a3)+
	move.b d5, (a3)+
copy
	tst.l d5
	beq.w advanced
	move.b (a1)+, (a3)+
	subq.l #1, d5
	bra.w copy
punctuation
	cmpi.w #tokens.KIND_AT, d4
	bhi.w bad
	moveq #1, d1
	bsr.w room
	bne.w bad
	move.b d4, (a3)+
advanced
	addq.l #1, d7
	bra.w next
complete
	move.l a3, d0
	sub.l Frame.Packed(a5), d0
	move.w d0, (a6)
	move.l d0, Frame.Used(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; pack

; A0=completed Frame,D0/D1=exact packed leaf bounds. Return original borrowed
; Identifier/Register spelling in A1/D1; other registers preserved. No aliases,
; scope targets, numeric values or normalized identities participate.
lookup	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	movea.l a0, a5
	bsr.w leaf
	bne.w bad
	bsr.w lexeme
	bne.w bad
	tst.l d1
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; lookup

; Same packed-leaf contract, but exact source bytes rather than policy-folded
; lexemes. Source spans are one-based half-open columns; SpellingStart is the
; bounded source view's zero-based origin. Missing/invalid raw views reject.
lookupRaw	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	movea.l a0, a5
	bsr.w leaf
	bne.w bad
	move.l source.Token.Start(a0), d0
	move.l source.Token.End(a0), d1
	movea.l Frame.Source(a5), a0
	move.l Frame.SourceBytes(a5), d2
	move.l Frame.SpellingStart(a5), d3
	bsr.w rawSpan
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; lookupRaw

; A0=bounded raw source,D2=extent,D3=its zero-based origin. D0/D1 are
; one-based half-open TKVM columns. D0/CCR=status,A1/D1=exact spelling/bytes.
rawSpan	.block
	move.l d2, -(sp)
	subq.l #1, d0
	bcs.w bad
	subq.l #1, d1
	bcs.w bad
	sub.l d3, d0
	bcs.w bad
	sub.l d3, d1
	bcs.w bad
	cmp.l d0, d1
	bls.w bad
	cmp.l d2, d1
	bhi.w bad
	move.l a0, d2
	beq.w bad
	add.l (sp), d2
	bcs.w bad
	movea.l a0, a1
	adda.l d0, a1
	sub.l d0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; rawSpan
	.priv
; A5=completed Frame,D0/D1=packed leaf. Shared identity-free row framing.
leaf	.block
	move.l d0, d6
	move.l d1, d7
	cmp.l d7, d6
	bhs.w bad
	cmp.l Frame.Used(a5), d7
	bhi.w bad
	move.l Frame.Last(a5), d3
	sub.l Frame.First(a5), d3
	movea.l Frame.Map(a5), a2
	moveq #0, d2
find
	cmp.l d3, d2
	bhs.w bad
	moveq #0, d0
	move.w (a2)+, d0
	cmp.l d6, d0
	beq.w found
	addq.l #1, d2
	bra.w find
found
	moveq #0, d0
	move.w (a2), d0
	cmp.l d7, d0
	bne.w bad
	add.l Frame.First(a5), d2
	mulu.w #source.TOKEN_BYTES, d2
	movea.l Frame.Tokens(a5), a0
	adda.l d2, a0
	cmpi.w #tokens.KIND_REGISTER, source.Token.Kind(a0)
	bhi.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; leaf
	.priv
lexeme	.block
	move.l source.Token.Offset(a0), d0
	move.l source.Token.Length(a0), d1
	move.l Frame.LexemeBytes(a5), d5
	sub.l d0, d5
	bcs.w bad
	cmp.l d5, d1
	bhi.w bad
	move.l Frame.Lexemes(a5), d5
	tst.l d1
	beq.w empty
	tst.l d5
	beq.w bad
empty
	add.l d0, d5
	bcs.w bad
	movea.l d5, a1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; lexeme
room	.block
	move.l a3, d0
	add.l d1, d0
	bcs.w bad
	cmp.l a4, d0
	bhi.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; room
	.endsection
	.endmodule
