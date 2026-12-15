	.pub
; A2/A3=bounded operand cursor/end. Advance A2 over horizontal whitespace.
; Other registers preserved, CCR scratch.
skip	.block
next
	cmpa.l a3, a2
	bhs.w done
	cmpi.b #9, (a2)
	beq.w more
	cmpi.b #' ', (a2)
	bne.w done
more
	addq.l #1, a2
	bra.w next
done
	rts
	.bend  ; skip

	.priv
endOfCall	.block
	bsr.w skip
	cmpa.l a3, a2
	bhs.w good
	cmpi.b #';', (a2)
	bne.w reject
good
	moveq #0, d0
	rts
	.bend  ; endOfCall
	.pub
; Return D0/CCR=1 for invalid syntax, all other registers preserved.
reject	.block
	moveq #1, d0
	rts
	.bend  ; reject

	.priv
alignCall	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #3, d0
	blo.w reject
	cmpi.b #'0', (a2)+
	bne.w reject
	cmpi.b #',', (a2)+
	bne.w reject
	move.b (a2)+, d0
	cmpi.b #'2', d0
	beq.w endOfCall
	cmpi.b #'4', d0
	beq.w endOfCall
	bra.w reject
	.bend  ; alignCall

	.pub
; A0/D0=writable active-profile line/bytes, optional trailing CR. Normalize
; complete indented INCLUDE <...> to .include "..." and INCLUDE '...' to
; INCLUDE "...". Recognize INCBIN comments after a complete path,
; including a single attached star. D0/CCR=status, D1=1 for angle search, else
; zero. Preserve others and length.
normalizePath	.block
	movem.l d2-d6/a0-a5, -(sp)
	moveq #0, d6
	movea.l a0, a2
	movea.l a0, a4
	lea 0(a0, d0.l), a3
	tst.l d0
	beq.w good
	cmpi.b #13, -1(a3)
	bne.w head
	subq.l #1, a3
head
	bsr.w nextWord
	beq.w good
	cmpi.b #':', -1(a2)
	bne.w unlabelled
	bsr.w nextWord
	bra.w asset
unlabelled
	cmpi.l #7, d0
	bne.w asset
	cmpa.l a4, a0
	beq.w good
	movea.l a0, a4
	bsr.w find
	cmpi.l #3, d0
	bne.w good
	bsr.w skip
	cmpa.l a3, a2
	bhs.w good
	movea.l a2, a5
	moveq #39, d3
	cmp.b (a2), d3
	beq.w check
	cmpi.b #'<', (a2)
	bne.w good
	moveq #'>', d3
check
	addq.l #1, a2
	bsr.w readPath
	bne.w done
	movea.l a2, a1
	bsr.w endOfCall
	bne.w done
	move.b #34, (a5)
	move.b #34, -1(a1)
	cmpi.b #'>', d3
	bne.w good
	move.b #'.', -1(a4)
	moveq #1, d6
	bra.w good
asset
	cmpi.l #6, d0
	bne.w good
	bsr.w find
	lea BinaryKeyword(pc), a0
	cmpa.l a0, a1
	bne.w good
	bsr.w skip
	cmpa.l a3, a2
	bhs.w good
	cmpi.b #34, (a2)+
	bne.w good
	moveq #34, d3
	bsr.w readPath
	bne.w good
	movea.l a2, a1
	bsr.w skip
	cmpa.l a3, a2
	bhs.w good
	cmpi.b #'*', (a2)
	bne.w good
	cmpa.l a1, a2
	beq.w attached
	movea.l a2, a5
	addq.l #1, a2
	cmpa.l a3, a2
	bhs.w marker
	cmpi.b #' ', (a2)
	bne.w marker
	bsr.w skip
	cmpa.l a3, a2
	bhs.w marker
	move.b (a2), d0
	subi.b #'0', d0
	cmpi.b #9, d0
	bls.w good
	bra.w marker
attached
	movea.l a2, a5
	addq.l #1, a2
	cmpa.l a3, a2
	bne.w good
marker
	move.b #';', (a5)
good
	moveq #0, d0
done
	move.l d6, d1
	movem.l (sp)+, d2-d6/a0-a5
	tst.l d0
	rts
	.bend  ; normalizePath

	.priv
path	.block
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #'"', (a2)+
	bne.w reject
	moveq #34, d3
	bsr.w readPath
	bne.w reject
	bra.w endOfCall
	.bend  ; path

; A2/A3=bounded cursor/end,D3.b=closing delimiter. D0/CCR=status.
; A2 advances past the closing delimiter. Clobbers A1/D1 only.
readPath	.block
part
	movea.l a2, a1
scan
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2)+, d0
	cmp.b d3, d0
	beq.w component
	cmpi.b #'/', d0
	beq.w component
	cmpi.b #'.', d0
	beq.w scan
	cmpi.b #'-', d0
	beq.w scan
	bsr.w nameChar
	beq.w scan
	bra.w reject
component
	move.l a2, d1
	sub.l a1, d1
	subq.l #1, d1
	beq.w reject
	cmpi.l #2, d1
	bhi.w accepted
	cmpi.b #'.', (a1)
	bne.w accepted
	cmpi.l #1, d1
	beq.w reject
	cmpi.b #'.', 1(a1)
	beq.w reject
accepted
	cmpi.b #'/', d0
	beq.w part
	moveq #0, d0
	rts
	.bend  ; readPath

	.pub
; D0.b ASCII in, Z iff alphanumeric or underscore. D1 scratch.
nameChar	.block
	cmpi.b #'_', d0
	beq.w done
	cmpi.b #'0', d0
	blo.w no
	cmpi.b #'9', d0
	bls.w yes
	move.b d0, d1
	ori.b #32, d1
	cmpi.b #'a', d1
	blo.w no
	cmpi.b #'z', d1
	bhi.w no
yes
	moveq #0, d1
	rts
no
	moveq #1, d1
done
	rts
	.bend  ; nameChar

; A2/A3=cursor/end. Consume unsigned decimal or dollar hex. D0/CCR=status,
; D4=result, A2 advanced, D1/D3/A1 scratch. Other registers preserved.
literal	.block
	moveq #0, d4
	moveq #10, d3
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #'$', (a2)
	bne.w start
	addq.l #1, a2
	moveq #16, d3
start
	movea.l a2, a1
digit
	cmpa.l a3, a2
	bhs.w done
	moveq #0, d0
	move.b (a2), d0
	subi.b #'0', d0
	cmpi.b #9, d0
	bls.w addDigit
	cmpi.b #16, d3
	bne.w done
	move.b (a2), d0
	ori.b #32, d0
	subi.b #'a', d0
	cmpi.b #5, d0
	bhi.w done
	addi.b #10, d0
addDigit
	cmpi.b #16, d3
	beq.w hex
	cmpi.l #429496729, d4
	bhi.w reject
	bra.w accumulate
hex
	cmpi.l #$0fffffff, d4
	bhi.w reject
accumulate
	mulu.l d3, d4
	add.l d0, d4
	bcs.w reject
	addq.l #1, a2
	bra.w digit
done
	cmpa.l a1, a2
	beq.w reject
	moveq #0, d0
	rts
	.bend  ; literal

	.priv
; D6 points at the reviewed lowercase DS.* spelling. Check the entire
; byte count before .res expands. DCB retains its word-sized count.
reserveCount	.block
	movea.l d6, a0
	moveq #1, d2
	cmpi.b #'b', 3(a0)
	beq.w factor
	moveq #2, d2
	cmpi.b #'w', 3(a0)
	beq.w factor
	moveq #4, d2
factor
	bsr.w literal
	bne.w reject
	tst.l d4
	beq.w reject
	mulu.l d4, d2
	bvs.w reject
	tst.l d2
	bmi.w reject
	cmpa.l a3, a2
	bhs.w endOfCall
	cmpi.b #'*', (a2)
	bne.w endOfCall
	addq.l #1, a2
	bra.w factor
	.bend  ; reserveCount

repeat	.block
	bsr.w literal
	bne.w reject
	tst.l d4
	beq.w reject
	cmpi.l #65535, d4
	bhi.w reject
	cmpa.l a3, a2
	bhs.w endOfCall
	cmpi.b #',', (a2)
	bne.w endOfCall
	addq.l #1, a2
	bsr.w literal
	bne.w reject
	cmpi.l #7, d5
	bne.w wordSize
	cmpi.l #255, d4
	bhi.w reject
wordSize
	cmpi.l #8, d5
	bne.w endOfCall
	cmpi.l #65535, d4
	bhi.w reject
	bra.w endOfCall
	.bend  ; repeat

; DC accepts grouped +/- expressions, plus products and quotients for W/L.
; D6 tracks open groups within one compact item. The shared expression
; parser owns evaluation and precedence, including forward references.
; Width, final range and address parity belong to .checked and mot.i.
values	.block
item
	moveq #0, d6
	bsr.w skip
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2), d2
	cmpi.b #34, d2
	beq.w quoted
	cmpi.b #39, d2
	beq.w quoted
term
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #'+', (a2)
	beq.w sign
	cmpi.b #'-', (a2)
	bne.w atom
sign
	addq.l #1, a2
atom
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2), d0
	cmpi.b #'(', d0
	bne.w leaf
	addq.l #1, d6
	addq.l #1, a2
	bra.w term
leaf
	cmpi.b #'$', d0
	beq.w number
	cmpi.b #'9', d0
	bls.w number
	bsr.w nameChar
	bne.w reject
name
	addq.l #1, a2
	cmpa.l a3, a2
	bhs.w separator
	move.b (a2), d0
	bsr.w nameChar
	beq.w name
	bra.w operator
number
	bsr.w literal
	bne.w reject
operator
	cmpa.l a3, a2
	bhs.w separator
	cmpi.b #')', (a2)
	bne.w arithmetic
	subq.l #1, d6
	bcs.w reject
	addq.l #1, a2
	bra.w operator
arithmetic
	cmpi.b #'+', (a2)
	beq.w term
	cmpi.b #'-', (a2)
	beq.w term
	cmpi.l #4, d5
	beq.w separator
	cmpi.b #'*', (a2)
	beq.w binary
	cmpi.b #'/', (a2)
	bne.w separator
binary
	addq.l #1, a2
	bra.w term
quoted
	cmpi.l #4, d5
	bne.w reject
	addq.l #1, a2
	movea.l a2, a1
text
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2)+, d0
	cmp.b d2, d0
	beq.w closeQuote
	cmpi.b #32, d0
	blo.w reject
	cmpi.b #126, d0
	bhi.w reject
	cmpi.b #92, d0
	beq.w reject
	bra.w text
closeQuote
	addq.l #1, a1
	cmpa.l a1, a2
	beq.w reject
separator
	tst.l d6
	bne.w reject
	cmpa.l a3, a2
	bhs.w endOfCall
	cmpi.b #',', (a2)
	bne.w endOfCall
	addq.l #1, a2
	bra.w item
	.bend  ; values
