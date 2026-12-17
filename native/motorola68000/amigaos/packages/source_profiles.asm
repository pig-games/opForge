; Shared names and physical-header classification for package source profiles.
; @opforge-owner: opforge.packages.source_profiles
	.module opforge.packages.source_profiles
	.cpu 68020
	.pub
OPFORGE = 0
MOT = 1
COUNT = 2
CODE = 0
TRIVIA = 1
TITLE = 2
DECLARATION = 3
MALFORMED = 4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=name, D0=bounded bytes. D0/CCR=0 and D1=profile ID on exact match,
; otherwise D0=1. Preserves all other registers. CLI and source share names.
lookup	.block
	movem.l d2-d3/a1-a3, -(sp)
	lea Names(pc), a1
	moveq #0, d1
row
	moveq #0, d2
	move.b (a1)+, d2
	beq.w missing
	cmp.l d2, d0
	bne.w advance
	movea.l a1, a2
	movea.l a0, a3
	moveq #0, d3
compare
	cmpm.b (a3)+, (a2)+
	bne.w advance
	addq.l #1, d3
	cmp.l d2, d3
	blo.w compare
	moveq #0, d0
	bra.w done
advance
	adda.l d2, a1
	addq.l #1, d1
	bra.w row
missing
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a1-a3
	rts
	.bend  ; lookup
Names	.byte 7, "opforge", 3, "mot", 0
Header	.byte ".syntax"
	.align 2

	.include "source_aliases.i"

; A0/D0=nonempty keyword/length,A1=table of byte ID, length and lowercase
; spelling, terminated by zero ID. D0/CCR=matched ID or zero,A1=matching
; spelling if found. D1-D4 scratch. Preserve A0/A2-A6/D5-D7.
findByTable	.block
	; Most words miss. Fold the initial ASCII letter once, then only
	; compare suffixes of rows with the same length and initial byte.
	tst.l d0
	beq.s absent
	move.b (a0), d2
	cmpi.b #'A', d2
	blo.s ready
	cmpi.b #'Z', d2
	bhi.s ready
	ori.b #$20, d2
ready
	moveq #0, d1
row
	tst.b (a1)+
	beq.s absent
	move.b (a1)+, d1
	cmp.l d1, d0
	bne.s next
	cmp.b (a1), d2
	bne.s next
	moveq #1, d3
	cmp.l d1, d3
	bhs.s found
letter
	move.b 0(a0, d3.l), d4
	cmpi.b #'A', d4
	blo.s compare
	cmpi.b #'Z', d4
	bhi.s compare
	ori.b #$20, d4
compare
	cmp.b 0(a1, d3.l), d4
	bne.s next
	addq.l #1, d3
	cmp.l d1, d3
	blo.s letter
found
	moveq #0, d0
	move.b -2(a1), d0
	rts
next
	adda.l d1, a1
	bra.s row
absent
	moveq #0, d0
	rts
	.bend  ; findByTable

; A0=physical line, D0=byte count (optional trailing CR), D1.w=profile.
; D0/CCR=kind, D1=ID for DECLARATION. Others preserved. No token grammar or
; package state is required before the CLI has selected the initial CPU.
classify	.block
	movem.l d2-d3/a0-a3, -(sp)
	tst.l d0
	beq.w emptyLine
	lea 0(a0, d0.l), a2
	cmpi.b #13, -1(a2)
	bne.w ready
	subq.l #1, a2
ready
	cmpa.l a2, a0
	bhs.w emptyLine
	cmpi.b #'*', (a0)
	beq.w starLine
	bsr.w skipSpace
	cmpa.l a2, a0
	bhs.w emptyLine
	cmpi.b #';', (a0)
	beq.w emptyLine
	cmpi.b #'.', (a0)+
	bne.w ordinary
	lea Header+1(pc), a1
	moveq #5, d2
keyword
	cmpa.l a2, a0
	bhs.w ordinary
	move.b (a0)+, d3
	ori.b #32, d3
	cmp.b (a1)+, d3
	bne.w ordinary
	dbra d2, keyword
	cmpa.l a2, a0
	bhs.w badHeader
	cmpi.b #';', (a0)
	beq.w badHeader
	movea.l a0, a3
	bsr.w skipSpace
	cmpa.l a3, a0
	beq.w ordinary  ; .syntaxName belongs to the ordinary grammar
	movea.l a0, a1
value
	cmpa.l a2, a0
	bhs.w valueEnd
	cmpi.b #';', (a0)
	beq.w valueEnd
	cmpi.b #' ', (a0)
	beq.w valueEnd
	cmpi.b #9, (a0)
	beq.w valueEnd
	addq.l #1, a0
	bra.w value
valueEnd
	move.l a0, d0
	sub.l a1, d0
	bsr.w skipSpace
	cmpa.l a2, a0
	bhs.w resolve
	cmpi.b #';', (a0)
	bne.w badHeader
resolve
	movea.l a1, a0
	bsr.w lookup
	bne.w badHeader
	moveq #DECLARATION, d0
	bra.w done
badHeader
	moveq #MALFORMED, d0
	bra.w done
emptyLine
	moveq #TRIVIA, d0
	bra.w done
ordinary
	moveq #CODE, d0
	bra.w done
starLine
	cmpi.w #MOT, d1
	bne.w ordinary
	; Column-one banner or title only. Never swallow *= or * = origins.
	addq.l #1, a0
	cmpa.l a2, a0
	bhs.w acceptedTitle
	cmpi.b #'*', (a0)
	beq.w acceptedTitle
	cmpi.b #'-', (a0)
	bne.w titleSpace
	moveq #5, d2
banner
	cmpa.l a2, a0
	bhs.w ordinary
	cmpi.b #'-', (a0)+
	bne.w ordinary
	dbra d2, banner
	bra.w acceptedTitle
titleSpace
	movea.l a0, a1
	bsr.w skipSpace
	cmpa.l a1, a0
	beq.w ordinary
	cmpa.l a2, a0
	bhs.w acceptedTitle
	cmpi.b #'=', (a0)
	bne.w acceptedTitle
	moveq #2, d2
equals
	cmpa.l a2, a0
	bhs.w ordinary
	cmpi.b #'=', (a0)+
	bne.w ordinary
	dbra d2, equals
acceptedTitle
	moveq #TITLE, d0
done
	movem.l (sp)+, d2-d3/a0-a3
	rts
	.bend  ; classify

	.priv
; A0=cursor, A2=end. Advance through bounded horizontal whitespace only.
; Preserves all other registers, CCR unspecified.
skipSpace	.block
next
	cmpa.l a2, a0
	bhs.w done
	cmpi.b #' ', (a0)
	beq.w advance
	cmpi.b #9, (a0)
	bne.w done
advance
	addq.l #1, a0
	bra.w next
done
	rts
	.bend  ; skipSpace
	.endsection
	.section data, kind=data
	.pub
InvalidHeader	.byte "invalid .syntax declaration, expected mot or opforge", 0
DuplicateHeader	.byte "duplicate .syntax declaration", 0
LateHeader	.byte "late .syntax declaration, expected file header", 0
	.endsection
	.endmodule
