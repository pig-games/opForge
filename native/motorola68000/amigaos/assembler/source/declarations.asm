; Preparation-only index of explicit module declarations in discovered files.
; Names and file ordinals are stored as offsets and values, never pointers.
; @opforge-owner: opforge.assembler.source.declarations
	.module opforge.assembler.source.declarations
	.cpu 68020
	.pub
LIMIT = 512
ARENA_BYTES = 16384
BLANK = 0
OTHER = 1
OPEN = 2
CLOSE = 3
Row	.struct
File	.word ?
Name	.word ?
Length	.word ?
FileDerived	.word ?
.endstruct
ROW_BYTES = Row.FileDerived+2
State	.struct
Count	.word ?
Used	.word ?
.endstruct
ROWS = State.Used+2
ARENA = ROWS+LIMIT*ROW_BYTES
EXPLICIT_FILES = ARENA+ARENA_BYTES
SCRATCH_BYTES = EXPLICIT_FILES+LIMIT*2
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=caller-owned SCRATCH_BYTES. Reset the bounded index. D0/CCR=status.
begin	.block
	movem.l d1/a0, -(sp)
	clr.w State.Count(a0)
	clr.w State.Used(a0)
	lea EXPLICIT_FILES(a0), a0
	move.w #LIMIT-1, d1
clear
	clr.w (a0)+
	dbra d1, clear
	movem.l (sp)+, d1/a0
	moveq #0, d0
	rts
	.bend  ; begin

; A0=index,A1=source line,D0=line bytes,D1=one-based candidate file ordinal.
; Record a leading .module name, ignoring all unrecognized source lines. This scanner
; only selects files; the normal frontend validates any file actually loaded.
; D0/CCR=status; other registers preserved.
line	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d1, d7
	movea.l a1, a0
	bsr.w scan
	cmpi.l #OPEN, d0
	bne.w skip
	cmpi.l #255, d1
	bhi.w skip
	movea.l a1, a4
	move.l d1, d5
	moveq #0, d3
	bsr.w appendRow
	bra.w done
skip
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; line

; A0=raw line,D0=readable bytes. Return D0/CCR=BLANK/OTHER/OPEN/CLOSE,
; D1=name bytes,A1=borrowed name for OPEN; otherwise both outputs are zero.
; Preserve all other registers, including A0. Only space/tab trivia and literal
; module boundaries are recognized: no tokenization, validation or effects.
; The caller owns name limits, indexing and selection; no view is retained.
scan	.block
	movem.l d2-d5/a0/a2-a3, -(sp)
	movea.l a0, a2
	move.l d0, d2
	moveq #0, d1
	suba.l a1, a1
space
	tst.l d2
	beq.w whitespace
	cmpi.b #' ', (a2)
	beq.w advance
	cmpi.b #9, (a2)
	bne.w directive
advance
	addq.l #1, a2
	subq.l #1, d2
	bra.w space
directive
	cmpi.b #'.', (a2)+
	bne.w unrecognized
	subq.l #1, d2
	beq.w unrecognized
	moveq #0, d0
	move.b (a2), d0
	bsr.w fold
	lea Keyword, a3
	moveq #6, d3
	moveq #OPEN, d4
	cmpi.b #'m', d0
	beq.w compareKeyword
	cmpi.b #'e', d0
	bne.w unrecognized
	lea EndKeyword, a3
	moveq #9, d3
	moveq #CLOSE, d4
compareKeyword
	cmp.l d3, d2
	blo.w unrecognized
	move.l d3, d5
next
	moveq #0, d0
	move.b (a2)+, d0
	bsr.w fold
	cmp.b (a3)+, d0
	bne.w unrecognized
	subq.l #1, d5
	bne.w next
	sub.l d3, d2
	cmpi.l #CLOSE, d4
	beq.w ending
	tst.l d2
	beq.w unrecognized
	cmpi.b #' ', (a2)
	beq.w nameSpace
	cmpi.b #9, (a2)
	bne.w unrecognized
nameSpace
	tst.l d2
	beq.w unrecognized
	cmpi.b #' ', (a2)
	beq.w nameAdvance
	cmpi.b #9, (a2)
	bne.w nameStart
nameAdvance
	addq.l #1, a2
	subq.l #1, d2
	bra.w nameSpace
nameStart
	movea.l a2, a1
name
	tst.l d2
	beq.w named
	move.b (a2)+, d0
	cmpi.b #' ', d0
	beq.w named
	cmpi.b #9, d0
	beq.w named
	cmpi.b #13, d0
	beq.w named
	cmpi.b #';', d0
	beq.w named
	addq.l #1, d1
	subq.l #1, d2
	bra.w name
named
	tst.l d1
	bne.w selected
unrecognized
	moveq #OTHER, d4
	bra.w empty
whitespace
	moveq #BLANK, d4
empty
	moveq #0, d1
	suba.l a1, a1
selected
	move.l d4, d0
	movem.l (sp)+, d2-d5/a0/a2-a3
	tst.l d0
	rts
ending
	tst.l d2
	beq.w selected
	move.b (a2), d0
	cmpi.b #' ', d0
	beq.w selected
	cmpi.b #9, d0
	beq.w selected
	cmpi.b #13, d0
	beq.w selected
	cmpi.b #';', d0
	beq.w selected
	bra.w unrecognized
	.bend  ; scan

; A0=index,A1=basename,D0=bytes,D1=one-based candidate ordinal.
; Add a fallback that find ignores if the file declares any explicit module.
; D0/CCR=status; other registers preserved.
fileDerived	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	move.l d0, d5
	move.l d1, d7
	moveq #1, d3
	bsr.w appendRow
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; fileDerived
	.priv

; A4=name,D5=length,D7=file ordinal,D3=basename fallback flag,A6=index.
; D0/CCR=status; scratch registers. Names are folded into the index arena.
appendRow	.block
	tst.l d5
	beq.w appendBad
	cmpi.l #255, d5
	bhi.w appendBad
	tst.l d7
	beq.w appendBad
	cmpi.l #LIMIT, d7
	bhi.w appendBad
	moveq #0, d0
	move.w State.Count(a6), d0
	cmpi.w #LIMIT, d0
	bhs.w appendBad
	moveq #0, d1
	move.w State.Used(a6), d1
	add.l d5, d1
	cmpi.l #ARENA_BYTES, d1
	bhi.w appendBad
	mulu.w #ROW_BYTES, d0
	lea ROWS(a6), a3
	adda.l d0, a3
	move.w d7, Row.File(a3)
	move.w State.Used(a6), Row.Name(a3)
	move.w d5, Row.Length(a3)
	move.w d3, Row.FileDerived(a3)
	tst.w d3
	bne.w copyStart
	move.l d7, d0
	subq.w #1, d0
	add.w d0, d0
	lea EXPLICIT_FILES(a6), a1
	move.w #1, 0(a1, d0.w)
copyStart
	lea ARENA(a6), a2
	moveq #0, d0
	move.w State.Used(a6), d0
	adda.l d0, a2
copy
	moveq #0, d0
	move.b (a4)+, d0
	bsr.w fold
	move.b d0, (a2)+
	subq.l #1, d5
	bne.w copy
	move.w d1, State.Used(a6)
	addq.w #1, State.Count(a6)
	moveq #0, d0
	rts
appendBad
	moveq #1, d0
	rts
	.bend  ; appendRow
	.pub

; A0=index,A1=module name,D0=name bytes. Return D0=0,D1=file ordinal,
; D2=one for basename fallback or zero for explicit declaration;
; for exactly one declaring file; D0=1 for absent or ambiguous declarations.
; Repeated declarations within one file are left for full preparation to reject.
; Other registers except D2 preserved; CCR reflects D0.
find	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	move.l d0, d6
	moveq #0, d7
	moveq #0, d5
	moveq #0, d2
next
	cmp.w State.Count(a6), d7
	bhs.w finish
	move.l d7, d0
	mulu.w #ROW_BYTES, d0
	lea ROWS(a6), a4
	adda.l d0, a4
	tst.w Row.FileDerived(a4)
	beq.w compareLength
	moveq #0, d0
	move.w Row.File(a4), d0
	subq.w #1, d0
	add.w d0, d0
	lea EXPLICIT_FILES(a6), a1
	tst.w 0(a1, d0.w)
	bne.w advance
compareLength
	cmp.w Row.Length(a4), d6
	bne.w advance
	lea ARENA(a6), a3
	moveq #0, d0
	move.w Row.Name(a4), d0
	adda.l d0, a3
	movea.l a5, a2
	move.l d6, d4
compare
	moveq #0, d0
	move.b (a2)+, d0
	bsr.w fold
	cmp.b (a3)+, d0
	bne.w advance
	subq.l #1, d4
	bne.w compare
	moveq #0, d0
	move.w Row.File(a4), d0
	tst.l d5
	beq.w first
	cmp.l d5, d0
	bne.w bad
	bra.w advance
first
	move.l d0, d5
	move.w Row.FileDerived(a4), d2
advance
	addq.l #1, d7
	bra.w next
finish
	tst.l d5
	beq.w bad
	move.l d5, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #0, d2
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; find

; A0=index,D0=one-based file ordinal. D0=one if explicitly declared.
; Other registers preserved.
explicitFile	.block
	movem.l d1/a0, -(sp)
	subq.w #1, d0
	add.w d0, d0
	moveq #0, d1
	lea EXPLICIT_FILES(a0), a0
	move.w 0(a0, d0.w), d1
	move.l d1, d0
	movem.l (sp)+, d1/a0
	rts
	.bend  ; explicitFile
	.priv

; D0=ASCII byte. Fold only the spelling, not an opcode or package identity.
fold	.block
	cmpi.b #'A', d0
	blo.w done
	cmpi.b #'Z', d0
	bhi.w done
	addi.b #32, d0
done
	rts
	.bend  ; fold
	.endsection
	.section data, kind=data
Keyword	.byte "module"
EndKeyword	.byte "endmodule"
	.endsection
	.endmodule
