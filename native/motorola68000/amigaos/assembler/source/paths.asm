; Bounded Amiga source-path normalization and include authorization.
; @opforge-owner: opforge.assembler.source.paths
	.module opforge.assembler.source.paths
	.cpu 68020
	.pub
CAPACITY = 256
SEARCH_LOCAL = 1; exclude configured roots
SEARCH_UNIQUE = 2; exactly one distinct owner across local and roots
SEARCH_FALLBACK = 3; prefer local, otherwise require one distinct root
State	.struct
Scratch	.res CAPACITY
	.endstruct
STATE_BYTES = State.Scratch+CAPACITY
Request	.struct
Name	.long ?  ; borrowed relative name
Path	.long ?  ; writable CAPACITY-byte directory prefix, replaced by result
Author	.long ?  ; borrowed physical source authorizing the request
Roots	.long ?  ; borrowed count * CAPACITY-byte root table, valid for this call
Count	.long ?
	.endstruct
REQUEST_BYTES = Request.Count+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=NUL source path,A1=CAPACITY-byte destination. D0/CCR=0 parent found,
; 1 invalid or no separator. Other registers preserved. No filesystem access.

parent	.block
	bsr.w directory
	bne.w done
	tst.b (a1)
	seq d0
	andi.l #1, d0
done
	rts
	.bend  ; parent

; A0=NUL source path,A1=CAPACITY-byte destination. D0/CCR=0 for a valid
; source directory, 1 for an empty or overlong source. Other registers kept.
; A bare filename belongs to the current AmigaDOS drawer (empty prefix).
directory	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a2
	moveq #0, d2
	moveq #-1, d3
findSeparator
	cmpi.l #CAPACITY, d2
	bhs.w pathBad
	move.b (a2)+, d1
	beq.w foundSeparator
	cmpi.b #'/', d1
	beq.w keepSeparator
	cmpi.b #':', d1
	bne.w nextSeparator
keepSeparator
	move.l d2, d3
nextSeparator
	addq.l #1, d2
	bra.w findSeparator
foundSeparator
	tst.l d2
	beq.w pathBad
	move.l d3, d2
	addq.l #1, d2
	beq.w terminate
copyParent
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w copyParent
terminate
	clr.b (a1)
	moveq #0, d0
	bra.w parentDone
pathBad
	moveq #1, d0
parentDone
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; directory

; A0=NUL base,A1=CAPACITY-byte destination. Copy base with a final separator.
; D0/CCR=0 success,1 invalid/too long; other registers preserved.

base	.block
	movem.l d1-d2/a0-a1, -(sp)
	moveq #0, d1
baseByte
	cmpi.l #CAPACITY-2, d1
	bhs.w baseBad
	move.b (a0)+, d2
	beq.w baseEnd
	move.b d2, (a1)+
	addq.l #1, d1
	bra.w baseByte
baseEnd
	tst.l d1
	beq.w baseReady
	cmpi.b #'/', -1(a1)
	beq.w baseReady
	cmpi.b #':', -1(a1)
	beq.w baseReady
	move.b #'/', (a1)+
baseReady
	clr.b (a1)
	moveq #0, d0
	bra.w baseDone
baseBad
	moveq #1, d0
baseDone
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; base

; A0=State,A1=Request. Resolve Path prefix + Name, then authorize the result.
; Name/Author are bounded NUL strings; Roots contains Count complete rows.
; D0/CCR=0 resolved,1 denied,-1 invalid. Other registers preserved. Path may
; change on failure. Scratch is owned by this state; request borrows end at return.

resolve	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	movea.l Request.Author(a6), a2
	movea.l Request.Path(a6), a0
	bsr.w normalize
	bne.w invalidPath
	movea.l Request.Path(a6), a0
	moveq #0, d7
	moveq #0, d4
prefixLength
	cmpi.l #CAPACITY-1, d7
	bhs.w invalidPath
	move.b (a0)+, d0
	beq.w appendName
	cmpi.b #':', d0
	bne.w prefixNext
	move.l d7, d4
	addq.l #1, d4
prefixNext
	addq.l #1, d7
	bra.w prefixLength
appendName
	suba.l #1, a0
	tst.l d7
	beq.w baseReady
	cmpi.b #':', -1(a0)
	beq.w baseReady
	cmpi.l #CAPACITY-2, d7
	bhs.w invalidPath
	move.b #'/', (a0)+
	addq.l #1, d7
baseReady
	clr.b (a0)
	movea.l Request.Name(a6), a1
	moveq #0, d6
checkComponent
	move.b (a1), d0
	beq.w componentEnd
	cmpi.b #'/', d0
	beq.w componentEnd
	addq.l #1, d6
	addq.l #1, a1
	bra.w checkComponent
componentEnd
	tst.l d6
	beq.w invalidPath
	cmpi.l #1, d6
	bne.w checkDouble
	cmpi.b #'.', -1(a1)
	bne.w copyName
	bra.w skipComponent
checkDouble
	cmpi.l #2, d6
	bne.w copyName
	cmpi.b #'.', -2(a1)
	bne.w copyName
	cmpi.b #'.', -1(a1)
	bne.w copyName
	cmp.l d4, d7
	bls.w invalidPath
	; A0/D7 point past the last slash. Back up to the preceding slash.
	subq.l #1, a0
	subq.l #1, d7
parentComponent
	subq.l #1, a0
	subq.l #1, d7
	cmp.l d4, d7
	blo.w invalidPath
	beq.w parentAtFloor
	cmpi.b #'/', (a0)
	bne.w parentComponent
	addq.l #1, a0
	addq.l #1, d7
parentAtFloor
	clr.b (a0)
skipComponent
	tst.b (a1)
	beq.w invalidPath
	addq.l #1, a1
	moveq #0, d6
	bra.w checkComponent
copyName
	suba.l d6, a1
	move.l d7, d2
	add.l d6, d2
	cmpi.l #CAPACITY-1, d2
	bhs.w invalidPath
copyComponent
	move.b (a1)+, (a0)+
	subq.l #1, d6
	bne.w copyComponent
	move.b (a1), d0
	beq.w nameDone
	move.b (a1)+, (a0)+
	addq.l #1, d2
	move.l d2, d7
	bra.w checkComponent
nameDone
	clr.b (a0)
	movea.l Request.Path(a6), a0
	bsr.w normalize
	bne.w invalidPath
	movea.l a2, a0
	bsr.w authorize
	bne.w openFailed
	moveq #0, d0
	bra.w done
openFailed
	moveq #1, d0
	bra.w done
invalidPath
	moveq #-1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolve

; A0=CAPACITY-byte writable NUL path. Normalize separators and dot components
; in place without crossing its volume/relative start. D0/CCR=0 valid,1 invalid.
; Other registers preserved. No storage retained.

normalize	.block
	movem.l d1-d6/a0-a2, -(sp)
	movea.l a0, a1
	moveq #0, d3
	moveq #0, d4
volumeByte
	cmpi.l #CAPACITY-1, d3
	bhs.w pathBad
	move.b 0(a0, d3.l), d0
	beq.w noVolume
	cmpi.b #'/', d0
	beq.w noVolume
	cmpi.b #':', d0
	beq.w volumeEnd
	addq.l #1, d3
	bra.w volumeByte
volumeEnd
	addq.l #1, d3
	move.l d3, d4
	adda.l d3, a0
	adda.l d3, a1
	bra.w component
noVolume
	moveq #0, d3
component
	move.b (a0), d0
	beq.w pathEnd
	cmpi.b #'/', d0
	bne.w componentStart
	addq.l #1, a0
	bra.w component
componentStart
	movea.l a0, a2
	moveq #0, d6
componentByte
	move.b (a0), d0
	beq.w componentEnd
	cmpi.b #'/', d0
	beq.w componentEnd
	addq.l #1, a0
	addq.l #1, d6
	bra.w componentByte
componentEnd
	cmpi.l #1, d6
	bne.w doubleDot
	cmpi.b #'.', (a2)
	beq.w component
doubleDot
	cmpi.l #2, d6
	bne.w keepComponent
	cmpi.b #'.', (a2)
	bne.w keepComponent
	cmpi.b #'.', 1(a2)
	bne.w keepComponent
	cmp.l d4, d3
	bls.w pathBad
popComponent
	subq.l #1, a1
	subq.l #1, d3
	cmp.l d4, d3
	bls.w component
	cmpi.b #'/', (a1)
	bne.w popComponent
	bra.w component
keepComponent
	cmp.l d4, d3
	beq.w copyComponent
	move.b #'/', (a1)+
	addq.l #1, d3
copyComponent
	move.b (a2)+, (a1)+
	addq.l #1, d3
	subq.l #1, d6
	bne.w copyComponent
	bra.w component
pathEnd
	clr.b (a1)
	moveq #0, d0
	bra.w pathDone
pathBad
	moveq #1, d0
pathDone
	movem.l (sp)+, d1-d6/a0-a2
	tst.l d0
	rts
	.bend  ; normalize

; A0=State,A1=normalized candidate,A2=existing source path. Normalize a
; scratch copy of existing; D0/CCR=0 equal,1 distinct/invalid. Clobbers D2;
; other registers preserved.

sameNormalized	.block
	movem.l d1/a0-a3/a5, -(sp)
	movea.l a0, a5
	movea.l a1, a3
	movea.l a2, a0
	movea.l a3, a2
	lea State.Scratch(a5), a1
	move.w #CAPACITY-1, d1
copyByte
	move.b (a0)+, (a1)+
	beq.w copied
	dbra d1, copyByte
	moveq #1, d0
	bra.w compared
copied
	lea State.Scratch(a5), a0
	bsr.w normalize
	bne.w distinct
	movea.l a2, a0
	lea State.Scratch(a5), a1
	bsr.w same
	bra.w compared
distinct
	moveq #1, d0
compared
	movem.l (sp)+, d1/a0-a3/a5
	tst.l d0
	rts
	.bend  ; sameNormalized

; A0/A1=NUL paths; ASCII case-insensitive comparison, without normalization.
; D0/CCR=0 equal,1 distinct. Clobbers D1/D2/A0/A1.

same	.block
	moveq #0, d0
compare
	move.b (a0)+, d1
	move.b (a1)+, d2
	cmpi.b #'A', d1
	blo.w firstFolded
	cmpi.b #'Z', d1
	bhi.w firstFolded
	addi.b #32, d1
firstFolded
	cmpi.b #'A', d2
	blo.w secondFolded
	cmpi.b #'Z', d2
	bhi.w secondFolded
	addi.b #32, d2
secondFolded
	cmp.b d2, d1
	bne.w distinct
	tst.b d1
	bne.w compare
	rts
distinct
	moveq #1, d0
	rts
	.bend  ; same

	.priv
; A5=State,A6=Request,A0=author path. Shared only inside resolve.

authorize	.block
	movem.l d1-d5/a0-a2, -(sp)
	lea State.Scratch(a5), a1
	bsr.w directory
	bne.w denied
	bsr.w allowed
	beq.w permitted
	moveq #0, d5
root
	cmp.l Request.Count(a6), d5
	bhs.w denied
	move.l d5, d0
	lsl.l #8, d0
	movea.l Request.Roots(a6), a0
	adda.l d0, a0
	lea State.Scratch(a5), a1
	move.w #CAPACITY-1, d2
copyRootByte
	move.b (a0)+, (a1)+
	beq.w compareRoot
	dbra d2, copyRootByte
	bra.w denied
compareRoot
	bsr.w allowed
	beq.w permitted
	addq.l #1, d5
	bra.w root
permitted
	moveq #0, d0
	bra.w authorizationDone
denied
	moveq #1, d0
authorizationDone
	movem.l (sp)+, d1-d5/a0-a2
	tst.l d0
	rts
	.bend  ; authorize

allowed	.block
	lea State.Scratch(a5), a0
	bsr.w normalize
	bne.w notAllowed
	movea.l Request.Path(a6), a0
	lea State.Scratch(a5), a1
compareByte
	move.b (a1)+, d1
	beq.w rootEnd
	move.b (a0)+, d0
	beq.w notAllowed
	bsr.w fold
	move.b d0, d2
	move.b d1, d0
	bsr.w fold
	cmp.b d0, d2
	bne.w notAllowed
	bra.w compareByte
rootEnd
	lea State.Scratch+1(a5), a2
	cmpa.l a2, a1
	beq.w current
	move.b (a0), d0
	beq.w allowed
	cmpi.b #'/', d0
	beq.w allowed
	cmpi.b #':', -2(a1)
	beq.w allowed
	bra.w notAllowed
	; A normalized relative path cannot escape its floor. A volume or
	; assign still needs a matching explicit root, even for a bare author.
current
	move.b (a0)+, d0
	beq.w allowed
	cmpi.b #':', d0
	bne.w current
notAllowed
	moveq #1, d0
	rts
allowed
	moveq #0, d0
	rts
	.bend  ; allowed

fold	.block
	cmpi.b #'A', d0
	blo.w folded
	cmpi.b #'Z', d0
	bhi.w folded
	addi.b #32, d0
folded
	rts
	.bend  ; fold

	.endsection
	.endmodule
