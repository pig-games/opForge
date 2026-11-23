; Bounded import-map suffix within the existing section preparation owner.
; Prefix grammar remains in imports.line; framing remains in nested_operands.
	.priv
ImportMapWork	.struct
Snapshot	.res SNAPSHOT_BYTES
Actual	.long ?
Suffix	.long ?
Owner	.word ?
Rows	.word ?  ; rows belonging to this import, including consumed seeds
Count	.long ?
Keys	.res MAP_CAPACITY*2
.endstruct
IMPORT_MAP_WORK_BYTES = ImportMapWork.Keys+MAP_CAPACITY*2
	.pub
; A0=first token after module,A1=scope,A2=section State,A4=record end,
; D0=imported module index,D1=importing owner. Return A4 at suffix start.
; D0/CCR=status,D2=map-row mask (zero on absence/failure); others preserved.
; Commit the complete list at once; A4 retains the suffix boundary.
importMap	.block
	movem.l d1/d3-d7/a0-a3/a5-a6, -(sp)
	suba.w #IMPORT_MAP_WORK_BYTES, sp
	move.l a2, ImportMapWork.Actual(sp)
	move.w d1, ImportMapWork.Owner(sp)
	clr.l ImportMapWork.Count(sp)
	clr.w ImportMapWork.Rows(sp)
	movea.l a1, a6
	movea.l a2, a5
	move.l d0, d7
	movea.l a4, a3
	movea.l a0, a2
scan
	cmpa.l a3, a2
	beq.w noMap
	bhi.w badMap
	movea.l a2, a0
	movea.l a3, a1
	moveq #0, d0
	move.b (a2), d0
	cmpi.b #nested.RAW_BRACKET_OPEN, d0
	beq.w group
	cmpi.b #nested.RAW_BRACE_OPEN, d0
	beq.w group
	cmpi.b #nested.RAW_PAREN_OPEN, d0
	beq.w group
	jsr nested.rawTokenBytes
	bne.w badMap
	cmpi.l #source.NAME_TOKEN_BYTES, d1
	bne.w advance
	cmpi.b #1, (a2)
	bhi.w advance
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #source.NAME_TOKEN_BYTES+1, d0
	blo.w advance
	cmpi.b #nested.RAW_BRACE_OPEN, source.NAME_TOKEN_BYTES(a2)
	bne.w advance
	move.l a2, d4
	bsr.w mapName
	bne.w notMap
	lea MapWord(pc), a0
	moveq #3, d0
	bsr.w matches
	beq.w found
notMap
	movea.l d4, a2
	moveq #source.NAME_TOKEN_BYTES, d1
	bra.w advance
group
	jsr nested.rawGroupBytes
	bne.w badMap
advance
	adda.l d1, a2
	bra.w scan
found
	move.l d4, ImportMapWork.Suffix(sp)
	movea.l a5, a0
	movea.l sp, a1
	move.l #SNAPSHOT_BYTES, d0
	bsr.w copyOutputBytes
	movea.l sp, a5
	addq.l #1, a2  ; opening brace already framed by the suffix probe
entry
	bsr.w mapName
	bne.w badMap
	move.w d1, d5
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #2, d0
	blo.w badMap
	cmpi.b #19, (a2)+
	bne.w badMap
	cmpi.b #37, (a2)+
	bne.w badMap
	bsr.w mapName
	bne.w badMap
	move.l a4, -(sp)
	movea.l a5, a4
	bsr.w slot
	movea.l (sp)+, a4
	tst.l d0
	bmi.w badMap
	move.w d0, d6
	bsr.w uniqueMapKey
	bne.w badMap
	bsr.w mergeMapPair
	bne.w badMap
	cmpa.l a3, a2
	bhs.w badMap
	cmpi.b #nested.RAW_BRACE_CLOSE, (a2)
	beq.w close
	cmpi.b #nested.RAW_COMMA, (a2)
	bne.w entry
	addq.l #1, a2
	bra.w entry  ; a trailing comma cannot satisfy the next required name
close
	addq.l #1, a2
	cmpa.l a3, a2
	bne.w badMap
	movea.l a5, a0
	movea.l ImportMapWork.Actual(a5), a1
	bsr.w publishNamesState
	movea.l ImportMapWork.Suffix(a5), a4
noMap
	moveq #0, d2
	move.w ImportMapWork.Rows(sp), d2
	moveq #0, d0
	bra.w done
badMap
	moveq #0, d2
	moveq #1, d0
done
	adda.w #IMPORT_MAP_WORK_BYTES, sp
	movem.l (sp)+, d1/d3-d7/a0-a3/a5-a6
	tst.l d0
	rts
	.bend  ; importMap
	.priv
; D5=folded logical identity,A5=staged work/State. The list rejects
; duplicate logical keys only; reached-source ownership decides target conflicts.
uniqueMapKey	.block
	movem.l d1-d2/a0, -(sp)
	move.l ImportMapWork.Count(a5), d2
	cmpi.l #MAP_CAPACITY, d2
	bhs.w bad
	lea ImportMapWork.Keys(a5), a0
next
	tst.l d2
	beq.w append
	moveq #0, d0
	move.w (a0), d0
	moveq #0, d1
	move.w d5, d1
	bsr.w sameName
	beq.w bad
	addq.l #2, a0
	subq.l #1, d2
	bra.w next
append
	move.w d5, (a0)
	addq.l #1, ImportMapWork.Count(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; uniqueMapKey

; Match each configuration seed once, otherwise append in source order.
; D5/D6=pair,D7=imported module index,A5=staged work/State.
mergeMapPair	.block
	movem.l d1-d3/a0, -(sp)
	moveq #0, d3
seeded
	cmp.w State.MapCount(a5), d3
	bhs.w append
	move.w State.Seeded(a5), d0
	btst d3, d0
	beq.w next
	move.l d3, d0
	lsl.l #3, d0
	lea MAPS(a5), a0
	adda.l d0, a0
	move.w ImportMapWork.Owner(a5), d0
	cmp.w Map.Owner(a0), d0
	bne.w next
	move.w d7, d0
	addq.w #1, d0
	cmp.w Map.Module(a0), d0
	bne.w next
	cmp.w Map.Logical(a0), d5
	bne.w next
	cmp.w Map.Concrete(a0), d6
	bne.w next
	move.w State.Seeded(a5), d0
	bclr d3, d0
	move.w d0, State.Seeded(a5)
	bra.w good
next
	addq.w #1, d3
	bra.w seeded
append
	moveq #0, d0
	move.w State.MapCount(a5), d0
	cmpi.w #MAP_CAPACITY, d0
	bhs.w bad
	lsl.l #3, d0
	lea MAPS(a5), a0
	adda.l d0, a0
	move.w ImportMapWork.Owner(a5), d0
	beq.w bad
	move.w d0, Map.Owner(a0)
	move.w d7, d0
	addq.w #1, d0
	move.w d0, Map.Module(a0)
	move.w d5, Map.Logical(a0)
	move.w d6, Map.Concrete(a0)
	addq.w #1, State.MapCount(a5)
good
	move.w ImportMapWork.Rows(a5), d0
	bset d3, d0
	move.w d0, ImportMapWork.Rows(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; mergeMapPair

; Section state is A5; A4 remains the caller's output boundary.
mapName	.block
	move.l a4, -(sp)
	movea.l a5, a4
	bsr.w name
	movea.l (sp)+, a4
	rts
	.bend  ; mapName
	.pub
