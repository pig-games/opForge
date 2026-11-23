; Numeric region and placement lowering within binary_section_prepare.
; @opforge-owner: opforge.assembler.prepare.sections

; A2/A3=bounded packed operands,A4=section state,A5=record,A6=scope.
; Regions retain only an index, inclusive bounds and alignment after preparation.
; D0/CCR=status; line owns caller preservation.
prepareRegion	.block
	tst.w State.Active(a4)
	bne.w bad
	bsr.w name
	bne.w bad
	move.w d1, d6
	bsr.w regionSlot
	bmi.w bad
	move.w d0, d7
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #4, (a2)+
	bne.w bad
	bsr.w literal
	bne.w bad
	move.l d1, -(sp)
	cmpa.l a3, a2
	bhs.w popBad
	cmpi.b #4, (a2)+
	bne.w popBad
	bsr.w literal
	bne.w popBad
	; The later placement scan checks bound order. Check the inclusive end
	; against the package active on this source line before publishing.
	movea.l layout.State.Package(a6), a0
	cmpa.w #0, a0
	beq.w popBad
	cmp.l pkg.Header.MaxAddress(a0), d1
	bhi.w popBad
	move.l d1, -(sp)
	bsr.w optionalAlignment
	bne.w pairBad
	lea 14(a5), a0
	bsr.w writeLong
	move.l (sp)+, d1
	lea 9(a5), a0
	bsr.w writeLong
	move.l (sp)+, d1
	lea 5(a5), a0
	bsr.w writeLong
	move.b d7, 13(a5)
	moveq #source.LAYOUT_REGION, d5
	move.w State.RegionDeclared(a4), d0
	bset d7, d0
	move.w d0, State.RegionDeclared(a4)
	move.b #17, (a5)
	move.b #source.FLAG_LAYOUT, 1(a5)
	move.b d5, 4(a5)
	moveq #0, d0
	rts
pairBad
	addq.l #4, sp
popBad
	addq.l #4, sp
bad
	moveq #1, d0
	rts
	.bend  ; prepareRegion

; Placement names reserve numeric slots; declaration and geometry validation
; occur after discovery; explicit slots select section and region geometry.
preparePlace	.block
	tst.w State.Active(a4)
	bne.w bad
	bsr.w name
	bne.w bad
	move.w d1, d6
	bsr.w slot
	bmi.w bad
	move.w d0, d7
	bsr.w name
	bne.w bad
	lea InWord(pc), a0
	moveq #2, d0
	bsr.w matches
	bne.w bad
	bsr.w name
	bne.w bad
	bsr.w regionSlot
	bmi.w bad
	move.w d0, d4
	bsr.w optionalAlignment
	bne.w bad
	lea 7(a5), a0
	bsr.w writeLong
	move.b d7, 5(a5)
	move.b d4, 6(a5)
	moveq #source.LAYOUT_PLACE, d5
	move.w State.RegionReferenced(a4), d0
	bset d4, d0
	move.w d0, State.RegionReferenced(a4)
	move.b #10, (a5)
	move.b #source.FLAG_LAYOUT, 1(a5)
	move.b d5, 4(a5)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; preparePlace

; Optional trailing ,align=N; default one. D1=value,D0/CCR=status.
optionalAlignment	.block
	cmpa.l a3, a2
	beq.w default
	cmpi.b #4, (a2)+
	bne.w bad
	bsr.w name
	bne.w bad
	lea AlignWord(pc), a0
	moveq #5, d0
	bsr.w matches
	bne.w bad
	bsr.w alignmentValue
	bne.w bad
	cmpa.l a3, a2
	bne.w bad
	moveq #0, d0
	rts
default
	moveq #1, d1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; optionalAlignment

; A2/A3=packed =literal. Positive power-of-two alignment, D1=value.
alignmentValue	.block
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #34, (a2)+
	bne.w bad
	bsr.w literal
	bne.w bad
	tst.l d1
	beq.w bad
	move.l d1, d0
	subq.l #1, d0
	and.l d1, d0
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; alignmentValue

; Decode one already normalized u32 literal. D1=value,D0/CCR=status.
literal	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #5, d0
	blo.w bad
	cmpi.b #2, (a2)+
	bne.w bad
	move.l (a2)+, d1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; literal

; D1=value,A0=destination. Write four big-endian bytes and advance A0.
; Preserves D1; CCR unspecified. The owning module requires 68020.
writeLong	.block
	move.l d1, (a0)+
	rts
	.bend  ; writeLong

; D1=region name,A4=section state,A6=scope. D0=index or -1.
regionSlot	.block
	move.l d2, -(sp)
	moveq #1, d2
	bsr.w internExact
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; regionSlot

; Stage one bounded pack and its section-name slots before publishing either.
; Existing name/slot helpers retain dotted identities; no placement is executed.
; A2/A3=operands/end,A4=section State,A5=source record,A6=scope.
; D0/CCR=status; enclosing line preserves registers. Failure leaves State/record.
PACK_SCRATCH_BYTES = (source.PACK_MAX_RECORD_BYTES+1)&$fffffffe
preparePack	.block
	tst.w State.Active(a4)
	bne.w bad
	move.l a4, -(sp)
	suba.w #SNAPSHOT_BYTES+PACK_SCRATCH_BYTES, sp
	movea.l sp, a1
	movea.l a4, a0
	move.w #SNAPSHOT_BYTES/2-1, d0
snapshot
	move.w (a0)+, (a1)+
	dbra d0, snapshot
	movea.l sp, a4
	bsr.w name
	bne.w discard
	lea InWord(pc), a0
	moveq #2, d0
	bsr.w matches
	bne.w discard
	bsr.w name
	bne.w discard
	bsr.w regionSlot
	bmi.w discard
	move.l d0, d7
	cmpa.l a3, a2
	bhs.w discard
	cmpi.b #5, (a2)+  ; packed colon
	bne.w discard
	moveq #0, d6
section
	cmpi.w #source.PLACEMENT_CAPACITY, d6
	bhs.w discard
	bsr.w name
	bne.w discard
	bsr.w slot
	bmi.w discard
	lea SNAPSHOT_BYTES+source.PackRecord.Sections(sp), a1
	move.b d0, 0(a1, d6.w)
	addq.w #1, d6
	cmpa.l a3, a2
	beq.w ready
	cmpi.b #4, (a2)+  ; packed comma
	bne.w discard
	bra.w section
ready
	move.w State.RegionReferenced(a4), d0
	bset d7, d0
	move.w d0, State.RegionReferenced(a4)
	lea SNAPSHOT_BYTES(sp), a1
	move.w source.RecordHeader.Line(a5), source.RecordHeader.Line(a1)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a1)
	move.b #source.LAYOUT_PACK, source.LayoutRecord.Opcode(a1)
	move.b d7, source.PackRecord.Region(a1)
	move.b d6, source.PackRecord.Count(a1)
	addq.w #source.PACK_PREFIX_BYTES, d6
	move.w d6, d1
	subq.w #1, d1
	move.b d1, source.RecordHeader.Length(a1)
	movea.l a5, a0
publishRecord
	move.b (a1)+, (a0)+
	subq.w #1, d6
	bne.w publishRecord
	movea.l SNAPSHOT_BYTES+PACK_SCRATCH_BYTES(sp), a0
	movea.l a0, a1
	movea.l sp, a0
	bsr.w publishNamesState
	moveq #0, d0
	bra.w release
discard
	moveq #1, d0
release
	adda.w #SNAPSHOT_BYTES+PACK_SCRATCH_BYTES, sp
	movea.l (sp)+, a4
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; preparePack
