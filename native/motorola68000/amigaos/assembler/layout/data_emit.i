; @opforge-owner: opforge.assembler.layout.assembly
; Shared built-in data execution. Included inside binary_assembly so output and
; relocation accounting retain a single owner; grammar belongs to packed_data.
DataCall	.struct
Request	.res dataabi.PRVM_REQUEST_FRAME_SIZE
Result	.res 32
Record	.res 256
End	.long ?
Cursor	.long ?
Pc	.long ?  ; one statement-start PC for every value on this line
Fill	.long ?  ; zero for .emit, one for .fill, two with literal proof
Repeat	.long ?
Total	.long ?
	.endstruct
DATA_CALL_BYTES = DataCall.Total+4
DATA_STAGE_GRAMMAR = 40
DATA_STAGE_SPANS = 41
DATA_STAGE_VALUE = 42
DATA_STAGE_RANGE = 43
DATA_STAGE_OUTPUT = 44

; D6=field width (1/2/4), Context.High:D1=full signed value, A2=Context.
; D0/CCR=0 for a signed or unsigned fit. Other registers preserved.
checkDataRange	.block
	move.l pkg.Context.High(a2), d0
	bne.w negative
	cmpi.w #4, d6
	beq.w good
	cmpi.w #2, d6
	beq.w unsignedWord
	cmpi.l #$ff, d1
	bls.w good
	bra.w bad
unsignedWord
	cmpi.l #$ffff, d1
	bls.w good
	bra.w bad
negative
	cmpi.l #-1, d0
	bne.w bad
	cmpi.w #4, d6
	beq.w signedLong
	cmpi.w #2, d6
	beq.w signedWord
	cmpi.l #$ffffff80, d1
	bhs.w good
	bra.w bad
signedWord
	cmpi.l #$ffff8000, d1
	bhs.w good
	bra.w bad
signedLong
	cmpi.l #$80000000, d1
	blo.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; checkDataRange

; A0=data operands,A1=bounded end,A2=Context,A3=package,D0=head ID,D1=proof.
; D0/CCR=status; all other registers preserved. Uses bounded stack scratch.
emitData	.block
	movem.l d1-d7/a0-a6, -(sp)
	.ASSEMBLY_FAILURE_STAGE FailureStage, #DATA_STAGE_GRAMMAR
	suba.w #DATA_CALL_BYTES, sp
	movea.l sp, a6
	clr.l DataCall.Fill(a6)
	cmp.w pkg.Header.FillDirective(a3), d0
	bne.w statementPc
	moveq #1, d0
	tst.l d1
	beq.w fillReady
	addq.l #1, d0
fillReady
	move.l d0, DataCall.Fill(a6)
statementPc
	move.l pkg.Context.Pc(a2), DataCall.Pc(a6)
	lea -5(a0), a4
	move.l a1, d6
	sub.l a4, d6
	bcs.w bad
	addq.l #4, d6
	cmpi.l #256, d6
	bhi.w bad
	lea DataCall.Record(a6), a5
	move.l d6, d0
	subq.l #1, d0
	move.b d0, (a5)+
	clr.b (a5)+
	clr.w (a5)+
	move.l d6, d0
	subq.l #4, d0
copyRecord
	move.b (a4)+, (a5)+
	subq.l #1, d0
	bne.w copyRecord
	; The proof is private prepared metadata, not a source qualifier.
	clr.b DataCall.Record+source.RECORD_HEADER_BYTES+dataabi.PackedDot.Name+dataabi.PackedName.Qualifier(a6)
	lea DataCall.Request(a6), a0
	moveq #dataabi.PRVM_REQUEST_FRAME_SIZE/4-1, d0
clearRequest
	clr.l (a0)+
	dbra d0, clearRequest
	clr.w (a0)
	lea DataCall.Request(a6), a0
	move.l #dataabi.PRVM_MAGIC_OPRP, dataabi.PRVM_FRAME_MAGIC(a0)
	move.w #dataabi.PRVM_REQUEST_FRAME_SIZE, dataabi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #dataabi.PRVM_ENTRY_KIND_PACKED_DATA, dataabi.PRVM_FRAME_ENTRY_KIND(a0)
	lea DataCall.Record(a6), a4
	move.l a4, dataabi.PRVM_FRAME_SOURCE_PTR(a0)
	move.l d6, dataabi.PRVM_FRAME_SOURCE_LEN(a0)
	move.l pkg.Header.DataPlan(a3), d0
	lea 0(a3, d0.l), a5
	move.l a5, dataabi.PRVM_FRAME_PROGRAM_PTR(a0)
	move.l pkg.Header.DataPlanBytes(a3), dataabi.PRVM_FRAME_PROGRAM_LEN(a0)
	lea DataCall.Result(a6), a5
	move.l a5, dataabi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #32, dataabi.PRVM_FRAME_RESULT_CAPACITY(a0)
	move.l #1024, dataabi.PRVM_FRAME_STEP_BUDGET(a0)
	moveq #dataabi.PRVM_REQUEST_FRAME_SIZE, d0
	movem.l a2-a3, -(sp)
	jsr datavm.run
	movem.l (sp)+, a2-a3
	bne.w bad
	.ASSEMBLY_FAILURE_STAGE FailureStage, #DATA_STAGE_SPANS
	cmpi.l #1, d1
	bne.w bad
	cmpi.l #32, d3
	bne.w bad
	cmpi.w #dataabi.PRVM_RESULT_PACKED_DATA, (a5)
	bne.w bad
	tst.l dataabi.PRVM_DATA_PREFIX_BYTES(a5)
	bne.w bad
	move.l dataabi.PRVM_DATA_UNIT_OFFSET(a5), d0
	cmpi.l #9, d0
	bne.w bad
	move.l dataabi.PRVM_DATA_UNIT_BYTES(a5), d1
	beq.w bad
	add.l d0, d1
	bcs.w bad
	cmp.l d6, d1
	bhs.w bad
	cmpi.b #4, 0(a4, d1.l)
	bne.w bad
	addq.l #1, d1
	cmp.l dataabi.PRVM_DATA_VALUES_OFFSET(a5), d1
	bne.w bad
	move.l dataabi.PRVM_DATA_VALUES_BYTES(a5), d2
	beq.w bad
	add.l d1, d2
	bcs.w bad
	cmp.l d6, d2
	bne.w bad
	lea 0(a4, d1.l), a0
	move.l a0, DataCall.Cursor(a6)
	lea 0(a4, d2.l), a1
	move.l a1, DataCall.End(a6)
	move.l dataabi.PRVM_DATA_FIXED_WIDTH(a5), d6
	bne.w widthReady
	lea 0(a4, d0.l), a0
	lea -1(a4, d1.l), a1
	jsr expr.evaluateWithSymbols
	bne.w bad
	tst.l d2
	bne.w bad
	tst.l pkg.Context.High(a2)
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	tst.l d1
	beq.w bad
	tst.w pkg.Context.Relocatable(a2)
	beq.w unitReady
	tst.l d4
	bne.w bad
unitReady
	move.l d1, d6
widthReady
	tst.l DataCall.Fill(a6)
	beq.w value
	lea SectionState, a0
	jsr sections.checkInitialized
	bne.w bad
	movea.l DataCall.Cursor(a6), a0
	movea.l DataCall.End(a6), a1
	bsr.w layoutScalar
	bne.w bad
	tst.l d2
	bne.w bad  ; count sizes the current traversal
	tst.l pkg.Context.High(a2)
	bne.w bad  ; nonnegative u32
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #4, (a0)+
	bne.w bad
	move.l a0, DataCall.Cursor(a6)
	move.l d1, DataCall.Repeat(a6)
	move.l d1, d0
	mulu.l d6, d0
	bvs.w bad
	move.l d0, DataCall.Total(a6)
	beq.w value
	move.l d0, d1
	subq.l #1, d1
	add.l DataCall.Pc(a6), d1
	bcs.w bad
	cmp.l pkg.Header.MaxAddress(a3), d1
	bhi.w bad
	lea SectionState, a0
	movea.l a2, a1
	jsr sections.checkEmit
	bne.w bad
value
	.ASSEMBLY_FAILURE_STAGE FailureStage, #DATA_STAGE_VALUE
	movea.l DataCall.Cursor(a6), a0
	movea.l DataCall.End(a6), a1
	movea.l a0, a5
	move.l pkg.Context.Pc(a2), -(sp)
	move.l DataCall.Pc(a6), pkg.Context.Pc(a2)
	jsr expr.evaluate
	move.l (sp)+, pkg.Context.Pc(a2)
	tst.l d0
	bne.w bad
	tst.l DataCall.Fill(a6)
	beq.w checkScalarRange
	cmpa.l a1, a0
	bne.w bad  ; exactly one repeated scalar
checkScalarRange
	.ASSEMBLY_FAILURE_STAGE FailureStage, #DATA_STAGE_RANGE
	tst.l d2
	beq.w resolved
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	moveq #0, d1
	bra.w checkFill
resolved
	tst.l DataCall.Fill(a6)
	beq.w scalarRange
	tst.l DataCall.Repeat(a6)
	beq.w checkFill
scalarRange
	; Rust scalar data semantics keep the low u32, including signed values.
	cmpi.l #4, d6
	bhs.w reloc
	move.l d6, d0
	lsl.l #3, d0
	move.l d1, d3
	lsr.l d0, d3
	tst.l d3
	bne.w bad
reloc
	tst.l DataCall.Fill(a6)
	bne.w checkFill
	; Relocation classification uses long width comparison, avoiding truncation
	; of an arbitrary positive u32 unit into a legacy word-sized unit.
	cmpi.l #4, d6
	beq.w mark
	tst.w pkg.Context.Relocatable(a2)
	beq.w rangeReady
	movem.l d1/a0, -(sp)
	movea.l a5, a0
	jsr hunkrefs.affineTarget
	movem.l (sp)+, d1/a0
	tst.l d0
	bne.w bad
	bra.w rangeReady
mark
	bsr.w markDataReloc
	bne.w bad
	bra.w rangeReady
checkFill
	tst.l DataCall.Fill(a6)
	beq.w rangeReady
	tst.w pkg.Context.Relocatable(a2)
	beq.w fillPass
	tst.w SectionState+sections.State.HunkSelected
	beq.w fillPass
	; Rust requires authored literal unit and value expressions for selected
	; Hunk sections, even if the repeated value resolves to an absolute scalar.
	cmpi.l #2, DataCall.Fill(a6)
	bne.w bad
fillPass
	tst.l DataCall.Repeat(a6)
	beq.w good
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w rangeReady
	move.l DataCall.Total(a6), d0
	suba.l a0, a0
	bsr.w emitBytes
	bne.w bad
	bra.w good
rangeReady
	move.l a0, DataCall.Cursor(a6)
	move.l d6, d5
	cmpi.l #4, d5
	bls.w scalarWidth
	moveq #4, d5
scalarWidth
	lea DataBytes, a4
	move.l d5, d4
	tst.w pkg.Header.LittleEndian(a3)
	beq.w big
little
	move.b d1, (a4)+
	lsr.l #8, d1
	subq.l #1, d4
	bne.w little
	bra.w scalarReady
big
	subq.l #1, d4
	lsl.l #3, d4
bigLoop
	move.l d1, d3
	lsr.l d4, d3
	move.b d3, (a4)+
	subq.l #8, d4
	subq.l #1, d5
	bne.w bigLoop
scalarReady
repeatScalar
	move.l d6, d7
	cmpi.l #4, d7
	bls.w writeScalar
	subq.l #4, d7
	tst.w pkg.Header.LittleEndian(a3)
	bne.w writeScalar
	suba.l a0, a0
	move.l d7, d0
	bsr.w emitBytes
	bne.w bad
writeScalar
	.ASSEMBLY_FAILURE_STAGE FailureStage, #DATA_STAGE_OUTPUT
	move.l d6, d0
	cmpi.l #4, d0
	bls.w scalarCount
	moveq #4, d0
scalarCount
	lea DataBytes, a0
	bsr.w emitBytes
	bne.w bad
	cmpi.l #4, d6
	bls.w next
	tst.w pkg.Header.LittleEndian(a3)
	beq.w next
	suba.l a0, a0
	move.l d7, d0
	bsr.w emitBytes
	bne.w bad
next
	tst.l DataCall.Fill(a6)
	beq.w nextValue
	subq.l #1, DataCall.Repeat(a6)
	bne.w repeatScalar
	bra.w good
nextValue
	movea.l DataCall.Cursor(a6), a0
	movea.l DataCall.End(a6), a1
	cmpa.l a1, a0
	beq.w good
	cmpa.l a1, a0
	bhi.w bad
	cmpi.b #4, (a0)+
	bne.w bad
	cmpa.l a1, a0
	bhs.w bad
	move.l a0, DataCall.Cursor(a6)
	bra.w value
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #DATA_CALL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; emitData
