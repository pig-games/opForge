; Check the contiguous BS55 tables before following any dictionary ID.
; D0 is the preceding exclusive end. The final limit is the runtime extent.
CANDIDATE_EXTENT	.macro countArg, strideArg, endArg, badArg
	move.l .countArg(a4), d1
	cmpi.l #COUNT_LIMIT, d1
	bhi.w .badArg
	mulu.w #.strideArg, d1
	add.l d1, d0
	bcs.w .badArg
	cmp.l .endArg(a4), d0
	bne.w .badArg
.endmacro

; A4=capsule, D3/D4=runtime bounds. D0/CCR=status. Preserve D3/D4/D7/A4.
; Validate the ID streams once for the lifetime of the immutable capsule.
; A row or stage can then select only a bounded window in its own stream.
candidateStorage	.block
	move.l package.Header.Rows(a4), d0
	cmp.l d3, d0
	blo.w bad
	btst #0, d0
	bne.w bad
	.CANDIDATE_EXTENT package.Header.RowCount, package.ROW_BYTES, package.Header.RegisterRows, bad
	.CANDIDATE_EXTENT package.Header.RegisterCount, package.REGISTER_BYTES, package.Header.Programs, bad
	.CANDIDATE_EXTENT package.Header.ProgramCount, package.PROGRAM_BYTES, package.Header.Details, bad
	.CANDIDATE_EXTENT package.Header.DetailCount, package.DETAIL_BYTES, package.Header.Stages, bad
	.CANDIDATE_EXTENT package.Header.StageCount, package.STAGE_BYTES, package.Header.Projections, bad
	.CANDIDATE_EXTENT package.Header.ProjectionCount, package.PROJECTION_BYTES, package.Header.StageLinks, bad
	move.l package.Header.ProjectionLinks(a4), d1
	cmp.l d0, d1
	blo.w bad
	move.l package.Header.Exclusions(a4), d2
	cmp.l d1, d2
	blo.w bad
	move.l package.Header.ExclusionEnd(a4), d5
	cmp.l d2, d5
	blo.w bad
	cmp.l d4, d5
	bhi.w bad
	or.l d2, d5
	or.l d1, d5
	btst #0, d5
	bne.w bad
	move.l package.Header.DiagnosticPool(a4), d5
	beq.w links
	cmp.l package.Header.ExclusionEnd(a4), d5
	bne.w bad
links
	lea 0(a4, d0.l), a0
	lea 0(a4, d1.l), a1
	move.l package.Header.StageCount(a4), d6
stageIds
	cmpa.l a1, a0
	beq.w projectionTable
	move.w (a0)+, d0
	cmp.w d6, d0
	bhs.w bad
	bra.w stageIds
projectionTable
	lea 0(a4, d2.l), a1
	move.l package.Header.ProjectionCount(a4), d6
projectionIds
	cmpa.l a1, a0
	beq.w stageTable
	move.w (a0)+, d0
	cmp.w d6, d0
	bhs.w bad
	bra.w projectionIds
stageTable
	movea.l a4, a3
	adda.l package.Header.Stages(a4), a3
	move.l package.Header.StageCount(a4), d6
stage
	tst.l d6
	beq.w details
	cmpi.b #2, package.SequenceStage.Kind(a3)
	bhi.w bad
	tst.b package.SequenceStage.Reserved(a3)
	bne.w bad
	tst.w package.SequenceStage.Reserved2(a3)
	bne.w bad
	move.w package.SequenceStage.InputCount(a3), d1
	beq.w bad
	move.l package.SequenceStage.Inputs(a3), d0
	bsr.w projectionSpan
	bne.w bad
	adda.w #package.STAGE_BYTES, a3
	subq.l #1, d6
	bra.w stage
details
	movea.l a4, a3
	adda.l package.Header.Details(a4), a3
	move.l package.Header.DetailCount(a4), d6
detail
	tst.l d6
	beq.w rows
	cmpi.b #13, package.Detail.RequiredForm2(a3)
	bhi.w bad
	tst.w package.Detail.RoleReserved(a3)
	bne.w bad
	moveq #0, d0
	move.w package.Detail.Diagnostic(a3), d0
	beq.w exclusions
	bsr.w validateMessageTemplate
	bne.w bad
exclusions
	move.l package.Detail.Exclusions(a3), d0
	beq.w nextDetail
	btst #0, d0
	bne.w bad
	cmp.l package.Header.Exclusions(a4), d0
	blo.w bad
	cmp.l package.Header.ExclusionEnd(a4), d0
	bhs.w bad
	move.w 0(a4, d0.l), d1
	beq.w bad
	mulu.w #4, d1
	addq.l #2, d0
	add.l d1, d0  ; bounded capsule plus at most 65535 pairs
	cmp.l package.Header.ExclusionEnd(a4), d0
	bhi.w bad
nextDetail
	adda.w #package.DETAIL_BYTES, a3
	subq.l #1, d6
	bra.w detail
rows
	movea.l a4, a3
	adda.l package.Header.Rows(a4), a3
	move.l package.Header.RowCount(a4), d6
candidate
	tst.l d6
	beq.w good
	move.w package.Row.Detail(a3), d0
	cmp.w package.Header.DetailCount+2(a4), d0
	bhs.w bad
	mulu.w #package.DETAIL_BYTES, d0
	add.l package.Header.Details(a4), d0
	lea 0(a4, d0.l), a0
	; Wrapper codes 12 and 13 are legal only in an existing operand slot.
	tst.b package.Detail.RequiredForm2(a0)
	beq.w recipe
	cmpi.b #package.SHAPE_VALUE_TRIPLE, package.Row.Shape(a3)
	blo.w bad
	cmpi.b #package.SHAPE_REGISTER_PREFIX_PAIR, package.Row.Shape(a3)
	beq.w bad
recipe
	cmpi.b #package.RECIPE_DIAGNOSTIC, package.Row.Recipe(a3)
	bne.w roles
	tst.w package.Detail.Diagnostic(a0)
	beq.w bad
	cmpi.b #package.DIAGNOSTIC_SHAPE, package.Row.Shape(a3)
	bne.w bad
	cmpi.b #package.OPERAND_LIMIT, package.Detail.Program+1(a0)
	bhi.w bad
	cmpi.b #1, package.Detail.Program(a0)
	bhi.w bad
	move.w package.Detail.TableProgram(a0), d1
	cmpi.w #$ffff, d1
	beq.w roles
	andi.w #$7fff, d1
	cmpi.w #package.DIAGNOSTIC_TUPLE_SECOND*256+package.OPERAND_LIMIT-1, d1
	bhi.w bad
	cmpi.b #package.OPERAND_LIMIT, d1
	bhs.w bad
roles
	move.w package.Detail.RoleCount(a0), d1
	move.l package.Row.RoleInputs(a3), d0
	bsr.w projectionSpan
	bne.w bad
	move.w package.Detail.InputCount(a0), d1
	move.l package.Row.Inputs(a3), d0
	cmpi.b #package.RECIPE_SEQUENCE, package.Row.Recipe(a3)
	bne.w projections
	tst.w d1
	beq.w bad
	cmpi.w #8, d1
	bhi.w bad
	move.l package.Header.StageLinks(a4), d2
	move.l package.Header.ProjectionLinks(a4), d5
	bsr.w linkSpan
	bra.w check
projections
	bsr.w projectionSpan
check
	bne.w bad
	adda.w #package.ROW_BYTES, a3
	subq.l #1, d6
	bra.w candidate
good
	moveq #SUCCESS, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; candidateStorage

; D0=offset, D1.W=count. Empty spans must use offset zero.
; D0/CCR=status. Scratch D1/D2/D5. The containing stream is already bounded.
projectionSpan	.block
	cmpi.w #ROLE_LIMIT, d1
	bhi.w bad
	tst.w d1
	bne.w present
	tst.l d0
	bne.w bad
	rts
present
	move.l package.Header.ProjectionLinks(a4), d2
	move.l package.Header.Exclusions(a4), d5
	bra.w linkSpan
bad
	moveq #INVALID, d0
	rts
	.bend  ; projectionSpan

; D2/D5=checked stream bounds. Other arguments and results as projectionSpan.
linkSpan	.block
	btst #0, d0
	bne.w bad
	cmp.l d2, d0
	blo.w bad
	cmp.l d5, d0
	bhi.w bad
	sub.l d0, d5
	mulu.w #package.LINK_BYTES, d1
	cmp.l d5, d1
	bhi.w bad
	moveq #SUCCESS, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; linkSpan
