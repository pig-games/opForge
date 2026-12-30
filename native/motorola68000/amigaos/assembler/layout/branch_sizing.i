; @opforge-owner: opforge.assembler.layout.encoding
; Scalar observations retain previous symbol values but not the widths
; or positions that placed them. Keep one row per checked branch occurrence.
; A different record, target, program or section invalidates the hint.
BranchWidth	.struct
Operand	.long ?
Target	.word ?
Program	.word ?
Section	.word ?
Bytes	.word ?
Position	.long ?
	.endstruct
BRANCH_WIDTH_BYTES = BranchWidth.Position+4
	.pub
; A0=assembly context. Begin an ordered pass, discarding unused tail rows.
; Preserves all registers, CCR unspecified. Discovery starts with no rows.
beginBranchWidths	.block
	move.l a0, BranchOwner
	move.l BranchCursor, BranchWidths+memory.Block.Used
	clr.l BranchCursor
	rts
	.bend  ; beginBranchWidths

; Retire the layout-owned width rows. Preserves all registers, CCR unspecified.
releaseBranchWidths	.block
	move.l a0, -(sp)
	lea BranchWidths, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l BranchCursor
	clr.l BranchOwner
	movea.l (sp)+, a0
	rts
	.bend  ; releaseBranchWidths

	.priv
; A checked branch with a higher-ranked form is a substitution for
; a relocatable address. Use the wider form during discovery, in flat
; output, for scalar values, and for unresolved or cross-section names.
; A2=assembly context. D0/CCR=0 on proof. Other registers preserved.
BRANCH_SUBSTITUTION = 2
branchEligibility	.block
	tst.w package.Context.Relocatable(a2)
	beq.w bad
	move.w package.Context.CurrentSection(a2), d0
	beq.w bad
	cmp.w ScalarTarget, d0
	bne.w bad
	cmpi.l #references.NO_BASE, ScalarOriginalIdentity
	beq.w bad
	move.w #BRANCH_SUBSTITUTION, CheckedBranch
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; branchEligibility

; D3=projected branch target, decoded from the little-endian VM input.
; Other registers preserved, CCR unspecified.
branchTarget	.block
	move.l Records+ReplayInput.Target+encoding.ScalarInput.Value, d3
	ror.w #8, d3
	swap d3
	ror.w #8, d3
	rts
	.bend  ; branchTarget

; Same ABI as encoding.semantic, with A2=assembly context, A5=selected row.
; Retain only exact labels. No assumptions about constants, addends, or
; projected values that lost their original identity. Final width is strict.
sizedBranch	.block
	cmpi.w #package.PROGRAM_BRANCH, d2
	bne.w bad
	cmpa.l BranchOwner, a2
	bne.w ordinary
	movem.l d1-d4/a0-a4, -(sp)
	movea.l OperandStart, a0
	movea.l OperandEnd, a1
	bsr.w exactTarget
	tst.l d0
	bne.w skip
	cmp.l package.Context.Count(a2), d1
	bhs.w skip
	move.l BranchCursor, d2
	move.l d2, d0
	addi.l #BRANCH_WIDTH_BYTES, d0
	bcs.w failed
	move.l d0, d4
	lea BranchWidths, a0
	jsr memory.reserve
	bne.w failed
	move.l d4, BranchCursor
	movea.l memory.Block.Pointer(a0), a3
	adda.l d2, a3
	move.l BranchWidth.Operand(a3), d3
	move.l OperandStart, BranchWidth.Operand(a3)
	moveq #0, d0
	cmp.l memory.Block.Used(a0), d2
	blo.w previous
	move.l d4, memory.Block.Used(a0)
	bra.w bind
previous
	cmp.l OperandStart, d3
	bne.w bind
	cmp.w BranchWidth.Target(a3), d1
	bne.w bind
	move.w Attempt.Detail+package.Detail.Program(a5), d3
	cmp.w BranchWidth.Program(a3), d3
	bne.w bind
	move.w package.Context.CurrentSection(a2), d3
	cmp.w BranchWidth.Section(a3), d3
	bne.w bind
	cmpi.l #references.NO_BASE, ScalarOriginalIdentity
	beq.w bind
	move.w BranchWidth.Bytes(a3), d0
	cmpi.w #BRANCH_SUBSTITUTION, CheckedBranch
	beq.w substitution
	; A previous width can move the target itself. Earlier instructions
	; can also move this branch. For a retained forward label, compare
	; both addresses in the same completed layout until strict emission.
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bind
	tst.w UnstableZero
	beq.w bind
	tst.w Unresolved
	bne.w bind
	tst.w package.Context.Relocatable(a2)
	beq.w automatic  ; flat ScalarTarget is a symbol ID, not a section
	move.w package.Context.CurrentSection(a2), d3
	cmp.w ScalarTarget, d3
	bne.w bind
automatic
	cmpi.l #encoding.REQUEST_AUTO, Records+ReplayInput.Candidate+encoding.ScalarInput.Value
	bne.w bind
	move.l BranchWidth.Position(a3), d4
	cmpi.l #-1, d4
	beq.w bind
	cmp.l package.Context.Pc(a2), d4
	beq.w bind
	bsr.w branchTarget
	cmp.l d4, d3
	bls.w bind
	cmp.l package.Context.Pc(a2), d3
	bls.w bind
	; Only the branch VM's scratch context changes. Section advancement
	; and all other instructions use the current pass's actual position.
	move.l d4, encoding.Context.Pc(a6)
	bra.w bind
substitution
	; Test substitutions against current layout, except at the immediate
	; successor where shrinking can move the target to a reserved offset.
	bsr.w branchTarget
	sub.l package.Context.Pc(a2), d3
	cmp.l d0, d3
	beq.w bind
	moveq #0, d0
bind
	move.l #-1, BranchWidth.Position(a3)  ; no position from a failed candidate
	move.w d1, BranchWidth.Target(a3)
	move.w Attempt.Detail+package.Detail.Program(a5), BranchWidth.Program(a3)
	move.w package.Context.CurrentSection(a2), BranchWidth.Section(a3)
	movea.l a3, a4
	movem.l (sp)+, d1-d4/a0-a3
	; Original A4 is still on the stack. The VM preserves the row pointer.
	move.w d0, -(sp)
	cmpi.w #BRANCH_SUBSTITUTION, CheckedBranch
	bne.w execute
	; A proven section address can be tested now. An unresolved
	; placeholder has no proof and must yield to the wider candidate.
	clr.b encoding.Context.TargetEpochUnstable(a6)
execute
	jsr encoding.layoutBranch
	move.l package.Context.Pc(a2), encoding.Context.Pc(a6)
	tst.l d0
	bne.w done
	cmpi.w #BRANCH_SUBSTITUTION, CheckedBranch
	bne.w selected
	cmpi.w #encoding.POSITION_PROOF_SINGLE, encoding.Context.Result+encoding.Result.PositionProofCount(a6)
	bne.w refused
selected
	cmpi.w #2, package.Context.Pass(a2)
	bne.w retain
	tst.w (sp)
	beq.w done
	cmp.w (sp), d1
	beq.w done
refused
	moveq #1, d0
	bra.w done
retain
	move.l package.Context.Pc(a2), BranchWidth.Position(a4)
	move.w d1, BranchWidth.Bytes(a4)
done
	addq.l #2, sp
	movea.l (sp)+, a4
	rts
skip
	movem.l (sp)+, d1-d4/a0-a4
ordinary
	cmpi.w #BRANCH_SUBSTITUTION, CheckedBranch
	beq.w bad
	jmp encoding.semantic
failed
	movem.l (sp)+, d1-d4/a0-a4
bad
	moveq #1, d0
	rts
	.bend  ; sizedBranch
