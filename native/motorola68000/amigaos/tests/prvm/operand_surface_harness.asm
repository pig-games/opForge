; Operand surface ABI, budget, malformed-input and atomic adapter controls.
; @opforge-owner: opforge.tests.prvm.operand_surface_harness
	.module opforge.tests.prvm.operand_surface_harness
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.operand_surface as service
	.use opforge.assembler.prepare.operand_surface as adapter
	.use opforge.packages.format as package
	.priv
	.section code, kind=code
	.pub
; D0/CCR=0 iff component controls pass; all other registers preserved.
; Mutable fixtures are private to this harness. No CPU/mnemonic spelling is used.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #30, d7
	bsr.w baseline
	bsr.w invoke
	bne.w failed
	cmpi.l #1, d1
	bne.w failed
	tst.l d2
	bne.w failed
	cmpi.l #abi.PRVM_RESULT_RECORD_SIZE, d3
	bne.w failed
	cmpi.w #abi.PRVM_RESULT_OPERAND_SURFACE, Result
	bne.w failed
	cmpi.w #abi.PRVM_OPERAND_SURFACE_DOTTED_CALLEE, Result+2
	bne.w failed
	tst.l Result+4
	bne.w failed
	cmpi.l #3, Result+8
	bne.w failed
	cmpi.l #13, Result+12
	bne.w failed
	cmpi.l #22, Result+16
	bne.w failed
	cmpi.l #7, Result+20
	bne.w failed
	cmpi.l #1, Result+24
	bne.w failed
	tst.l Result+28
	bne.w failed
	moveq #31, d7
	; 1 initialization + 1 row + 3 facets + 3 scan + 1 publish.
	move.l #8, abi.PRVM_FRAME_STEP_BUDGET(a4)
	moveq #abi.PRVM_STATUS_BUDGET_EXCEEDED, d5
	bsr.w rejection
	bne.w failed
	moveq #32, d7
	move.l #9, abi.PRVM_FRAME_STEP_BUDGET(a4)
	bsr.w invoke
	bne.w failed
	moveq #33, d7
	; Exact capacity succeeds, short capacity cannot publish partial output.
	move.l #31, abi.PRVM_FRAME_RESULT_CAPACITY(a4)
	moveq #abi.PRVM_STATUS_OUTPUT_OVERFLOW, d5
	bsr.w rejection
	bne.w failed
	moveq #34, d7
	move.l #32, abi.PRVM_FRAME_RESULT_CAPACITY(a4)
	move.l #100, abi.PRVM_FRAME_STEP_BUDGET(a4)
	move.l #1, abi.PRVM_FRAME_FLAGS(a4)
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
	bsr.w rejection
	bne.w failed
	moveq #35, d7
	clr.l abi.PRVM_FRAME_FLAGS(a4)
	movea.l a4, a0
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE-1, d0
	jsr service.run
	cmpi.l #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	bne.w failed
	moveq #36, d7
	; Invalid span addresses borrowed source, and no context still validates it.
	move.w #2, abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4)
	move.l #13, Facets+abi.TokenRecord.SourceEnd
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d5
	bsr.w rejection
	bne.w failed
	cmpi.l #13, d2
	bne.w failed
	moveq #37, d7
	move.l #17, Facets+abi.TokenRecord.SourceEnd
	bsr.w invoke
	bne.w failed
	tst.l d1
	bne.w failed
	moveq #38, d7
	move.w #1, abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4)
	move.w #abi.PRVM_TOKEN_KIND_COLON, Facets+2*abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	bsr.w rejection
	bne.w failed
	cmpi.l #18, d2
	bne.w failed
	move.w #abi.PRVM_TOKEN_KIND_IDENTIFIER, Facets+2*abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	moveq #39, d7
	move.w #abi.PRVM_TOKEN_KIND_COMMA, Facets+abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	bsr.w rejection
	bne.w failed
	cmpi.l #17, d2
	bne.w failed
	move.w #abi.PRVM_TOKEN_KIND_COLON, Facets+abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	moveq #40, d7
	move.b #1, Plan+service.Plan.Reserved
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d5
	bsr.w rejection
	bne.w failed
	cmpi.l #1, d2
	bne.w failed
	clr.b Plan+service.Plan.Reserved
	moveq #41, d7
	move.b #1, Plan+service.PLAN_HEADER_BYTES+service.Row.Qualifier
	bsr.w rejection
	bne.w failed
	cmpi.l #11, d2
	bne.w failed
	clr.b Plan+service.PLAN_HEADER_BYTES+service.Row.Qualifier
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d5
	move.w #2, abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4)
	moveq #42, d7
	; Grouping is opaque to an unmatched context; matched malformed groups fail.
	move.w #abi.PRVM_TOKEN_KIND_OPEN_BRACE, Facets+abi.TokenRecord.Kind
	bsr.w invoke
	bne.w failed
	move.w #1, abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4)
	bsr.w rejection
	bne.w failed
	cmpi.l #22, d2
	bne.w failed
	move.w #abi.PRVM_TOKEN_KIND_IDENTIFIER, Facets+abi.TokenRecord.Kind
	moveq #43, d7
	; Full-plan overlap is rejected before matching or output publication.
	lea Overlap, a0
	move.l #22, d0
	jsr service.validateProgram
	cmpi.l #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	bne.w failed
	moveq #44, d7
	; Only a complete plan can prove absence. A short length must keep
	; the full request path, even for an unrelated mnemonic.
	lea Plan, a0
	moveq #2, d1
	moveq #PlanEnd-Plan-1, d0
	jsr service.mayMatch
	beq.w failed
	lea Plan, a0
	moveq #PlanEnd-Plan, d0
	jsr service.mayMatch
	bne.w failed
	lea Plan, a0
	moveq #1, d1
	moveq #PlanEnd-Plan, d0
	jsr service.mayMatch
	beq.w failed
	bsr.w adapterControls
	bne.w failed
	bsr.w directionalControls
	bne.w failed
	moveq #0, d0
	bra.w done
failed
	move.l d7, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.priv
baseline	.block
	lea Request, a4
	movea.l a4, a0
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE/2-1, d0
clear
	clr.w (a0)+
	dbra d0, clear
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a4)
	move.w #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a4)
	move.w #abi.PRVM_ENTRY_KIND_OPERAND_SURFACE, abi.PRVM_FRAME_ENTRY_KIND(a4)
	move.l #Record, abi.PRVM_FRAME_SOURCE_PTR(a4)
	move.l #22, abi.PRVM_FRAME_SOURCE_LEN(a4)
	move.l #Facets, abi.PRVM_FRAME_TOKEN_PTR(a4)
	move.l #3, abi.PRVM_FRAME_TOKEN_COUNT(a4)
	move.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	move.l #Plan, abi.PRVM_FRAME_PROGRAM_PTR(a4)
	move.l #PlanEnd-Plan, abi.PRVM_FRAME_PROGRAM_LEN(a4)
	move.l #Result, abi.PRVM_FRAME_RESULT_PTR(a4)
	move.l #32, abi.PRVM_FRAME_RESULT_CAPACITY(a4)
	move.l #100, abi.PRVM_FRAME_STEP_BUDGET(a4)
	move.w #1, abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4)
	move.b #1, abi.PRVM_OPERAND_SURFACE_FRAME_OPERAND(a4)
	rts
	.bend  ; baseline
invoke	.block
	movea.l a4, a0
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, d0
	jsr service.run
	rts
	.bend  ; invoke
; D5=expected error. Seed a sentinel and verify failure leaves all output intact.
; D0/CCR=zero pass,D2 retains service error offset for caller checks.
rejection	.block
	lea Result, a0
	moveq #7, d0
seed
	move.l #$a5a5a5a5, (a0)+
	dbra d0, seed
	bsr.w invoke
	cmp.l d5, d0
	bne.w failed
	tst.l d1
	bne.w failed
	tst.l d3
	bne.w failed
	lea Result, a0
	moveq #7, d0
check
	cmpi.l #$a5a5a5a5, (a0)+
	bne.w failed
	dbra d0, check
	moveq #0, d0
	rts
failed
	moveq #1, d0
	rts
	.bend  ; rejection
adapterControls	.block
	moveq #60, d7
	lea Package, a1
	move.l #Plan-Package, package.Header.OperandSourcePlan(a1)
	move.l #PlanEnd-Plan, package.Header.OperandSourceBytes(a1)
	bsr.w resetRecord
	lea MutableRecord, a0
	lea Package, a1
	moveq #28, d0
	jsr adapter.line
	beq.w failed
	lea Record, a0
	lea MutableRecord, a1
	moveq #21, d0
unchanged
	cmpm.b (a0)+, (a1)+
	bne.w failed
	dbra d0, unchanged
	moveq #61, d7
	; Exact aggregate capacity: one dotted call adds seven bytes.
	lea MutableRecord, a0
	lea Package, a1
	moveq #29, d0
	jsr adapter.line
	bne.w failed
	lea Expected, a0
	lea MutableRecord, a1
	moveq #28, d0
expectedByte
	cmpm.b (a0)+, (a1)+
	bne.w failed
	dbra d0, expectedByte
	moveq #62, d7
	; No context leaves even opaque payload punctuation unchanged.
	bsr.w resetRecord
	move.b #2, MutableRecord+6
	lea MutableRecord, a0
	lea Package, a1
	moveq #22, d0
	jsr adapter.line
	bne.w failed
	cmpi.b #21, MutableRecord
	bne.w failed
	cmpi.b #abi.PRVM_TOKEN_KIND_COLON, MutableRecord+17
	bne.w failed
	moveq #63, d7
	; A visitor still sees both original operands when the plan has no row.
	lea ordinaryVisitor, a2
	lea Visits, a3
	clr.l (a3)
	moveq #22, d0
	jsr adapter.lineWithVisitor
	bne.w failed
	cmpi.l #2, (a3)
	bne.w failed
	moveq #64, d7
	; An unrelated mnemonic still rejects truncated names, unbalanced groups
	; and empty operands, without publishing any rewrite.
	move.b #20, MutableRecord
	moveq #22, d0
	jsr adapter.line
	cmpi.l #2, d0
	bne.w failed
	move.b #21, MutableRecord
	move.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, MutableRecord+17
	moveq #22, d0
	jsr adapter.line
	cmpi.l #2, d0
	bne.w failed
	move.b #abi.PRVM_TOKEN_KIND_COLON, MutableRecord+17
	move.b #abi.PRVM_TOKEN_KIND_COMMA, MutableRecord+8
	moveq #22, d0
	jsr adapter.line
	cmpi.l #2, d0
	bne.w failed
	cmpi.b #21, MutableRecord
	bne.w failed
	moveq #0, d0
	rts
failed
	moveq #1, d0
	rts
	.bend  ; adapterControls

directionalControls	.block
	moveq #70, d7
	bsr.w baseline
	move.b #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, Plan+service.PLAN_HEADER_BYTES+service.Row.Separator
	move.l #2, abi.PRVM_FRAME_TOKEN_COUNT(a4)
	move.w #abi.PRVM_OPERAND_SURFACE_SHIFT_RIGHT, Facets+abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	bsr.w invoke
	bne.w failed
	cmpi.l #1, d1
	bne.w failed
	cmpi.w #abi.PRVM_OPERAND_SURFACE_DOTTED_CALLEE+abi.PRVM_OPERAND_SURFACE_DIRECTION_RESULT, Result+2
	bne.w failed
	cmpi.l #2, Result+8
	bne.w failed
	cmpi.l #1, Result+24
	bne.w failed
	cmpi.l #-1, Result+28
	bne.w failed
	moveq #71, d7
	move.w #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, Facets+abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	bsr.w invoke
	bne.w failed
	cmpi.l #1, Result+28
	bne.w failed
	moveq #72, d7
	move.l #1, abi.PRVM_FRAME_TOKEN_COUNT(a4)
	bsr.w invoke
	bne.w failed
	cmpi.l #1, Result+24
	bne.w failed
	tst.l Result+28
	bne.w failed
	moveq #73, d7
	move.l #3, abi.PRVM_FRAME_TOKEN_COUNT(a4)
	move.w #abi.PRVM_OPERAND_SURFACE_SHIFT_RIGHT, Facets+2*abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d5
	bsr.w rejection
	bne.w failed
	moveq #74, d7
	lea ShiftRecord, a0
	lea MutableRecord, a1
	moveq #ShiftEnd-ShiftRecord-1, d0
copy
	move.b (a0)+, (a1)+
	dbra d0, copy
	lea MutableRecord, a0
	lea Package, a1
	move.l #256, d0
	jsr adapter.line
	bne.w failed
	lea MutableRecord, a0
	lea ShiftExpected, a1
	moveq #ShiftExpectedEnd-ShiftExpected-1, d0
compare
	cmpm.b (a0)+, (a1)+
	bne.w failed
	dbra d0, compare
	moveq #0, d0
	bra.w restore
failed
	moveq #1, d0
restore
	move.b #abi.PRVM_TOKEN_KIND_COLON, Plan+service.PLAN_HEADER_BYTES+service.Row.Separator
	move.w #abi.PRVM_TOKEN_KIND_COLON, Facets+abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	move.w #abi.PRVM_TOKEN_KIND_IDENTIFIER, Facets+2*abi.PRVM_TOKEN_RECORD_SIZE+abi.TokenRecord.Kind
	tst.l d0
	rts
	.bend  ; directionalControls

; D0=ordinal, D1=separator, A2=descriptor, A3=visit counter. D0/CCR=status.
ordinaryVisitor	.block
	cmp.l (a3), d0
	bne.w bad
	cmpi.l #-1, d1
	bne.w bad
	cmpa.w #0, a2
	bne.w bad
	addq.l #1, (a3)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; ordinaryVisitor
resetRecord	.block
	lea Record, a0
	lea MutableRecord, a1
	moveq #21, d0
copy
	move.b (a0)+, (a1)+
	dbra d0, copy
	rts
	.bend  ; resetRecord
	.endsection
	.section data, kind=data
	.align 2
Package
	.for package.HEADER_BYTES
	.byte 0
	.endfor
Plan	.byte abi.PRVM_OP_OPERAND_SURFACE, 0
	.word 1
	.word 1
	.byte 0, 1
	.word 7
	.byte abi.PRVM_TOKEN_KIND_COLON, abi.PRVM_OPERAND_SURFACE_ANY_QUALIFIER+abi.PRVM_OPERAND_SURFACE_DOTTED_CALLEE
	.byte abi.OP_PUBLISH, abi.OP_END
PlanEnd
Overlap	.byte abi.PRVM_OP_OPERAND_SURFACE, 0
	.word 2
	.for 2
	.word 1
	.byte 0, 1
	.word 7
	.byte abi.PRVM_TOKEN_KIND_COLON, abi.PRVM_OPERAND_SURFACE_ANY_QUALIFIER
	.endfor
	.byte abi.OP_PUBLISH, abi.OP_END
Record	.byte 21, 1, 0, 1, 0, 0, 1, 0, 0, 0, 2, 0, 4, 0, 0, 3, 0, 5, 0, 0, 4, 0
Expected	.byte 28, 1, 0, 1, 0, 0, 1, 0, 0, 0, 2, 0, 4, 7, 0, 0, 7, 0, 14, 0, 0, 3, 0, 4, 0, 0, 4, 0, 15
ShiftRecord	.byte 17, 1, 0, 1, 0, 0, 1, 0, 0, 0, 2, 0, 4, 0, 0, 3, 0, abi.PRVM_OPERAND_SURFACE_SHIFT_RIGHT
ShiftEnd
ShiftExpected	.byte 29, 1, 0, 1, 0, 0, 1, 0, 0, 0, 2, 0, 4, 7, 0, 0, 7, 0, 14, 0, 0, 3, 0, 4, 2, $ff, $ff, $ff, $ff, 15
ShiftExpectedEnd
	.align 2
Facets
	.word 0, 0
	.long 13, 17, 0, 0
	.word abi.PRVM_TOKEN_KIND_COLON, 0
	.long 17, 18, 0, 0
	.word 0, 0
	.long 18, 22, 0, 0
	.endsection
	.section bss, kind=bss
Request	.res byte, abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE
Result	.res byte, abi.PRVM_RESULT_RECORD_SIZE
MutableRecord	.res byte, 256
Visits	.res long, 1
	.endsection
	.endmodule
