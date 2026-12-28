; Package-owned outer-separated operand-call recognition over lexical facets.
; @opforge-owner: opforge.vm.prvm.operand_surface
	.module opforge.vm.prvm.operand_surface
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.request as request
	.include "../../debug/telemetry_macros.i"
	.pub
Plan	.struct
Opcode	.byte ?
Reserved	.byte ?
Count	.word ?
	.endstruct
PLAN_HEADER_BYTES = Plan.Count+2
Row	.struct
Mnemonic	.word ?
Qualifier	.byte ?
Operand	.byte ?
Callee	.word ?
Separator	.byte ?
Flags	.byte ?
	.endstruct
	.priv
Work	.struct
Budget	.long ?
Selected	.long ?
Count	.long ?
Separator	.long ?
Direction	.long ?
Depth	.long ?
PreviousEnd	.long ?
Closers	.res abi.PRVM_OPERAND_SURFACE_MAX_TOKENS
	.endstruct
WORK_BYTES = Work.Closers+abi.PRVM_OPERAND_SURFACE_MAX_TOKENS
	.section code, kind=code
	.pub
; A0=validated immutable plan, D0=bytes, D1.w=mnemonic. D0/CCR=0 only when
; no row can select this mnemonic. A possible match or uncertain bounds
; require the full service. Clobbers D2-D3/A0. No operand grammar is applied.
mayMatch	.block
	cmpi.l #abi.PRVM_OPERAND_SURFACE_PLAN_BASE_SIZE, d0
	blo.w possible
	moveq #0, d2
	move.w Plan.Count(a0), d2
	cmpi.w #abi.PRVM_OPERAND_SURFACE_MAX_ROWS, d2
	bhi.w possible
	move.w d2, d3
	mulu.w #abi.PRVM_OPERAND_SURFACE_ROW_SIZE, d3
	addq.l #abi.PRVM_OPERAND_SURFACE_PLAN_BASE_SIZE, d3
	cmp.l d0, d3
	bne.w possible
	adda.w #PLAN_HEADER_BYTES, a0
	bra.w next
row
	cmp.w Row.Mnemonic(a0), d1
	beq.w possible
	adda.w #abi.PRVM_OPERAND_SURFACE_ROW_SIZE, a0
next
	dbra d2, row
	moveq #0, d0
	rts
possible
	moveq #1, d0
	rts
	.bend  ; mayMatch

; A0=bounded plan,D0=bytes. D0=status/CCR; all other registers preserved.
; Reuse the complete service validation with an empty facet domain; no result
; buffer is needed and package validation remains the owner of dictionary bounds.
validateProgram	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, sp
	movea.l sp, a1
	movea.l a1, a2
	move.l d0, d2
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE/2-1, d1
clear
	clr.w (a2)+
	dbra d1, clear
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a1)
	move.w #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a1)
	move.w #abi.PRVM_ENTRY_KIND_OPERAND_SURFACE, abi.PRVM_FRAME_ENTRY_KIND(a1)
	move.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a1)
	move.l a0, abi.PRVM_FRAME_PROGRAM_PTR(a1)
	move.l d2, abi.PRVM_FRAME_PROGRAM_LEN(a1)
	move.l #2048, abi.PRVM_FRAME_STEP_BUDGET(a1)
	movea.l a1, a0
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, d0
	bsr.w run
	adda.w #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, sp
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; validateProgram

; A0=START request,D0=available bytes. D0=status,D1=count,D2=error offset,
; D3=used result bytes. Clobbers A0-A2/CCR; preserves D4-D7/A3-A6.
; No result bytes are written before complete plan/facet/structure validation.
run	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d4-d7/a3-a6, -(sp)
	suba.w #WORK_BYTES, sp
	movea.l sp, a3
	movea.l a0, a4
	moveq #0, d2
	moveq #0, d3
	cmpi.l #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, d0
	blo.w argument
	move.l a4, d1
	beq.w argument
	btst #0, d1
	bne.w argument
	addi.l #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, d1
	bcs.w argument
	moveq #abi.PRVM_ENTRY_KIND_OPERAND_SURFACE, d1
	jsr request.start
	bne.w failed
	cmpi.w #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a4)
	bne.w argument
	cmpi.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	bne.w argument
	tst.w abi.PRVM_FRAME_TOKEN_PADDING(a4)
	bne.w argument
	lea abi.PRVM_FRAME_LEXEME_PTR(a4), a0
	moveq #1, d1
lexemeZero
	tst.l (a0)+
	bne.w argument
	dbra d1, lexemeZero
	lea abi.PRVM_FRAME_RESUME_PTR(a4), a0
	moveq #5, d1
channelsZero
	tst.l (a0)+
	bne.w argument
	dbra d1, channelsZero
	lea abi.PRVM_FRAME_FLAGS(a4), a0
	moveq #2, d1
reservedZero
	tst.l (a0)+
	bne.w argument
	dbra d1, reservedZero
	tst.l abi.PRVM_OPERAND_SURFACE_FRAME_RESERVED(a4)
	bne.w argument
	cmpi.b #2, abi.PRVM_OPERAND_SURFACE_FRAME_OPERAND(a4)
	bhi.w argument
	cmpi.l #abi.PRVM_OPERAND_SURFACE_MAX_TOKENS, abi.PRVM_FRAME_TOKEN_COUNT(a4)
	bhi.w argument
	move.l abi.PRVM_FRAME_STEP_BUDGET(a4), Work.Budget(a3)
	bmi.w argument
	bsr.w tick
	bne.w failed
	movea.l abi.PRVM_FRAME_PROGRAM_PTR(a4), a5
	move.l abi.PRVM_FRAME_PROGRAM_LEN(a4), d0
	cmpi.l #abi.PRVM_OPERAND_SURFACE_PLAN_BASE_SIZE, d0
	blo.w program
	movea.l a5, a0
	bsr.w extent
	bne.w argument
	move.l a5, d0
	btst #0, d0
	bne.w argument
	cmpi.b #abi.PRVM_OP_OPERAND_SURFACE, Plan.Opcode(a5)
	bne.w program
	moveq #1, d2
	tst.b Plan.Reserved(a5)
	bne.w program
	moveq #2, d2
	moveq #0, d7
	move.w Plan.Count(a5), d7
	cmpi.l #abi.PRVM_OPERAND_SURFACE_MAX_ROWS, d7
	bhi.w program
	move.l d7, d0
	lsl.l #3, d0
	addq.l #abi.PRVM_OPERAND_SURFACE_PLAN_BASE_SIZE, d0
	cmp.l abi.PRVM_FRAME_PROGRAM_LEN(a4), d0
	bne.w program
	move.l d0, d2
	subq.l #2, d2
	lea -2(a5, d0.l), a0
	cmpi.b #abi.OP_PUBLISH, (a0)+
	bne.w program
	tst.b (a0)
	bne.w program
	clr.l Work.Selected(a3)
	lea PLAN_HEADER_BYTES(a5), a6
	moveq #0, d6
row
	cmp.l d7, d6
	bhs.w chargeRows
	move.l a6, d2
	sub.l a5, d2
	addq.l #3, d2
	cmpi.b #2, Row.Operand(a6)
	bhi.w program
	addq.l #3, d2
	cmpi.b #abi.PRVM_TOKEN_KIND_COLON, Row.Separator(a6)
	beq.w separatorValid
	cmpi.b #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, Row.Separator(a6)
	bne.w program
separatorValid
	addq.l #1, d2
	move.b Row.Flags(a6), d0
	andi.b #$fc, d0
	bne.w program
	btst #0, Row.Flags(a6)
	beq.w overlapStart
	tst.b Row.Qualifier(a6)
	bne.w program
overlapStart
	move.l a6, d2
	sub.l a5, d2
	lea PLAN_HEADER_BYTES(a5), a0
	moveq #0, d5
overlap
	cmp.l d6, d5
	bhs.w select
	move.w Row.Mnemonic(a0), d0
	cmp.w Row.Mnemonic(a6), d0
	bne.w nextPrevious
	move.b Row.Operand(a0), d0
	cmp.b Row.Operand(a6), d0
	bne.w nextPrevious
	btst #0, Row.Flags(a0)
	bne.w program
	btst #0, Row.Flags(a6)
	bne.w program
	move.b Row.Qualifier(a0), d0
	cmp.b Row.Qualifier(a6), d0
	beq.w program
nextPrevious
	addq.l #abi.PRVM_OPERAND_SURFACE_ROW_SIZE, a0
	addq.l #1, d5
	bra.w overlap
select
	move.w abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4), d0
	cmp.w Row.Mnemonic(a6), d0
	bne.w nextRow
	move.b abi.PRVM_OPERAND_SURFACE_FRAME_OPERAND(a4), d0
	cmp.b Row.Operand(a6), d0
	bne.w nextRow
	btst #0, Row.Flags(a6)
	bne.w selected
	move.b abi.PRVM_OPERAND_SURFACE_FRAME_QUALIFIER(a4), d0
	cmp.b Row.Qualifier(a6), d0
	bne.w nextRow
selected
	move.l a6, Work.Selected(a3)
nextRow
	addq.l #abi.PRVM_OPERAND_SURFACE_ROW_SIZE, a6
	addq.l #1, d6
	bra.w row
chargeRows
	moveq #0, d6
chargeRow
	cmp.l d7, d6
	bhs.w facets
	bsr.w tick
	bne.w failed
	addq.l #1, d6
	bra.w chargeRow
facets
	moveq #0, d2
	movea.l abi.PRVM_FRAME_SOURCE_PTR(a4), a0
	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d0
	bsr.w extent
	bne.w argument
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a0
	move.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d0
	bsr.w extent
	bne.w argument
	move.l abi.PRVM_FRAME_TOKEN_COUNT(a4), d7
	cmpi.l #abi.PRVM_OPERAND_SURFACE_MAX_TOKENS, d7
	bhi.w argument
	movea.l abi.PRVM_FRAME_TOKEN_PTR(a4), a6
	move.l a6, d0
	btst #0, d0
	bne.w argument
	move.l d7, d0
	mulu.w #abi.PRVM_TOKEN_RECORD_SIZE, d0
	movea.l a6, a0
	bsr.w extent
	bne.w argument
	clr.l Work.PreviousEnd(a3)
	moveq #0, d6
facet
	cmp.l d7, d6
	bhs.w scanStart
	move.l abi.TokenRecord.SourceStart(a6), d2
	cmpi.w #40, abi.TokenRecord.Kind(a6)
	bhi.w token
	tst.w abi.TokenRecord.NumericStatus(a6)
	bne.w token
	tst.l abi.TokenRecord.LexemeOffset(a6)
	bne.w token
	tst.l abi.TokenRecord.LexemeBytes(a6)
	bne.w token
	cmp.l Work.PreviousEnd(a3), d2
	blo.w token
	move.l abi.TokenRecord.SourceEnd(a6), d0
	cmp.l d2, d0
	bls.w token
	cmp.l abi.PRVM_FRAME_SOURCE_LEN(a4), d0
	bhi.w token
	move.l d0, Work.PreviousEnd(a3)
	bsr.w tick
	bne.w failed
	adda.w #abi.PRVM_TOKEN_RECORD_SIZE, a6
	addq.l #1, d6
	bra.w facet
scanStart
	moveq #0, d2
	tst.l Work.Selected(a3)
	beq.w absent
	movea.l abi.PRVM_FRAME_TOKEN_PTR(a4), a6
	clr.l Work.Depth(a3)
	move.l #-1, Work.Separator(a3)
	clr.l Work.Direction(a3)
	moveq #0, d6
scan
	cmp.l d7, d6
	bhs.w scanEnd
	bsr.w tick
	bne.w failed
	move.l abi.TokenRecord.SourceStart(a6), d2
	move.w abi.TokenRecord.Kind(a6), d0
	cmpi.w #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, d0
	blo.w punctuation
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d0
	bhi.w postfix
	btst #0, d0
	bne.w close
	addq.w #1, d0
	move.l Work.Depth(a3), d1
	move.b d0, Work.Closers(a3, d1.l)
	addq.l #1, Work.Depth(a3)
	bra.w advance
close
	move.l Work.Depth(a3), d1
	beq.w token
	subq.l #1, d1
	cmp.b Work.Closers(a3, d1.l), d0
	bne.w token
	move.l d1, Work.Depth(a3)
	bra.w advance
punctuation
	tst.l Work.Depth(a3)
	bne.w advance
	cmpi.w #abi.PRVM_TOKEN_KIND_COMMA, d0
	beq.w token
	movea.l Work.Selected(a3), a0
	moveq #0, d1
	move.b Row.Separator(a0), d1
	cmp.w d1, d0
	bne.w advance
	tst.l Work.Separator(a3)
	bpl.w token
	tst.l d6
	beq.w token
	move.l d6, d0
	addq.l #1, d0
	cmp.l d7, d0
	bhs.w token
	move.l d6, Work.Separator(a3)
	bra.w advance
postfix
	tst.l Work.Depth(a3)
	bne.w advance
	movea.l Work.Selected(a3), a0
	cmpi.b #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, Row.Separator(a0)
	bne.w advance
	cmpi.w #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, d0
	beq.w left
	cmpi.w #abi.PRVM_OPERAND_SURFACE_SHIFT_RIGHT, d0
	bne.w advance
	moveq #-1, d1
	bra.w direction
left
	moveq #1, d1
direction
	tst.l d6
	beq.w token
	move.l d6, d0
	addq.l #1, d0
	cmp.l d7, d0
	bne.w token
	move.l d6, Work.Separator(a3)
	move.l d1, Work.Direction(a3)
advance
	adda.w #abi.PRVM_TOKEN_RECORD_SIZE, a6
	addq.l #1, d6
	bra.w scan
scanEnd
	move.l Work.PreviousEnd(a3), d2
	tst.l Work.Depth(a3)
	bne.w token
	moveq #0, d2
	movea.l Work.Selected(a3), a0
	cmpi.b #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, Row.Separator(a0)
	bne.w ordinaryEnd
	tst.l d7
	beq.w absent
	tst.l Work.Separator(a3)
	bpl.w capacityCheck
	move.l d7, Work.Separator(a3)
	bra.w capacityCheck
ordinaryEnd
	tst.l Work.Separator(a3)
	bmi.w absent
capacityCheck
	cmpi.l #abi.PRVM_RESULT_RECORD_SIZE, abi.PRVM_FRAME_RESULT_CAPACITY(a4)
	blo.w capacity
	bsr.w tick
	bne.w failed
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a0
	move.l a0, d0
	btst #0, d0
	bne.w argument
	movea.l Work.Selected(a3), a1
	move.w #abi.PRVM_RESULT_OPERAND_SURFACE, (a0)+
	moveq #0, d0
	move.b Row.Flags(a1), d0
	andi.w #abi.PRVM_OPERAND_SURFACE_DOTTED_CALLEE, d0
	cmpi.b #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, Row.Separator(a1)
	bne.w flagsReady
	ori.w #abi.PRVM_OPERAND_SURFACE_DIRECTION_RESULT, d0
flagsReady
	move.w d0, (a0)+
	clr.l (a0)+
	move.l d7, (a0)+
	movea.l abi.PRVM_FRAME_TOKEN_PTR(a4), a2
	move.l abi.TokenRecord.SourceStart(a2), (a0)+
	move.l abi.TokenRecord.SourceEnd-abi.PRVM_TOKEN_RECORD_SIZE(a6), (a0)+
	moveq #0, d0
	move.w Row.Callee(a1), d0
	move.l d0, (a0)+
	move.l Work.Separator(a3), (a0)+
	move.l Work.Direction(a3), (a0)+
	moveq #1, d1
	moveq #abi.PRVM_RESULT_RECORD_SIZE, d3
	moveq #abi.PRVM_STATUS_OK, d0
	bra.w done
absent
	moveq #abi.PRVM_STATUS_OK, d0
	bra.w failed
argument
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	bra.w zeroOffset
program
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	bra.w failed
token
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	bra.w failed
capacity
	moveq #abi.PRVM_STATUS_OUTPUT_OVERFLOW, d0
zeroOffset
	moveq #0, d2
failed
	moveq #0, d1
	moveq #0, d3
	cmpi.l #abi.PRVM_STATUS_BUDGET_EXCEEDED, d0
	bne.w done
	moveq #0, d2
done
	.TELEMETRY_VM_LEAVE
	adda.w #WORK_BYTES, sp
	tst.l d0
	movem.l (sp)+, d4-d7/a3-a6
	rts
	.bend  ; run
	.priv
; Charge one step. No other register changes; CCR reflects status.
tick	.block
	tst.l Work.Budget(a3)
	beq.w exhausted
	subq.l #1, Work.Budget(a3)
	moveq #abi.PRVM_STATUS_OK, d0
	rts
exhausted
	moveq #abi.PRVM_STATUS_BUDGET_EXCEEDED, d0
	rts
	.bend  ; tick
; A0/D0=borrowed extent. Empty null spans allowed; nonempty spans must not wrap.
; D0=status/CCR,D1 scratch. A0 kept.
extent	.block
	tst.l d0
	beq.w ok
	move.l a0, d1
	beq.w invalid
	add.l d0, d1
	bcs.w invalid
ok
	moveq #abi.PRVM_STATUS_OK, d0
	rts
invalid
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; extent
	.endsection
	.endmodule
