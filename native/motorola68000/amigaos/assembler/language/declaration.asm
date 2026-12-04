; Apply the shared PRVM declaration plan to the canonical scalar declaration.
; Only numeric spans are consumed; scope and expression owners retain semantics.
; @opforge-owner: opforge.assembler.language.declaration
	.module opforge.assembler.language.declaration
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.assembler.source.records as source
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.macro_runtime as parser
	.pub
Frame	.struct
Request	.res abi.PRVM_REQUEST_FRAME_SIZE
Result	.res abi.PRVM_RESULT_RECORD_SIZE
.endstruct
FRAME_BYTES = Frame.Result+abi.PRVM_RESULT_RECORD_SIZE
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=writer record,A1=validated package. D0/CCR=status; other registers kept.
; Shrinks a matched declaration in place, retaining its source line and label.
; Run after template capture/expansion or configuration record selection, before
; scope/conditional consumers. No lexical recipe or PackedMap is reused afterward.
normalize	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	suba.w #FRAME_BYTES, sp
	movea.l sp, a3
	movea.l sp, a0
	moveq #FRAME_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a3)
	move.w #abi.PRVM_REQUEST_FRAME_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a3)
	move.w #abi.PRVM_ENTRY_KIND_PACKED_DECLARATION, abi.PRVM_FRAME_ENTRY_KIND(a3)
	move.l a5, abi.PRVM_FRAME_SOURCE_PTR(a3)
	moveq #0, d6
	move.b (a5), d6
	addq.l #1, d6
	move.l d6, abi.PRVM_FRAME_SOURCE_LEN(a3)
	move.l package.Header.DeclarationPlan(a6), d0
	lea 0(a6, d0.l), a0
	move.l a0, abi.PRVM_FRAME_PROGRAM_PTR(a3)
	move.l package.Header.DeclarationPlanBytes(a6), abi.PRVM_FRAME_PROGRAM_LEN(a3)
	lea Frame.Result(a3), a0
	move.l a0, abi.PRVM_FRAME_RESULT_PTR(a3)
	move.l #abi.PRVM_RESULT_RECORD_SIZE, abi.PRVM_FRAME_RESULT_CAPACITY(a3)
	move.l #3, abi.PRVM_FRAME_STEP_BUDGET(a3)
	movea.l a3, a0
	moveq #abi.PRVM_REQUEST_FRAME_SIZE, d0
	move.l a3, -(sp)
	jsr parser.run
	movea.l (sp)+, a3
	bne.w release
	tst.l d1
	beq.w good
	cmpi.l #1, d1
	bne.w bad
	cmpi.w #abi.PRVM_RESULT_PACKED_DECLARATION, Frame.Result(a3)
	bne.w bad
	move.l Frame.Result+abi.PRVM_DECLARATION_VALUE_OFFSET(a3), d0
	cmpi.l #9, d0
	blo.w bad
	cmp.l d6, d0
	bhi.w bad
	move.l Frame.Result+abi.PRVM_DECLARATION_VALUE_BYTES(a3), d1
	move.l d0, d2
	add.l d1, d2
	bcs.w bad
	cmp.l d6, d2
	bne.w bad
	lea 0(a5, d0.l), a0
	lea 8(a5), a1
	moveq #source.TOKEN_CONSTANT_DECLARATION, d2
	cmpi.w #abi.PRVM_DECLARATION_IMMUTABLE, Frame.Result+abi.PRVM_DECLARATION_ROLE(a3)
	beq.w roleReady
	cmpi.w #abi.PRVM_DECLARATION_MUTABLE, Frame.Result+abi.PRVM_DECLARATION_ROLE(a3)
	beq.w mutableRole
	cmpi.w #abi.PRVM_DECLARATION_UPDATE, Frame.Result+abi.PRVM_DECLARATION_ROLE(a3)
	beq.w updateRole
	cmpi.w #abi.PRVM_DECLARATION_CONDITIONAL, Frame.Result+abi.PRVM_DECLARATION_ROLE(a3)
	bne.w bad
	moveq #source.TOKEN_CONDITIONAL_DECLARATION, d2
	bra.w roleReady
updateRole
	moveq #0, d2
	move.w Frame.Result+abi.PRVM_DECLARATION_UPDATE_ACTION(a3), d2
	cmpi.w #source.UPDATE_ACTION_MAX, d2
	bhi.w bad
	addi.w #source.TOKEN_UPDATE_FIRST, d2
	bra.w roleReady
mutableRole
	moveq #source.TOKEN_MUTABLE_DECLARATION, d2
roleReady
	; Qualification is now represented by the complete numeric identity.
	; Scope metadata retains the explicit-name marker for lexical resolution.
	clr.b abi.PackedLabel.Qualifier(a5)
	move.b d2, (a1)+
copy
	tst.l d1
	beq.w copied
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bra.w copy
copied
	move.l a1, d0
	sub.l a5, d0
	subq.l #1, d0
	move.b d0, (a5)
good
	moveq #0, d0
	bra.w release
bad
	moveq #1, d0
release
	adda.w #FRAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; normalize

; A0=normalized record,D0=bounded byte count. D0/CCR=0 without a label or
; declaration,1 otherwise; other registers preserved. Repetition owners call
; this only for selected ordinary records in an unscoped loop body.
requireUnlabeled	.block
	cmpi.l #source.DECLARATION_HEADER_BYTES, d0
	blo.w good
	cmpi.b #source.TOKEN_NAME_MAX, source.DeclarationRecord.Name(a0)
	bhi.w good
	btst #0, source.RecordHeader.Flags(a0)
	beq.w bad
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.DeclarationRecord.Marker(a0)
	beq.w bad
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, source.DeclarationRecord.Marker(a0)
	beq.w bad
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, source.DeclarationRecord.Marker(a0)
	blo.w good
	cmpi.b #source.TOKEN_UPDATE_LAST, source.DeclarationRecord.Marker(a0)
	bls.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; requireUnlabeled
	.endsection
	.endmodule
