; Actual package encoding with repeated, distinct and affine source identities.
	.module opforge.tests.assembler.fixup_identity_probe
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.layout.encoding as encoding
	.use opforge.packages.format as package
	.use opforge.packages.validation as validation
	.use opforge.assembler.layout.dependency_layout as dependencies
	.use opforge.assembler.symbols.bindings as bindings
	.use opforge.assembler.language.decl_activity as activity
	.use opforge.assembler.language.repeat_inventory as inventory
	.use opforge.assembler.values.values as values
	.use opforge.assembler.layout.hunk_references as references
	.use opforge.assembler.prepare.operand_paths as paths
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.products as products
	.use opforge.assembler.modules.admission as admission
	.use opforge.assembler.source.records as source
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.modules.template_names as templateNames
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as scopeLayout
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.memory as memory
	.use opforge.vm.encoding.runtime as execution
	.use opforge.vm.prvm.abi as abi
	.priv
RESET_RECORD_BYTES = abi.PRVM_PACKED_RECORD_BYTES+abi.PRVM_PACKED_DOT_BYTES+abi.PRVM_PACKED_NAME_BYTES
INTERFACE_RECORD_BYTES = source.DECLARATION_HEADER_BYTES+5
PathCase	.struct
Start	.long ?
End	.long ?
Projection	.long ?
Status	.long ?
Observed	.long ?
Value	.long ?
StatusFailure	.long ?
ObservationFailure	.long ?
	.endstruct
PATH_CASE_COUNT = 4
PATH_SECTION_STATUS = 26
PATH_SECTION_OBSERVATION = 27
PATH_ABSOLUTE_THREE_STATUS = 28
PATH_ABSOLUTE_THREE_OBSERVATION = 29
PATH_ABSOLUTE_TWO_STATUS = 30
PATH_ABSOLUTE_TWO_OBSERVATION = 31
PATH_STRUCTURAL_STATUS = 32
PATH_STRUCTURAL_OBSERVATION = 33
PATH_VALUE = 34
PATH_OWNER = 35
PATH_STRUCTURAL_INPUT = 166
PATH_STRUCTURAL_PROJECTION = 167
PATH_STRUCTURAL_UNWRAP = 168
FAIL_RELATIVE_FIELD = 44
FAIL_RELATIVE_FIELD_STALE = 45
IntervalCase	.struct
Program	.long ?
Bytes	.long ?
Candidate	.long ?
Minimum	.long ?
Maximum	.long ?
Status	.long ?
Failure	.long ?
	.endstruct
INTERVAL_CASE_COUNT = 8
SOLE_FIXUP_CASE_BYTES = 8*4
BRANCH_READER = 46
	.section entry, kind=code
	.pub
; D0=0 only after all real package instructions and the result file complete.
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	move.l d0, DosBase
	beq.w done
	jsr encodeCases
	bne.w closeLibrary
	movea.l DosBase, a6
	move.l #OutputPath, d1
	move.l #dos.MODE_NEW_FILE, d2
	jsr dos.OPEN(a6)
	move.l d0, Handle
	beq.w closeLibrary
	move.l d0, d1
	move.l #Result, d2
	move.l ResultBytes, d3
	jsr dos.WRITE(a6)
	cmp.l ResultBytes, d0
	bne.w closeFile
	clr.l ReturnCode
closeFile
	move.l Handle, d1
	jsr dos.CLOSE(a6)
	tst.l d0
	bne.w closeLibrary
	move.l #20, ReturnCode
closeLibrary
	movea.l DosBase, a1
	.exec.closeLibrary
done
	move.l ReturnCode, d0
	movem.l (sp)+, d2-d7/a2-a6
	tst.l d0
	rts
	.bend  ; start
	.endsection
	.section code, kind=code
	.priv
encodeCases	.block
	; Admit the complete fixture including its numeric path-step trailer.
	move.l #PathStepsEnd-Package, Package+package.Header.Bytes
	bsr.w admitPackage
	bne.w bad
	bsr.w branchReaderChecks
	bne.w bad
	lea Context, a2
	move.l #Values, package.Context.Values(a2)
	move.l #Defined, package.Context.Defined(a2)
	move.l #SectionIds, package.Context.SectionIds(a2)
	move.l #SYMBOL_COUNT, package.Context.Count(a2)
	move.l #Package, package.Context.Package(a2)
	move.l #$1020, package.Context.Pc(a2)
	move.w #2, package.Context.Pass(a2)
	move.w #1, package.Context.Relocatable(a2)
	move.w #1, package.Context.CurrentSection(a2)
	move.l #$1000, Values+FIRST_ID*8
	move.l #$1010, Values+SECOND_ID*8
	move.b #dependencies.LABEL, Defined+FIRST_ID
	move.b #dependencies.LABEL, Defined+SECOND_ID
	move.b #1, SectionIds+FIRST_ID
	move.b #1, SectionIds+SECOND_ID
	lea Cases, a3
	lea Result, a5
	moveq #3, d6
nextCase
	movea.l (a3)+, a0
	movea.l (a3)+, a1
	move.l #MOVE_ID, d0
	moveq #LONG_QUALIFIER, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	bne.w bad
	cmpa.w #0, a0
	beq.w bad
	movea.l a0, a4
	cmpi.l #encoding.SOURCE_NOT_REQUESTED, d2
	bne.w bad
	cmpi.w #encoding.SOURCE_NOT_REQUESTED, encoding.Result.SourceStatus(a4)
	bne.w bad
	tst.w encoding.Result.SourceCount(a4)
	bne.w bad
	cmp.l encoding.Result.Used(a4), d1
	bne.w bad
	lea encoding.Result.Payload(a4), a0
	cmpa.l a0, a1
	bne.w bad
	move.l d1, (a5)+
	move.l d1, d4
	moveq #0, d5
	move.w encoding.Result.Vm+execution.Result.FixupCount(a4), d5
	cmpi.l #16, d5
	bhi.w bad
	move.l d5, (a5)+
copyBytes
	move.b (a1)+, (a5)+
	subq.l #1, d4
	bne.w copyBytes
	moveq #0, d7
nextFixup
	cmp.l d5, d7
	bhs.w nextInstruction
	move.l d7, d0
	lsl.l #2, d0
	lea encoding.Result.FixupOffsets(a4), a0
	move.l 0(a0, d0.l), (a5)+
	move.l d7, d2
	add.l d2, d2
	moveq #0, d1
	lea encoding.Result.FixupWidths(a4), a0
	move.w 0(a0, d2.l), d1
	move.l d1, (a5)+
	lea encoding.Result.FixupTargets(a4), a0
	move.w 0(a0, d2.l), d1
	move.l d1, (a5)+
	lea encoding.Result.FixupAddends(a4), a0
	move.l 0(a0, d0.l), (a5)+
	lea encoding.Result.FixupIdentities(a4), a0
	move.l 0(a0, d0.l), d1
	cmpi.l #references.NO_BASE, d1
	beq.w bad
	move.l d1, (a5)+
	addq.l #1, d7
	bra.w nextFixup
nextInstruction
	cmpi.l #3, d6
	bne.w instructionChecked
	bsr.w mutationChecks
	bne.w bad
instructionChecked
	dbra d6, nextCase
	; Both requests may select a narrow encodable displacement. Retain whether
	; package input requested a candidate or automatic selection chose one.
	move.l #$1040, package.Context.Pc(a2)
	lea BranchQualifiers, a3
	moveq #1, d6
branchRequest
	lea BranchOperand, a0
	lea BranchOperandEnd, a1
	move.l #BSR_ID, d0
	move.l (a3)+, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	bne.w bad
	cmpa.w #0, a0
	beq.w bad
	movea.l a0, a4
	move.l d1, (a5)+
	add.l d1, package.Context.Pc(a2)
	move.l d1, d4
copyBranch
	move.b (a1)+, (a5)+
	subq.l #1, d4
	bne.w copyBranch
	; Whole-branch programs own their replay recipe, not a sole fixup field.
	cmpi.l #1, d6
	bne.w requestedCandidate
	move.l #FAIL_RELATIVE_FIELD, ReturnCode
	bsr.w relativeFieldChecks
	bne.w bad
requestedCandidate
	cmpi.w #$ffff, encoding.Result.RecipeProgram(a4)
	beq.w bad
	cmpi.w #1, encoding.Result.Vm+execution.Result.PositionProofCount(a4)
	bne.w bad
	tst.w encoding.Result.Vm+execution.Result.FixupCount(a4)
	bne.w bad
	cmpi.l #SECOND_ID, encoding.Result.RecipeIdentity(a4)
	bne.w bad
	move.l encoding.Result.Vm+execution.Result.PositionProofRequested(a4), (a5)+
	dbra d6, branchRequest
	move.l #21, ReturnCode
	bsr.w admissionChecks
	bne.w bad
	move.l #22, ReturnCode
	bsr.w templateNameChecks
	bne.w bad
	move.l #23, ReturnCode
	bsr.w qualifiedChecks
	bne.w bad
	move.l #24, ReturnCode
	bsr.w geometryChecks
	bne.w bad
	movea.l a0, a4
	; The preceding ordinary absolute instruction must not expose stale
	; relative evidence from the earlier branch, regardless of its old bytes.
	move.l #FAIL_RELATIVE_FIELD_STALE, ReturnCode
	cmpi.l #execution.POSITION_FIXUP_UNPROVEN, encoding.Result.Vm+execution.Result.PositionFixupCount(a4)
	bne.w bad
	cmpi.w #2, encoding.Result.Vm+execution.Result.FixupCount(a4)
	bne.w bad
	move.l #25, ReturnCode
	bsr.w soleFixupChecks
	bne.w bad
	bsr.w truncatedScalarChecks
	bne.w bad
	move.l #26, ReturnCode
	bsr.w pathChecks
	bne.w bad
	bsr.w branchIntervalChecks
	bne.w bad
	move.l a5, d0
	lea Result, a0
	sub.l a0, d0
	move.l d0, ResultBytes
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; encodeCases

; Each fixture policy change starts a new admitted borrow; keep caller pointers.
admitPackage	.block
	movem.l a0-a1, -(sp)
	lea Package, a0
	move.l #PathStepsEnd-Package, d0
	suba.l a1, a1
	jsr validation.validate
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; admitPackage

; Dynamic request rejection uses admitted, unchanged descriptor geometry.
branchReaderChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #BRANCH_READER, ReturnCode
	move.l Package+package.Header.ProgramCount, d1
	bsr.w rejectedBranchReader
	bne.w bad
	moveq #0, d1
	lea Package, a3
	adda.l package.Header.Programs(a3), a3
findOtherKind
	cmpi.w #package.PROGRAM_BRANCH, package.Program.Kind(a3)
	bne.w otherKind
	addq.l #1, d1
	adda.w #package.PROGRAM_BYTES, a3
	cmp.l Package+package.Header.ProgramCount, d1
	blo.w findOtherKind
	bra.w bad
otherKind
	bsr.w rejectedBranchReader
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; branchReaderChecks

; D1 selects an out-of-range ID or an admitted non-branch descriptor.
rejectedBranchReader	.block
	lea Package, a0
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
	jsr encoding.positionInterval
	tst.l d0
	beq.w bad
	lea Package, a0
	lea Result, a1
	moveq #0, d0
	jsr encoding.patchPosition
	tst.l d0
	beq.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; rejectedBranchReader

; Exercise the retained owner mutation on a real two-fixup result. Rejections
; compare the complete result, including unused payload, for accidental writes.
mutationChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.w Package+package.Header.LittleEndian, -(sp)
	movea.l a4, a0
	addq.l #2, a0
	moveq #0, d0
	bsr.w rejectedPatch
	bne.w bad
	lea RejectedIndices, a3
	moveq #REJECTED_INDEX_COUNT-1, d6
nextIndex
	movea.l a4, a0
	move.l (a3)+, d0
	bsr.w rejectedPatch
	bne.w bad
	dbra d6, nextIndex
	move.w #2, encoding.Result.FixupWidths(a4)
	moveq #0, d0
	bsr.w rejectedPatch
	move.w #4, encoding.Result.FixupWidths(a4)
	tst.l d0
	bne.w bad
	move.l encoding.Result.FixupOffsets(a4), d7
	move.l #4093, encoding.Result.FixupOffsets(a4)
	moveq #0, d0
	bsr.w rejectedPatch
	move.l d7, encoding.Result.FixupOffsets(a4)
	tst.l d0
	bne.w bad
	; The last complete longword is inside the fixed payload capacity.
	move.l encoding.Result.Payload+4092(a4), -(sp)
	move.l #4092, encoding.Result.FixupOffsets(a4)
	clr.w Package+package.Header.LittleEndian
	bsr.w admitPackage
	bne.w boundaryBad
	move.l #$11223344, d1
	moveq #0, d0
	jsr encoding.patchOutputFixup
	bne.w boundaryBad
	cmpi.l #$11223344, encoding.Result.Payload+4092(a4)
	bne.w boundaryBad
	cmpi.l #$11223344, encoding.Result.FixupAddends(a4)
	bne.w boundaryBad
	move.l (sp)+, encoding.Result.Payload+4092(a4)
	move.l d7, encoding.Result.FixupOffsets(a4)
	moveq #0, d0
	jsr encoding.patchOutputFixup
	bne.w bad
	cmpi.l #$11223344, encoding.Result.Payload+2(a4)
	bne.w bad
	cmpi.l #$11223344, encoding.Result.FixupAddends(a4)
	bne.w bad
	move.w #1, Package+package.Header.LittleEndian
	bsr.w admitPackage
	bne.w bad
	moveq #0, d0
	jsr encoding.patchOutputFixup
	bne.w bad
	cmpi.l #$44332211, encoding.Result.Payload+2(a4)
	bne.w bad
	cmpi.l #$11223344, encoding.Result.FixupAddends(a4)
	bne.w bad
	moveq #0, d0
	bra.w done
boundaryBad
	addq.l #4, sp
bad
	moveq #1, d0
done
	move.l d0, d6
	move.w (sp)+, Package+package.Header.LittleEndian
	bsr.w admitPackage
	bne.w restored
	move.l d6, d0
restored
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
; A0=requested result,D0=full index. All other inputs are deliberate canaries.
rejectedPatch
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	movea.l a4, a1
	lea MutationSnapshot, a3
	move.l #encoding.RESULT_BYTES-1, d3
snapshot
	move.b (a1)+, (a3)+
	dbra d3, snapshot
	move.l d7, d0
	move.l #$11223344, d1
	move.l #$55667788, d2
	move.l a0, -(sp)
	jsr encoding.patchOutputFixup
	beq.w rejectedBadPointer
	cmpa.l (sp), a0
	lea 4(sp), sp
	bne.w rejectedBad
	cmpi.l #$11223344, d1
	bne.w rejectedBad
	cmpi.l #$55667788, d2
	bne.w rejectedBad
	movea.l a4, a1
	lea MutationSnapshot, a3
	move.l #encoding.RESULT_BYTES-1, d3
unchanged
	cmpm.b (a1)+, (a3)+
	bne.w rejectedBad
	dbra d3, unchanged
	moveq #0, d0
	bra.w rejectedDone
rejectedBadPointer
	addq.l #4, sp
rejectedBad
	moveq #1, d0
rejectedDone
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; mutationChecks

	.include "module_template_names_checks.i"

; Package reset is retained; ambient package/text mutations reject admission.
admissionChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.w Package+package.Header.CpuDirective, ResetRecord+abi.PRVM_PACKED_RECORD_BYTES+abi.PackedDot.Name+abi.PackedName.Id
	move.w Package+package.Header.CpuName, ResetRecord+abi.PRVM_PACKED_RECORD_BYTES+abi.PRVM_PACKED_DOT_BYTES+abi.PackedName.Id
	lea ResetRecord, a0
	lea ResetInterfaceRecords, a1
	moveq #RESET_RECORD_BYTES-1, d0
copyReset
	move.b (a0)+, (a1)+
	dbra d0, copyReset
	lea ResetInterfaceRecords, a0
	moveq #RESET_RECORD_BYTES+INTERFACE_RECORD_BYTES, d0
	lea Package, a1
	jsr admission.interfaceOnly
	bne.w bad
	cmpi.l #RESET_RECORD_BYTES, d1
	bne.w bad
	lea ResetInterfaceRecords, a0
	cmpa.l a0, a1
	bne.w bad
	lea InterfaceRecord, a0
	moveq #INTERFACE_RECORD_BYTES, d0
	lea Package, a1
	jsr admission.interfaceOnly
	bne.w bad
	tst.l d1
	bne.w bad
	cmpa.w #0, a1
	bne.w bad
	lea InterfaceRecord, a0
	moveq #INTERFACE_RECORD_BYTES, d0
	lea Package, a1
	jsr admission.prepare
	bne.w bad
	tst.l d1
	bne.w bad
	cmpa.w #0, a1
	bne.w bad
	lea NoResetInstruction, a0
	move.l #NoResetInstructionEnd-NoResetInstruction, d0
	lea Package, a1
	jsr admission.prepare
	cmpi.l #admission.UNSUPPORTED, d0
	bne.w bad
	; A declaration does not grant a later CPU control prefix eligibility.
	lea InterfaceRecord, a0
	moveq #INTERFACE_RECORD_BYTES+RESET_RECORD_BYTES, d0
	lea Package, a1
	jsr admission.interfaceOnly
	cmpi.l #admission.UNSUPPORTED, d0
	bne.w bad
	lea ResetRecord, a0
	moveq #RESET_RECORD_BYTES, d0
	lea Package, a1
	moveq #1, d1
	moveq #2, d2
	jsr admission.prepare
	bne.w bad
	cmpi.l #RESET_RECORD_BYTES, d1
	bne.w bad
	lea ResetRecord, a0
	cmpa.l a0, a1
	bne.w bad
	moveq #RESET_RECORD_BYTES*2, d0
	lea Package, a1
	moveq #1, d1
	moveq #2, d2
	jsr admission.prepare
	cmpi.l #admission.UNSUPPORTED, d0
	bne.w bad
	lea ResetRecord, a0
	moveq #RESET_RECORD_BYTES*2, d0
	lea Package, a1
	jsr admission.textSafe
	bne.w bad
	lea TextDefinitionRecord, a0
	moveq #RESET_RECORD_BYTES, d0
	jsr admission.textSafe
	cmpi.l #admission.UNSUPPORTED, d0
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; admissionChecks

; Failed address-dependent scalar encoding publishes no result. A new encode
; starts a fresh borrow; fixed package fixups retain placement-independent facts.
geometryChecks	.block
	movem.l d1-d7/a1-a6, -(sp)
	lea IdentityOwner, a0
	move.l #SYMBOL_COUNT, d0
	jsr values.init
	bne.w bad
	move.l #IdentityOwner, package.Context.Owner(a2)
	move.w #package.POSITION_OBSERVATION_POLICY, package.Context.ExpressionPolicy(a2)
	lea IdentityPlans, a1
	move.l #IdentityPlansEnd-IdentityPlans, d0
	jsr bindings.install
	bne.w bad
	bsr.w strictReferences
	bne.w bad
	; A no-section private interface cannot capture the ambient PC. The same
	; expression remains valid in ordinary mode with its original numeric PC.
	clr.w package.Context.CurrentSection(a2)
	lea CurrentExpression, a0
	lea CurrentExpressionEnd, a1
	jsr expression.evaluateValue
	tst.l d0
	beq.w bad
	clr.w package.Context.ExpressionPolicy(a2)
	lea CurrentExpression, a0
	lea CurrentExpressionEnd, a1
	jsr expression.evaluateValue
	tst.l d0
	bne.w bad
	cmp.l package.Context.Pc(a2), d1
	bne.w bad
	move.w #package.POSITION_OBSERVATION_POLICY, package.Context.ExpressionPolicy(a2)
	move.w #1, package.Context.CurrentSection(a2)
	lea PostincrementOperand, a0
	lea PostincrementOperandEnd, a1
	move.l #MOVE_ID, d0
	moveq #BYTE_QUALIFIER, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	bne.w bad
	cmpi.l #2, d1
	bne.w bad
	cmpi.w #POSTINCREMENT_WORD, (a1)
	bne.w bad
	bsr.w plainProof
	bne.w bad
	lea Operands3, a0
	lea Operands3End, a1
	move.l #MOVE_ID, d0
	moveq #LONG_QUALIFIER, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	bne.w bad
	bsr.w plainProof
	bne.w bad
	bsr.w fixedFields
	bne.w bad
	lea RangeOperand, a0
	lea RangeOperandEnd, a1
	move.l #MOVEQ_ID, d0
	moveq #0, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	beq.w bad
	; A failed attempt publishes neither a metadata borrow nor byte output.
	cmpa.w #0, a0
	bne.w bad
	cmpa.w #0, a1
	bne.w bad
	tst.l d1
	bne.w bad
	; MOVE.W first considers CCR/SR forms. They evaluate the section
	; scalar before rejecting D0's register class; ordinary MOVE then succeeds.
	; Keep that failed-candidate observation in the published successful result.
	lea RangeOperand, a0
	lea RangeOperandEnd, a1
	move.l #MOVE_ID, d0
	moveq #WORD_QUALIFIER, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	bne.w bad
	cmpa.w #0, a0
	beq.w bad
	cmpi.l #4, d1
	bne.w bad
	cmpi.l #FALLBACK_MOVE_WORD, (a1)
	bne.w bad
	tst.w encoding.Result.Geometry(a0)
	beq.w bad
	bsr.w fixedFields
	bne.w bad
	moveq #0, d7
	bra.w cleanup
bad
	suba.l a0, a0
	moveq #1, d7
cleanup
	move.l a0, -(sp)
	move.w #1, package.Context.CurrentSection(a2)
	clr.w package.Context.ExpressionPolicy(a2)
	clr.l package.Context.Owner(a2)
	lea IdentityOwner, a0
	jsr values.release
	movea.l (sp)+, a0
	move.l d7, d0
	movem.l (sp)+, d1-d7/a1-a6
	tst.l d0
	rts
plainProof
	cmpa.w #0, a0
	beq.w missingFields
	tst.w encoding.Result.Vm+execution.Result.FixupCount(a0)
	bne.w missingFields
	tst.w encoding.Result.Geometry(a0)
	bne.w missingFields
	; NONE, rather than clearing old field bytes, invalidates stale evidence.
	tst.l encoding.Result.Vm+execution.Result.PositionFixupCount(a0)
	bne.w missingFields
	moveq #0, d0
	rts

strictReferences
	lea StrictReferenceCases, a3
	moveq #3, d7
strictNext
	movea.l (a3)+, a0
	movea.l (a3)+, a1
	move.l (a3)+, d6
	movem.l a0-a1, -(sp)
	jsr references.geometryExpression
	cmp.l d6, d0
	movem.l (sp)+, a0-a1
	bne.w missingFields
	jsr references.geometryTokens
	cmp.l d6, d0
	bne.w missingFields
	dbra d7, strictNext
	; Ordinary relocation identity still cancels these same-section bases.
	lea BlockDifference, a0
	lea BlockDifferenceEnd, a1
	jsr references.tokens
	tst.l d0
	bne.w missingFields
	moveq #0, d0
	rts
fixedFields
	lea Operands0, a0
	lea Operands0End, a1
	move.l #MOVE_ID, d0
	moveq #LONG_QUALIFIER, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	bne.w done
	cmpa.w #0, a0
	beq.w missingFields
	cmpi.w #2, encoding.Result.Vm+execution.Result.FixupCount(a0)
	bne.w missingFields
	moveq #0, d0
	move.w encoding.Result.Geometry(a0), d0
	rts
missingFields
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; geometryChecks

; A selected whole-branch program deliberately invalidates the narrower
; sole-fixup evidence. It must not expose stale bytes from another encoder.
relativeFieldChecks	.block
	; The branch VM deliberately poisons sole-field evidence. Inspect that
	; concrete fact rather than duplicating the consumer's eligibility policy.
	cmpi.l #execution.POSITION_FIXUP_UNPROVEN, encoding.Result.Vm+execution.Result.PositionFixupCount(a4)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; relativeFieldChecks

; A second ordinary scalar field invalidates the sole-relative proof even
; though that field does not observe PC. Instruction cancellation coverage is
; independent: multiple plain relative fields are safe for the same target.
soleFixupChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea SoleFixupCases, a3
	moveq #(SoleFixupCasesEnd-SoleFixupCases)/SOLE_FIXUP_CASE_BYTES-1, d7
next
	lea SoleFixupContext, a0
	move.l #execution.CONTEXT_BYTES/2-1, d0
clear
	clr.w (a0)+
	dbra d0, clear
	lea SoleFixupContext, a6
	move.l #SoleFixupOutput, execution.Context.Output(a6)
	move.l #8, execution.Context.Capacity(a6)
	move.l #SoleFixupInputs, execution.Context.Input(a6)
	move.w #3, execution.Context.InputCount(a6)
	move.w #7, execution.Context.FirstInputLen(a6)
	move.l #$1000, execution.Context.Pc(a6)
	move.l #SoleFixupIdentities, execution.Context.InputIdentities(a6)
	move.l #execution.POSITION_FIXUP_NO_ID, execution.Context.Result+execution.Result.PositionFixupIdentity(a6)
	movea.l (a3)+, a1
	move.l (a3)+, d1
	moveq #package.PROGRAM_FIXUP, d2
	jsr execution.semantic
	tst.l d0
	bne.w bad
	tst.l (a3)
	beq.w singleStage
	; Reuse the same context: a later VM execution must retain prior poison.
	move.w d1, execution.Context.WriteOffset(a6)
	movea.l (a3)+, a1
	move.l (a3)+, d1
	jsr execution.semantic
	tst.l d0
	bne.w bad
	bra.w outputReady
singleStage
	addq.l #8, a3
outputReady
	cmp.l (a3)+, d1
	bne.w bad
	move.l (a3)+, d0
	cmp.l execution.Context.Result+execution.Result.PositionFixupCount(a6), d0
	bne.w bad
	move.l (a3)+, d0
	cmpi.l #2, d1
	bne.w pair
	cmp.w SoleFixupOutput, d0
	bne.w bad
	cmpi.l #execution.POSITION_FIXUP_SINGLE, execution.Context.Result+execution.Result.PositionFixupCount(a6)
	bne.w checked
	cmpi.l #37, execution.Context.Result+execution.Result.PositionFixupIdentity(a6)
	bne.w bad
	tst.l execution.Context.Result+execution.Result.PositionField+execution.RelativeField.Offset(a6)
	bne.w bad
	cmpi.l #2, execution.Context.Result+execution.Result.PositionField+execution.RelativeField.Width(a6)
	bne.w bad
	tst.l execution.Context.Result+execution.Result.PositionField+execution.RelativeField.LittleEndian(a6)
	bne.w bad
	cmpi.l #2, execution.Context.Result+execution.Result.PositionField+execution.RelativeField.Adjustment(a6)
	bne.w bad
	cmpi.l #$1040, execution.Context.Result+execution.Result.PositionField+execution.RelativeField.Value(a6)
	bne.w bad
	cmpi.l #execution.FIXUP_RANGE_SIGNED, execution.Context.Result+execution.Result.PositionField+execution.RelativeField.Range(a6)
	bne.w bad
	bra.w checked
pair
	cmp.l SoleFixupOutput, d0
	bne.w bad
	cmpi.l #6, d1
	bne.w checked
	cmpi.w #$003e, SoleFixupOutput+4
	bne.w bad
checked
	cmpi.w #1, execution.Context.Result+execution.Result.PositionDependent(a6)
	bne.w bad
	move.l (a3)+, d0
	cmp.w execution.Context.Result+execution.Result.PositionProofCount(a6), d0
	bne.w bad
	tst.w d0
	beq.w targetReady
	cmpi.w #execution.POSITION_PROOF_MULTIPLE, d0
	bhi.w targetReady
	cmpi.w #1, execution.Context.Result+execution.Result.PositionProofTarget(a6)
	bne.w bad
targetReady
	tst.w execution.Context.Result+execution.Result.FixupCount(a6)
	bne.w bad
	dbra d7, next
	moveq #0, d0
	bra.w done
bad
	; Case-index status identifies the failing fixture without guest logging.
	moveq #100, d0
	add.l d7, d0
	move.l d0, ReturnCode
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; soleFixupChecks

; Current encoding VM scalar projection contract, independent of CPU packages.
truncatedScalarChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea TruncatedScalarCases, a5
	move.l #150, d7
next
	lea SoleFixupContext, a6
	movea.l a6, a0
	move.l #execution.CONTEXT_BYTES/2-1, d0
clear
	clr.w (a0)+
	dbra d0, clear
	clr.l SoleFixupOutput
	clr.l SoleFixupOutput+4
	move.l #SoleFixupOutput, execution.Context.Output(a6)
	movea.l (a5)+, a1
	move.l (a5)+, d1
	move.l (a5)+, execution.Context.Input(a6)
	move.l (a5)+, execution.Context.Capacity(a6)
	move.w #1, execution.Context.InputCount(a6)
	move.w #4, execution.Context.FirstInputLen(a6)
	moveq #package.PROGRAM_ENCODING, d2
	jsr execution.semantic
	tst.l (a5)+
	bne.w rejection
	tst.l d0
	bne.w bad
	cmp.l (a5)+, d1
	bne.w bad
	move.l (a5)+, d0
	cmp.l SoleFixupOutput, d0
	bne.w bad
	bra.w checked
rejection
	tst.l d0
	beq.w bad
	addq.l #8, a5
checked
	addq.l #1, d7
	cmpa.l #TruncatedScalarCasesEnd, a5
	blo.w next
	moveq #0, d0
	bra.w done
bad
	move.l d7, ReturnCode
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; truncatedScalarChecks

; Path scalar failures stay observed; structural mismatch does not inspect
; the scalar inside it. The package extension contains only numeric path steps.
pathChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l Values+FIRST_ID*8, -(sp)
	move.w package.Context.ExpressionPolicy(a2), -(sp)
	move.l package.Context.Owner(a2), -(sp)
	; POSITION policy evaluates even compact literals through the typed VM.
	; Keep its required owner live, independently of earlier component sessions.
	lea PathOwner, a0
	move.l #SYMBOL_COUNT, d0
	jsr values.init
	beq.w ownerReady
	move.l #PATH_OWNER, ReturnCode
	bra.w bad
ownerReady
	move.l #PathOwner, package.Context.Owner(a2)
	move.l #3, Values+FIRST_ID*8
	move.w #package.POSITION_OBSERVATION_POLICY, package.Context.ExpressionPolicy(a2)
	bsr.w nestedInstructionChecks
	bne.w bad
	lea PathCases, a3
	moveq #PATH_CASE_COUNT-1, d7
next
	movea.l PathCase.Start(a3), a0
	movea.l PathCase.End(a3), a1
	movea.l PathCase.Projection(a3), a4
	cmpa.l #PathUnwrapProjection, a4
	bne.w evaluatePath
	bsr.w structuralPathChecks
	bne.w bad
evaluatePath
	jsr paths.evaluateGeometry
	cmp.l PathCase.Status(a3), d0
	beq.w statusReady
	move.l PathCase.StatusFailure(a3), ReturnCode
	bra.w bad
statusReady
	cmp.l PathCase.Observed(a3), d1
	beq.w observationReady
	move.l PathCase.ObservationFailure(a3), ReturnCode
	bra.w bad
observationReady
	tst.l d0
	bne.w checked
	cmp.l PathCase.Value(a3), d3
	beq.w checked
	move.l #PATH_VALUE, ReturnCode
	bra.w bad
checked
	lea PathCase.ObservationFailure+4(a3), a3
	dbra d7, next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, package.Context.Owner(a2)
	move.w (sp)+, package.Context.ExpressionPolicy(a2)
	move.l (sp)+, Values+FIRST_ID*8
	move.l d0, -(sp)
	lea PathOwner, a0
	jsr values.release
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; pathChecks

; Separate fixture integrity and direct unwrap rejection from the path evaluator.
; Run after the preceding scalar cases, while the same owner remains live.
; A0/A1/A2/A3/A4 are the table's exact inputs; all are preserved. D0/CCR=status.
structuralPathChecks	.block
	movem.l d1/a0-a1, -(sp)
	move.l ReturnCode, -(sp)
	move.l #PATH_STRUCTURAL_INPUT, ReturnCode
	cmpa.l #PathSectionProduct, a0
	bne.w bad
	cmpa.l #PathSectionProductEnd, a1
	bne.w bad
	cmpi.b #products.BINARY_TAG, (a0)
	bne.w bad
	move.l #PATH_STRUCTURAL_PROJECTION, ReturnCode
	move.l #Package, d1
	cmp.l package.Context.Package(a2), d1
	bne.w bad
	cmpi.b #package.PROJECTION_PATH, package.Projection.Kind(a4)
	bne.w bad
	cmpi.w #paths.STEP_BYTES*2, package.Projection.Class(a4)
	bne.w bad
	cmpi.l #PathUnwrapScale-Package, package.Projection.Literal(a4)
	bne.w bad
	cmpi.l #paths.UNWRAP_PAREN<<24, PathUnwrapScale
	bne.w bad
	cmpi.l #paths.SCALE_VALUE<<24, PathUnwrapScale+paths.STEP_BYTES
	bne.w bad
	move.l #PATH_STRUCTURAL_UNWRAP, ReturnCode
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	cmpi.l #nested.STATUS_MALFORMED, d0
	bne.w bad
	move.l (sp)+, ReturnCode
	moveq #0, d0
	bra.w done
bad
	addq.l #4, sp
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; structuralPathChecks

; Actual package path offsets and complete MOVE.W row execution are retained
; alongside the unchanged-source frontend and full-extension matrix checks.
nestedInstructionChecks	.block
	movem.l d1-d2/a0-a1, -(sp)
	lea NestedMoveOperands, a0
	lea NestedMoveOperandsEnd, a1
	move.l #MOVE_ID, d0
	moveq #WORD_QUALIFIER, d1
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	jsr encoding.encode
	tst.l d0
	bne.w bad
	cmpi.l #6, d1
	bne.w bad
	cmpi.l #NESTED_MOVE_PREFIX, (a1)
	bne.w bad
	cmpi.w #NESTED_MOVE_DISPLACEMENT, 4(a1)
	bne.w bad
	tst.w encoding.Result.Vm+execution.Result.FixupCount(a0)
	bne.w bad
	tst.w encoding.Result.Vm+execution.Result.PositionDependent(a0)
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	move.l #130, ReturnCode
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; nestedInstructionChecks

; Synthetic current-contract candidates exercise interval holes, endpoints,
; earlier AUTO candidates, explicit-only masks, missing IDs and signed overflow.
branchIntervalChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea IntervalCases, a3
	moveq #INTERVAL_CASE_COUNT-1, d7
next
	movea.l IntervalCase.Program(a3), a1
	move.l IntervalCase.Bytes(a3), d1
	move.l IntervalCase.Candidate(a3), d2
	move.l IntervalCase.Minimum(a3), d3
	move.l IntervalCase.Maximum(a3), d4
	jsr execution.validateBranchInterval
	cmp.l IntervalCase.Status(a3), d0
	bne.w bad
	lea IntervalCase.Failure+4(a3), a3
	dbra d7, next
	moveq #0, d0
	bra.w done
bad
	move.l IntervalCase.Failure(a3), ReturnCode
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; branchIntervalChecks

; Numeric qualified plans retain declaration identity even when values coincide.
qualifiedChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea IdentityOwner, a0
	move.l #SYMBOL_COUNT, d0
	jsr values.init
	bne.w bad
	move.l #IdentityOwner, package.Context.Owner(a2)
	lea IdentityPlans, a1
	move.l #IdentityPlansEnd-IdentityPlans, d0
	jsr bindings.install
	bne.w bad
	move.l #$1000, Values+SECOND_ID*8
	lea QualifiedCases, a3
	moveq #2, d7
next
	movea.l (a3)+, a0
	movea.l (a3)+, a1
	move.l (a3)+, d6
	jsr references.affineTarget
	cmpi.l #references.STATUS_SECTION, d0
	bne.w bad
	cmp.l d6, d1
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	dbra d7, next
	; An active member candidate commits; a later whole scalar cannot win.
	lea IdentityOwner, a0
	move.l #PROJECTED_ID, d1
	jsr bindings.scalarIdentity
	cmpi.l #values.BOUNDS, d0
	bne.w bad
	bsr.w selectedCandidateChecks
	bne.w bad
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	move.l #$1010, Values+SECOND_ID*8
	clr.l package.Context.Owner(a2)
	lea IdentityOwner, a0
	jsr values.release
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; qualifiedChecks

; Candidate identity is selected before values/types; only inactive permits a
; shorter declaration. Keep the existing artifact protocol unchanged.
selectedCandidateChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea CandidateOwner, a0
	moveq #4, d0
	jsr values.init
	bne.w bad
	lea CandidatePlans, a1
	moveq #18, d0
	jsr bindings.install
	bne.w bad
	moveq #3, d1
	moveq #4, d2
	moveq #1, d0
	jsr bindings.selectedCandidate
	tst.l d0
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	cmpi.l #1, d2
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	cmpi.w #0, (a1)
	bne.w bad
	movea.l CandidateOwner+values.Owner.Bindings+memory.Block.Pointer, a6
	adda.w #12, a6
	cmpa.l a6, a1
	bne.w bad
	; An exact zero budget rejects before querying the first candidate.
	moveq #3, d1
	moveq #4, d2
	moveq #0, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.MALFORMED, d0
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	; Owner.Count is4, but this caller can address only identity0.
	moveq #3, d1
	moveq #1, d2
	moveq #2, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.MALFORMED, d0
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	; An ordinary identity has no candidate plan and consumes no inspection.
	moveq #0, d1
	moveq #4, d2
	moveq #2, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.BOUNDS, d0
	bne.w bad
	tst.l d3
	bne.w bad
	lea CandidateActivity, a4
	lea CandidateInventory, a1
	move.l a1, activity.State.Inventory(a4)
	move.l #4, activity.State.Count(a4)
	lea CandidateDeclarations, a1
	move.l a1, CandidateInventory+inventory.State.Declarations+memory.Block.Pointer
	moveq #7, d4
clearDeclarations
	clr.l (a1)+
	dbra d4, clearDeclarations
	move.w #inventory.LOOP_CONTROLLED, CandidateDeclarations+inventory.DECL_BYTES+inventory.Decl.Kind
	lea CandidateCurrent, a1
	move.l a1, activity.State.Current+memory.Block.Pointer(a4)
	moveq #3, d4
clearCurrent
	clr.l (a1)+
	dbra d4, clearCurrent
	lea CandidatePublished, a1
	move.l a1, activity.State.Published+memory.Block.Pointer(a4)
	moveq #3, d4
clearPublished
	clr.l (a1)+
	dbra d4, clearPublished
	move.l a4, CandidateOwner+values.Owner.DeclarationActivity
	move.l #-1, CandidatePublished+4
	moveq #3, d1
	moveq #4, d2
	moveq #2, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.BOUNDS, d0
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	; A completed inactive longer declaration permits the second candidate.
	clr.l CandidatePublished+4
	moveq #3, d1
	moveq #4, d2
	moveq #2, d0
	jsr bindings.selectedCandidate
	tst.l d0
	bne.w bad
	cmpi.l #2, d1
	bne.w bad
	tst.l d2
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	moveq #3, d1
	moveq #4, d2
	moveq #1, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.MALFORMED, d0
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	; The second candidate must also obey the caller's smaller count.
	moveq #3, d1
	moveq #2, d2
	moveq #2, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.MALFORMED, d0
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	; ACTIVE commits to the member base even with no defined compound value.
	move.l #1, CandidatePublished+4
	moveq #3, d1
	moveq #4, d2
	moveq #1, d0
	jsr bindings.selectedCandidate
	tst.l d0
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	cmpi.l #1, d2
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	; All inactive candidates remain unavailable after exact full traversal.
	clr.l CandidatePublished+4
	move.w #inventory.LOOP_CONTROLLED, CandidateDeclarations+2*inventory.DECL_BYTES+inventory.Decl.Kind
	moveq #3, d1
	moveq #4, d2
	moveq #2, d0
	jsr bindings.selectedCandidate
	cmpi.l #values.BOUNDS, d0
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	clr.l CandidateOwner+values.Owner.DeclarationActivity
	lea CandidateOwner, a0
	jsr values.release
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; selectedCandidateChecks
	.endsection
	.section data, kind=data
	.priv
	.include "instruction_fixup_identity_fixture.i"
	.align 4
Cases	.long Operands0, Operands0End, Operands1, Operands1End
	.long Operands2, Operands2End, Operands3, Operands3End
BranchQualifiers	.long WORD_QUALIFIER, 0
; count boundary, negative, high-word aliases, capacity boundary, scaling wrap.
RejectedIndices	.long 2,-1,$10000,$10001,16,$40000000
REJECTED_INDEX_COUNT = 6
QualifiedCases	.long QualifiedFirst, QualifiedFirstEnd, FIRST_ID
	.long QualifiedSecond, QualifiedSecondEnd, SECOND_ID
	.long QualifiedAddend, QualifiedAddendEnd, FIRST_ID
StrictReferenceCases	.long BlockDifference, BlockDifferenceEnd, references.STATUS_SECTION
	.long UnknownExpression, UnknownExpressionEnd, references.STATUS_SECTION
	.long CurrentExpression, CurrentExpressionEnd, references.STATUS_SECTION
	.long TypedDifference, TypedDifferenceEnd, references.STATUS_BAD
IdentityPlans	.word QUALIFIED_FIRST_ID, 1
	.long 12
	.word FIRST_ID, 0
	.word QUALIFIED_SECOND_ID, 1
	.long 12
	.word SECOND_ID, 0
	.word PROJECTED_ID, 2
	.long 18
	.word FIRST_ID, 1, MEMBER_ID
	.word SECOND_ID, 0
IdentityPlansEnd
CandidatePlans
	.word 3,2
	.long 18
	.word 1,1,0,2,0
ResetInterfaceRecords	.fill byte, RESET_RECORD_BYTES, 0
InterfaceRecord	.byte INTERFACE_RECORD_BYTES-1, abi.PRVM_PACKED_FLAG_INDENT
	.word 0
	.byte abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word FIRST_ID
	.byte 0, source.TOKEN_CONSTANT_DECLARATION, $81, 3, $13, 7, 0
ResetRecord	.byte RESET_RECORD_BYTES-1, abi.PRVM_PACKED_FLAG_INDENT
	.word 0
	.byte abi.PRVM_TOKEN_KIND_DOT, abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word 0
	.byte 0, abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word 0
	.byte 0
PackageStateRecord	.byte RESET_RECORD_BYTES-1, abi.PRVM_PACKED_FLAG_INDENT
	.word 0
	.byte abi.PRVM_TOKEN_KIND_DOT, abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word FPU_ID
	.byte 0, abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word NONE_ID
	.byte 0
TextDefinitionRecord	.byte RESET_RECORD_BYTES-1, abi.PRVM_PACKED_FLAG_INDENT
	.word 0
	.byte abi.PRVM_TOKEN_KIND_DOT, abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word ENCODE_ID
	.byte 0, abi.PRVM_TOKEN_KIND_IDENTIFIER
	.word 1
	.byte 0
	.align 4
Package	.incbin "instruction_fixup_identity_package.bin"
	.align 4
PathScale
	.byte paths.SCALE_VALUE, 0
	.word 0
PathUnwrapScale
	.byte paths.UNWRAP_PAREN, 0
	.word 0
	.byte paths.SCALE_VALUE, 0
	.word 0
PathStepsEnd
PathScaleProjection
	.byte package.PROJECTION_PATH, 0
	.word paths.STEP_BYTES
	.long PathScale-Package
	.word $ffff, 0
PathUnwrapProjection
	.byte package.PROJECTION_PATH, 0
	.word paths.STEP_BYTES*2
	.long PathUnwrapScale-Package
	.word $ffff, 0
PathCases
	.long PathSectionProduct, PathSectionProductEnd, PathScaleProjection, paths.STATUS_MALFORMED, 1, 0, PATH_SECTION_STATUS, PATH_SECTION_OBSERVATION
	.long PathThreeProduct, PathThreeProductEnd, PathScaleProjection, paths.STATUS_MALFORMED, 0, 0, PATH_ABSOLUTE_THREE_STATUS, PATH_ABSOLUTE_THREE_OBSERVATION
	.long PathTwoProduct, PathTwoProductEnd, PathScaleProjection, paths.STATUS_OK, 0, 1, PATH_ABSOLUTE_TWO_STATUS, PATH_ABSOLUTE_TWO_OBSERVATION
	.long PathSectionProduct, PathSectionProductEnd, PathUnwrapProjection, paths.STATUS_MALFORMED, 0, 0, PATH_STRUCTURAL_STATUS, PATH_STRUCTURAL_OBSERVATION
IntervalCases
	.long IntervalHoleProgram, IntervalHoleProgramEnd-IntervalHoleProgram, 7, -1, 1, 1, 36
	.long IntervalHoleProgram, IntervalHoleProgramEnd-IntervalHoleProgram, 7, 1, 2, 0, 37
	.long IntervalHoleProgram, IntervalHoleProgramEnd-IntervalHoleProgram, 7, -129, -1, 1, 38
	.long IntervalHoleProgram, IntervalHoleProgramEnd-IntervalHoleProgram, 7, 2, 1, 1, 39
	.long IntervalLaterProgram, IntervalLaterProgramEnd-IntervalLaterProgram, 7, 130, 200, 1, 40
	.long IntervalHoleProgram, IntervalHoleProgramEnd-IntervalHoleProgram, 3, 1, 2, 1, 41
	.long IntervalHoleProgram, IntervalHoleProgramEnd-IntervalHoleProgram, 99, 1, 2, 1, 42
	.long IntervalOverflowProgram, IntervalOverflowProgramEnd-IntervalOverflowProgram, 9, $80000000, $80000000, 1, 43
; Serialized project fields: input,width,BE,base,LE adjustment,
; reject unresolved,LE placeholder,signed range,no relocation.
RELATIVE_INPUT_PROJECT	.macro input
	.byte execution.FIXUP_OP_PROJECT,.input,2,0,2,2,0,0,0,0,0,0,0,0,0,0
.endmacro
RELATIVE_PROJECT	.macro
	.RELATIVE_INPUT_PROJECT 0
.endmacro
IDENTITY_PROJECT	.macro input, base, adjustment
	.byte execution.FIXUP_OP_PROJECT_TRANSFORMED,.input,2,0,.base,.adjustment,0,0,0,0,0,0,0,0,0,0
	.byte execution.FIXUP_TRANSFORM_IDENTITY
.endmacro
SoleRelativeProgram
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
SoleRelativeProgramEnd
IdentityRelativeProgram
	.IDENTITY_PROJECT 0,2,2
	.byte execution.FIXUP_OP_END
IdentityRelativeProgramEnd
NonidentityRelativeProgram
	.byte execution.FIXUP_OP_PROJECT_TRANSFORMED,0,2,0,2,2,0,0,0,0,0,0,0,0,0,0
	.byte execution.FIXUP_TRANSFORM_ALIGNED_BIT_OR,1,0,0,0,0,0,0,0,execution.FIXUP_OP_END
NonidentityRelativeProgramEnd
RelativeScalarProgram
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_PROJECT,1,2,0,0,0,0,0,0,0,0,0,0,0,0,0,execution.FIXUP_OP_END
RelativeScalarProgramEnd
ScalarRelativeProgram
	.byte execution.FIXUP_OP_PROJECT,1,2,0,0,0,0,0,0,0,0,0,0,0,0,0
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
ScalarRelativeProgramEnd
; Same-source absolute fields are unrepresented; true constants remain valid.
IdentityAbsoluteProgram
	.IDENTITY_PROJECT 0,0,0
	.byte execution.FIXUP_OP_END
IdentityAbsoluteProgramEnd
IdentityConstantProgram
	.IDENTITY_PROJECT 1,0,0
	.byte execution.FIXUP_OP_END
IdentityConstantProgramEnd
MixedRelativeAbsoluteProgram
	.RELATIVE_PROJECT
	.IDENTITY_PROJECT 0,0,0
	.byte execution.FIXUP_OP_END
MixedRelativeAbsoluteProgramEnd
MixedAbsoluteRelativeProgram
	.IDENTITY_PROJECT 0,0,0
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
MixedAbsoluteRelativeProgramEnd
MixedRelativeConstantProgram
	.RELATIVE_PROJECT
	.IDENTITY_PROJECT 1,0,0
	.byte execution.FIXUP_OP_END
MixedRelativeConstantProgramEnd
MixedConstantRelativeProgram
	.IDENTITY_PROJECT 1,0,0
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
MixedConstantRelativeProgramEnd
DoubleRelativeProgram
	.RELATIVE_PROJECT
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
DoubleRelativeProgramEnd
TripleRelativeProgram
	.RELATIVE_PROJECT
	.RELATIVE_PROJECT
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
TripleRelativeProgramEnd
MismatchedRelativeProgram
	.RELATIVE_PROJECT
	.RELATIVE_INPUT_PROJECT 2
	.byte execution.FIXUP_OP_END
MismatchedRelativeProgramEnd
ReverseMismatchedRelativeProgram
	.RELATIVE_INPUT_PROJECT 2
	.RELATIVE_PROJECT
	.byte execution.FIXUP_OP_END
ReverseMismatchedRelativeProgramEnd
SoleFixupInputs
	.byte 1,$40,$10,0,0,0,1
	.byte 7,0,$34,$12,0,0,$ff,$ff
	.byte 7,1,$40,$10,0,0,0,2
	.align 4
SoleFixupIdentities	.long 37,execution.POSITION_FIXUP_NO_ID,38
SoleFixupCases
; First program/bytes, optional next program/bytes, output length,
; sole-field state, output bytes, cancellation state.
	.long RelativeScalarProgram,RelativeScalarProgramEnd-RelativeScalarProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$003e1234,1
	.long ScalarRelativeProgram,ScalarRelativeProgramEnd-ScalarRelativeProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$1234003e,1
	.long SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,0,0,2,execution.POSITION_FIXUP_SINGLE,$003e,1
	.long IdentityRelativeProgram,IdentityRelativeProgramEnd-IdentityRelativeProgram,0,0,2,execution.POSITION_FIXUP_SINGLE,$003e,0
	.long NonidentityRelativeProgram,NonidentityRelativeProgramEnd-NonidentityRelativeProgram,0,0,2,execution.POSITION_FIXUP_UNPROVEN,$003e,0
	.long MixedRelativeAbsoluteProgram,MixedRelativeAbsoluteProgramEnd-MixedRelativeAbsoluteProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$003e1040,execution.POSITION_PROOF_UNPROVEN
	.long MixedAbsoluteRelativeProgram,MixedAbsoluteRelativeProgramEnd-MixedAbsoluteRelativeProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$1040003e,execution.POSITION_PROOF_UNPROVEN
	.long MixedRelativeConstantProgram,MixedRelativeConstantProgramEnd-MixedRelativeConstantProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$003e1234,1
	.long MixedConstantRelativeProgram,MixedConstantRelativeProgramEnd-MixedConstantRelativeProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$1234003e,1
	.long SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,IdentityAbsoluteProgram,IdentityAbsoluteProgramEnd-IdentityAbsoluteProgram,4,execution.POSITION_FIXUP_UNPROVEN,$003e1040,execution.POSITION_PROOF_UNPROVEN
	.long IdentityAbsoluteProgram,IdentityAbsoluteProgramEnd-IdentityAbsoluteProgram,SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,4,execution.POSITION_FIXUP_UNPROVEN,$1040003e,execution.POSITION_PROOF_UNPROVEN
	.long SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,IdentityConstantProgram,IdentityConstantProgramEnd-IdentityConstantProgram,4,execution.POSITION_FIXUP_UNPROVEN,$003e1234,1
	.long IdentityConstantProgram,IdentityConstantProgramEnd-IdentityConstantProgram,SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,4,execution.POSITION_FIXUP_UNPROVEN,$1234003e,1
	.long SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,4,execution.POSITION_FIXUP_UNPROVEN,$003e003e,execution.POSITION_PROOF_MULTIPLE
	.long DoubleRelativeProgram,DoubleRelativeProgramEnd-DoubleRelativeProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$003e003e,execution.POSITION_PROOF_MULTIPLE
	.long TripleRelativeProgram,TripleRelativeProgramEnd-TripleRelativeProgram,0,0,6,execution.POSITION_FIXUP_UNPROVEN,$003e003e,execution.POSITION_PROOF_MULTIPLE
	.long MismatchedRelativeProgram,MismatchedRelativeProgramEnd-MismatchedRelativeProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$003e003e,execution.POSITION_PROOF_UNPROVEN
	.long ReverseMismatchedRelativeProgram,ReverseMismatchedRelativeProgramEnd-ReverseMismatchedRelativeProgram,0,0,4,execution.POSITION_FIXUP_UNPROVEN,$003e003e,execution.POSITION_PROOF_UNPROVEN
	.long MixedRelativeAbsoluteProgram,MixedRelativeAbsoluteProgramEnd-MixedRelativeAbsoluteProgram,SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,6,execution.POSITION_FIXUP_UNPROVEN,$003e1040,execution.POSITION_PROOF_UNPROVEN
	.long IdentityAbsoluteProgram,IdentityAbsoluteProgramEnd-IdentityAbsoluteProgram,DoubleRelativeProgram,DoubleRelativeProgramEnd-DoubleRelativeProgram,6,execution.POSITION_FIXUP_UNPROVEN,$1040003e,execution.POSITION_PROOF_UNPROVEN
	.long MismatchedRelativeProgram,MismatchedRelativeProgramEnd-MismatchedRelativeProgram,SoleRelativeProgram,SoleRelativeProgramEnd-SoleRelativeProgram,6,execution.POSITION_FIXUP_UNPROVEN,$003e003e,execution.POSITION_PROOF_UNPROVEN
SoleFixupCasesEnd
	.align 4
; program/bytes,input,capacity,expected failure,length,first four output bytes.
TruncatedScalarCases
	.long TruncatedByte,5,ScalarNegative,1,0,1,$ff000000
	.long TruncatedWordLe,5,ScalarNegative,2,0,2,$ffff0000
	.long TruncatedWordLe,5,ScalarNegative,1,1,0,0
	.long TruncatedMissingInput,5,ScalarNegative,4,1,0,0
	.long TruncatedHeader,2,ScalarNegative,4,1,0,0
	.long TruncatedWordLe,4,ScalarNegative,4,1,0,0
	.long TruncatedBadWidth,5,ScalarNegative,4,1,0,0
	.long TruncatedBadEndian,5,ScalarNegative,4,1,0,0
	.long TruncatedLongBe,5,ScalarMinimum,4,0,4,$80000000
	.long TruncatedLongLe,5,ScalarMinimum,4,0,4,$00000080
	.long TruncatedWordLe,5,ScalarOverWord,2,0,2,0
	.long CheckedWord,21,ScalarFour,2,0,2,$00040000
	.long CheckedWord,21,ScalarNegative,4,1,0,0
	.long CheckedWord,21,ScalarOverWord,4,1,0,0
	.long Truncated24Be,5,ScalarOverWord,3,0,3,$01000000
	.long Truncated24Le,5,ScalarOverWord,3,0,3,$00000100
TruncatedScalarCasesEnd
TruncatedByte	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,1,0,$ff
TruncatedWordLe	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,2,1,$ff
TruncatedMissingInput	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,1,2,0,$ff
TruncatedHeader	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0
TruncatedBadWidth	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,5,0,$ff
TruncatedBadEndian	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,2,2,$ff
Truncated24Be	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,3,0,$ff
Truncated24Le	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,3,1,$ff
TruncatedLongBe	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,4,0,$ff
TruncatedLongLe	.byte execution.ENCODING_OP_TRUNCATED_SCALAR,0,4,1,$ff
; Ordinary checked scalar retains its inclusive unsigned word range.
CheckedWord	.byte execution.ENCODING_OP_SCALAR,0,2,0,0,0,0,0,0,0,0,0,$ff,$ff,0,0,0,0,0,0,$ff
ScalarFour	.byte 4,0,0,0
ScalarNegative	.byte $ff,$ff,$ff,$ff
ScalarMinimum	.byte 0,0,0,$80
ScalarOverWord	.byte 0,0,1,0
	.align 4

DosName
	.dos.libraryName
; The parity runner uses CD Work:. Relative output also permits a caller-owned
; working directory when this same probe executes on hardware.
OutputPath	.byte "output.bin", 0
	.endsection
	.section bss, kind=bss
	.priv
	.align 4
SoleFixupContext	.res byte, execution.CONTEXT_BYTES
SoleFixupOutput	.res byte, 8
MutationSnapshot	.res byte, encoding.RESULT_BYTES
Context	.res byte, package.CONTEXT_BYTES
Values	.res byte, SYMBOL_COUNT*8
Defined	.res byte, SYMBOL_COUNT
SectionIds	.res byte, SYMBOL_COUNT
	.align 4
IdentityOwner	.res byte, values.OWNER_BYTES
CandidateOwner	.res byte, values.OWNER_BYTES
CandidateActivity	.res byte, activity.STATE_BYTES
CandidateInventory	.res byte, inventory.STATE_BYTES
CandidateDeclarations	.res byte, 4*inventory.DECL_BYTES
CandidateCurrent	.res long, 4
CandidatePublished	.res long, 4
PathOwner	.res byte, values.OWNER_BYTES
Result	.res byte, 256
ResultBytes	.res long, 1
ReturnCode	.res long, 1
DosBase	.res long, 1
Handle	.res long, 1
	.endsection
	.output "instruction-fixup-identity.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
