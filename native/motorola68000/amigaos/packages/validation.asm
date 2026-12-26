; @opforge-owner: opforge.packages.validation
; Shared structural boundary for embedded and external BS54 packages.
; Checks identity, regions and table records. Preparation policy validation is
; delegated to its shared VM owner; runtime engines retain execution bounds.
	.module opforge.packages.validation
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.packages.names as names
	.use opforge.assembler.layout.state as state
	.use opforge.platform.memory as memory
	.use opforge.vm.tkvm.abi as tokenizer_abi
	.use opforge.vm.prvm.abi as parser_abi
	.use opforge.vm.prvm.packed_branch as branches
	.use opforge.vm.prvm.packed_declaration as declarations
	.use opforge.vm.prvm.packed_text as text
	.use opforge.vm.prvm.packed_metadata as metadata
	.use opforge.vm.prvm.statement_abi as statement_abi
	.use opforge.vm.prvm.statement_compile as statement_compile
	.use opforge.vm.prvm.statement_match as statement_match
	.use opforge.vm.prvm.statement_head as statement_head
	.use opforge.vm.prvm.operand_surface as operandSurface
	.pub
SUCCESS = 0
INVALID = 1
TARGET_LIMIT = 26
COUNT_LIMIT = 65535
ROW_BYTES = package.ROW_BYTES
REGISTER_BYTES = package.REGISTER_BYTES
PROGRAM_BYTES = package.PROGRAM_BYTES
ROLE_BYTES = 12
ROLE_LIMIT = 16
TOKENIZER_MIN_BYTES = package.TOKENIZER_BYTES+4
	.priv
DictionaryRange	.struct
Pointer	.long ?
Remaining	.long ?
Offset	.long ?
	.endstruct
DICTIONARY_RANGE_BYTES = DictionaryRange.Offset+4
DICTIONARY_WORK_BYTES = 2*DICTIONARY_RANGE_BYTES
	.pub
	.section code, kind=code
; A0=BS54 bytes,D0=readable length,A1=optional expected canonical NUL key.
; D0/CCR=status. Preserves all other registers; no allocation or mutation.
; Readable length is trusted; every package read stays inside that span.
; Success admits one immutable full capsule to preparation and tokenizer setup;
; clients retain it until all sessions finish. Runtime-only prefixes are separate.
validate	.block
	movem.l d1/a2, -(sp)
	moveq #0, d1
	suba.l a2, a2
	bsr.w validateWithCommon
	movem.l (sp)+, d1/a2
	tst.l d0
	rts
	.bend  ; validate

; As validate, with A2/D1 the established family lease bytes and extent.
; Compact allocations carry their checked common pointer before the capsule.
validateWithCommon	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -DICTIONARY_WORK_BYTES(sp), sp
	move.l a2, DictionaryRange.Pointer(sp)
	move.l d1, DictionaryRange.Remaining(sp)
	clr.l DictionaryRange.Offset(sp)
	movea.l a0, a4
	movea.l a1, a5
	move.l d0, d7
	cmpi.l #package.HEADER_BYTES, d7
	blo.w bad
	cmpi.l #memory.LIMIT, d7
	bhi.w bad
	move.l a4, d0
	btst #0, d0
	bne.w bad
	add.l d7, d0
	bcs.w bad
	cmpi.l #package.MAGIC, package.Header.Magic(a4)
	bne.w bad
	cmp.l package.Header.Bytes(a4), d7
	bne.w bad
	move.l package.Header.NameDomain(a4), d0
	or.l package.Header.NameDomainLow(a4), d0
	beq.w bad
	move.l package.Header.DictionaryCapacity(a4), d0
	cmpi.l #COUNT_LIMIT, d0
	bhi.w bad
	cmp.l package.Header.DictionaryCount(a4), d0
	blo.w bad
	move.w package.Header.CpuName(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.FillDirective(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.BuiltinLenName(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.BuiltinSplitName(a4), d1
	cmp.w package.Header.NameCount(a4), d1
	bhs.w bad
	cmp.w d0, d1
	beq.w bad
	move.w package.Header.ErrorDirective(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.WarningDirective(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.DsDirective(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.ForDirective(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.Header.EndforDirective(a4), d1
	cmp.w package.Header.NameCount(a4), d1
	bhs.w bad
	cmp.w d0, d1
	beq.w bad
	move.l package.Header.RuntimeBytes(a4), d4
	cmpi.l #package.HEADER_BYTES, d4
	blo.w bad
	cmp.l d7, d4
	bhi.w bad
	btst #0, d4
	bne.w bad
	move.l package.Header.TargetOffset(a4), d0
	moveq #0, d1
	move.w package.Header.TargetBytes(a4), d1
	beq.w bad
	cmpi.w #TARGET_LIMIT, d1
	bhi.w bad
	move.w package.Header.TargetFlags(a4), d2
	andi.w #$ff-package.TARGET_PRESERVE_WRAPPERS-package.TARGET_NESTED_PATHS-package.TARGET_ADDITIVE_PATHS-package.TARGET_WHOLE_REGISTER_LIST-package.TARGET_ABSOLUTE_FACTS-package.TARGET_DEFAULT_SCALAR, d2
	bne.w bad
	move.b package.Header.TargetFlags(a4), d2
	sne d2
	btst #4, package.Header.TargetFlags+1(a4)
	sne d3
	cmp.b d3, d2
	bne.w bad
	move.l #package.HEADER_BYTES, d3
	bsr.w span
	bne.w bad
	moveq #0, d2
keyByte
	move.b 0(a3, d2.l), d0
	cmpi.b #'_', d0
	beq.w keyNext
	cmpi.b #'-', d0
	beq.w keyNext
	cmpi.b #'0', d0
	blo.w bad
	cmpi.b #'9', d0
	bls.w keyNext
	cmpi.b #'A', d0
	blo.w bad
	cmpi.b #'Z', d0
	bls.w keyNext
	cmpi.b #'a', d0
	blo.w bad
	cmpi.b #'z', d0
	bhi.w bad
keyNext
	addq.l #1, d2
	cmp.l d1, d2
	blo.w keyByte
	move.l a5, d0
	beq.w tables
	moveq #0, d2
identity
	move.b 0(a5, d2.l), d0
	beq.w bad
	cmp.b 0(a3, d2.l), d0
	bne.w bad
	addq.l #1, d2
	cmp.l d1, d2
	blo.w identity
	tst.b 0(a5, d2.l)
	bne.w bad
tables
	move.l package.Header.MemberBindings(a4), d0
	move.l package.Header.MemberBindingCount(a4), d2
	moveq #package.MEMBER_BINDING_BYTES, d1
	bsr.w table
	bne.w bad
	move.l package.Header.MemberBindingCount(a4), d6
memberLoop
	tst.l d6
	beq.w candidateTables
	move.w package.MemberBinding.Name(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w package.MemberBinding.Field(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	tst.w package.MemberBinding.Reserved(a3)
	bne.w bad
	adda.w #package.MEMBER_BINDING_BYTES, a3
	subq.l #1, d6
	bra.w memberLoop
candidateTables
	move.l package.Header.DiagnosticPool(a4), d0
	beq.w candidateRows
	btst #0, d0
	bne.w bad
	cmpi.l #package.HEADER_BYTES, d0
	blo.w bad
	move.l d0, d3
	move.l package.Header.RuntimeBytes(a4), d4
	moveq #2, d1
	bsr.w span
	bne.w bad
	moveq #0, d0
	move.w (a3), d0
	beq.w candidateBounds
	bsr.w validateMessageTemplate
	bne.w bad
candidateBounds
	move.l #package.HEADER_BYTES, d3
candidateRows
	move.l package.Header.Rows(a4), d0
	move.l package.Header.RowCount(a4), d2
	moveq #ROW_BYTES, d1
	bsr.w table
	bne.w bad
	move.l package.Header.RowCount(a4), d6
candidateLoop
	tst.l d6
	beq.w registerTable
	cmpi.b #13, package.Row.RequiredForm2(a3)
	bhi.w bad
	moveq #0, d0
	move.w package.Row.Diagnostic(a3), d0
	cmpi.b #package.RECIPE_DIAGNOSTIC, package.Row.Recipe(a3)
	bne.w messageReference
	tst.w d0
	beq.w bad
	cmpi.b #package.DIAGNOSTIC_SHAPE, package.Row.Shape(a3)
	bne.w bad
	cmpi.w #16, package.Row.InputCount(a3)
	bhi.w bad
	cmpi.b #package.OPERAND_LIMIT, package.Row.Program+1(a3)
	bhi.w bad
	cmpi.b #1, package.Row.Program(a3)
	bhi.w bad
	move.w package.Row.TableProgram(a3), d1
	cmpi.w #$ffff, d1
	beq.w messageReference
	andi.w #$7fff, d1
	cmpi.w #package.DIAGNOSTIC_TUPLE_SECOND*256+package.OPERAND_LIMIT-1, d1
	bhi.w bad
	cmpi.b #package.OPERAND_LIMIT, d1
	bhs.w bad
messageReference
	tst.w d0
	beq.w roleReserved
	bsr.w validateMessageTemplate
	bne.w bad
roleReserved
	tst.w package.Row.RoleReserved(a3)
	bne.w bad
	moveq #0, d1
	move.w package.Row.RoleCount(a3), d1
	cmpi.w #ROLE_LIMIT, d1
	bhi.w bad
	move.l package.Row.RoleInputs(a3), d0
	tst.w d1
	bne.w roleSpan
	tst.l d0
	bne.w bad
	bra.w nextCandidate
roleSpan
	btst #0, d0
	bne.w bad
	mulu.w #ROLE_BYTES, d1
	move.l a3, -(sp)
	bsr.w span
	movea.l (sp)+, a3
	bne.w bad
nextCandidate
	adda.w #ROW_BYTES, a3
	subq.l #1, d6
	bra.w candidateLoop
registerTable
	move.l package.Header.RegisterRows(a4), d0
	move.l package.Header.RegisterCount(a4), d2
	moveq #REGISTER_BYTES, d1
	bsr.w table
	bne.w bad
	move.l package.Header.Programs(a4), d0
	move.l package.Header.ProgramCount(a4), d2
	moveq #PROGRAM_BYTES, d1
	bsr.w table
	bne.w bad
	movea.l a3, a2
	move.l package.Header.ProgramCount(a4), d6
programLoop
	tst.l d6
	beq.w preparation
	cmpi.w #package.PROGRAM_FIXED, package.Program.Kind(a2)
	blo.w bad
	cmpi.w #package.PROGRAM_VALUE, package.Program.Kind(a2)
	bhi.w bad
	move.w package.Program.Context(a2), d0
	beq.w programSpan
	cmpi.w #package.PROGRAM_VALUE, package.Program.Kind(a2)
	bne.w bad
	cmpi.w #package.PROGRAM_CONTEXT_PC, d0
	beq.w programSpan
	cmpi.w #package.PROGRAM_CONTEXT_SYMBOL, d0
	beq.w programSpan
	subi.w #package.PROGRAM_CONTEXT_STATE, d0
	move.l a2, -(sp)
	movea.l a4, a2
	jsr state.read
	movea.l (sp)+, a2
	bne.w bad
programSpan
	move.l package.Program.Offset(a2), d0
	btst #0, d0
	bne.w bad
	move.l package.Program.Bytes(a2), d1
	beq.w bad
	bsr.w span
	bne.w bad
	adda.w #PROGRAM_BYTES, a2
	subq.l #1, d6
	bra.w programLoop
preparation
	move.l package.Header.LoopPlan(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.LoopPlanBytes(a4), d1
	cmpi.l #parser_abi.LOOP_PROGRAM_BYTES, d1
	bne.w bad
	bsr.w span
	bne.w bad
	cmpi.b #parser_abi.OP_LOOP_HEADER, (a3)
	bne.w bad
	cmpi.b #parser_abi.OP_PUBLISH, parser_abi.LoopProgram.Publish(a3)
	bne.w bad
	tst.b parser_abi.LoopProgram.End(a3)
	bne.w bad
	move.w parser_abi.LoopProgram.ForHigh(a3), d0
	cmp.w package.Header.ForDirective(a4), d0
	bne.w bad
	moveq #0, d0
	move.b parser_abi.LoopProgram.InHigh(a3), d0
	lsl.w #8, d0
	move.b parser_abi.LoopProgram.InLow(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.b parser_abi.LoopProgram.EndforHigh(a3), d0
	lsl.w #8, d0
	move.b parser_abi.LoopProgram.EndforLow(a3), d0
	cmp.w package.Header.EndforDirective(a4), d0
	bne.w bad
	move.b parser_abi.LoopProgram.WhileHigh(a3), d0
	lsl.w #8, d0
	move.b parser_abi.LoopProgram.WhileLow(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.b parser_abi.LoopProgram.EndwhileHigh(a3), d0
	lsl.w #8, d0
	move.b parser_abi.LoopProgram.EndwhileLow(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	moveq #0, d0
	move.w parser_abi.LoopProgram.BforHigh(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	moveq #0, d0
	move.w parser_abi.LoopProgram.BwhileHigh(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.l package.Header.BranchPlan(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.BranchPlanBytes(a4), d1
	cmpi.l #branches.PROGRAM_BYTES, d1
	bne.w bad
	bsr.w span
	bne.w bad
	cmpi.b #branches.OPCODE, branches.Program.Opcode(a3)
	bne.w bad
	cmpi.b #branches.HEAD_COUNT, branches.Program.Count(a3)
	bne.w bad
	cmpi.b #parser_abi.OP_PUBLISH, branches.Program.Publish(a3)
	bne.w bad
	tst.b branches.Program.End(a3)
	bne.w bad
	lea branches.Program.Rows(a3), a2
	moveq #1, d6
branchRows
	move.w (a2), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	cmp.b branches.Row.Role(a2), d6
	bne.w bad
	moveq #0, d0
	cmpi.w #branches.GUARD, d6
	beq.w branchExpression
	cmpi.w #branches.MATCH, d6
	beq.w branchExpression
	cmpi.w #branches.CASE, d6
	beq.w branchExpression
	cmpi.w #branches.ELSEIF, d6
	bhi.w branchPolicy
branchExpression
	moveq #1, d0
branchPolicy
	cmp.b branches.Row.Expression(a2), d0
	bne.w bad
	addq.w #1, d6
	adda.w #branches.ROW_BYTES, a2
	cmpi.w #branches.HEAD_COUNT+1, d6
	blo.w branchRows
	move.l package.Header.TextPlan(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.TextPlanBytes(a4), d1
	cmpi.l #text.PROGRAM_BYTES, d1
	bne.w bad
	bsr.w span
	bne.w bad
	movem.l d2-d7/a0-a2, -(sp)
	movea.l a3, a1
	moveq #0, d0
	suba.l a0, a0
	jsr text.nameRole
	movem.l (sp)+, d2-d7/a0-a2
	tst.l d0
	bne.w bad
	lea text.PROGRAM_HEADER(a3), a2
	moveq #text.HEAD_COUNT-1, d6
textNames
	moveq #0, d0
	move.b text.DIRECTIVE_ID(a2), d0
	lsl.w #8, d0
	move.b text.DIRECTIVE_ID+1(a2), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	adda.w #text.DIRECTIVE_BYTES, a2
	dbra d6, textNames
	move.l package.Header.ExpressionPlan(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.ExpressionPlanBytes(a4), d1
	beq.w bad
	cmpi.l #65535, d1
	bhi.w bad
	bsr.w span
	bne.w bad
	movea.l a4, a2
	jsr state.validate
	bne.w bad
	move.l package.Header.DeclarationPlan(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.DeclarationPlanBytes(a4), d1
	bsr.w span
	bne.w bad
	movea.l a3, a0
	move.l package.Header.DeclarationPlanBytes(a4), d0
	jsr declarations.validateProgram
	bne.w bad
	addq.l #2, a3
	moveq #2, d6
declarationRow
	moveq #0, d0
	move.b (a3), d0
	lsl.w #8, d0
	move.b 1(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	cmpi.b #1, 2(a3)
	blo.w bad
	cmpi.b #2, 2(a3)
	bhi.w bad
	addq.l #3, a3
	dbra d6, declarationRow
	moveq #0, d0
	move.b (a3), d0
	lsl.w #8, d0
	move.b 1(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.l package.Header.HeadPolicy(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.HeadPolicyBytes(a4), d1
	cmpi.l #4, d1
	bne.w bad
	bsr.w span
	bne.w bad
	moveq #0, d0
	move.w package.Header.EmitDirective(a4), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	tst.w package.Header.WordBytes(a4)
	beq.w bad
	move.l package.Header.DataPlan(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.DataPlanBytes(a4), d1
	cmpi.l #18, d1
	bne.w bad
	bsr.w span
	bne.w bad
	move.l d4, d3
	move.l d7, d4
	suba.l a5, a5
	move.l package.Header.DictionaryCount(a4), d6
	move.l package.Header.Dictionary(a4), d5
	btst #0, d5
	bne.w bad
	tst.l d5
	bpl.w dictionaryLoop
	movea.l DictionaryRange.Pointer(sp), a2
	move.l a2, d0
	beq.w bad
	cmpa.l package.CAPSULE_COMMON_POINTER(a4), a2
	bne.w bad
	andi.l #package.DICTIONARY_OFFSET_MASK, d5
	cmp.l d3, d5  ; dictionary follows the immutable runtime prefix
	bne.w bad
	move.l d5, d0
	move.l d6, d1
	add.l d1, d1
	addi.l #package.SHARED_DICTIONARY_BYTES, d1
	bsr.w span
	bne.w bad
	move.l DictionaryRange.Remaining(sp), d0
	cmp.l package.SharedDictionary.CommonBytes(a3), d0
	bne.w bad
	move.l d5, d0
	add.l d1, d0
	move.l package.SharedDictionary.LocalBytes(a3), d1
	cmpi.l #package.DICTIONARY_REFERENCE_LIMIT, d1
	bhi.w bad
	btst #0, d1
	bne.w bad
	move.l d0, d2
	add.l d1, d2
	cmp.l package.Header.Tokenizer(a4), d2
	bne.w bad
	bsr.w span
	bne.w bad
	move.l a3, DICTIONARY_RANGE_BYTES+DictionaryRange.Pointer(sp)
	move.l d1, DICTIONARY_RANGE_BYTES+DictionaryRange.Remaining(sp)
	clr.l DICTIONARY_RANGE_BYTES+DictionaryRange.Offset(sp)
	addi.l #package.SHARED_DICTIONARY_BYTES, d5
dictionaryLoop
	tst.l d6
	beq.w tokenizer
	tst.l package.Header.Dictionary(a4)
	bmi.w sharedEntry
	move.l d5, d0
	moveq #package.DICTIONARY_ENTRY_BYTES, d1
	bsr.w span
	bne.w bad
	moveq #0, d1
	move.w package.DictionaryEntry.Length(a3), d1
	beq.w bad
	addi.l #package.DICTIONARY_ENTRY_BYTES+1, d1
	andi.l #$fffffffe, d1
	move.l d5, d0
	bsr.w span
	bne.w bad
	add.l d1, d5
	bra.w validateEntry
sharedEntry
	moveq #0, d0
	move.w 0(a4, d5.l), d0
	addq.l #2, d5
	movea.l sp, a2
	btst #package.DICTIONARY_COMMON_BIT, d0
	bne.w sharedRange
	adda.w #DICTIONARY_RANGE_BYTES, a2
sharedRange
	andi.w #package.DICTIONARY_REFERENCE_MASK, d0
	cmp.l DictionaryRange.Offset(a2), d0
	bne.w bad
	cmpi.l #package.DICTIONARY_ENTRY_BYTES, DictionaryRange.Remaining(a2)
	blo.w bad
	movea.l DictionaryRange.Pointer(a2), a3
	moveq #0, d1
	move.w package.DictionaryEntry.Length(a3), d1
	beq.w bad
	addi.l #package.DICTIONARY_ENTRY_BYTES+1, d1
	andi.l #$fffffffe, d1
	cmp.l DictionaryRange.Remaining(a2), d1
	bhi.w bad
	add.l d1, DictionaryRange.Pointer(a2)
	sub.l d1, DictionaryRange.Remaining(a2)
	add.l d1, DictionaryRange.Offset(a2)
validateEntry
	cmpi.b #package.DICTIONARY_OPERAND_CALL, package.DictionaryEntry.Roles(a3)
	bne.w ordinaryRoles
	tst.b package.DictionaryEntry.Qualifier(a3)
	bne.w bad
	bra.w dictionaryName
ordinaryRoles
	cmpi.b #package.DICTIONARY_ROLE_ALLOWED, package.DictionaryEntry.Roles(a3)
	bhi.w bad
dictionaryName
	move.w package.DictionaryEntry.Name(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	btst #package.DICTIONARY_LEXICAL_NAMED_BIT, package.DictionaryEntry.Roles(a3)
	beq.w dictionaryCpuArgument
	btst #package.DICTIONARY_REGISTER_OR_NAMED_BIT, package.DictionaryEntry.Roles(a3)
	beq.w bad
dictionaryCpuArgument
	btst #package.DICTIONARY_CPU_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	beq.w dictionaryBuiltin
	cmpi.b #package.DICTIONARY_CPU_ARGUMENT, package.DictionaryEntry.Roles(a3)
	bne.w bad
	tst.b package.DictionaryEntry.Qualifier(a3)
	bne.w bad
	bra.w dictionaryNext
dictionaryBuiltin
	btst #package.DICTIONARY_BUILTIN_BIT, package.DictionaryEntry.Roles(a3)
	beq.w dictionaryNext
	moveq #0, d1
	cmp.w package.Header.BuiltinLenName(a4), d0
	beq.w builtinRole
	cmp.w package.Header.BuiltinSplitName(a4), d0
	bne.w bad
	moveq #1, d1
builtinRole
	tst.b package.DictionaryEntry.Qualifier(a3)
	bne.w bad
	move.l a5, d0
	bset d1, d0
	bne.w bad
	movea.l d0, a5
dictionaryNext
	subq.l #1, d6
	bra.w dictionaryLoop
tokenizer
	move.l a5, d0
	cmpi.l #3, d0
	bne.w bad
	; Validate a direct dictionary's start even when there are no entries.
	move.l package.Header.Dictionary(a4), d0
	bmi.w sharedEnd
	moveq #0, d1
	bsr.w span
	bne.w bad
	bra.w tokenizerSpan
sharedEnd
	move.l DictionaryRange.Remaining(sp), d0
	or.l DICTIONARY_RANGE_BYTES+DictionaryRange.Remaining(sp), d0
	bne.w bad
tokenizerSpan
	move.l package.Header.Tokenizer(a4), d0
	btst #0, d0
	bne.w bad
	move.l package.Header.TokenizerBytes(a4), d1
	cmpi.l #TOKENIZER_MIN_BYTES, d1
	blo.w bad
	bsr.w span
	bne.w bad
	cmpi.w #tokenizer_abi.CASE_UPPER, package.Tokenizer.CaseRule(a3)
	bhi.w bad
	moveq #0, d2
	move.w package.Tokenizer.States(a3), d2
	beq.w bad
	moveq #0, d0
	move.w package.Tokenizer.Start(a3), d0
	cmp.l d2, d0
	bhs.w bad
	lsl.l #2, d2
	addi.l #package.TOKENIZER_BYTES, d2
	cmp.l d1, d2
	bhs.w bad
	tst.l package.Tokenizer.StepBudget(a3)
	ble.w bad
	move.l d1, d0
	sub.l d2, d0  ; tokenizer bytecode length, excluding its state table
	moveq #0, d6
	move.w package.Tokenizer.States(a3), d6
	lea package.TOKENIZER_BYTES(a3), a0
tokenizerStates
	move.l (a0)+, d2
	cmp.l d0, d2
	bhs.w bad
	subq.l #1, d6
	bne.w tokenizerStates
	lea package.Header.MacroCall(a4), a2
	bsr.w macro
	bne.w bad
	lea package.Header.MacroHeader(a4), a2
	bsr.w macro
	bne.w bad
	lea package.Header.MacroFragments(a4), a2
	bsr.w macro
	bne.w bad
	lea package.Header.FilePlan(a4), a2
	bsr.w macro
	bne.w bad
	lea package.Header.MetadataPlan(a4), a2
	bsr.w macro
	bne.w bad
	movea.l a3, a0
	move.l d1, d0
	jsr metadata.validate
	bne.w bad
	lea package.Header.StatementCompile(a4), a2
	bsr.w preparationProgram
	bne.w bad
	move.l d1, d0
	jsr statement_compile.validateProgram
	bne.w bad
	lea package.Header.StatementMatch(a4), a2
	bsr.w preparationProgram
	bne.w bad
	move.l d1, d0
	jsr statement_match.validateProgram
	bne.w bad
	lea package.Header.StatementHead(a4), a2
	bsr.w preparationProgram
	bne.w bad
	move.l d1, d0
	jsr statement_head.validateProgram
	bne.w bad
	move.w statement_abi.HeadProgram.Definition(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w statement_abi.HeadProgram.EndMarker(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	; Operand normalization is retained with runtime numeric policy, before
	; the acquisition dictionary. Restore that region's bounds for its span.
	move.l #package.HEADER_BYTES, d3
	move.l package.Header.RuntimeBytes(a4), d4
	lea package.Header.OperandSourcePlan(a4), a2
	bsr.w preparationProgram
	bne.w bad
	move.l d1, d0
	jsr operandSurface.validateProgram
	bne.w bad
	moveq #0, d6
	move.w operandSurface.Plan.Count(a3), d6
	addq.l #operandSurface.PLAN_HEADER_BYTES, a3
operandSourceRow
	tst.l d6
	beq.w accepted
	move.w operandSurface.Row.Mnemonic(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	move.w operandSurface.Row.Callee(a3), d0
	cmp.w package.Header.NameCount(a4), d0
	bhs.w bad
	moveq #0, d0
	move.b operandSurface.Row.Qualifier(a3), d0
	bsr.w qualifierKnown
	bne.w bad
	adda.w #parser_abi.PRVM_OPERAND_SURFACE_ROW_SIZE, a3
	subq.l #1, d6
	bra.w operandSourceRow
accepted
	moveq #SUCCESS, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	lea DICTIONARY_WORK_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; validateWithCommon
	.priv
; D0=encoded qualifier. A4 is the package whose dictionary was validated above.
; Zero is absent; other qualifiers require an existing dictionary witness.
; D0/CCR=status; all other registers preserved.
qualifierKnown	.block
	tst.b d0
	beq.w known
	movem.l d2-d3/a0-a2, -(sp)
	move.b d0, d3
	movea.l a4, a0
	jsr names.begin
	move.l package.Header.DictionaryCount(a4), d2
next
	tst.l d2
	beq.w missing
	jsr names.next
	cmp.b package.DictionaryEntry.Qualifier(a2), d3
	beq.w found
	subq.l #1, d2
	bra.w next
missing
	moveq #INVALID, d0
	bra.w done
found
	moveq #SUCCESS, d0
done
	movem.l (sp)+, d2-d3/a0-a2
	tst.l d0
	rts
known
	moveq #SUCCESS, d0
	rts
	.bend  ; qualifierKnown
; D0=one-based value diagnostic offset,A4=capsule. Validate both templates
; entirely inside the retained runtime region. Preserve row cursor and bounds.
validateMessageTemplate	.block
	movem.l d1-d4/a3, -(sp)
	cmpi.l #3, d0
	blo.w bad
	subq.l #1, d0
	move.l package.Header.DiagnosticPool(a4), d3
	cmpi.l #package.HEADER_BYTES, d3
	blo.w bad
	add.l d3, d0
	bcs.w bad
	move.l package.Header.RuntimeBytes(a4), d4
	moveq #package.DIAGNOSTIC_LENGTHS, d1
	bsr.w span
	bne.w done
	moveq #0, d1
	move.b (a3)+, d1
	moveq #0, d2
	move.b (a3)+, d2
	add.l d2, d1
	beq.w bad
	move.b (a3)+, d2
	add.l d2, d1
	move.b (a3), d2
	add.l d2, d1
	move.l a3, d0
	sub.l a4, d0
	addq.l #1, d0
	bsr.w span
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d4/a3
	tst.l d0
	rts
	.bend  ; validateMessageTemplate
; D0=table offset,D2=count,D1=record bytes. D0/CCR=status,A3=table.
table	.block
	cmpi.l #COUNT_LIMIT, d2
	bhi.w bad
	btst #0, d0
	bne.w bad
	mulu.w d2, d1
	bra.w span
bad
	moveq #INVALID, d0
	rts
	.bend  ; table
; A2=offset/length fields; D3/D4=preparation bounds.
macro	.block
	move.l (a2), d0
	move.l 4(a2), d1
	beq.w bad
	bra.w span
bad
	moveq #INVALID, d0
	rts
	.bend  ; macro
; A2=program offset/length pair; D3/D4=preparation bounds.
; D0/CCR=status; A0/D1=checked program pointer/length for its VM validator.
; A3 is the checked span; other span-helper clobbers are D1/D2.
preparationProgram	.block
	move.l (a2), d0  ; package.PreparationProgram.Offset (zero offset)
	btst #0, d0
	bne.w bad
	move.l package.PreparationProgram.Bytes(a2), d1
	beq.w bad
	bsr.w span
	bne.w bad
	movea.l a3, a0
	moveq #SUCCESS, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; preparationProgram
; D0=offset,D1=bytes,D3=lower bound,D4=upper bound. A3=checked span.
; Subtraction avoids overflow in offset+length. D5-D7 and D1 preserved.
span	.block
	cmp.l d3, d0
	blo.w bad
	cmp.l d4, d0
	bhi.w bad
	move.l d4, d2
	sub.l d0, d2
	cmp.l d2, d1
	bhi.w bad
	lea 0(a4, d0.l), a3
	moveq #SUCCESS, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; span
	.endsection
	.endmodule
