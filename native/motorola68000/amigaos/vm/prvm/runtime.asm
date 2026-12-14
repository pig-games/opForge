; Native parser VM module for the AmigaOS PRVM runtime.

	.module opforge.vm.prvm.runtime
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.request as request
	.use opforge.vm.prvm.macro_runtime as macro_runtime
	.pub
	.include "../../debug/telemetry_macros.i"

PRVM_DEFAULT_STEP_BUDGET            = 256
PRVM_LEXEME_SCRATCH_CAPACITY        = 256

PRVM_PARSER_KIND_IDENTIFIER         = 1
PRVM_PARSER_KIND_DOT                = 3
PRVM_PARSER_KIND_COLON              = 4
PRVM_PARSER_KIND_OPERATOR           = 5
PRVM_PARSER_KIND_QUESTION           = 6
PRVM_PARSER_KIND_COMMA              = 7

PRVM_OPERATOR_PLUS                  = 1
PRVM_OPERATOR_EQ                    = 2
PRVM_OPERATOR_MULTIPLY              = 3

PRVM_RESUME_MAGIC                   = $50525253

Resume	.struct
Magic	.long ?
Bytes	.word ?
Continuation	.long ?
SlotIndex	.long ?
ProgramCursor	.long ?
ResultCount	.long ?
TokenCursor	.long ?
OperandCount	.long ?
StartToken	.long ?
EndToken	.long ?
.endstruct
PRVM_RESUME_LOCAL_STATE             = Resume.EndToken+4
PRVM_CONTINUATION_PARSE_OPERAND     = 1

PRVM_OPCODE_END                     = $00
PRVM_OPCODE_JUMP                    = $01
PRVM_OPCODE_JUMP_IF_FALSE           = $03
PRVM_OPCODE_CHECKPOINT              = $04
PRVM_OPCODE_ROLLBACK                = $05
PRVM_OPCODE_COMMIT                  = $06
PRVM_OPCODE_PEEK_KIND               = $10
PRVM_OPCODE_IS_EOL                  = $13
PRVM_OPCODE_PEEK_ASSIGNMENT         = $14
PRVM_OPCODE_PEEK_STAR_ORG           = $15
PRVM_OPCODE_ADVANCE                 = $20
PRVM_OPCODE_CONSUME_OPERATOR        = $22
PRVM_OPCODE_LOAD_IDENTIFIER         = $30
PRVM_OPCODE_LOAD_INLINE_TEXT        = $33
PRVM_OPCODE_PARSE_OPTIONAL_LABEL    = $40
PRVM_OPCODE_SCAN_COMMA_BOUNDARIES   = $41
PRVM_OPCODE_PARSE_OPERAND_EXPR      = $50
PRVM_OPCODE_BEGIN_STATEMENT         = $60
PRVM_OPCODE_SET_MNEMONIC            = $62
PRVM_OPCODE_FINISH_LINE             = $64
PRVM_OPCODE_SET_DOT_MNEMONIC        = $65
PRVM_OPCODE_FINISH_ASSIGNMENT       = $66

; A checkpoint preserves the native builder and immutable scan identity.
CheckpointRecord	.struct
Cursor	.long ?
ResultCount	.long ?
ResultBytes	.long ?
OperandCount	.long ?
Finished	.long ?
Label	.long ?
Bool	.long ?
Loaded	.long ?
LoadedColStart	.long ?
LoadedColEnd	.long ?
LoadedOffset	.long ?
LoadedLen	.long ?
LabelColStart	.long ?
LabelColEnd	.long ?
LabelOffset	.long ?
LabelLen	.long ?
ScanValid	.long ?
ScanOrigin	.long ?
ScanEnd	.long ?
ScanNext	.long ?
ScanIndex	.long ?
	.endstruct

LOCAL_LOADED_FLAG                   = 0
LOCAL_LOADED_COL_START              = 4
LOCAL_LOADED_COL_END                = 8
LOCAL_LOADED_LEXEME_OFFSET          = 12
LOCAL_LOADED_LEXEME_LEN             = 16
LOCAL_FINISHED_FLAG                 = 20
LOCAL_STEP_COUNT                    = 24
LOCAL_OPERAND_COUNT                 = 28
LOCAL_EXPR_START_TOKEN              = 32
LOCAL_EXPR_END_TOKEN                = 36
LOCAL_EXPR_SLOT_INDEX               = 40
LOCAL_LABEL_FLAG                    = 44
LOCAL_LABEL_COL_START               = 48
LOCAL_LABEL_COL_END                 = 52
LOCAL_LABEL_LEXEME_OFFSET           = 56
LOCAL_LABEL_LEXEME_LEN              = 60
LOCAL_BOOL_VALUE                    = 64
LOCAL_CHECKPOINT_DEPTH              = 68
LOCAL_SCAN_VALID                    = 72
LOCAL_SCAN_ORIGIN                   = 76
LOCAL_SCAN_END                      = 80
LOCAL_SCAN_NEXT                     = 84
LOCAL_SCAN_INDEX                    = 88
LOCAL_CHECKPOINT_STACK              = 92
LOCAL_CHECKPOINT_RECORD_SIZE        = CheckpointRecord.ScanIndex + 4
LOCAL_CHECKPOINT_MAX_DEPTH          = 4
LOCAL_SIZE                          = LOCAL_CHECKPOINT_STACK + LOCAL_CHECKPOINT_RECORD_SIZE * LOCAL_CHECKPOINT_MAX_DEPTH

PRVM_RESUME_STATE_SIZE              = PRVM_RESUME_LOCAL_STATE + LOCAL_SIZE

	.section data, kind=data

AbiMarker
	.byte "OPFORGE-PRVM-ABI-V1", 0

	.endsection

	.section code, kind=code

	.pub

; ---------------------------------------------------------------------------
; Native parser VM entry.
;
; Call ABI:
; - A0: PRVM_REQUEST_FRAME_V1 pointer
; - D0: request frame size in bytes
;
; Return ABI:
; - D0: PRVM_STATUS_*
; - D1: result record count on success
; - D2: final token cursor or status-specific offset
; - D3: committed result bytes on success
; ---------------------------------------------------------------------------
prvmRun68000	.block
	movem.l d4-d7/a4-a6, -(sp)
	move.l a0, d1  ; null-check the frame before touching any offset fields
	beq.w invalidArgument
	cmpi.l #abi.PRVM_REQUEST_FRAME_SIZE, d0
	blt invalidArgument

	cmpi.w #abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq macroEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_MACRO_FRAGMENTS, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq macroEntry

	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movea.l a0, a4  ; A4 is the stable request-frame base for the runtime run
	suba.l #LOCAL_SIZE, sp  ; fixed native frame mirrors Rust parser VM execution state
	lea 0(sp), a3  ; A3 addresses LOCAL_* slots while opcodes consume A0-A2/D0-D3
	movea.l a3, a0
	move.w #LOCAL_SIZE / 4 - 1, d0
clearLocals
	clr.l (a0)+
	dbra d0, clearLocals
	clr.l d2

	jsr request.header
	bne invalidArgumentWithLocals
	cmpi.w #abi.PRVM_CALL_MODE_START, abi.PRVM_FRAME_CALL_MODE(a4)
	beq validateEntryKind
	cmpi.w #abi.PRVM_CALL_MODE_RESUME, abi.PRVM_FRAME_CALL_MODE(a4)
	bne invalidArgumentWithLocals
validateEntryKind
	cmpi.w #abi.PRVM_ENTRY_KIND_OPASM_STATEMENT, abi.PRVM_FRAME_ENTRY_KIND(a4)  ; current PRVM slice routes opasm statements only
	bne entryBoundary
	cmpi.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	bne invalidArgumentWithLocals
	tst.l abi.PRVM_FRAME_FLAGS(a4)
	bne invalidArgumentWithLocals

	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d6
	bmi invalidArgumentWithLocals
	beq validateTokenBuffer
	move.l abi.PRVM_FRAME_SOURCE_PTR(a4), d0
	beq invalidArgumentWithLocals

validateTokenBuffer
	move.l abi.PRVM_FRAME_TOKEN_COUNT(a4), d4
	bmi invalidArgumentWithLocals
	beq validateLexemeBuffer
	move.l abi.PRVM_FRAME_TOKEN_PTR(a4), d0
	beq invalidArgumentWithLocals

validateLexemeBuffer
	move.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bmi invalidArgumentWithLocals
	beq validateProgramBuffer
	move.l abi.PRVM_FRAME_LEXEME_PTR(a4), d7
	beq invalidArgumentWithLocals

validateProgramBuffer
	move.l abi.PRVM_FRAME_PROGRAM_LEN(a4), d6
	ble invalidProgramAtCursor
	move.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d0
	beq invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_RESULT_PTR(a4), d0
	beq invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d0
	bmi invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_DIAGNOSTIC_PTR(a4), d0
	beq invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_RESUME_PTR(a4), d0
	beq invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_RESUME_CAPACITY(a4), d0
	cmpi.l #PRVM_RESUME_STATE_SIZE, d0
	blt invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_EXPR_REQUEST_PTR(a4), d0
	beq invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_EXPR_REQUEST_SIZE(a4), d0
	cmpi.l #abi.PRVM_EXPR_REQUEST_RECORD_SIZE, d0
	blt invalidArgumentWithLocals
	move.l abi.PRVM_FRAME_EXPR_RESULT_COUNT(a4), d0
	bmi invalidArgumentWithLocals
	beq validateExpressionResultBufferDone
	move.l abi.PRVM_FRAME_EXPR_RESULT_PTR(a4), d7
	beq invalidArgumentWithLocals
validateExpressionResultBufferDone

	movea.l abi.PRVM_FRAME_SOURCE_PTR(a4), a0  ; PRVM consumes one logical line; iterator/router split newlines first
	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d6
	clr.l d0
newlineScanLoop
	cmp.l d6, d0
	bcc newlineScanDone
	cmpi.b #10, 0(a0, d0.l)
	beq newlineUnsupported
	cmpi.b #13, 0(a0, d0.l)
	beq newlineUnsupported
	addq.l #1, d0
	bra newlineScanLoop

newlineUnsupported
	clr.l d1
	move.l d0, d2
	clr.l d3
	moveq #abi.PRVM_STATUS_NEWLINE_UNSUPPORTED, d0
	bra returnWithLocals

newlineScanDone
	movea.l abi.PRVM_FRAME_PROGRAM_PTR(a4), a5
	move.l abi.PRVM_FRAME_PROGRAM_LEN(a4), d6
	lea 0(a5, d6.l), a6
	move.l abi.PRVM_FRAME_STEP_BUDGET(a4), d6
	bgt startProgram
	move.l #PRVM_DEFAULT_STEP_BUDGET, d6

startProgram
	cmpi.w #abi.PRVM_CALL_MODE_RESUME, abi.PRVM_FRAME_CALL_MODE(a4)
	beq resumeFromExpression
	clr.l d1
	clr.l d2
	clr.l d3

programLoop
	move.l LOCAL_STEP_COUNT(a3), d0
	addq.l #1, d0
	move.l d0, LOCAL_STEP_COUNT(a3)
	cmp.l d6, d0
	bhi budgetExceeded
	cmpa.l a6, a5
	bcc invalidProgramAtCursor

	moveq #0, d7
	move.b (a5)+, d7
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	cmpi.b #PRVM_OPCODE_END, d7
	beq opcodeEnd
	cmpi.b #PRVM_OPCODE_JUMP, d7
	beq opcodeJump
	cmpi.b #PRVM_OPCODE_JUMP_IF_FALSE, d7
	beq opcodeJumpIfFalse
	cmpi.b #PRVM_OPCODE_CHECKPOINT, d7
	beq opcodeCheckpoint
	cmpi.b #PRVM_OPCODE_ROLLBACK, d7
	beq opcodeRollback
	cmpi.b #PRVM_OPCODE_COMMIT, d7
	beq opcodeCommit
	cmpi.b #PRVM_OPCODE_PEEK_KIND, d7
	beq opcodePeekKind
	cmpi.b #PRVM_OPCODE_IS_EOL, d7
	beq opcodeIsEol
	cmpi.b #PRVM_OPCODE_PEEK_ASSIGNMENT, d7
	beq opcodePeekAssignment
	cmpi.b #PRVM_OPCODE_PEEK_STAR_ORG, d7
	beq opcodePeekStarOrg
	cmpi.b #PRVM_OPCODE_ADVANCE, d7
	beq opcodeAdvance
	cmpi.b #PRVM_OPCODE_CONSUME_OPERATOR, d7
	beq opcodeConsumeOperator
	cmpi.b #PRVM_OPCODE_LOAD_IDENTIFIER, d7
	beq opcodeLoadIdentifier
	cmpi.b #PRVM_OPCODE_LOAD_INLINE_TEXT, d7
	beq opcodeLoadInlineText
	cmpi.b #PRVM_OPCODE_PARSE_OPTIONAL_LABEL, d7
	beq opcodeParseOptionalLabel
	cmpi.b #PRVM_OPCODE_SCAN_COMMA_BOUNDARIES, d7
	beq opcodeScanCommaBoundaries
	cmpi.b #PRVM_OPCODE_PARSE_OPERAND_EXPR, d7
	beq opcodeParseOperandExpr
	cmpi.b #PRVM_OPCODE_BEGIN_STATEMENT, d7
	beq opcodeBeginStatement
	cmpi.b #PRVM_OPCODE_SET_MNEMONIC, d7
	beq opcodeSetMnemonic
	cmpi.b #PRVM_OPCODE_FINISH_LINE, d7
	beq opcodeFinishLine
	cmpi.b #PRVM_OPCODE_SET_DOT_MNEMONIC, d7
	beq opcodeSetDotMnemonic
	cmpi.b #PRVM_OPCODE_FINISH_ASSIGNMENT, d7
	beq opcodeFinishAssignment
	bra unsupportedOpcode

opcodeEnd
	tst.l LOCAL_FINISHED_FLAG(a3)
	beq invalidProgramAtCursor
	moveq #abi.PRVM_STATUS_OK, d0
	bra returnWithLocals

opcodeJump
	bsr.w readProgramTarget
	bne returnWithLocals
	movea.l d5, a5
	bra programLoop

opcodeJumpIfFalse
	bsr.w readProgramTarget
	bne returnWithLocals
	tst.l LOCAL_BOOL_VALUE(a3)
	bne programLoop
	movea.l d5, a5
	bra programLoop

opcodeCheckpoint
	bsr.w pushCheckpoint
	bne returnWithLocals
	bra programLoop

opcodeRollback
	bsr.w popCheckpointAddress
	bne returnWithLocals
	move.l (a0)+, d2
	move.l (a0)+, d1
	move.l (a0)+, d3
	move.l (a0)+, LOCAL_OPERAND_COUNT(a3)
	move.l (a0)+, LOCAL_FINISHED_FLAG(a3)
	move.l (a0)+, LOCAL_LABEL_FLAG(a3)
	move.l (a0)+, LOCAL_BOOL_VALUE(a3)
	move.l (a0)+, LOCAL_LOADED_FLAG(a3)
	move.l (a0)+, LOCAL_LOADED_COL_START(a3)
	move.l (a0)+, LOCAL_LOADED_COL_END(a3)
	move.l (a0)+, LOCAL_LOADED_LEXEME_OFFSET(a3)
	move.l (a0)+, LOCAL_LOADED_LEXEME_LEN(a3)
	move.l (a0)+, LOCAL_LABEL_COL_START(a3)
	move.l (a0)+, LOCAL_LABEL_COL_END(a3)
	move.l (a0)+, LOCAL_LABEL_LEXEME_OFFSET(a3)
	move.l (a0)+, LOCAL_LABEL_LEXEME_LEN(a3)
	move.l (a0)+, LOCAL_SCAN_VALID(a3)
	move.l (a0)+, LOCAL_SCAN_ORIGIN(a3)
	move.l (a0)+, LOCAL_SCAN_END(a3)
	move.l (a0)+, LOCAL_SCAN_NEXT(a3)
	move.l (a0)+, LOCAL_SCAN_INDEX(a3)
	bra programLoop

opcodeCommit
	bsr.w popCheckpointAddress
	bne returnWithLocals
	bra programLoop

opcodePeekKind
	cmpa.l a6, a5
	bcc invalidProgramAtCursor
	moveq #0, d0
	move.b (a5)+, d0
	bsr.w peekKind
	move.l d0, LOCAL_BOOL_VALUE(a3)
	bra programLoop

opcodeIsEol
	clr.l LOCAL_BOOL_VALUE(a3)
	cmp.l d4, d2
	bcs programLoop
	move.l #1, LOCAL_BOOL_VALUE(a3)
	bra programLoop

opcodePeekAssignment
	clr.l LOCAL_BOOL_VALUE(a3)
	tst.l LOCAL_LABEL_FLAG(a3)
	beq programLoop
	cmp.l d4, d2
	bcc programLoop
	bsr.w currentTokenPtr
	bne returnWithLocals
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_EQ, 0(a1)
	bne programLoop
	move.l #1, LOCAL_BOOL_VALUE(a3)
	bra programLoop

opcodePeekStarOrg
	clr.l LOCAL_BOOL_VALUE(a3)
	tst.l LOCAL_LABEL_FLAG(a3)
	bne programLoop
	move.l d2, d0
	bsr.w tokenPtrByIndex
	bne returnWithLocals
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_MULTIPLY, 0(a1)
	bne programLoop
	move.l d2, d0
	addq.l #1, d0
	cmp.l d4, d0
	bcc programLoop
	bsr.w tokenPtrByIndex
	bne returnWithLocals
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_EQ, 0(a1)
	bne programLoop
	move.l #1, LOCAL_BOOL_VALUE(a3)
	bra programLoop

opcodeAdvance
	cmp.l d4, d2
	bcc programLoop
	addq.l #1, d2
	bra programLoop

opcodeConsumeOperator
	cmpa.l a6, a5
	bcc invalidProgramAtCursor
	moveq #0, d0
	move.b (a5)+, d0
	bsr.w currentTokenPtr
	bne returnWithLocals
	move.w 0(a1), d7
	cmpi.b #PRVM_OPERATOR_PLUS, -1(a5)
	beq consumePlus
	cmpi.b #PRVM_OPERATOR_EQ, -1(a5)
	beq consumeEq
	cmpi.b #PRVM_OPERATOR_MULTIPLY, -1(a5)
	beq consumeMultiply
	bra invalidTokenAtCursor

consumePlus
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_PLUS, d7
	bne invalidTokenAtCursor
	addq.l #1, d2
	bra programLoop

consumeEq
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_EQ, d7
	bne invalidTokenAtCursor
	addq.l #1, d2
	bra programLoop

consumeMultiply
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_MULTIPLY, d7
	bne invalidTokenAtCursor
	addq.l #1, d2
	bra programLoop

opcodeLoadIdentifier
	bsr.w currentTokenPtr
	bne returnWithLocals
	cmpi.w #abi.PRVM_TOKEN_KIND_IDENTIFIER, 0(a1)
	bne invalidTokenAtCursor
	move.l 4(a1), d0
	beq invalidTokenAtCursor
	move.l 8(a1), d7
	cmp.l d0, d7
	bcs invalidTokenAtCursor
	move.l 12(a1), d0
	move.l 16(a1), d7
	beq invalidTokenAtCursor
	move.l d0, d5
	add.l d7, d5
	bcs invalidTokenAtCursor
	cmp.l abi.PRVM_FRAME_LEXEME_LEN(a4), d5
	bhi invalidTokenAtCursor
	move.l 4(a1), LOCAL_LOADED_COL_START(a3)
	move.l 8(a1), LOCAL_LOADED_COL_END(a3)
	move.l 12(a1), LOCAL_LOADED_LEXEME_OFFSET(a3)
	move.l 16(a1), LOCAL_LOADED_LEXEME_LEN(a3)
	move.l #1, LOCAL_LOADED_FLAG(a3)
	bra programLoop

opcodeLoadInlineText
	cmpa.l a6, a5
	bcc invalidProgramAtCursor
	moveq #0, d0
	move.b (a5)+, d0
	move.l d0, d7
	movea.l a5, a0
	adda.l d7, a0
	cmpa.l a6, a0
	bhi invalidProgramAtCursor
	move.l abi.PRVM_FRAME_LEXEME_LEN(a4), d5
	move.l d5, d0
	add.l d7, d0
	bcs invalidProgramAtCursor
	cmpi.l #PRVM_LEXEME_SCRATCH_CAPACITY, d0
	bhi invalidProgramAtCursor
	move.l d5, LOCAL_LOADED_LEXEME_OFFSET(a3)
	move.l d7, LOCAL_LOADED_LEXEME_LEN(a3)
	clr.l LOCAL_LOADED_COL_START(a3)
	move.l d7, LOCAL_LOADED_COL_END(a3)
	move.l d0, abi.PRVM_FRAME_LEXEME_LEN(a4)
	movea.l abi.PRVM_FRAME_LEXEME_PTR(a4), a0
	adda.l d5, a0
	tst.l d7
	beq loadInlineDone

loadInlineCopyLoop
	move.b (a5)+, (a0)+
	subq.l #1, d7
	bne loadInlineCopyLoop

loadInlineDone
	move.l #1, LOCAL_LOADED_FLAG(a3)
	bra programLoop

opcodeParseOptionalLabel
	tst.l d2
	bne programLoop
	movea.l abi.PRVM_FRAME_TOKEN_PTR(a4), a1
	move.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bsr.w leadingLabel
	bne invalidTokenAtCursor
	tst.l d2
	beq programLoop
	move.l 4(a1), LOCAL_LABEL_COL_START(a3)
	move.l 8(a1), LOCAL_LABEL_COL_END(a3)
	move.l 12(a1), LOCAL_LABEL_LEXEME_OFFSET(a3)
	move.l 16(a1), LOCAL_LABEL_LEXEME_LEN(a3)
	move.l #1, LOCAL_LABEL_FLAG(a3)
	bsr.w emitLabelText
	bne returnWithLocals
	bra programLoop

opcodeBeginStatement
	clr.l LOCAL_LOADED_FLAG(a3)
	clr.l LOCAL_FINISHED_FLAG(a3)
	clr.l LOCAL_OPERAND_COUNT(a3)
	clr.l LOCAL_LABEL_FLAG(a3)
	bsr.w emitBeginStatement
	bne returnWithLocals
	bra programLoop

opcodeSetMnemonic
	tst.l LOCAL_LOADED_FLAG(a3)
	beq invalidProgramAtCursor
	bsr.w emitMnemonicText
	bne returnWithLocals
	clr.l LOCAL_LOADED_FLAG(a3)
	bra programLoop

opcodeSetDotMnemonic
	tst.l LOCAL_LOADED_FLAG(a3)
	beq invalidProgramAtCursor
	bsr.w emitDirectiveText
	bne returnWithLocals
	clr.l LOCAL_LOADED_FLAG(a3)
	bra programLoop

opcodeFinishLine
	bsr.w emitFinishLine
	bne returnWithLocals
	move.l #1, LOCAL_FINISHED_FLAG(a3)
	bra programLoop

opcodeFinishAssignment
	tst.l LOCAL_LABEL_FLAG(a3)
	beq invalidProgramAtCursor
	move.l d4, d2
	bsr.w emitFinishLine
	bne returnWithLocals
	move.l #1, LOCAL_FINISHED_FLAG(a3)
	bra programLoop

opcodeScanCommaBoundaries
	move.l #1, LOCAL_SCAN_VALID(a3)
	move.l d2, LOCAL_SCAN_ORIGIN(a3)
	move.l d4, LOCAL_SCAN_END(a3)
	move.l d2, LOCAL_SCAN_NEXT(a3)
	bra programLoop

opcodeParseOperandExpr
	movea.l a5, a0
	adda.l #4, a0
	cmpa.l a6, a0
	bhi invalidProgramAtCursor
	move.b (a5)+, d0
	cmpi.b #$FF, d0
	bne unsupportedOpcode
	move.b (a5)+, d0
	cmpi.b #$FF, d0
	bne unsupportedOpcode
	move.b (a5)+, d0
	cmpi.b #$FF, d0
	bne unsupportedOpcode
	move.b (a5)+, d0
	cmpi.b #$FF, d0
	bne unsupportedOpcode
	tst.l LOCAL_SCAN_VALID(a3)
	beq programLoop
	move.l LOCAL_SCAN_ORIGIN(a3), d0
	cmp.l LOCAL_SCAN_END(a3), d0
	bcc programLoop
	move.l d0, LOCAL_SCAN_NEXT(a3)
	clr.l LOCAL_SCAN_INDEX(a3)
	bra requestOperandAtCursor

requestOperandAtCursor
	bsr.w nextBoundary
	bne returnWithLocals
	move.l LOCAL_OPERAND_COUNT(a3), d0
	move.l d0, LOCAL_EXPR_SLOT_INDEX(a3)
	bsr.w emitOperandTextSpan
	bne returnWithLocals
	bsr.w writeExpressionRequest
	bne returnWithLocals
	bsr.w writeResumeState
	bne returnWithLocals
	move.l LOCAL_EXPR_SLOT_INDEX(a3), d1
	move.l LOCAL_EXPR_START_TOKEN(a3), d2
	move.l #PRVM_RESUME_STATE_SIZE, d3
	moveq #abi.PRVM_STATUS_EXPR_REQUEST, d0
	bra returnWithLocals

resumeFromExpression
	movea.l abi.PRVM_FRAME_RESUME_PTR(a4), a2
	cmpi.l #PRVM_RESUME_MAGIC, Resume.Magic(a2)
	bne invalidResume
	cmpi.w #PRVM_RESUME_STATE_SIZE, Resume.Bytes(a2)
	bne invalidResume
	cmpi.l #PRVM_CONTINUATION_PARSE_OPERAND, Resume.Continuation(a2)
	bne invalidResume
	lea PRVM_RESUME_LOCAL_STATE(a2), a0
	movea.l a3, a1
	move.w #LOCAL_SIZE / 4 - 1, d7
restoreLocals
	move.l (a0)+, (a1)+
	dbra d7, restoreLocals
	move.l Resume.SlotIndex(a2), d0
	cmp.l LOCAL_EXPR_SLOT_INDEX(a3), d0
	bne invalidResume
	move.l Resume.OperandCount(a2), d0
	cmp.l LOCAL_OPERAND_COUNT(a3), d0
	bne invalidResume
	move.l Resume.StartToken(a2), d0
	cmp.l LOCAL_EXPR_START_TOKEN(a3), d0
	bne invalidResume
	move.l Resume.EndToken(a2), d0
	cmp.l LOCAL_EXPR_END_TOKEN(a3), d0
	bne invalidResume
	move.l Resume.SlotIndex(a2), LOCAL_EXPR_SLOT_INDEX(a3)
	move.l Resume.ResultCount(a2), d2
	move.l Resume.TokenCursor(a2), d1
	move.l Resume.OperandCount(a2), LOCAL_OPERAND_COUNT(a3)
	move.l Resume.StartToken(a2), LOCAL_EXPR_START_TOKEN(a3)
	move.l Resume.EndToken(a2), LOCAL_EXPR_END_TOKEN(a3)
	bsr.w validateResumeLocals
	bne invalidResume
	move.l Resume.ProgramCursor(a2), d0
	bsr.w validateContinuationPc
	bne invalidResume
	move.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d0
	add.l Resume.ProgramCursor(a2), d0
	bcs invalidResume
	movea.l d0, a5
	cmpa.l a6, a5
	bcc invalidResume
	move.l d1, d3
	lsl.l #5, d3
	bsr.w validateExpressionResultSlot
	bne returnWithLocals
	move.w 0(a1), -(sp)
	bsr.w emitOperandExprSlot
	bne resumeEmitFailed
	move.w (sp)+, d7
	move.l LOCAL_OPERAND_COUNT(a3), d0
	addq.l #1, d0
	move.l d0, LOCAL_OPERAND_COUNT(a3)
	cmpi.w #abi.PRVM_EXPR_SLOT_READY_ERROR, d7
	beq programLoop
	addq.l #1, LOCAL_SCAN_INDEX(a3)
	move.l LOCAL_SCAN_NEXT(a3), d0
	cmp.l LOCAL_SCAN_END(a3), d0
	bls requestOperandAtCursor
	bra programLoop

resumeEmitFailed
	addq.l #2, sp
	bra returnWithLocals

entryBoundary
	clr.l d1
	clr.l d2
	clr.l d3
	moveq #abi.PRVM_STATUS_ENTRY_BOUNDARY, d0
	bra returnWithLocals

invalidTokenAtCursor
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	bra returnWithLocals

invalidProgramAtCursor
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	bra returnWithLocals

outputOverflow
	moveq #abi.PRVM_STATUS_OUTPUT_OVERFLOW, d0
	rts

unsupportedOpcode
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_UNSUPPORTED_OPCODE, d0
	bra returnWithLocals

invalidResume
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_RESUME, d0
	bra returnWithLocals

expressionResultInvalid
	move.l LOCAL_EXPR_SLOT_INDEX(a3), d1
	clr.l d3
	moveq #abi.PRVM_STATUS_EXPR_RESULT_INVALID, d0
	bra returnWithLocals

budgetExceeded
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_BUDGET_EXCEEDED, d0
	bra returnWithLocals

invalidArgumentWithLocals
	clr.l d1
	clr.l d2
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	bra returnWithLocals

returnWithLocals
	.TELEMETRY_VM_LEAVE
	adda.l #LOCAL_SIZE, sp
	movem.l (sp)+, d4-d7/a4-a6
	rts

macroEntry
	movem.l (sp)+, d4-d7/a4-a6
	jmp macro_runtime.run

invalidArgument
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	clr.l d1
	clr.l d2
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	.TELEMETRY_VM_LEAVE
	movem.l (sp)+, d4-d7/a4-a6
	rts
	.bend  ; prvmRun68000
	
; Cursor-only execution of BeginStatement, ParseOptionalLeadingLabel,
; FinishLine, End. The caller supplies a validated package span and a bounded
; logical prefix. A different program still needs ordinary PRVM execution.
; A0=program,D0=bytes,A1=tokens,D1=lexeme bytes,D3=token count (0..2).
; D0/CCR=status (-1 for another program), D2=cursor. Other registers kept.
HEAD_PROGRAM = (PRVM_OPCODE_BEGIN_STATEMENT<<24)|(PRVM_OPCODE_PARSE_OPTIONAL_LABEL<<16)|(PRVM_OPCODE_FINISH_LINE<<8)|PRVM_OPCODE_END
headCursor	.block
	cmpi.l #4, d0
	bne.w other
	cmpi.l #HEAD_PROGRAM, (a0)
	bne.w other
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d4-d5/d7, -(sp)
	move.l d3, d4
	move.l d1, d0
	bsr.w leadingLabel
	movem.l (sp)+, d4-d5/d7
	bne.w done
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
done
	.TELEMETRY_VM_LEAVE
	rts
other
	moveq #-1, d0
	rts
	.bend  ; headCursor

	.priv
; A1=first token,D4=count,D0=lexeme bytes. D0/CCR=status,D2=cursor.
; Both callers start at token zero. Clobbers D5/D7, preserves A1.
leadingLabel	.block
	moveq #0, d2
	tst.l d4
	beq.w good
	cmpi.w #abi.PRVM_TOKEN_KIND_IDENTIFIER, (a1)
	beq.w name
	cmpi.w #abi.PRVM_TOKEN_KIND_REGISTER, (a1)
	bne.w good
name
	cmpi.l #1, 4(a1)
	beq.w spelling
	; An adjacent colon disambiguates a label even in indented code.
	cmpi.l #2, d4
	blo.w good
	cmpi.w #abi.PRVM_TOKEN_KIND_COLON, abi.PRVM_TOKEN_RECORD_SIZE(a1)
	bne.w good
	move.l abi.PRVM_TOKEN_RECORD_SIZE+4(a1), d5
	cmp.l 8(a1), d5
	bne.w good
spelling
	move.l 12(a1), d5
	move.l 16(a1), d7
	beq.w invalid
	add.l d7, d5
	bcs.w invalid
	cmp.l d0, d5
	bhi.w invalid
	moveq #1, d2
	cmpi.l #2, d4
	blo.w good
	cmpi.w #abi.PRVM_TOKEN_KIND_COLON, abi.PRVM_TOKEN_RECORD_SIZE(a1)
	bne.w good
	move.l abi.PRVM_TOKEN_RECORD_SIZE+4(a1), d0
	cmp.l 8(a1), d0
	bne.w good
	moveq #2, d2
good
	moveq #0, d0
	rts
invalid
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	rts
	.bend  ; leadingLabel

; Walk one retained operand range without changing the token cursor.
; Inputs: local scan next/end, D4 = token count, A3/A4 = state/request.
; Outputs: D0 = status; local expression start/end and scan-next updated.
; Clobbers: D5/D7/A1; D1/D3 cleared only on invalid token.
; CCR: reflects D0; stack depth unchanged.
nextBoundary	.block
	move.l LOCAL_SCAN_NEXT(a3), d5
	move.l d5, LOCAL_EXPR_START_TOKEN(a3)
	; Independent signed depths match the shared Rust boundary walker. Unmatched
	; closes remain negative, so their following commas are not top-level.
	clr.l -(sp)
	clr.l -(sp)
	clr.l -(sp)
findOperandEndLoop
	cmp.l LOCAL_SCAN_END(a3), d5
	bcc operandEndFoundWithDepths
	move.l d5, d0
	bsr.w tokenPtrByIndex
	bne operandTokenInvalid
	move.w 0(a1), d7
	cmpi.w #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d7
	beq operandOpenParen
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d7
	beq operandCloseParen
	cmpi.w #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, d7
	beq operandOpenBracket
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_BRACKET, d7
	beq operandCloseBracket
	cmpi.w #abi.PRVM_TOKEN_KIND_OPEN_BRACE, d7
	beq operandOpenBrace
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, d7
	beq operandCloseBrace
	cmpi.w #abi.PRVM_TOKEN_KIND_COMMA, d7
	bne operandNextToken
	tst.l 0(sp)
	bne operandNextToken
	tst.l 4(sp)
	bne operandNextToken
	tst.l 8(sp)
	beq operandEndFoundWithDepths
	bra operandNextToken
operandOpenParen
	addq.l #1, 0(sp)
	bra operandNextToken
operandCloseParen
	subq.l #1, 0(sp)
	bra operandNextToken
operandOpenBracket
	addq.l #1, 4(sp)
	bra operandNextToken
operandCloseBracket
	subq.l #1, 4(sp)
	bra operandNextToken
operandOpenBrace
	addq.l #1, 8(sp)
	bra operandNextToken
operandCloseBrace
	subq.l #1, 8(sp)
operandNextToken
	addq.l #1, d5
	bra findOperandEndLoop
operandTokenInvalid
	adda.l #12, sp
	rts
operandEndFoundWithDepths
	adda.l #12, sp

operandEndFound
	move.l d5, LOCAL_EXPR_END_TOKEN(a3)
	addq.l #1, d5
	move.l d5, LOCAL_SCAN_NEXT(a3)
	clr.l d0
	rts
	.bend  ; nextBoundary

; Derive spans for ordinary and empty operand ranges.
; Outputs: D0 = status, D5/D7 = columns; clobbers A1.
; CCR: reflects D0.
operandSpan	.block
	move.l LOCAL_EXPR_START_TOKEN(a3), d0
	cmp.l d4, d0
	bcc atEnd
	bsr.w tokenPtrByIndex
	bne return
	move.l 4(a1), d5
	move.l 8(a1), d7
	move.l LOCAL_EXPR_END_TOKEN(a3), d0
	cmp.l LOCAL_EXPR_START_TOKEN(a3), d0
	beq ready
	subq.l #1, d0
	bsr.w tokenPtrByIndex
	bne return
	move.l 8(a1), d7
ready
	clr.l d0
return
	rts
atEnd
	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d5
	addq.l #1, d5
	move.l d5, d7
	clr.l d0
	rts
	.bend  ; operandSpan

; Validate the resumed scan, result counts and checkpoint depth before use.
; Inputs: restored local snapshot/header; outputs D0 = zero iff valid.
; Clobbers: D0/D5/D7/A0. CCR reflects D0.
validateResumeLocals	.block
	cmp.l d4, d2
	bhi invalid
	move.l d1, d0
	lsl.l #5, d0
	move.l d0, d7
	lsr.l #5, d7
	cmp.l d1, d7
	bne invalid
	cmp.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d0
	bhi invalid
	cmp.l LOCAL_STEP_COUNT(a3), d6
	bcs invalid
	cmpi.l #LOCAL_CHECKPOINT_MAX_DEPTH, LOCAL_CHECKPOINT_DEPTH(a3)
	bhi invalid
	cmpi.l #1, LOCAL_SCAN_VALID(a3)
	bne invalid
	move.l LOCAL_SCAN_ORIGIN(a3), d0
	cmp.l LOCAL_SCAN_END(a3), d0
	bhi invalid
	move.l LOCAL_SCAN_END(a3), d7
	cmp.l d4, d7
	bhi invalid
	move.l LOCAL_EXPR_START_TOKEN(a3), d0
	cmp.l LOCAL_SCAN_ORIGIN(a3), d0
	bcs invalid
	cmp.l LOCAL_EXPR_END_TOKEN(a3), d0
	bhi invalid
	move.l LOCAL_EXPR_END_TOKEN(a3), d0
	cmp.l d7, d0
	bhi invalid
	addq.l #1, d0
	cmp.l LOCAL_SCAN_NEXT(a3), d0
	bne invalid
	move.l LOCAL_EXPR_SLOT_INDEX(a3), d0
	cmp.l LOCAL_OPERAND_COUNT(a3), d0
	bne invalid
	move.l LOCAL_SCAN_INDEX(a3), d0
	cmp.l d4, d0
	bhi invalid
	cmpi.l #1, LOCAL_LOADED_FLAG(a3)
	bhi invalid
	cmpi.l #1, LOCAL_LABEL_FLAG(a3)
	bhi invalid
	cmpi.l #1, LOCAL_FINISHED_FLAG(a3)
	bhi invalid
	cmpi.l #1, LOCAL_BOOL_VALUE(a3)
	bhi invalid
	tst.l LOCAL_LOADED_FLAG(a3)
	beq checkLabelSpan
	move.l LOCAL_LOADED_LEXEME_OFFSET(a3), d0
	add.l LOCAL_LOADED_LEXEME_LEN(a3), d0
	bcs invalid
	cmp.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bhi invalid
checkLabelSpan
	tst.l LOCAL_LABEL_FLAG(a3)
	beq checkSavedStates
	move.l LOCAL_LABEL_LEXEME_OFFSET(a3), d0
	add.l LOCAL_LABEL_LEXEME_LEN(a3), d0
	bcs invalid
	cmp.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bhi invalid
checkSavedStates
	move.l LOCAL_CHECKPOINT_DEPTH(a3), d5
	lea LOCAL_CHECKPOINT_STACK(a3), a0
checkCheckpoint
	tst.l d5
	beq valid
	move.l CheckpointRecord.Cursor(a0), d0
	cmp.l d4, d0
	bhi invalid
	move.l CheckpointRecord.ResultCount(a0), d0
	lsl.l #5, d0
	move.l d0, d7
	lsr.l #5, d7
	cmp.l CheckpointRecord.ResultCount(a0), d7
	bne invalid
	cmp.l CheckpointRecord.ResultBytes(a0), d0
	bne invalid
	cmp.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d0
	bhi invalid
	cmpi.l #1, CheckpointRecord.Finished(a0)
	bhi invalid
	cmpi.l #1, CheckpointRecord.Label(a0)
	bhi invalid
	cmpi.l #1, CheckpointRecord.Bool(a0)
	bhi invalid
	cmpi.l #1, CheckpointRecord.Loaded(a0)
	bhi invalid
	tst.l CheckpointRecord.Loaded(a0)
	beq checkpointLabelSpan
	move.l CheckpointRecord.LoadedOffset(a0), d0
	add.l CheckpointRecord.LoadedLen(a0), d0
	bcs invalid
	cmp.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bhi invalid
checkpointLabelSpan
	tst.l CheckpointRecord.Label(a0)
	beq checkpointScan
	move.l CheckpointRecord.LabelOffset(a0), d0
	add.l CheckpointRecord.LabelLen(a0), d0
	bcs invalid
	cmp.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bhi invalid
checkpointScan
	cmpi.l #1, CheckpointRecord.ScanValid(a0)
	bhi invalid
	move.l CheckpointRecord.ScanOrigin(a0), d0
	cmp.l CheckpointRecord.ScanEnd(a0), d0
	bhi invalid
	move.l CheckpointRecord.ScanEnd(a0), d7
	cmp.l d4, d7
	bhi invalid
	addq.l #1, d7
	move.l CheckpointRecord.ScanNext(a0), d0
	cmp.l CheckpointRecord.ScanOrigin(a0), d0
	bcs invalid
	cmp.l d7, d0
	bhi invalid
	cmp.l CheckpointRecord.ScanIndex(a0), d4
	bcs invalid
	adda.l #LOCAL_CHECKPOINT_RECORD_SIZE, a0
	subq.l #1, d5
	bra checkCheckpoint
valid
	clr.l d0
	rts
invalid
	moveq #1, d0
	rts
	.bend  ; validateResumeLocals

; Resume only at a decoded opcode boundary, following dynamic 0x50.
; Inputs: D0 = offset, A2 = resume; outputs D0 = zero iff valid.
; Clobbers: D0/D5/D7/A0-A1. CCR reflects D0.
validateContinuationPc	.block
	cmp.l abi.PRVM_FRAME_PROGRAM_LEN(a4), d0
	bcc invalid
	movea.l abi.PRVM_FRAME_PROGRAM_PTR(a4), a0
	movea.l a0, a1
	adda.l d0, a1
	moveq #0, d5
walk
	cmpa.l a1, a0
	beq found
	bhi invalid
	moveq #0, d7
	move.b (a0)+, d7
	moveq #0, d5
	cmpi.b #PRVM_OPCODE_JUMP, d7
	beq twoBytes
	cmpi.b #PRVM_OPCODE_JUMP_IF_FALSE, d7
	beq twoBytes
	cmpi.b #PRVM_OPCODE_PEEK_KIND, d7
	beq oneByte
	cmpi.b #PRVM_OPCODE_CONSUME_OPERATOR, d7
	beq oneByte
	cmpi.b #PRVM_OPCODE_LOAD_INLINE_TEXT, d7
	beq inlineText
	cmpi.b #PRVM_OPCODE_PARSE_OPERAND_EXPR, d7
	bne walk
	lea 4(a0), a0
	moveq #1, d5
	bra walk
oneByte
	addq.l #1, a0
	bra walk
twoBytes
	addq.l #2, a0
	bra walk
inlineText
	cmpa.l a1, a0
	bcc invalid
	moveq #0, d7
	move.b (a0)+, d7
	adda.l d7, a0
	bra walk
found
	tst.l d5
	beq invalid
	cmpi.l #$FFFFFFFF, -4(a0)
	bne invalid
	clr.l d0
	rts
invalid
	moveq #1, d0
	rts
	.bend  ; validateContinuationPc

currentTokenPtr	.block
	move.l d2, d0
	bra tokenPtrByIndex
	.bend  ; currentTokenPtr

tokenPtrByIndex	.block
	cmp.l d4, d0
	bcc invalidToken
	lsl.l #4, d0
	move.l d0, d7
	lsr.l #4, d7
	lsl.l #2, d7
	add.l d7, d0
	movea.l abi.PRVM_FRAME_TOKEN_PTR(a4), a1
	adda.l d0, a1
	clr.l d0
	rts

invalidToken
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	rts
	.bend  ; tokenPtrByIndex

readProgramTarget	.block
	movea.l a5, a0
	adda.l #2, a0
	cmpa.l a6, a0
	bhi invalidProgram
	moveq #0, d5
	move.b (a5)+, d5
	moveq #0, d7
	move.b (a5)+, d7
	lsl.l #8, d7
	or.l d7, d5
	move.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d0
	add.l d5, d0
	movea.l d0, a0
	cmpa.l a6, a0
	bhi invalidProgram
	move.l a0, d5
	clr.l d0
	rts

invalidProgram
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	rts
	.bend  ; readProgramTarget

pushCheckpoint	.block
	move.l LOCAL_CHECKPOINT_DEPTH(a3), d0
	cmpi.l #LOCAL_CHECKPOINT_MAX_DEPTH, d0
	bcc invalidProgram
	bsr.w checkpointAddressForDepth
	move.l d2, (a0)+
	move.l d1, (a0)+
	move.l d3, (a0)+
	move.l LOCAL_OPERAND_COUNT(a3), (a0)+
	move.l LOCAL_FINISHED_FLAG(a3), (a0)+
	move.l LOCAL_LABEL_FLAG(a3), (a0)+
	move.l LOCAL_BOOL_VALUE(a3), (a0)+
	move.l LOCAL_LOADED_FLAG(a3), (a0)+
	move.l LOCAL_LOADED_COL_START(a3), (a0)+
	move.l LOCAL_LOADED_COL_END(a3), (a0)+
	move.l LOCAL_LOADED_LEXEME_OFFSET(a3), (a0)+
	move.l LOCAL_LOADED_LEXEME_LEN(a3), (a0)+
	move.l LOCAL_LABEL_COL_START(a3), (a0)+
	move.l LOCAL_LABEL_COL_END(a3), (a0)+
	move.l LOCAL_LABEL_LEXEME_OFFSET(a3), (a0)+
	move.l LOCAL_LABEL_LEXEME_LEN(a3), (a0)+
	move.l LOCAL_SCAN_VALID(a3), (a0)+
	move.l LOCAL_SCAN_ORIGIN(a3), (a0)+
	move.l LOCAL_SCAN_END(a3), (a0)+
	move.l LOCAL_SCAN_NEXT(a3), (a0)+
	move.l LOCAL_SCAN_INDEX(a3), (a0)+
	addq.l #1, LOCAL_CHECKPOINT_DEPTH(a3)
	clr.l d0
	rts

invalidProgram
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	rts
	.bend  ; pushCheckpoint

popCheckpointAddress	.block
	move.l LOCAL_CHECKPOINT_DEPTH(a3), d0
	beq invalidProgram
	subq.l #1, d0
	move.l d0, LOCAL_CHECKPOINT_DEPTH(a3)
	bsr.w checkpointAddressForDepth
	clr.l d0
	rts

invalidProgram
	clr.l d1
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	rts
	.bend  ; popCheckpointAddress

checkpointAddressForDepth	.block
	move.l d0, d5
	mulu.w #LOCAL_CHECKPOINT_RECORD_SIZE, d5
	lea LOCAL_CHECKPOINT_STACK(a3), a0
	adda.l d5, a0
	rts
	.bend  ; checkpointAddressForDepth

peekKind	.block
	cmp.l d4, d2
	bcc false
	move.l d2, d5
	lsl.l #4, d5
	move.l d2, d7
	lsl.l #2, d7
	add.l d7, d5
	movea.l abi.PRVM_FRAME_TOKEN_PTR(a4), a1
	adda.l d5, a1
	cmpi.b #PRVM_PARSER_KIND_IDENTIFIER, d0
	beq identifier
	cmpi.b #PRVM_PARSER_KIND_DOT, d0
	beq dot
	cmpi.b #PRVM_PARSER_KIND_COLON, d0
	beq colon
	cmpi.b #PRVM_PARSER_KIND_OPERATOR, d0
	beq operator
	cmpi.b #PRVM_PARSER_KIND_QUESTION, d0
	beq question
	cmpi.b #PRVM_PARSER_KIND_COMMA, d0
	beq comma
	bra false

identifier
	cmpi.w #abi.PRVM_TOKEN_KIND_IDENTIFIER, 0(a1)
	bne false
	moveq #1, d0
	rts

dot
	cmpi.w #abi.PRVM_TOKEN_KIND_DOT, 0(a1)
	bne false
	moveq #1, d0
	rts

colon
	cmpi.w #abi.PRVM_TOKEN_KIND_COLON, 0(a1)
	bne false
	moveq #1, d0
	rts

operator
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_PLUS, 0(a1)
	blt false
	cmpi.w #abi.PRVM_TOKEN_KIND_OP_EQ, 0(a1)
	bgt false
	moveq #1, d0
	rts

question
	clr.l d0
	rts

comma
	cmpi.w #abi.PRVM_TOKEN_KIND_COMMA, 0(a1)
	bne false
	moveq #1, d0
	rts

false
	clr.l d0
	rts
	.bend  ; peekKind

resultRecordPtr	.block
	move.l d1, d0
	lsl.l #5, d0
	move.l d0, d7
	addi.l #abi.PRVM_RESULT_RECORD_SIZE, d7
	cmp.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d7
	bhi overflow
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a2
	adda.l d0, a2
	clr.l d0
	rts

overflow
	moveq #abi.PRVM_STATUS_OUTPUT_OVERFLOW, d0
	rts
	.bend  ; resultRecordPtr

commitResultRecord	.block
	addq.l #1, d1
	move.l d1, d3
	lsl.l #5, d3
	clr.l d0
	rts
	.bend  ; commitResultRecord

emitBeginStatement	.block
	bsr.w resultRecordPtr
	bne return
	move.w #abi.PRVM_RESULT_BEGIN_STATEMENT, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	clr.l 8(a2)
	clr.l 12(a2)
	clr.l 16(a2)
	clr.l 20(a2)
	clr.l 24(a2)
	clr.l 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitBeginStatement

emitLabelText	.block
	tst.l LOCAL_LABEL_FLAG(a3)
	beq return
	bsr.w resultRecordPtr
	bne return
	move.w #abi.PRVM_RESULT_LABEL_TEXT, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	move.l LOCAL_LABEL_COL_START(a3), 8(a2)
	move.l LOCAL_LABEL_COL_END(a3), 12(a2)
	move.l LOCAL_LABEL_LEXEME_OFFSET(a3), 16(a2)
	move.l LOCAL_LABEL_LEXEME_LEN(a3), 20(a2)
	clr.l 24(a2)
	clr.l 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitLabelText

emitMnemonicText	.block
	bsr.w resultRecordPtr
	bne return
	move.w #abi.PRVM_RESULT_MNEMONIC_TEXT, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	move.l LOCAL_LOADED_COL_START(a3), 8(a2)
	move.l LOCAL_LOADED_COL_END(a3), 12(a2)
	move.l LOCAL_LOADED_LEXEME_OFFSET(a3), 16(a2)
	move.l LOCAL_LOADED_LEXEME_LEN(a3), 20(a2)
	clr.l 24(a2)
	clr.l 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitMnemonicText

emitDirectiveText	.block
	bsr.w resultRecordPtr
	bne return
	move.w #abi.PRVM_RESULT_DIRECTIVE_TEXT, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	move.l LOCAL_LOADED_COL_START(a3), 8(a2)
	move.l LOCAL_LOADED_COL_END(a3), 12(a2)
	move.l LOCAL_LOADED_LEXEME_OFFSET(a3), 16(a2)
	move.l LOCAL_LOADED_LEXEME_LEN(a3), 20(a2)
	clr.l 24(a2)
	clr.l 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitDirectiveText

emitOperandTextSpan	.block
	bsr.w operandSpan
	bne return
	move.l d5, -(sp)
	move.l d7, -(sp)
	bsr.w resultRecordPtr
	move.l (sp)+, d7
	move.l (sp)+, d5
	tst.l d0
	bne return
	move.w #abi.PRVM_RESULT_OPERAND_TEXT, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	move.l d5, 8(a2)
	move.l d7, 12(a2)
	move.l LOCAL_EXPR_START_TOKEN(a3), 16(a2)
	move.l LOCAL_EXPR_END_TOKEN(a3), 20(a2)
	clr.l 24(a2)
	clr.l 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitOperandTextSpan

emitOperandExprSlot	.block
	bsr.w operandSpan
	bne return
	move.l d5, -(sp)
	move.l d7, -(sp)
	bsr.w resultRecordPtr
	move.l (sp)+, d7
	move.l (sp)+, d5
	tst.l d0
	bne return
	move.w #abi.PRVM_RESULT_OPERAND_EXPR_SLOT, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	move.l d5, 8(a2)
	move.l d7, 12(a2)
	move.l LOCAL_OPERAND_COUNT(a3), 16(a2)
	move.l LOCAL_EXPR_SLOT_INDEX(a3), 20(a2)
	move.l LOCAL_EXPR_START_TOKEN(a3), 24(a2)
	move.l LOCAL_EXPR_END_TOKEN(a3), 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitOperandExprSlot

emitFinishLine	.block
	bsr.w resultRecordPtr
	bne return
	move.w #abi.PRVM_RESULT_FINISH_LINE, 0(a2)
	clr.w 2(a2)
	move.l abi.PRVM_FRAME_LINE_NUM(a4), 4(a2)
	clr.l 8(a2)
	clr.l 12(a2)
	clr.l 16(a2)
	clr.l 20(a2)
	clr.l 24(a2)
	clr.l 28(a2)
	bra commitResultRecord

return
	rts
	.bend  ; emitFinishLine

writeExpressionRequest	.block
	movem.l d1-d2/a1-a2, -(sp)
	movea.l abi.PRVM_FRAME_EXPR_REQUEST_PTR(a4), a2
	move.w #abi.PRVM_EXPR_REQUEST_MODE_DYNAMIC, abi.ExprRequest.Mode(a2)
	move.l LOCAL_SCAN_INDEX(a3), abi.ExprRequest.OperandIndex(a2)
	move.l LOCAL_EXPR_SLOT_INDEX(a3), abi.ExprRequest.SlotIndex(a2)
	move.l LOCAL_EXPR_START_TOKEN(a3), abi.ExprRequest.StartToken(a2)
	move.l LOCAL_EXPR_END_TOKEN(a3), abi.ExprRequest.EndToken(a2)
	move.l LOCAL_EXPR_START_TOKEN(a3), d0
	cmp.l d4, d0
	bcc endSpan
	bsr.w tokenPtrByIndex
	bne return
	move.l 4(a1), d1
	move.l 8(a1), d2
	move.l LOCAL_EXPR_END_TOKEN(a3), d0
	cmp.l LOCAL_EXPR_START_TOKEN(a3), d0
	beq.s writeSpan
	subq.l #1, d0
	cmp.l d4, d0
	bcc.s writeSingleTokenSpan
	bsr.w tokenPtrByIndex
	bne return
	move.l 8(a1), d2
	bra.s writeSpan

writeSingleTokenSpan
	move.l 8(a1), d2

writeSpan
	move.l abi.PRVM_FRAME_LINE_NUM(a4), abi.ExprRequest.Line(a2)
	move.l d1, abi.ExprRequest.SourceStart(a2)
	move.l d2, abi.ExprRequest.SourceEnd(a2)
	clr.l d0
	bra.s returnOk

endSpan
	move.l abi.PRVM_FRAME_LINE_NUM(a4), abi.ExprRequest.Line(a2)
	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d0
	addq.l #1, d0
	move.l d0, abi.ExprRequest.SourceStart(a2)
	move.l d0, abi.ExprRequest.SourceEnd(a2)
	clr.l d0
	bra.s returnOk

return
	movem.l (sp)+, d1-d2/a1-a2
	rts

returnOk
	movem.l (sp)+, d1-d2/a1-a2
	rts
	.bend  ; writeExpressionRequest

writeResumeState	.block
	movea.l abi.PRVM_FRAME_RESUME_PTR(a4), a2
	move.l #PRVM_RESUME_MAGIC, Resume.Magic(a2)
	move.w #PRVM_RESUME_STATE_SIZE, Resume.Bytes(a2)
	move.l #PRVM_CONTINUATION_PARSE_OPERAND, Resume.Continuation(a2)
	move.l LOCAL_EXPR_SLOT_INDEX(a3), Resume.SlotIndex(a2)
	move.l a5, d0
	sub.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d0
	move.l d0, Resume.ProgramCursor(a2)
	move.l d2, Resume.ResultCount(a2)
	move.l d1, Resume.TokenCursor(a2)
	move.l LOCAL_OPERAND_COUNT(a3), Resume.OperandCount(a2)
	move.l LOCAL_EXPR_START_TOKEN(a3), Resume.StartToken(a2)
	move.l LOCAL_EXPR_END_TOKEN(a3), Resume.EndToken(a2)
	lea PRVM_RESUME_LOCAL_STATE(a2), a0
	movea.l a3, a1
	move.w #LOCAL_SIZE / 4 - 1, d7
copyLocals
	move.l (a1)+, (a0)+
	dbra d7, copyLocals
	clr.l d0
	rts
	.bend  ; writeResumeState

validateExpressionResultSlot	.block
	move.l LOCAL_EXPR_SLOT_INDEX(a3), d0
	cmp.l abi.PRVM_FRAME_EXPR_RESULT_COUNT(a4), d0
	bcc invalid
	lsl.l #5, d0
	movea.l abi.PRVM_FRAME_EXPR_RESULT_PTR(a4), a1
	adda.l d0, a1
	move.w 0(a1), d0
	cmpi.w #abi.PRVM_EXPR_SLOT_READY, d0
	beq ready
	cmpi.w #abi.PRVM_EXPR_SLOT_READY_ERROR, d0
	bne invalid
ready
	tst.w 2(a1)
	bne invalid
	move.l 4(a1), d0
	cmp.l LOCAL_EXPR_SLOT_INDEX(a3), d0
	bne invalid
	cmpi.l #$FFFFFFFF, 24(a1)
	bne invalid
	tst.l 28(a1)
	bne invalid
	clr.l d0
	rts

invalid
	move.l LOCAL_EXPR_SLOT_INDEX(a3), d1
	clr.l d3
	moveq #abi.PRVM_STATUS_EXPR_RESULT_INVALID, d0
	rts
	.bend  ; validateExpressionResultSlot

	.endsection
	.endmodule
