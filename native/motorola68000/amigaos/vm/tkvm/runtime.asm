; Native tokenizer VM runtime used by tkpkg and test harnesses.
;
; Owns the runtime-model constants and interpreter loop.
; @opforge-owner: opforge.vm.tkvm.runtime

	.module opforge.vm.tkvm.runtime
	.cpu 68020
	.include "../../debug/memory_telemetry.i"
	.pub
	.use opforge.vm.tkvm.abi as abi
	.use opforge.vm.tkvm.state
	.use opforge.vm.tkvm.char_predicates
	.use opforge.vm.tkvm.scanner
.ifdef OPFORGE_PROGRESS_RUNTIME_COUNTERS
	.use opforge.debug.runtime_profile as runtime_profile
.endif

TOKEN_RECIPE_VALID              = $8000
TOKEN_RECIPE_INVALID            = $4000
TOKEN_RECIPE_FLAGS              = TOKEN_RECIPE_VALID+TOKEN_RECIPE_INVALID
TOKEN_RECIPE_LOW_MASK           = $ffff-TOKEN_RECIPE_FLAGS

NUMBER_FLAG_UNDERSCORES          = 1
NUMBER_FLAG_CASE_INSENSITIVE    = 2
NUMBER_VALID                    = 1
NUMBER_MALFORMED                = 2
NUMBER_OVERFLOW                 = 3

TOKEN_RECORD_SIZE               = 20
SOURCE_BUFFER_CAPACITY          = 1024
TOKEN_BUFFER_CAPACITY           = 64
SCRATCH_BUFFER_CAPACITY         = 1024

; The fixed capacities above intentionally match the AmigaOS host harness so the
; native VM and the CLI/report layer agree on how much source, token, and scratch
; state can be exchanged without any additional negotiation structure.

; tkvm_run_68000 local frame layout.
;
; Call ABI:
; - A0 / D0: source buffer pointer and source byte length
; - A1 / D1: token buffer pointer and token capacity in records
; - A2 / D2: scratch buffer pointer and scratch capacity in bytes
; - A3 / D3: tokenizer bytecode pointer and program length in bytes
;
; Return ABI:
; - D0: abi.STATUS_*
; - D1: emitted token count
; - D2: final source cursor
; - D3: scratch bytes committed into lexemeScratch
; - D4: original source code end on success, zero on failure
	.include "local_frame.i"

	.section code, kind=code

; Check the whole operand before reading a predicate, even on fall-through.
; Advance A0 to the next opcode so every taken branch has its target at -4.
BRANCH_OPERANDS	.macro bytes, invalid
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #.bytes, d0
	blo.w .invalid
	addq.l #.bytes, a0
.endmacro

	.pub

; ---------------------------------------------------------------------------
; Native tokenizer VM interpreter.
;
; Inputs:
; - A0: source buffer pointer.
; - A1: token record output buffer pointer.
; - A2: scratch/lexeme buffer pointer.
; - A3: tokenizer bytecode program pointer.
; - D0: source byte length.
; - D1: token capacity in 20-byte records.
; - D2: scratch capacity in bytes.
; - D3: tokenizer bytecode length in bytes.
;
; Outputs:
; - D0: abi.STATUS_* result.
; - D1: emitted token count on success or partial progress.
; - D2: status-specific cursor/column value on failures that report one.
; - D3: committed scratch bytes on success or partial progress.
; - D4: original-source byte offset of the first consumed comment, or source
;   length when no comment was consumed; zero on failure.
; D5-D7/A4-A6 are preserved; D4 is an output.
;
; Clobbers:
; - D0-D4/A0-A3/CCR
;
; CCR:
; - Reflects D0 on return.
; ---------------------------------------------------------------------------
tkvmRun68000	.block
	.TOKEN_BEGIN d0
	movem.l d5-d7/a4-a6, -(sp)
.ifdef OPFORGE_PROGRESS_RUNTIME_COUNTERS
	movem.l d0-d1, -(sp)
	moveq #runtime_profile.OPFORGE_RUNTIME_VM_TKVM, d0
	moveq #runtime_profile.OPFORGE_RUNTIME_PROGRAM_TOKENIZER, d1
	jsr runtime_profile.opforgeRuntimeProfileEnterVmV1
	movem.l (sp)+, d0-d1
.endif
	movea.l a2, a6  ; preserve scratch base separately so A2 can become the interpreter-local frame pointer
	movea.l a0, a4  ; source bytes base, equivalent to VmTokenizerInputStream.bytes
	movea.l a1, a5  ; token record output base
	move.l d0, d4  ; source byte length / maximum cursor
	move.l d1, d5  ; token capacity in 20-byte records
	move.l d2, d6  ; scratch capacity in bytes
	move.l d3, d7  ; bytecode length in bytes
	suba.l #LOCAL_SIZE, sp  ; local spill area for pending token metadata and saved PC
	lea 0(sp), a2  ; A2 now points at LOCAL_* slots for the duration of interpretation

	clr.l d1  ; emitted token count starts at 0
	clr.l d2  ; source cursor starts at column 1 / byte 0
	clr.l d3  ; scratch bytes committed starts at 0
	move.l d4, LOCAL_CODE_END(a2)
	moveq #-1, d0  ; sentinel current byte = EOF until ReadChar runs
	move.l d0, LOCAL_CURRENT_BYTE(a2)
	clr.w state.TkvmLastFailureKind
	clr.w state.TkvmLastFailureOperand

	tst.l d4  ; reject negative lengths/capacities before dereferencing any caller pointers
	bmi invalidArgument
	tst.l d5
	bmi invalidArgument
	tst.l d6
	bmi invalidArgument
	tst.l d7
	bmi invalidArgument

	tst.l d4  ; non-empty source requires a non-null source pointer
	beq checkTokenPointer
	move.l a4, d0
	beq invalidArgument

checkTokenPointer
	tst.l d5  ; non-zero token capacity requires a writable token buffer
	beq checkScratchPointer
	move.l a5, d0
	beq invalidArgument

checkScratchPointer
	tst.l d6  ; non-zero scratch capacity requires a writable scratch buffer
	beq checkProgramPointer
	move.l a6, d0
	beq invalidArgument

checkProgramPointer
	tst.l d7  ; bytecode length 0 cannot encode a valid tokenizer program
	beq invalidProgramAtCursor
	move.l a3, d0
	beq invalidArgument

	; Reject CR/LF before interpreting this single source line. One read
	; suffices for both checks. D0 includes the byte being examined.
	movea.l a4, a1
	move.l d4, d0
	beq.w newlineScanDone
newlineScanLoop
	.TOKEN_WORK #3, #1
	move.b (a1)+, d1
	cmpi.b #10, d1
	beq.w newlineUnsupported
	cmpi.b #13, d1
	beq.w newlineUnsupported
	subq.l #1, d0
	bne.w newlineScanLoop
	bra.w newlineScanDone

newlineUnsupported
	move.l d4, d2
	sub.l d0, d2
	moveq #0, d1
	moveq #abi.STATUS_NEWLINE_UNSUPPORTED, d0
	bra return

newlineScanDone
	moveq #0, d1
	moveq #0, d0
	move.w state.TkvmProgramStartState, d0
	cmp.l state.TkvmProgramStateCount, d0
	bcc invalidProgramAtCursor
	move.l state.TkvmProgramStateTablePtr, d1
	beq.w invalidProgramAtCursor
	movea.l d1, a1
	add.l d0, d0
	add.l d0, d0
	adda.l d0, a1
	move.l (a1), d0
	cmp.l d7, d0
	bhi invalidProgramAtCursor
	lea 0(a3, d0.l), a0
	move.l d7, LOCAL_PROGRAM_BYTES(a2)
	lea 0(a3, d7.l), a1
	move.l a1, LOCAL_PROGRAM_END(a2)
	move.l state.TkvmStepBudget, d7
	moveq #0, d1  ; zero emitted tokens

; Main bytecode dispatch loop.
; A0 is the native program counter, A1 is the bytecode end pointer, D2 is the
; source cursor, and LOCAL_CURRENT_BYTE stores the last ReadChar result. This
; corresponds directly to the Rust match over TokenizerVmOpcode.
programLoop
	; Charge each attempted instruction before checking its PC. D7 is the
	; remaining unsigned budget, preserved by all scanner and rule helpers.
	subq.l #1, d7
	bcs stepLimitExceeded
	movea.l LOCAL_PROGRAM_END(a2), a1
	cmp.l d4, d2
	bhi invalidProgramAtCursor
	cmpa.l a1, a0
	bcc invalidProgramAtCursor

dispatchOpcode
	moveq #0, d0
	move.b (a0)+, d0
.ifdef OPFORGE_PROGRESS_RUNTIME_COUNTERS
	movem.l d0-d1, -(sp)
	moveq #runtime_profile.OPFORGE_RUNTIME_VM_TKVM, d0
	moveq #runtime_profile.OPFORGE_RUNTIME_PROGRAM_TOKENIZER, d1
	jsr runtime_profile.opforgeRuntimeProfileRecordOpcodeV1
	movem.l (sp)+, d0-d1
.endif

	.TOKEN_OPCODE d0
	; The native slice implements opcode values 0..20.
	; Unsupported shared VM slots still get explicit table entries so the
	; opcode-to-handler mapping stays visible and future additions stay local.
	cmpi.b #abi.OP_COMPOSE_NAMES, d0
	bhi invalidProgramAtCursor
	; Relative offsets keep A1 at the program end for variable-length rules.
	add.w d0, d0
	move.w TkvmOpcodeDispatchTable(pc, d0.w), d0
	jmp 2(pc, d0.w)  ; the table begins just after the index extension word

TkvmOpcodeDispatchTable
	.word opcodeEnd-TkvmOpcodeDispatchTable
	.word opcodeReadChar-TkvmOpcodeDispatchTable
	.word opcodeAdvance-TkvmOpcodeDispatchTable
	.word opcodeStartLexeme-TkvmOpcodeDispatchTable
	.word opcodePushChar-TkvmOpcodeDispatchTable
	.word opcodeEmitToken-TkvmOpcodeDispatchTable
	.word opcodeSetState-TkvmOpcodeDispatchTable
	.word opcodeJump-TkvmOpcodeDispatchTable
	.word opcodeJumpIfEol-TkvmOpcodeDispatchTable
	.word opcodeJumpIfByteEq-TkvmOpcodeDispatchTable
	.word opcodeJumpIfClass-TkvmOpcodeDispatchTable
	.word opcodeFail-TkvmOpcodeDispatchTable
	.word opcodeEmitFailure-TkvmOpcodeDispatchTable
	.word invalidProgramAtCursor-TkvmOpcodeDispatchTable
	.word invalidProgramAtCursor-TkvmOpcodeDispatchTable
	.word opcodeScanIdentifier-TkvmOpcodeDispatchTable
	.word opcodeScanNumber-TkvmOpcodeDispatchTable
	.word opcodeScanString-TkvmOpcodeDispatchTable
	.word opcodeScanSymbol-TkvmOpcodeDispatchTable
	.word opcodeNormalizeNumbers-TkvmOpcodeDispatchTable
	.word opcodeComposeNames-TkvmOpcodeDispatchTable

opcodeComposeNames
	jsr composeNames
	bne return
	bra programLoop

opcodeNormalizeNumbers
	jsr normalizeNumbers
	bne return
	bra programLoop

opcodeEnd
	cmp.l d4, d2  ; Rust runtime also only accepts END when the source cursor is at EOL
	bne invalidProgramAtCursor
	moveq #abi.STATUS_SUCCESS, d0
	bra return

	; ReadChar mirrors VmTokenizerInputStream.current_byte(): live bytes are zero-extended
	; into D0 and only EOF uses the -1 sentinel stored in LOCAL_CURRENT_BYTE.
opcodeReadChar
	moveq #0, d0
	cmp.l d4, d2
	bcc storeEofByte
	.TOKEN_WORK #3, #1
	move.b 0(a4, d2.l), d0
	bra storeCurrentByte
storeEofByte
	moveq #-1, d0
storeCurrentByte
	move.l d0, LOCAL_CURRENT_BYTE(a2)

	bra programLoop

opcodeAdvance
	cmp.l d4, d2  ; advance saturates at EOL, same as VmTokenizerInputStream.advance()
	bcc programLoop
	addq.l #1, d2
	bra programLoop

opcodeStartLexeme
	clr.l LOCAL_PENDING_LEX_LEN(a2)
	move.l d2, LOCAL_PENDING_START(a2)
	move.l d2, LOCAL_PENDING_END(a2)
	bra programLoop

opcodePushChar
	move.l LOCAL_CURRENT_BYTE(a2), d0
	bmi invalidProgramAtCursor
	move.l d1, LOCAL_TEMP_U32(a2)
	move.l d3, d1
	add.l LOCAL_PENDING_LEX_LEN(a2), d1
	cmp.l d6, d1
	bcc lexemeOverflowAtCursor
	movea.l a6, a1
	adda.l d1, a1
	move.b d0, (a1)
	addq.l #1, LOCAL_PENDING_LEX_LEN(a2)
	move.l d2, d1
	addq.l #1, d1
	move.l d1, LOCAL_PENDING_END(a2)
	move.l LOCAL_TEMP_U32(a2), d1
	bra programLoop

opcodeEmitToken
	cmpa.l a1, a0
	bcc invalidProgramAtCursor
	moveq #0, d0
	move.b (a0)+, d0
	move.w d0, LOCAL_PENDING_KIND(a2)
	move.l a0, LOCAL_OPCODE_CURSOR(a2)
	.TOKEN_SCOPE_BEGIN #0
	jsr scanner.normalizePendingCase
	jsr scanner.commitPendingToken
	bne return
	.TOKEN_SCOPE_END #0
	movea.l LOCAL_OPCODE_CURSOR(a2), a0
	bra programLoop

opcodeSetState
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #2, d0
	blo invalidProgramAtCursor
	move.l d1, LOCAL_TEMP_U32(a2)
	moveq #0, d0
	move.b (a0)+, d0
	moveq #0, d1
	move.b (a0)+, d1
	lsl.w #8, d1
	or.w d1, d0
	cmp.l state.TkvmProgramStateCount, d0
	bcc invalidProgramAtCursor
	move.l state.TkvmProgramStateTablePtr, d1
	beq.w invalidProgramAtCursor
	movea.l d1, a1
	add.l d0, d0
	add.l d0, d0
	adda.l d0, a1
	move.l (a1), d0
	cmp.l LOCAL_PROGRAM_BYTES(a2), d0
	bhi invalidProgramAtCursor
	lea 0(a3, d0.l), a0
	move.l LOCAL_TEMP_U32(a2), d1
	bra programLoop

opcodeFail
	cmpa.l a1, a0
	bcc invalidProgramAtCursor
	moveq #0, d0
	move.b (a0)+, d0
	move.w #abi.FAILURE_FAIL, state.TkvmLastFailureKind
	move.w d0, state.TkvmLastFailureOperand
	bra vmFailureAtCursor

opcodeEmitFailure
	cmpa.l a1, a0
	bcc invalidProgramAtCursor
	moveq #0, d0
	move.b (a0)+, d0
	move.w #abi.FAILURE_EMIT_DIAG, state.TkvmLastFailureKind
	move.w d0, state.TkvmLastFailureOperand
	bra vmFailureAtCursor

opcodeJump
	.BRANCH_OPERANDS 4, invalidProgramAtCursor
	bra.w takeBranch

opcodeJumpIfEol
	.BRANCH_OPERANDS 4, invalidProgramAtCursor
	cmp.l d4, d2
	bne programLoop
	.TOKEN_WORK #4, #1
	bra.w takeBranch

opcodeJumpIfByteEq
	.BRANCH_OPERANDS 5, invalidProgramAtCursor
	move.l LOCAL_CURRENT_BYTE(a2), d0
	bmi programLoop  ; EOF cannot equal a byte, including $ff
	cmp.b -5(a0), d0
	bne programLoop
	.TOKEN_WORK #5, #1
	bra.w takeBranch

opcodeJumpIfClass
	.BRANCH_OPERANDS 5, invalidProgramAtCursor
	move.l LOCAL_CURRENT_BYTE(a2), d0
	bmi programLoop
	lea char_predicates.ByteClasses, a1
	adda.l d0, a1
	move.b -5(a0), d0
	cmpi.b #abi.CLASS_QUOTE, d0
	bhi programLoop
	move.b ClassMasks(pc, d0.l), d0
	and.b (a1), d0
	beq programLoop
	.TOKEN_WORK #6, #1

; Decode the little-endian target only when taken. A target exactly at the
; program end is checked on the next step, after accounting for its budget.
takeBranch
	move.l -4(a0), d0
	ror.w #8, d0
	swap d0
	ror.w #8, d0
	cmp.l LOCAL_PROGRAM_BYTES(a2), d0
	bhi invalidProgramAtCursor
	lea 0(a3, d0.l), a0
	bra programLoop

; TKVM class IDs 1..5 in ABI order. ID zero and unsupported IDs never match.
ClassMasks
	.byte 0, char_predicates.MASK_SPACE, char_predicates.MASK_START
	.byte char_predicates.MASK_CONTINUE, char_predicates.MASK_DIGIT, char_predicates.MASK_QUOTE

; The scan helpers below mirror vm_scan_identifier_token,
; vm_scan_number_token, vm_scan_string_token, and vm_scan_symbol_token in
; tokenizer_runtime_utils.rs. The helper bodies reuse A0, so the interpreter
; saves and restores the native program counter around each call.
opcodeScanIdentifier
	move.l a0, LOCAL_OPCODE_CURSOR(a2)
	.TOKEN_SCOPE_BEGIN #0
	jsr scanner.scanIdentifierToken
	bne return
	.TOKEN_SCOPE_END #0
	movea.l LOCAL_OPCODE_CURSOR(a2), a0
	bra programLoop

opcodeScanNumber
	move.l a0, LOCAL_OPCODE_CURSOR(a2)
	.TOKEN_SCOPE_BEGIN #0
	jsr scanner.scanNumberToken
	bne return
	.TOKEN_SCOPE_END #0
	movea.l LOCAL_OPCODE_CURSOR(a2), a0
	bra programLoop

opcodeScanString
	move.l a0, LOCAL_OPCODE_CURSOR(a2)
	.TOKEN_SCOPE_BEGIN #0
	jsr scanner.scanStringToken
	bne return
	.TOKEN_SCOPE_END #0
	movea.l LOCAL_OPCODE_CURSOR(a2), a0
	bra programLoop

opcodeScanSymbol
	move.l a0, LOCAL_OPCODE_CURSOR(a2)
	.TOKEN_SCOPE_BEGIN #0
	jsr scanner.scanSymbolToken
	bne return
	.TOKEN_SCOPE_END #0
	movea.l LOCAL_OPCODE_CURSOR(a2), a0
	bra programLoop

invalidArgument
	clr.l d1
	clr.l d2
	clr.l d3
	moveq #abi.STATUS_INVALID_ARGUMENT, d0
	bra return

vmFailureAtCursor
	moveq #abi.STATUS_VM_FAILURE, d0
	bra return

stepLimitExceeded
	moveq #abi.STATUS_STEP_LIMIT_EXCEEDED, d0
	bra return

lexemeOverflowAtCursor
	move.l LOCAL_PENDING_START(a2), d2
	moveq #abi.STATUS_LEXEME_OVERFLOW, d0
	bra return

; Invalid program is reserved for truncated bytecode, bad jump targets, or
; opcode/operand combinations that the native interpreter refuses to execute.
invalidProgramAtCursor
	moveq #abi.STATUS_INVALID_PROGRAM, d0

return
	.TOKEN_SCOPE_CLOSE #0
.ifdef OPFORGE_PROGRESS_RUNTIME_COUNTERS
	jsr runtime_profile.opforgeRuntimeProfileLeaveVmV1
.endif
	moveq #0, d4
	tst.l d0
	bne releaseFrame
	move.l LOCAL_CODE_END(a2), d4
releaseFrame
	tst.l d0  ; retain the public status CCR after loading the code-end output
	adda.l #LOCAL_SIZE, sp
	movem.l (sp)+, d5-d7/a4-a6
	rts
	.bend  ; tkvmRun68000

	.priv
	.include "numeric_normalization.i"
	.include "composed_names.i"

	.endsection
	.endmodule
