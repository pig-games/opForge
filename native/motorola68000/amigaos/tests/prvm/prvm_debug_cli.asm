; Optional AmigaOS PRVM report demo for the parity-locked runtime.

	.module main
	.cpu 68020
	.use opforge.vm.prvm.abi as prvm_abi
	.use opforge.vm.prvm.runtime

SYS_BASE                        = 4
RETURN_OK                       = 0
RETURN_FAIL                     = 20

OPEN_LIBRARY                    = -552
CLOSE_LIBRARY                   = -414
PUT_STR                         = -948

PRVM_OPCODE_END                 = $00
PRVM_OPCODE_JUMP                = $01
PRVM_OPCODE_JUMP_IF_FALSE       = $03
PRVM_OPCODE_PEEK_KIND           = $10
PRVM_OPCODE_IS_EOL              = $13
PRVM_OPCODE_PEEK_ASSIGNMENT     = $14
PRVM_OPCODE_PEEK_STAR_ORG       = $15
PRVM_OPCODE_ADVANCE             = $20
PRVM_OPCODE_CONSUME_OPERATOR    = $22
PRVM_OPCODE_LOAD_IDENTIFIER     = $30
PRVM_OPCODE_LOAD_INLINE_TEXT    = $33
PRVM_OPCODE_PARSE_OPTIONAL_LABEL = $40
PRVM_OPCODE_SCAN_COMMA_BOUNDARIES = $41
PRVM_OPCODE_PARSE_OPERAND_EXPR  = $50
PRVM_OPCODE_BEGIN_STATEMENT     = $60
PRVM_OPCODE_SET_MNEMONIC        = $62
PRVM_OPCODE_FINISH_LINE         = $64
PRVM_OPCODE_SET_DOT_MNEMONIC    = $65
PRVM_OPCODE_FINISH_ASSIGNMENT   = $66
PRVM_DEBUG_PROGRAM_LEN          = 59

	.section entry, kind=code

	.pub
	
start	.block
	moveq #RETURN_FAIL, d7

	lea DosName(PC), a1
	moveq #36, d0
	movea.l SYS_BASE.W, a6
	jsr OPEN_LIBRARY(a6)

	tst.l d0
	bne.s haveDos

	lea DosName(PC), a1
	moveq #0, d0
	movea.l SYS_BASE.W, a6
	jsr OPEN_LIBRARY(a6)
	tst.l d0
	beq.w done

haveDos
	movea.l d0, a5
	bsr.w buildRequestFrame
	lea RequestFrame(PC), a0
	move.l #prvm_abi.PRVM_REQUEST_FRAME_SIZE, d0
	jsr runtime.prvmRun68000

	lea PrvmStatus(PC), a0
	move.l d0, 0(a0)
	move.l d1, 4(a0)
	move.l d2, 8(a0)
	move.l d3, 12(a0)

	bsr.w validateResult
	bne.s reportFailure

	lea ReportSuccessText(PC), a1
	move.l a1, d1
	bsr.w putStr
	moveq #RETURN_OK, d7
	bra.s closeDos

reportFailure
	bsr.w formatStatus
	lea ReportFailureText(PC), a1
	move.l a1, d1
	bsr.w putStr

closeDos
	movea.l a5, a1
	movea.l SYS_BASE.W, a6
	jsr CLOSE_LIBRARY(a6)

done
	move.l d7, d0
	rts
	.bend  ; start
	.priv

putStr	.block
	movea.l a5, a6
	jsr PUT_STR(a6)
	rts
	.bend  ; putStr

buildRequestFrame	.block
	lea RequestFrame(PC), a0
	move.l #prvm_abi.PRVM_MAGIC_OPRP, prvm_abi.PRVM_FRAME_MAGIC(a0)
	move.w #prvm_abi.PRVM_REQUEST_FRAME_SIZE, prvm_abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #prvm_abi.PRVM_CALL_MODE_START, prvm_abi.PRVM_FRAME_CALL_MODE(a0)
	move.w #prvm_abi.PRVM_ENTRY_KIND_OPASM_STATEMENT, prvm_abi.PRVM_FRAME_ENTRY_KIND(a0)
	move.l #1, prvm_abi.PRVM_FRAME_LINE_NUM(a0)
	lea SourceLine(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_SOURCE_PTR(a0)
	move.l #10, prvm_abi.PRVM_FRAME_SOURCE_LEN(a0)
	lea TokenRecord(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_TOKEN_PTR(a0)
	move.l #3, prvm_abi.PRVM_FRAME_TOKEN_COUNT(a0)
	move.w #prvm_abi.PRVM_TOKEN_RECORD_SIZE, prvm_abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a0)
	clr.w prvm_abi.PRVM_FRAME_TOKEN_PADDING(a0)
	lea LexemeBytes(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_LEXEME_PTR(a0)
	move.l #8, prvm_abi.PRVM_FRAME_LEXEME_LEN(a0)
	lea ParserProgram(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_PROGRAM_PTR(a0)
	move.l #PRVM_DEBUG_PROGRAM_LEN, prvm_abi.PRVM_FRAME_PROGRAM_LEN(a0)
	lea ResultBuffer(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #128, prvm_abi.PRVM_FRAME_RESULT_CAPACITY(a0)
	lea ResultDiagnostic(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_DIAGNOSTIC_PTR(a0)
	move.l #32, prvm_abi.PRVM_FRAME_DIAGNOSTIC_CAPACITY(a0)
	lea ResumeBuffer(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_RESUME_PTR(a0)
	move.l #runtime.PRVM_RESUME_STATE_SIZE, prvm_abi.PRVM_FRAME_RESUME_CAPACITY(a0)
	lea ExprRequestBuffer(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_EXPR_REQUEST_PTR(a0)
	move.l #32, prvm_abi.PRVM_FRAME_EXPR_REQUEST_SIZE(a0)
	lea ExprResultBuffer(PC), a1
	move.l a1, prvm_abi.PRVM_FRAME_EXPR_RESULT_PTR(a0)
	move.l #0, prvm_abi.PRVM_FRAME_EXPR_RESULT_COUNT(a0)
	move.l #64, prvm_abi.PRVM_FRAME_STEP_BUDGET(a0)
	clr.l prvm_abi.PRVM_FRAME_FLAGS(a0)
	clr.l prvm_abi.PRVM_FRAME_RESERVED_FIRST(a0)
	clr.l prvm_abi.PRVM_FRAME_RESERVED_LAST(a0)
	rts
	.bend  ; buildRequestFrame

validateResult	.block
	lea PrvmStatus(PC), a1
	lea ResultBuffer(PC), a0
	cmpi.l #prvm_abi.PRVM_STATUS_OK, 0(a1)
	bne.w invalid
	cmpi.l #4, 4(a1)
	bne.w invalid
	cmpi.l #3, 8(a1)
	bne.w invalid
	cmpi.l #128, 12(a1)
	bne.w invalid
	cmpi.w #prvm_abi.PRVM_RESULT_BEGIN_STATEMENT, 0(a0)
	bne.w invalid
	cmpi.w #prvm_abi.PRVM_RESULT_LABEL_TEXT, 32(a0)
	bne.w invalid
	cmpi.l #1, 40(a0)
	bne.w invalid
	cmpi.l #6, 44(a0)
	bne.w invalid
	tst.l 48(a0)
	bne.w invalid
	cmpi.l #5, 52(a0)
	bne.w invalid
	cmpi.w #prvm_abi.PRVM_RESULT_MNEMONIC_TEXT, 64(a0)
	bne.w invalid
	cmpi.l #8, 72(a0)
	bne.w invalid
	cmpi.l #11, 76(a0)
	bne.w invalid
	cmpi.l #5, 80(a0)
	bne.w invalid
	cmpi.l #3, 84(a0)
	bne.w invalid
	cmpi.w #prvm_abi.PRVM_RESULT_FINISH_LINE, 96(a0)
	bne.w invalid
	clr.l d0
	rts

invalid
	moveq #1, d0
	rts
	.bend  ; validateResult

formatStatus	.block
	lea PrvmStatus(PC), a1
	move.l 0(a1), d0
	lea ReportFailureStatusHexDigits(PC), a0
	moveq #7, d2

loop
	rol.l #4, d0
	move.l d0, d3
	andi.b #$0F, d3
	cmpi.b #10, d3
	bcs.s digit
	addi.b #7, d3

digit
	addi.b #"0", d3
	move.b d3, (a0)+
	dbra d2, loop
	rts
	.bend  ; formatStatus

DosName
	.byte "dos.library", 0
ReportSuccessText
	.byte "OPFORGE-PRVM 1", 10
	.byte "STATUS 0", 10
	.byte "RESULTS 4", 10
	.byte "CURSOR 3", 10
	.byte "BYTES 128", 10
	.byte "RESULT 0 KIND begin_statement", 10
	.byte "RESULT 1 KIND label_text START 1 END 6 LEN 5 LEXHEX 7374617274", 10
	.byte "RESULT 2 KIND mnemonic_text START 8 END 11 LEN 3 LEXHEX 4E4F50", 10
	.byte "RESULT 3 KIND finish_line", 10
	.byte "END", 10, 0
ReportFailureText
	.byte "OPFORGE-PRVM 1", 10
	.byte "STATUS $"
ReportFailureStatusHexDigits
	.byte "00000000", 10
	.byte "RESULTS 0", 10
	.byte "CURSOR 0", 10
	.byte "BYTES 0", 10
	.byte "END", 10, 0

SourceLine
	.byte "start: NOP"

LexemeBytes
	.byte "startNOP"

ParserProgram
	.byte $60, $40, $13, $03, $08, $00, $64, $00
	.byte $14, $03, $0E, $00, $66, $00
	.byte $15, $03, $24, $00
	.byte $33, $04, ".", "o", "r", "g", $62, $20, $22, $02, $41, $50
	.byte $FF, $FF, $FF, $FF, $64, $00
	.byte $10, $03, $03, $30, $00, $20, $30, $65, $20, $01, $33, $00
	.byte $30, $62, $20, $41, $50, $FF, $FF, $FF, $FF, $64, $00

TokenRecord
	.word 0
	.word 0
	.long 1
	.long 6
	.long 0
	.long 5
	.word 5
	.word 0
	.long 6
	.long 7
	.long 0
	.long 0
	.word 0
	.word 0
	.long 8
	.long 11
	.long 5
	.long 3

PrvmStatus
	.long 0
PrvmResultCount
	.long 0
PrvmCursor
	.long 0
PrvmResultBytes
	.long 0

RequestFrame
	.fill byte, prvm_abi.PRVM_REQUEST_FRAME_SIZE, 0
ResultBuffer
	.fill byte, 128, 0
ResultDiagnostic
	.fill byte, 32, 0
ResumeBuffer
	.fill byte, runtime.PRVM_RESUME_STATE_SIZE, 0
ExprRequestBuffer
	.fill byte, 32, 0
ExprResultBuffer
	.fill byte, 32, 0

	.endsection
	.output "build/prvm_debug_cli.hunk", format=hunk, sections=entry, code
	.endmodule
