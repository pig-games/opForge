; Root preamble IO only; canonical tokenizer and shared PRVM own its grammar.
; @opforge-owner: opforge.cli.target
	.module opforge.cli.target
	.cpu 68020
	.use amigaos.dos.interface as dos
	.use opforge.cli.arguments as args
	.use opforge.packages.source_profiles as profiles
	.use opforge.assembler.source.line_input as lines
	.use opforge.vm.tkvm.runtime as tokenizer
	.use opforge.vm.tkvm.state as tkstate
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.macro_runtime as parser
	.pub
OK = 0
ERROR = 1
LINE_BYTES = 1024
PREAMBLE_LINES = 4096
	.section code, kind=code
; Fill omitted CPU from the root preamble, skipping includes/conditional bodies.
; Inputs A0=args.State,A6=DOS. Explicit CPU/package bypass all source IO.
; Outputs D0/CCR=OK or ERROR. Other registers preserved. TKVM controls restored.
select	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	tst.b args.State.Cpu(a4)
	bne.w bypass
	tst.b args.State.RuntimePackage(a4)
	bne.w bypass
	move.l tkstate.TkvmStepBudget, SavedBudget
	move.l tkstate.TkvmProgramStateTablePtr, SavedTable
	move.l tkstate.TkvmProgramStateCount, SavedCount
	move.w tkstate.TkvmProgramStartState.l, d0
	move.w d0, SavedStart.l
	move.w tkstate.TkvmLastFailureKind.l, d0
	move.w d0, SavedFailure.l
	move.w tkstate.TkvmLastFailureOperand.l, d0
	move.w d0, SavedOperand.l
	move.l #65536, tkstate.TkvmStepBudget
	move.l #StateOffsets, tkstate.TkvmProgramStateTablePtr
	move.l #1, tkstate.TkvmProgramStateCount
	clr.w tkstate.TkvmProgramStartState.l
	lea LineState, a0
	moveq #lines.SCRATCH_BYTES/4-1, d0
clearLineState
	clr.l (a0)+
	dbra d0, clearLineState
	move.l #ReadBuffer, LineState+lines.State.Buffer
	move.l #LINE_BYTES, LineState+lines.State.Capacity
	move.l a6, LineState+lines.State.Dos
	lea args.State.Input(a4), a0
	.dos.open name=a0, accessMode=#dos.MODE_OLD_FILE
	move.l d0, LineState+lines.State.Handle
	beq.w failed
	lea Request, a0
	moveq #abi.PRVM_REQUEST_FRAME_SIZE/4-1, d0
clearRequest
	clr.l (a0)+
	dbra d0, clearRequest
	clr.w (a0)
	lea Request, a0
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a0)
	move.w #abi.PRVM_REQUEST_FRAME_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #abi.PRVM_ENTRY_KIND_TARGET_BOOTSTRAP, abi.PRVM_FRAME_ENTRY_KIND(a0)
	move.l #Lexemes, Request+abi.PRVM_FRAME_SOURCE_PTR
	move.l #Tokens, Request+abi.PRVM_FRAME_TOKEN_PTR
	move.l #abi.PRVM_TOKEN_RECORD_SIZE, Request+abi.PRVM_FRAME_TOKEN_RECORD_SIZE
	move.l #BootstrapParser, Request+abi.PRVM_FRAME_PROGRAM_PTR
	move.l #BootstrapParserEnd-BootstrapParser, Request+abi.PRVM_FRAME_PROGRAM_LEN
	move.l #Result, Request+abi.PRVM_FRAME_RESULT_PTR
	move.l #1, Request+abi.PRVM_FRAME_RESULT_CAPACITY
	move.l #256, Request+abi.PRVM_FRAME_STEP_BUDGET
	clr.l ConditionalDepth
	move.w args.State.Syntax(a4), PreambleSyntax
	move.l #PREAMBLE_LINES, d5
nextLine
	subq.l #1, d5
	bmi.w failed
	lea LineState, a0
	lea LineBuffer, a1
	move.l #LINE_BYTES, d0
	jsr lines.next
	cmpi.l #lines.EOF, d0
	beq.w endOfFile
	tst.l d0
	bne.w failed
	bra.w tokenize
endOfFile
	tst.l d1
	beq.w defaultTarget
tokenize
	; DOS physical lines may retain a CR from CRLF input.
	tst.l d1
	beq.w lineReady
	lea LineBuffer, a0
	cmpi.b #13, -1(a0, d1.l)
	bne.w lineReady
	subq.l #1, d1
lineReady
	; A source profile is independent of CPU selection. Leave malformed
	; headers to physical acquisition for the original path and line.
	move.l d1, -(sp)
	move.l d1, d0
	move.w PreambleSyntax, d1
	lea LineBuffer, a0
	jsr profiles.classify
	cmpi.l #profiles.DECLARATION, d0
	bne.w headerReady
	move.w d1, PreambleSyntax
headerReady
	move.l (sp)+, d1
	tst.l d0
	bne.w nextLine
	move.l d1, d0
	lea Tokens, a1
	moveq #64, d1
	lea Lexemes, a2
	move.l #LINE_BYTES, d2
	lea BootstrapTokenizer, a3
	move.l #BootstrapTokenizerEnd-BootstrapTokenizer, d3
	jsr tokenizer.tkvmRun68000
	bne.w failed
	move.l d1, Request+abi.PRVM_FRAME_TOKEN_COUNT
	move.l d3, Request+abi.PRVM_FRAME_SOURCE_LEN
	clr.l Request+abi.PRVM_FRAME_FLAGS
	tst.l ConditionalDepth
	beq.w bootstrapReady
	move.l #abi.PRVM_BOOTSTRAP_SUPPRESS_DECLARATIONS, Request+abi.PRVM_FRAME_FLAGS
bootstrapReady
	lea Request, a0
	move.l #abi.PRVM_REQUEST_FRAME_SIZE, d0
	jsr parser.run
	bne.w failed
	tst.l d1
	beq.w nextLine
	lea Result, a0
	cmpi.w #abi.PRVM_RESULT_TARGET_BOOTSTRAP, (a0)  ; BootstrapResult.Kind (zero offset)
	bne.w failed
	cmpi.w #abi.PRVM_BOOTSTRAP_ENTER_CONDITIONAL, abi.BootstrapResult.Action(a0)
	beq.w enterConditional
	cmpi.w #abi.PRVM_BOOTSTRAP_LEAVE_CONDITIONAL, abi.BootstrapResult.Action(a0)
	beq.w leaveConditional
	cmpi.w #abi.PRVM_BOOTSTRAP_STOP, abi.BootstrapResult.Action(a0)
	beq.w defaultTarget
	cmpi.w #abi.PRVM_BOOTSTRAP_SELECT, abi.BootstrapResult.Action(a0)
	bne.w failed
	lea Lexemes, a0
	adda.l Result+abi.BootstrapResult.LexemeOffset, a0
	move.l Result+abi.BootstrapResult.LexemeBytes, d1
	bra.w copyTarget
enterConditional
	addq.l #1, ConditionalDepth
	bra.w nextLine
leaveConditional
	tst.l ConditionalDepth
	beq.w failed
	subq.l #1, ConditionalDepth
	bra.w nextLine
defaultTarget
	tst.l ConditionalDepth
	bne.w failed
	lea BootstrapDefault, a0
	movea.l a0, a1
	moveq #0, d1
measureDefault
	tst.b (a1)+
	beq.w defaultReady
	addq.l #1, d1
	cmpi.l #args.PATH_BYTES-1, d1
	bls.w measureDefault
	bra.w failed
defaultReady
	tst.l d1
	beq.w failed
copyTarget
	lea args.State.Cpu(a4), a1
	subq.l #1, d1
copyByte
	move.b (a0)+, (a1)+
	dbra d1, copyByte
	clr.b (a1)
	moveq #OK, d6
	bra.w cleanup
failed
	moveq #ERROR, d6
cleanup
	move.l LineState+lines.State.Handle, d1
	beq.w restore
	movea.l LineState+lines.State.Dos, a6
	.dos.close
	clr.l LineState+lines.State.Handle
restore
	move.l SavedBudget, tkstate.TkvmStepBudget
	move.l SavedTable, tkstate.TkvmProgramStateTablePtr
	move.l SavedCount, tkstate.TkvmProgramStateCount
	move.w SavedStart.l, d0
	move.w d0, tkstate.TkvmProgramStartState.l
	move.w SavedFailure.l, d0
	move.w d0, tkstate.TkvmLastFailureKind.l
	move.w SavedOperand.l, d0
	move.w d0, tkstate.TkvmLastFailureOperand.l
	move.l d6, d0
	bra.w done
bypass
	moveq #OK, d0
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; select
	.endsection
	.section data, kind=data
	.align 4
StateOffsets	.long 0
	.include "target_policy.i"
	.endsection
	.section bss, kind=bss
	.align 4
ConditionalDepth	.res long, 1
SavedBudget	.res long, 1
SavedTable	.res long, 1
SavedCount	.res long, 1
SavedStart	.res word, 1
SavedFailure	.res word, 1
SavedOperand	.res word, 1
PreambleSyntax	.res word, 1
	.align 4
LineState	.res byte, lines.SCRATCH_BYTES
Request	.res byte, abi.PRVM_REQUEST_FRAME_SIZE
Result	.res byte, abi.PRVM_RESULT_RECORD_SIZE
Tokens	.res byte, 64*abi.PRVM_TOKEN_RECORD_SIZE
ReadBuffer	.res byte, LINE_BYTES
LineBuffer	.res byte, LINE_BYTES
Lexemes	.res byte, LINE_BYTES
	.endsection
	.endmodule
