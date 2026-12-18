; Source-session orchestration of shared statement selection and expansion.
; Grammar lives in PRVM/TKVM; imports own exposure and templates own cursors.
; @opforge-owner: opforge.assembler.language.statement_execution
	.module opforge.assembler.language.statement_execution
	.cpu 68020
	.include "../../debug/memory_telemetry.i"
	.use opforge.platform.memory as memory
	.use opforge.packages.format as package
	.use opforge.packages.source_import as profileImport
	.use opforge.assembler.source.records as writer
	.use opforge.assembler.language.statements as definitions
	.use opforge.assembler.language.statement_session as session
	.use opforge.assembler.language.statement_call as calls
	.use opforge.assembler.language.statement_tail as tail
	.use opforge.assembler.language.statement_arguments as arguments
	.use opforge.assembler.language.templates as templates
	.use opforge.assembler.prepare.tokenizer_capsule as capsule_tokenizer
	.use opforge.assembler.prepare.syntax_view as syntaxView
	.use opforge.vm.prvm.statement_abi as abi
	.pub
BLOCK_BYTES = memory.Block.Used+4
State	.struct
Calls	.res calls.STATE_BYTES
Tail	.res tail.STATE_BYTES
Work	.res BLOCK_BYTES
Index	.res calls.INDEX_BYTES
	.endstruct
STATE_BYTES = State.Index+calls.INDEX_BYTES
Frame	.struct
State	.long ?
Source	.long ?  ; configured session.Frame, whose current writer record is live
Writer	.long ?  ; exclusive live writer.Frame, restored by argument preparation
InheritedLabelPresent	.long ?  ; numeric parent label, absent from lexical facets
InheritedLabel	.long ?
Spelling	.long ?
SpellingBytes	.long ?
SpellingOrigin	.long ?
	.endstruct
FRAME_BYTES = Frame.SpellingOrigin+4
ACTION_REGULAR = 0
ACTION_EXPANDED = 2; common frontend expansion queue action
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_PREPARATION_PROGRESS
	.section bss, kind=bss
FailureStep	.res long, 1
	.endsection
.endif
.endif
.endif
	.priv
STEP_FACETS = 1
STEP_ROUTE = 2
STEP_TAIL = 3
STEP_STORAGE = 4
STEP_SELECT = 5
STEP_TOKENIZER = 6
STEP_ARGUMENTS = 7
STEP_CALL = 8
STEP_QUEUE = 9
TOKEN_LIMIT = 64
SELECTION_BYTES = abi.SELECTION_BYTES+templates.PARAM_LIMIT*abi.CAPTURE_BYTES
FALLBACK_OFFSET = SELECTION_BYTES
FALLBACK_BYTES = 2*TOKEN_LIMIT*abi.TOKEN_BYTES
MATCH_OFFSET = FALLBACK_OFFSET+FALLBACK_BYTES
; Selector staging uses112 bytes/input. Matcher needs one nesting-stack word
; or Capture12 row per signature atom; current compilation consumes<=64 tokens.
MATCH_BYTES = TOKEN_LIMIT*(2*abi.TOKEN_BYTES+4*abi.CAPTURE_BYTES)+TOKEN_LIMIT*(4+abi.CAPTURE_BYTES)
TOKENS_OFFSET = MATCH_OFFSET+MATCH_BYTES
TOKENS_BYTES = TOKEN_LIMIT*(writer.Token.Length+4)
LEXEMES_OFFSET = TOKENS_OFFSET+TOKENS_BYTES
LEXEMES_BYTES = 5*templates.TEXT_LIMIT+TOKEN_LIMIT*12
ARGUMENTS_OFFSET = LEXEMES_OFFSET+LEXEMES_BYTES
ARGUMENTS_BYTES = templates.PARAM_LIMIT*templates.EXTERNAL_ARGUMENT_BYTES
PACKED_OFFSET = ARGUMENTS_OFFSET+ARGUMENTS_BYTES
FULL_OFFSET = PACKED_OFFSET+templates.ARG_LIMIT
FULL_BYTES = 252
KEY_OFFSET = FULL_OFFSET+FULL_BYTES
HEAD_OFFSET = KEY_OFFSET+calls.KEY_BYTES
WORK_BYTES = HEAD_OFFSET
STEP_BUDGET = 100000
Local	.struct
Source	.res session.SNAPSHOT_BYTES
Arguments	.res session.SNAPSHOT_BYTES
Prepare	.res calls.PREPARE_FRAME_BYTES
Tail	.res tail.FRAME_BYTES
Select	.res calls.SELECT_FRAME_BYTES
Pack	.res arguments.FRAME_BYTES
Call	.res templates.ExternalCall.FullBytes+2
Views	.long ?
ViewCount	.long ?
Label	.long ?
	.endstruct
LOCAL_BYTES = (Local.Label+4+3)&$fffffffc
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=zeroed State or prior completed session. D0/CCR=zero; others preserved.
begin	.block
	bsr.w finish
	movem.l d1/a0, -(sp)
	lea State.Index(a0), a0
	move.w #calls.INDEX_BYTES/4-1, d1
clear
	clr.l (a0)+
	dbra d1, clear
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; begin
; A0=State. Release invocation scratch; definitions/templates remain external.
; D0/CCR=zero; other registers preserved.
finish	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	jsr calls.finish
	lea State.Tail(a1), a0
	jsr tail.finish
	lea State.Work(a1), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	moveq #0, d0
	movem.l (sp)+, a0-a1
	rts
	.bend  ; finish
; A0=Frame. D0/status,D1=ACTION_*. Other registers preserved. A successful
; expansion queues the selected private carrier; the frontend drains the common
; template cursor. No original file access or CPU-specific name parsing occurs.
run	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	movea.l a0, a5
	movea.l Frame.State(a5), a4
	movea.l Frame.Source(a5), a3
	movea.l sp, a6
	tst.l session.Frame.Active(a3)
	beq.w ordinary
	movea.l session.Frame.State(a3), a0
	tst.w definitions.State.Count(a0)
	beq.w ordinary
	tst.w definitions.State.Open(a0)
	bne.w ordinary
	tst.w definitions.State.Skipping(a0)
	bne.w ordinary
	movea.l session.Frame.Templates(a3), a0
	jsr templates.hasOpen
	bne.w ordinary
	tst.w templates.State.Skipping(a0)
	bne.w ordinary
	movea.l a3, a0
	lea Local.Source(a6), a1
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_FACETS
	jsr session.prepare
	bne.w failed
	; Only names and registers can start a head or its optional label.
	; The package is validated and prepare checked every facet, including
	; the tail. For an absent head there is no later budget consumer.
	move.l Local.Source+session.Snapshot.Count(a6), d0
	beq.w ordinary
	movea.l Local.Source+session.Snapshot.Views(a6), a0
	cmpi.b #abi.K_REGISTER, (a0)  ; TokenView.Kind
	bls.w routeRequest
	; The route charges one tick per policy row, token and UTF-8 scalar.
	; Packed literal bytes bound the scalar count. Keep the full request
	; if this bound cannot rule out a budget failure.
	add.l Local.Source+session.Snapshot.ArenaBytes(a6), d0
	bcs.w routeRequest
	cmpi.l #STEP_BUDGET-abi.POLICY_TYPE_COUNT, d0
	bls.w ordinary
routeRequest
	; Retain head/key scratch across tail facet reuse in this existing arena.
	move.l Local.Source+session.Snapshot.ArenaBytes(a6), d0
	addi.l #WORK_BYTES+templates.TEXT_LIMIT, d0
	bcs.w storageFailure
	add.l Local.Source+session.Snapshot.ArenaBytes(a6), d0
	bcs.w storageFailure
	move.l d0, d2
	lea State.Work(a4), a0
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_STORAGE
	jsr memory.reserveExact
	bne.w storageFailure
	move.l d2, memory.Block.Used(a0)
	bsr.w prepareRequest
	lea Local.Prepare(a6), a0
	moveq #calls.PREPARE_FRAME_BYTES, d0
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_ROUTE
	jsr calls.prepare
	bne.w failed
	tst.l d1
	beq.w ordinary
	tst.l State.Calls+calls.State.CaptureLabel(a4)
	beq.w tailRequestReady
	cmpi.l #1, State.Calls+calls.State.Matches(a4)
	bne.w invalidCapture
	tst.l Frame.InheritedLabelPresent(a5)
	bne.w invalidCapture
tailRequestReady
	bsr.w argumentCase
	bsr.w tailRequest
	lea Local.Tail(a6), a0
	lea State.Tail(a4), a1
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_TAIL
	jsr tail.prepare
	bne.w failed
	tst.l State.Calls+calls.State.DataList(a4)
	beq.w select
	bsr.w listArgument
	bne.w failed
select
	bsr.w selectRequest
	lea Local.Select(a6), a0
	moveq #calls.SELECT_FRAME_BYTES, d0
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_SELECT
	jsr calls.select
	bne.w failed
	tst.l d1
	beq.w ordinary
	movea.l State.Work+memory.Block.Pointer(a4), a2
	; Shared selection must choose the exact overload before unavailable imports
	; reject. Do this before argument packing can evaluate or mutate anything.
	movea.l session.Frame.Templates(a3), a0
	move.l abi.Selection.TemplateId(a2), d0
	jsr templates.requireBody
	bne.w failed
	cmpi.l #templates.PROVIDER, d1
	beq.w validateCall
	tst.l templates.State.Syntax(a0)
	beq.w accepted
validateCall
	bsr.w validateProfile
	bne.w failed
accepted
	move.l Local.Arguments+session.Snapshot.Views(a6), Local.Views(a6)
	move.l Local.Arguments+session.Snapshot.Count(a6), Local.ViewCount(a6)
	tst.l abi.Selection.FallbackUsed(a2)
	beq.w selectedViews
	lea FALLBACK_OFFSET(a2), a0
	move.l a0, Local.Views(a6)
	move.l d3, Local.ViewCount(a6)
selectedViews
	bsr.w packRequest
	movea.l session.Frame.Package(a3), a0
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_TOKENIZER
	jsr capsule_tokenizer.activate
	bne.w failed
	move.l a1, Local.Pack+arguments.Frame.Program(a6)
	move.l d1, Local.Pack+arguments.Frame.ProgramBytes(a6)
	lea Local.Pack(a6), a0
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_ARGUMENTS
	jsr arguments.run
	bne.w failed
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_CALL
	bsr.w callRequest
	bne.w failed
	movea.l session.Frame.Templates(a3), a0
	lea Local.Call(a6), a1
	.ASSEMBLY_FAILURE_STAGE FailureStep, #STEP_QUEUE
	move.l State.Calls+calls.State.DataList(a4), d0
	jsr templates.externalInvokeList
	bne.w storageFailure
	moveq #ACTION_EXPANDED, d1
	moveq #abi.OK, d0
	bra.w done
ordinary
	moveq #abi.OK, d0
failed
	moveq #ACTION_REGULAR, d1
	bra.w done
invalidCapture
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w failed
storageFailure
	moveq #definitions.TEMPLATE_FAILURE, d0
	bra.w failed
done
	; End preparation borrows on ordinary/error paths as well as selection.
	move.l d0, -(sp)
	movea.l a4, a0
	jsr calls.finish
	move.l (sp)+, d0
	adda.w #LOCAL_BYTES, sp
	tst.l d0
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; run
	.priv
; The selected list keyword is unique. Replace its complete tail with one
; string facet for the ordinary matcher and argument writer, retaining quotes
; and delimiters from the bounded spelling (physical, retained or generated).
; A3=session,A4=state,A5=frame,A6=locals. D0/status; other registers kept.
listArgument	.block
	movem.l d1-d7/a0-a3, -(sp)
	cmpi.l #1, State.Calls+calls.State.Matches(a4)
	bne.w bad
	move.l State.Calls+calls.State.ListIndex(a4), d4
	cmp.l Local.Arguments+session.Snapshot.Count(a6), d4
	bhs.w bad
	move.l State.Calls+calls.State.Route+abi.Route.HeadToken(a4), d5
	mulu.w #abi.TOKEN_BYTES, d5
	movea.l Local.Source+session.Snapshot.Views(a6), a2
	adda.l d5, a2
	move.l abi.TokenView.LiteralBytes(a2), d0
	cmp.l State.Calls+calls.State.Route+abi.Route.PrefixBytes(a4), d0
	bne.w bad
	move.l d4, d0
	sub.l State.Calls+calls.State.CaptureLabel(a4), d0
	bcs.w bad
	addq.l #1, d0
	mulu.w #abi.TOKEN_BYTES, d0
	cmpi.l #templates.SCALAR_EXPR, State.Calls+calls.State.DataList(a4)
	bne.w span
	cmpi.b #abi.K_STRING, abi.TokenView.Kind(a2, d0.l)
	bne.w span
	cmpi.l #1, abi.TokenView.DecodedBytes(a2, d0.l)
	beq.w span
	move.l Local.Arguments+session.Snapshot.Count(a6), d1
	subq.l #1, d1
	cmp.l d4, d1
	beq.w bad
span
	move.l abi.TokenView.ColStart(a2, d0.l), d0
	move.l Local.Source+session.Snapshot.Count(a6), d1
	subq.l #1, d1
	mulu.w #abi.TOKEN_BYTES, d1
	movea.l Local.Source+session.Snapshot.Views(a6), a2
	move.l abi.TokenView.ColEnd(a2, d1.l), d1
	movea.l Frame.Spelling(a5), a0
	move.l Frame.SpellingBytes(a5), d2
	move.l Frame.SpellingOrigin(a5), d3
	jsr syntaxView.rawSpan
	bne.w bad
	cmpi.l #templates.TEXT_LIMIT, d1
	bhi.w bad
	move.l Local.Arguments+session.Snapshot.ArenaBytes(a6), d6
	move.l Local.Source+session.Snapshot.ArenaBytes(a6), d0
	cmp.l d0, d6
	bhi.w bad
	movea.l State.Work+memory.Block.Pointer(a4), a2
	adda.l #WORK_BYTES, a2
	adda.l Local.Source+session.Snapshot.ArenaBytes(a6), a2
	movea.l Local.Arguments+session.Snapshot.Arena(a6), a0
	move.l a2, Local.Arguments+session.Snapshot.Arena(a6)
	move.l d6, d0
prefix
	tst.l d0
	beq.w tail
	move.b (a0)+, (a2)+
	subq.l #1, d0
	bra.w prefix
tail
	move.l d1, d0
copy
	move.b (a1)+, (a2)+
	subq.l #1, d0
	bne.w copy
	add.l d1, Local.Arguments+session.Snapshot.ArenaBytes(a6)
	movea.l Local.Arguments+session.Snapshot.Views(a6), a0
	move.l Local.Arguments+session.Snapshot.Count(a6), d0
	subq.l #1, d0
	mulu.w #abi.TOKEN_BYTES, d0
	move.l abi.TokenView.ColEnd(a0, d0.l), d2
	move.l d4, d0
	addq.l #1, d0
	move.l d0, Local.Arguments+session.Snapshot.Count(a6)
	mulu.w #abi.TOKEN_BYTES, d4
	adda.l d4, a0
	move.b #abi.K_STRING, abi.TokenView.Kind(a0)
	clr.b abi.TokenView.NumericStatus(a0)
	clr.l abi.TokenView.NumericHigh(a0)
	clr.l abi.TokenView.NumericLow(a0)
	move.l d6, abi.TokenView.LiteralOffset(a0)
	move.l d1, abi.TokenView.LiteralBytes(a0)
	move.l d1, abi.TokenView.DecodedBytes(a0)
	move.l d2, abi.TokenView.ColEnd(a0)
	moveq #abi.OK, d0
	bra.w done
bad
	moveq #abi.INVALID_ARGUMENT, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; listArgument

; A0=templates, D1=selected definition role. Borrow the exact declaration,
; never the caller-visible alias. No profile work on ordinary invocations.
validateProfile	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l templates.State.Syntax(a0), d6
	move.l d1, d7
	movea.l session.Frame.Package(a3), a4
	movea.l session.Frame.State(a3), a0
	adda.l #session.State.Definitions, a0
	movea.l Frame.State(a5), a1
	move.l State.Calls+calls.State.LastHandle(a1), d1
	jsr definitions.view
	bne.w done
	movea.l Frame.Spelling(a5), a0
	move.l Frame.SpellingBytes(a5), d0
	move.l Frame.InheritedLabelPresent(a5), d2
	jsr profileImport.validate
	beq.w done
	moveq #abi.INVALID_ARGUMENT, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; validateProfile
	.include "statement_exec_req.i"
	.endsection
	.endmodule
