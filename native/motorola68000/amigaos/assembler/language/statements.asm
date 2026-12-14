; Preparation-only ownership of numeric statement plans and template bodies.
; Shared PRVM owns all definition/signature grammar. Source binding and exposed
; import spellings belong to the caller and the existing scope/template owners.
; @opforge-owner: opforge.assembler.language.statements
	.module opforge.assembler.language.statements
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.packages.format as package
	.use opforge.assembler.source.records as writer
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.language.templates as templates
	.use opforge.assembler.language.macro_plans as macroPlans
	.use opforge.vm.prvm.abi as macroAbi
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_head as head
	.use opforge.vm.prvm.statement_compile as compiler
	.pub
ACTION_REGULAR = 0
ACTION_CONSUMED = 1
TOKEN_LIMIT = 64; current original-token acquisition/facet contract
STORAGE_FAILURE = 32
FORMAL_LIMIT = 33; current native template storage supports nine captures
TEMPLATE_FAILURE = 34
INTERN_FAILURE = 35
State	.struct
Count	.word ?  ; closed rows only, in definition order
Open	.word ?  ; pending row index plus one
Skipping	.word ?
Reserved	.word ?
	.endstruct
BLOCK_BYTES = memory.Block.Used+4
ROWS = State.Reserved+2
PLANS = ROWS+BLOCK_BYTES
KEYWORDS = PLANS+BLOCK_BYTES
STATE_BYTES = KEYWORDS+BLOCK_BYTES
Row	.struct
Name	.word ?
Scope	.word ?
Template	.word ?
CaptureCount	.word ?
Module	.word ?  ; source owner's modules.State.Active identity, zero global
Visibility	.word ?  ; per-overload source visibility: zero private, one public
KeywordOffset	.long ?
KeywordBytes	.long ?
PlanOffset	.long ?
PlanBytes	.long ?
Origin	.long ?
Line	.word ?
CaptureLabel	.byte ?
DataList	.byte ?
	.endstruct
ROW_BYTES = Row.DataList+1
Frame	.struct
State	.long ?
Templates	.long ?
Scope	.long ?
MacroPlans	.long ?
Package	.long ?  ; validated current capsule
Views	.long ?  ; canonical abi.TokenView rows
Count	.long ?
Arena	.long ?
ArenaBytes	.long ?
Ids	.long ?  ; one u16 identity per canonical facet
RawRecord	.long ?
RawBytes	.long ?  ; complete writer record, including its four-byte header
Origin	.long ?
Module	.long ?  ; source owner's module identity, never a lexical block
Visibility	.long ?  ; zero private, one public for this overload
Active	.long ?
Intern	.long ?  ; caller source-name interning callback, never a grammar parser
KeywordIntern	.long ?  ; source owner's opaque full-module statement-key binder
Context	.long ?
CompileOutput	.long ?
OutputCapacity	.long ?
CompileWork	.long ?
WorkCapacity	.long ?
StepBudget	.long ?
DataList	.long ?
	.endstruct
FRAME_BYTES = Frame.DataList+4
SeedFrame	.struct
State	.long ?
Row	.long ?  ; borrowed validated closed source row
Plan	.long ?
PlanBytes	.long ?
Keyword	.long ?
KeywordBytes	.long ?
Name	.long ?  ; canonical destination identities, all u16
Scope	.long ?
Module	.long ?
Template	.long ?  ; caller-owned unavailable external carrier handle
	.endstruct
SEED_FRAME_BYTES = SeedFrame.Template+4
	.priv
Local	.struct
Role	.long ?
Keyword	.long ?
Signature	.long ?
Captures	.long ?
PlanBytes	.long ?
PlanOffset	.long ?
KeywordOffset	.long ?
KeywordBytes	.long ?
KeywordNew	.long ?
RowOffset	.long ?
MacroBefore	.long ?
MacroHandle	.long ?
Name	.word ?
Scope	.word ?
CaptureLabel	.long ?
NameToken	.res writer.NAME_TOKEN_BYTES
Head	.res abi.HEAD_FRAME_BYTES
Compile	.res abi.COMPILE_FRAME_BYTES
Definition	.res templates.ExternalDefinition.HeaderPlan+4
MacroPlan	.res macroPlans.FRAME_BYTES
EmptyPackedMap	.word ?
Formals	.res (templates.PARAM_LIMIT+1)*macroPlans.ROW_BYTES
	.endstruct
LOCAL_BYTES = Local.Formals+(templates.PARAM_LIMIT+1)*macroPlans.ROW_BYTES
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=State. Release rows/plans/keyword spelling, clearing all live handles.
; D0/CCR=zero; other registers preserved. Safe on zero-initialized state.
finish	.block
	move.l a0, -(sp)
	lea ROWS(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	adda.w #BLOCK_BYTES, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	adda.w #BLOCK_BYTES, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp)+, a0
	clr.w State.Count(a0)
	clr.w State.Open(a0)
	clr.w State.Skipping(a0)
	moveq #abi.OK, d0
	rts
	.bend  ; finish

; A0=State. Definitions cannot cross a physical source boundary.
; D0/CCR=OK or INVALID_TOKEN; other registers preserved. Closed rows remain usable.
endFile	.block
	moveq #abi.OK, d0
	tst.w State.Open(a0)
	bne.w open
	tst.w State.Skipping(a0)
	beq.w done
open
	moveq #abi.INVALID_TOKEN, d0
done
	tst.l d0
	rts
	.bend  ; endFile

; A0=Frame. D0/CCR=PRVM status,D1=A8 role,D2=keyword/D3=signature indices.
; Other registers preserved. Classification changes no statement/template storage.
classify	.block
	movem.l d4/a0-a2/a5, -(sp)
	suba.w #abi.HEAD_FRAME_BYTES, sp
	movea.l a0, a5
	movea.l sp, a2
	moveq #abi.HEAD_CLASSIFY, d4
	bsr.w headRequest
	movea.l a2, a0
	moveq #abi.HEAD_FRAME_BYTES, d0
	jsr head.run
	adda.w #abi.HEAD_FRAME_BYTES, sp
	movem.l (sp)+, d4/a0-a2/a5
	tst.l d0
	rts
	.bend  ; classify

; A0=Frame. D0/CCR=status,D1=ACTION_*; other registers preserved.
; A8 selects roles, A6 compiles definitions, external templates own all bodies.
; Intern/KeywordIntern callbacks: A0/name,D0/bytes,A1/Context -> D0/status,
; D1/u16 source ID; lexical formals and opaque module keys stay independent;
; clobbers only D0/D1/A0/A1. Binding/namespace/package-name policy belongs to it.
; Nine captures is an explicit pending storage bound, reported as FORMAL_LIMIT.
; Output/work buffers belong to caller and must satisfy the shared A6 span ABI.
line	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	movea.l a0, a5
	movea.l Frame.State(a5), a6
	movea.l sp, a4
	cmpi.l #TOKEN_LIMIT, Frame.Count(a5)
	bhi.w invalidArgument
	cmpi.l #65535, Frame.Module(a5)
	bhi.w invalidArgument
	cmpi.l #1, Frame.Visibility(a5)
	bhi.w invalidArgument
	bsr.w classify
	bne.w failed
	move.l d1, Local.Role(a4)
	move.l d2, Local.Keyword(a4)
	move.l d3, Local.Signature(a4)
	tst.w State.Skipping(a6)
	beq.w body
	cmpi.l #abi.HEAD_END, d1
	bne.w consumed
	clr.w State.Skipping(a6)
	bra.w consumed
body
	tst.w State.Open(a6)
	beq.w outside
	cmpi.l #abi.HEAD_DEFINITION, d1
	beq.w invalidToken
	cmpi.l #abi.HEAD_END, d1
	beq.w close
	bsr.w record
	bne.w failed
	movea.l Frame.RawRecord(a5), a0
	movea.l Frame.Scope(a5), a1
	movea.l Frame.Templates(a5), a2
	jsr templates.role
	cmpi.l #templates.ROLE_MACRO, d0
	bhs.w invalidToken
	tst.l Frame.Active(a5)
	beq.w consumed
	movea.l Frame.Templates(a5), a0
	movea.l Frame.RawRecord(a5), a1
	jsr templates.externalCapture
	bne.w templateFailure
	bra.w consumed
close
	moveq #0, d0
	move.w State.Open(a6), d0
	subq.w #1, d0
	mulu.w #ROW_BYTES, d0
	movea.l ROWS+memory.Block.Pointer(a6), a1
	adda.l d0, a1
	moveq #0, d1
	move.w Row.Template(a1), d1
	movea.l Frame.Templates(a5), a0
	jsr templates.externalClose
	bne.w templateFailure
	addq.w #1, State.Count(a6)
	clr.w State.Open(a6)
	bra.w consumed
outside
	cmpi.l #abi.HEAD_DEFINITION, d1
	bne.w regular
	movea.l Frame.Templates(a5), a0
	tst.w templates.State.Open(a0)
	bne.w invalidToken
	tst.w templates.State.Skipping(a0)
	bne.w invalidToken
	lea Local.Head(a4), a2
	moveq #abi.HEAD_COMPLETE, d4
	bsr.w headRequest
	movea.l a2, a0
	moveq #abi.HEAD_FRAME_BYTES, d0
	jsr head.run
	bne.w failed
	move.l d2, Local.Keyword(a4)
	move.l d3, Local.Signature(a4)
	tst.l Frame.Active(a5)
	bne.w define
	move.w #1, State.Skipping(a6)
	bra.w consumed
define
	bsr.w definition
	bne.w failed
consumed
	moveq #ACTION_CONSUMED, d1
	moveq #abi.OK, d0
	bra.w done
regular
	moveq #ACTION_REGULAR, d1
	moveq #abi.OK, d0
	bra.w done
invalidArgument
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w failed
invalidToken
	moveq #abi.INVALID_TOKEN, d0
	bra.w failed
templateFailure
	moveq #TEMPLATE_FAILURE, d0
failed
	moveq #ACTION_REGULAR, d1
done
	adda.w #LOCAL_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; line

; A0=SeedFrame. D0/CCR=status,D1=new one-based closed handle (zero on failure).
; Other registers preserved. Append one unavailable overload in source order.
; Caller supplies a validated shared plan and closed Row, disjoint from destination
; pools and immutable for this call. Copy keyword/plan bytes verbatim; row scope,
; module/name and external carrier are remapped, visibility/origin stay exact.
; No body/default/formal ownership is required: execution checks the selected
; carrier before argument preparation. Failure leaves all published lengths intact.
seed	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l SeedFrame.State(a5), a6
	move.l a6, d0
	beq.w invalid
	btst #0, d0
	bne.w invalid
	tst.w State.Open(a6)
	bne.w invalid
	tst.w State.Skipping(a6)
	bne.w invalid
	cmpi.w #$ffff, State.Count(a6)
	beq.w invalid
	lea SeedFrame.Name(a5), a0
	moveq #3, d0
identities
	cmpi.l #$ffff, (a0)+
	bhi.w invalid
	dbra d0, identities
	tst.l SeedFrame.Template(a5)
	beq.w invalid
	movea.l SeedFrame.Row(a5), a4
	move.l a4, d0
	beq.w invalid
	btst #0, d0
	bne.w invalid
	addi.l #ROW_BYTES, d0
	bcs.w invalid
	cmpi.w #templates.PARAM_LIMIT, Row.CaptureCount(a4)
	bhi.w invalid
	cmpi.b #1, Row.CaptureLabel(a4)
	bhi.w invalid
	cmpi.b #templates.SCALAR_EXPR, Row.DataList(a4)
	bhi.w invalid
	cmpi.w #1, Row.Visibility(a4)
	bhi.w invalid
	move.l SeedFrame.Plan(a5), d0
	beq.w invalid
	btst #0, d0
	bne.w invalid
	move.l SeedFrame.PlanBytes(a5), d1
	beq.w invalid
	add.l d1, d0
	bcs.w invalid
	move.l SeedFrame.Keyword(a5), d0
	beq.w invalid
	move.l SeedFrame.KeywordBytes(a5), d1
	beq.w invalid
	add.l d1, d0
	bcs.w invalid
	moveq #0, d7
	move.w State.Count(a6), d7
	mulu.w #ROW_BYTES, d7
	move.l d7, d0
	addi.l #ROW_BYTES, d0
	lea ROWS(a6), a0
	jsr memory.reserve
	bne.w storage
	move.l PLANS+memory.Block.Used(a6), d6
	move.l d6, d0
	add.l SeedFrame.PlanBytes(a5), d0
	bcs.w storage
	addq.l #1, d0
	bcs.w storage
	andi.l #$fffffffe, d0
	move.l d0, d4
	lea PLANS(a6), a0
	jsr memory.reserve
	bne.w storage
	move.l KEYWORDS+memory.Block.Used(a6), d5
	move.l d5, d0
	add.l SeedFrame.KeywordBytes(a5), d0
	bcs.w storage
	move.l d0, d3
	lea KEYWORDS(a6), a0
	jsr memory.reserve
	bne.w storage
	movea.l SeedFrame.Plan(a5), a0
	movea.l PLANS+memory.Block.Pointer(a6), a1
	adda.l d6, a1
	move.l SeedFrame.PlanBytes(a5), d0
	bsr.w copy
	movea.l SeedFrame.Keyword(a5), a0
	movea.l KEYWORDS+memory.Block.Pointer(a6), a1
	adda.l d5, a1
	move.l SeedFrame.KeywordBytes(a5), d0
	bsr.w copy
	movea.l a4, a0
	movea.l ROWS+memory.Block.Pointer(a6), a1
	adda.l d7, a1
	moveq #ROW_BYTES, d0
	bsr.w copy
	movea.l ROWS+memory.Block.Pointer(a6), a0
	adda.l d7, a0
	move.w SeedFrame.Name+2(a5), Row.Name(a0)
	move.w SeedFrame.Scope+2(a5), Row.Scope(a0)
	move.w SeedFrame.Module+2(a5), Row.Module(a0)
	move.w SeedFrame.Template+2(a5), Row.Template(a0)
	move.l d6, Row.PlanOffset(a0)
	move.l SeedFrame.PlanBytes(a5), Row.PlanBytes(a0)
	move.l d5, Row.KeywordOffset(a0)
	move.l SeedFrame.KeywordBytes(a5), Row.KeywordBytes(a0)
	addi.l #ROW_BYTES, d7
	move.l d7, ROWS+memory.Block.Used(a6)
	move.l d4, PLANS+memory.Block.Used(a6)
	move.l d3, KEYWORDS+memory.Block.Used(a6)
	addq.w #1, State.Count(a6)
	moveq #0, d1
	move.w State.Count(a6), d1
	moveq #abi.OK, d0
	bra.w done
storage
	moveq #STORAGE_FAILURE, d0
	bra.w failed
invalid
	moveq #abi.INVALID_ARGUMENT, d0
failed
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; seed

; A0=State. D0=closed row count/CCR; other registers preserved.
count	.block
	moveq #0, d0
	move.w State.Count(a0), d0
	rts
	.bend  ; count

; A0=State,D1=one-based closed row handle. D0/CCR=status; on success A1=row,
; A2=plan,D2=plan bytes,A3=keyword,D3=keyword bytes. D1/other registers preserved.
; Borrowed pointers expire on the next storage mutation/begin/finish; stored
; rows contain only offsets, numeric IDs, body handles and opaque origins.
view	.block
	movem.l d1/d4, -(sp)
	tst.l d1
	beq.w invalid
	moveq #0, d4
	move.w State.Count(a0), d4
	cmp.l d4, d1
	bhi.w invalid
	subq.l #1, d1
	mulu.w #ROW_BYTES, d1
	movea.l ROWS+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	movea.l PLANS+memory.Block.Pointer(a0), a2
	adda.l Row.PlanOffset(a1), a2
	move.l Row.PlanBytes(a1), d2
	movea.l KEYWORDS+memory.Block.Pointer(a0), a3
	adda.l Row.KeywordOffset(a1), a3
	move.l Row.KeywordBytes(a1), d3
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
	moveq #0, d2
	moveq #0, d3
	suba.l a1, a1
	suba.l a2, a2
	suba.l a3, a3
done
	movem.l (sp)+, d1/d4
	tst.l d0
	rts
	.bend  ; view

; A0=State,D1=current closed handle (zero remains exhausted).
; D0/CCR=status,D1=next handle or zero; other registers preserved.
next	.block
	move.l d2, -(sp)
	tst.l d1
	beq.w exhausted
	moveq #0, d2
	move.w State.Count(a0), d2
	cmp.l d2, d1
	bhs.w exhausted
	addq.l #1, d1
	bra.w done
exhausted
	moveq #0, d1
done
	move.l (sp)+, d2
	moveq #abi.OK, d0
	rts
	.bend  ; next
	.priv
; A5=Frame,A2=HeadFrame,D4=shared A8 mode. Clobbers D0/D1/A0/A1 only.
headRequest	.block
	movea.l Frame.Package(a5), a0
	move.l package.Header.StatementHeadBytes(a0), abi.HeadFrame.ProgramBytes(a2)
	move.l package.Header.StatementHead(a0), d0
	adda.l d0, a0
	move.l a0, abi.HeadFrame.ProgramPtr(a2)
	move.l Frame.Views(a5), abi.HeadFrame.TokenPtr(a2)
	move.l Frame.Count(a5), abi.HeadFrame.TokenCount(a2)
	move.l Frame.Ids(a5), abi.HeadFrame.NamesPtr(a2)
	move.l Frame.Count(a5), abi.HeadFrame.NamesCount(a2)
	move.l d4, abi.HeadFrame.Mode(a2)
	move.l Frame.StepBudget(a5), abi.HeadFrame.StepBudget(a2)
	rts
	.bend  ; headRequest

; A5=Frame. D0/status/CCR; clobbers A0. No token/source grammar is interpreted.
record	.block
	move.l Frame.RawRecord(a5), d0
	beq.w invalid
	movea.l d0, a0
	move.l Frame.RawBytes(a5), d0
	cmpi.l #writer.RECORD_HEADER_BYTES, d0
	blo.w invalid
	cmpi.l #256, d0
	bhi.w invalid
	moveq #0, d0
	move.b writer.RecordHeader.Length(a0), d0
	addq.l #1, d0
	cmp.l Frame.RawBytes(a5), d0
	bne.w invalid
	moveq #abi.OK, d0
	rts
invalid
	moveq #abi.INVALID_TOKEN, d0
	rts
	.bend  ; record

; A5=Frame,A6=State,A4=locals. Compile and stage one immutable definition.
; D0/status/CCR; clobbers D1-D7/A0-A3. No pool usage/row publication until
; both the spelling owner and external template accept the definition.
definition	.block
	bsr.w record
	bne.w done
	movea.l Frame.Scope(a5), a0
	move.w layout.State.Current(a0), Local.Scope(a4)
	lea Local.Compile(a4), a2
	movea.l Frame.Package(a5), a0
	move.l package.Header.StatementCompileBytes(a0), abi.CompileFrame.ProgramBytes(a2)
	move.l package.Header.StatementCompile(a0), d0
	adda.l d0, a0
	move.l a0, abi.CompileFrame.ProgramPtr(a2)
	move.l Local.Signature(a4), d0
	move.l Frame.Count(a5), d1
	sub.l d0, d1
	bcs.w invalid
	move.l d1, abi.CompileFrame.TokenCount(a2)
	lsl.l #5, d0
	movea.l Frame.Views(a5), a0
	adda.l d0, a0
	move.l a0, abi.CompileFrame.TokenPtr(a2)
	; The required first label capture is supplied by the invocation head.
	; Compile it as ident in the session-owned arena, retaining the role
	; separately from the operand plan in the published statement row.
	clr.b Local.CaptureLabel(a4)
	cmpi.l #3, d1
	blo.w compile
	cmpi.b #abi.K_IDENTIFIER, (a0)
	bne.w compile
	cmpi.b #abi.K_COLON, abi.TOKEN_BYTES(a0)
	bne.w compile
	cmpi.l #5, abi.TokenView.LiteralBytes(a0)
	bne.w compile
	move.l abi.TokenView.LiteralOffset(a0), d0
	move.l Frame.ArenaBytes(a5), d1
	sub.l d0, d1
	bcs.w invalid
	cmpi.l #5, d1
	blo.w invalid
	movea.l Frame.Arena(a5), a1
	adda.l d0, a1
	move.l (a1), d0
	ori.l #$20202020, d0
	cmpi.l #$6c616265, d0  ; labe
	bne.w compile
	move.b 4(a1), d0
	ori.b #32, d0
	cmpi.b #'l', d0
	bne.w compile
	move.l #$6964656e, (a1)  ; iden
	move.b #'t', 4(a1)
	move.b #1, Local.CaptureLabel(a4)
compile
	move.l Frame.Arena(a5), abi.CompileFrame.ArenaPtr(a2)
	move.l Frame.ArenaBytes(a5), abi.CompileFrame.ArenaBytes(a2)
	move.l Frame.CompileOutput(a5), abi.CompileFrame.OutputPtr(a2)
	move.l Frame.OutputCapacity(a5), abi.CompileFrame.OutputCapacity(a2)
	move.l Frame.CompileWork(a5), abi.CompileFrame.WorkspacePtr(a2)
	move.l Frame.WorkCapacity(a5), abi.CompileFrame.WorkspaceCapacity(a2)
	move.l Frame.StepBudget(a5), abi.CompileFrame.StepBudget(a2)
	movea.l a2, a0
	moveq #abi.COMPILE_FRAME_BYTES, d0
	jsr compiler.run
	bne.w done
	move.l d1, Local.PlanBytes(a4)
	tst.l Frame.DataList(a5)
	beq.w signatureReady
	cmpi.l #templates.SCALAR_EXPR, Frame.DataList(a5)
	bhi.w invalid
	; A list consumes the suffix after scalar, comma pairs only.
	movea.l Frame.CompileOutput(a5), a0
	move.l abi.PlanHeader.RowCount(a0), d0
	lea abi.PLAN_HEADER_BYTES(a0), a1
	tst.b Local.CaptureLabel(a4)
	beq.w prefix
	subq.l #1, d0
	bls.w invalid
	adda.w #abi.ATOM_ROW_BYTES, a1
prefix
	tst.l d0
	beq.w invalid
	cmpi.b #abi.ATOM_CAPTURE, abi.AtomRow.Kind(a1)
	bne.w invalid
	subq.l #1, d0
	beq.w signatureReady
	adda.w #abi.ATOM_ROW_BYTES, a1
	cmpi.b #abi.ATOM_LITERAL, abi.AtomRow.Kind(a1)
	bne.w invalid
	cmpi.l #1, abi.AtomRow.PayloadBytes(a1)
	bne.w invalid
	move.l abi.AtomRow.PayloadOffset(a1), d1
	cmpi.b #',', 0(a0, d1.l)
	bne.w invalid
	adda.w #abi.ATOM_ROW_BYTES, a1
	subq.l #1, d0
	bra.w prefix
signatureReady
	bsr.w formals
	bne.w done
	bsr.w keyword
	bne.w done
	clr.b Local.NameToken(a4)
	move.w Local.Name(a4), Local.NameToken+writer.NameToken.Id(a4)
	clr.b Local.NameToken+writer.NameToken.Qualifier(a4)
	lea Local.NameToken(a4), a0
	movea.l Frame.Scope(a5), a1
	move.l Frame.Module(a5), d0
	jsr scopes.validateStatement
	bne.w internFailure
	bsr.w reserve
	bne.w done
	movea.l Frame.Templates(a5), a0
	jsr templates.externalReserve
	bne.w templateFailure
	movea.l Frame.MacroPlans(a5), a0
	move.l memory.Block.Used(a0), Local.MacroBefore(a4)
	lea Local.MacroPlan(a4), a0
	move.l Frame.MacroPlans(a5), macroPlans.Frame.Arena(a0)
	lea Local.Formals(a4), a1
	move.l a1, macroPlans.Frame.Events(a0)
	move.l Local.Captures(a4), d0
	addq.l #1, d0
	move.l d0, Local.MacroPlan+macroPlans.Frame.Count(a4)
	move.l Frame.CompileOutput(a5), Local.MacroPlan+macroPlans.Frame.Source(a4)
	move.l Local.PlanBytes(a4), Local.MacroPlan+macroPlans.Frame.SourceBytes(a4)
	clr.l Local.MacroPlan+macroPlans.Frame.SpellingStart(a4)
	; Manufactured formals carry spelling only; their zero token spans share
	; the empty stream's single terminal map entry, and auxiliary tokens are NONE.
	clr.w Local.EmptyPackedMap(a4)
	lea Local.EmptyPackedMap(a4), a1
	move.l a1, Local.MacroPlan+macroPlans.Frame.PackedMap(a4)
	clr.l Local.MacroPlan+macroPlans.Frame.TokenCount(a4)
	clr.l Local.MacroPlan+macroPlans.Frame.RecipeEvents(a4)
	clr.l Local.MacroPlan+macroPlans.Frame.RecipeCount(a4)
	lea Local.MacroPlan(a4), a0
	jsr macroPlans.create
	bne.w storageFailure
	move.l d1, Local.MacroHandle(a4)
	move.l d1, Local.Definition+templates.ExternalDefinition.HeaderPlan(a4)
	move.w Local.Name(a4), Local.Definition+templates.ExternalDefinition.Name(a4)
	move.w Local.Captures+2(a4), Local.Definition+templates.ExternalDefinition.ParamCount(a4)
	move.l Frame.Origin(a5), Local.Definition+templates.ExternalDefinition.Origin(a4)
	lea Local.NameToken(a4), a0
	movea.l Frame.Scope(a5), a1
	move.l Frame.Module(a5), d0
	jsr scopes.declareStatement
	bne.w declarationFailure
	movea.l Frame.Templates(a5), a0
	movea.l Frame.Scope(a5), a1
	lea Local.Definition(a4), a2
	jsr templates.externalBegin
	beq.w publish
	movea.l Frame.MacroPlans(a5), a0
	move.l Local.MacroBefore(a4), memory.Block.Used(a0)
	moveq #TEMPLATE_FAILURE, d0
	bra.w done
publish
	movea.l ROWS+memory.Block.Pointer(a6), a0
	adda.l Local.RowOffset(a4), a0
	move.w Local.Name(a4), Row.Name(a0)
	move.w Local.Scope(a4), Row.Scope(a0)
	move.w d1, Row.Template(a0)
	move.w Local.Captures+2(a4), Row.CaptureCount(a0)
	move.w Frame.Module+2(a5), Row.Module(a0)
	move.w Frame.Visibility+2(a5), Row.Visibility(a0)
	move.l Local.KeywordOffset(a4), Row.KeywordOffset(a0)
	move.l Local.KeywordBytes(a4), Row.KeywordBytes(a0)
	move.l Local.PlanOffset(a4), Row.PlanOffset(a0)
	move.l Local.PlanBytes(a4), Row.PlanBytes(a0)
	move.l Frame.Origin(a5), Row.Origin(a0)
	movea.l Frame.RawRecord(a5), a1
	move.w writer.RecordHeader.Line(a1), Row.Line(a0)
	move.b Local.CaptureLabel(a4), Row.CaptureLabel(a0)
	move.b Frame.DataList+3(a5), Row.DataList(a0)
	move.l Local.RowOffset(a4), d0
	addi.l #ROW_BYTES, d0
	move.l d0, ROWS+memory.Block.Used(a6)
	move.l Local.PlanOffset(a4), d0
	add.l Local.PlanBytes(a4), d0
	addq.l #1, d0
	andi.l #$fffffffe, d0
	move.l d0, PLANS+memory.Block.Used(a6)
	tst.l Local.KeywordNew(a4)
	beq.w opened
	move.l Local.KeywordOffset(a4), d0
	add.l Local.KeywordBytes(a4), d0
	move.l d0, KEYWORDS+memory.Block.Used(a6)
opened
	move.w State.Count(a6), d0
	addq.w #1, d0
	move.w d0, State.Open(a6)
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w done
declarationFailure
	movea.l Frame.MacroPlans(a5), a0
	move.l Local.MacroBefore(a4), memory.Block.Used(a0)
internFailure
	moveq #INTERN_FAILURE, d0
	bra.w done
templateFailure
	moveq #TEMPLATE_FAILURE, d0
	bra.w done
storageFailure
	moveq #STORAGE_FAILURE, d0
done
	rts
	.bend  ; definition

; Adapt trusted A6 capture payloads into the spelling owner's ordinary formal
; rows. A5=Frame,A4=locals. D0/status/CCR; clobbers D1-D7/A0-A3.
; Normal rows use zero packed spans; no source tokenization/macro grammar runs.
formals	.block
	lea Local.Formals(a4), a0
	moveq #(templates.PARAM_LIMIT+1)*macroPlans.ROW_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	clr.l Local.Captures(a4)
	movea.l Frame.CompileOutput(a5), a3
	move.l abi.PlanHeader.RowCount(a3), d7
	move.l d7, d0
	mulu.w #abi.ATOM_ROW_BYTES, d0
	addi.l #abi.PLAN_HEADER_BYTES, d0
	lea Local.Formals(a4), a0
	move.w #macroAbi.PRVM_RESULT_MACRO_LINE, macroPlans.Row.Kind(a0)
	move.l d0, macroPlans.Row.SpellingStart(a0)
	move.l Local.PlanBytes(a4), macroPlans.Row.SpellingEnd(a0)
	move.l #abi.NONE, macroPlans.Row.Aux2(a0)
	adda.w #abi.PLAN_HEADER_BYTES, a3
next
	tst.l d7
	beq.w complete
	cmpi.b #abi.ATOM_CAPTURE, abi.AtomRow.Kind(a3)
	bne.w advance
	move.l Local.Captures(a4), d6
	cmpi.l #templates.PARAM_LIMIT, d6
	bhs.w tooMany
	move.l Frame.CompileOutput(a5), d0
	movea.l d0, a0
	adda.l abi.AtomRow.PayloadOffset(a3), a0
	move.l abi.AtomRow.PayloadBytes(a3), d0
	move.l Frame.Intern(a5), d1
	bsr.w intern
	bne.w done
	move.l d6, d0
	add.w d0, d0
	lea Local.Definition+templates.ExternalDefinition.Parameter(a4), a1
	move.w d1, 0(a1, d0.w)
	move.l d6, d0
	addq.l #1, d0
	mulu.w #macroPlans.ROW_BYTES, d0
	lea Local.Formals(a4), a0
	adda.l d0, a0
	move.w #macroAbi.PRVM_RESULT_MACRO_FORMAL, macroPlans.Row.Kind(a0)
	move.l abi.AtomRow.PayloadOffset(a3), macroPlans.Row.SpellingStart(a0)
	move.l abi.AtomRow.PayloadOffset(a3), d0
	add.l abi.AtomRow.PayloadBytes(a3), d0
	move.l d0, macroPlans.Row.SpellingEnd(a0)
	move.l #abi.NONE, macroPlans.Row.Aux0(a0)
	move.l #abi.NONE, macroPlans.Row.Aux1(a0)
	addq.l #1, Local.Captures(a4)
advance
	adda.w #abi.ATOM_ROW_BYTES, a3
	subq.l #1, d7
	bra.w next
complete
	move.l Local.Captures(a4), Local.Formals+macroPlans.Row.Aux1(a4)
	moveq #abi.OK, d0
	bra.w done
tooMany
	moveq #FORMAL_LIMIT, d0
done
	rts
	.bend  ; formals

; A0/name,D0/bytes,D1=source-owner callback,A5=Frame.
; D0/status/CCR,D1=u16 source identity.
; Clobbers A0/A1; other registers preserved by the caller-provided callback.
intern	.block
	tst.l d1
	beq.w failed
	move.l a2, -(sp)
	movea.l d1, a2
	movea.l Frame.Context(a5), a1
	jsr (a2)
	movea.l (sp)+, a2
	tst.l d0
	bne.w failed
	cmpi.l #$ffff, d1
	bhi.w failed
	moveq #abi.OK, d0
	rts
failed
	moveq #INTERN_FAILURE, d0
	rts
	.bend  ; intern

; A5=Frame,A6=State,A4=locals. Select keyword facet/name and reuse its prior
; spelling offset for same-name overloads. D0/status/CCR; clobbers D1-D3/A0-A2.
keyword	.block
	move.l Local.Keyword(a4), d0
	lsl.l #5, d0
	movea.l Frame.Views(a5), a2
	adda.l d0, a2
	move.l Frame.ArenaBytes(a5), d0
	sub.l abi.TokenView.LiteralOffset(a2), d0
	bcs.w invalid
	move.l abi.TokenView.LiteralBytes(a2), d1
	beq.w invalid
	cmp.l d0, d1
	bhi.w invalid
	move.l d1, Local.KeywordBytes(a4)
	movea.l Frame.Arena(a5), a0
	adda.l abi.TokenView.LiteralOffset(a2), a0
	move.l d1, d0
	move.l Frame.KeywordIntern(a5), d1
	bsr.w intern
	bne.w done
	move.w d1, Local.Name(a4)
	move.l KEYWORDS+memory.Block.Used(a6), Local.KeywordOffset(a4)
	move.l #1, Local.KeywordNew(a4)
	moveq #0, d3
scan
	cmp.w State.Count(a6), d3
	bhs.w good
	move.l d3, d0
	mulu.w #ROW_BYTES, d0
	movea.l ROWS+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	cmp.w Row.Name(a0), d1
	beq.w reused
	addq.w #1, d3
	bra.w scan
reused
	move.l Row.KeywordOffset(a0), Local.KeywordOffset(a4)
	move.l Row.KeywordBytes(a0), Local.KeywordBytes(a4)
	clr.l Local.KeywordNew(a4)
good
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_TOKEN, d0
done
	rts
	.bend  ; keyword

; Reserve all statement pools before the spelling/template owners publish.
; A5=Frame,A6=State,A4=locals. D0/status/CCR; clobbers D1-D3/A0-A2.
; Copy staged immutable bytes without changing pool usage until open succeeds.
reserve	.block
	cmpi.w #$ffff, State.Count(a6)
	beq.w failed
	moveq #0, d0
	move.w State.Count(a6), d0
	mulu.w #ROW_BYTES, d0
	move.l d0, Local.RowOffset(a4)
	addi.l #ROW_BYTES, d0
	lea ROWS(a6), a0
	jsr memory.reserve
	bne.w failed
	move.l PLANS+memory.Block.Used(a6), d1
	move.l d1, Local.PlanOffset(a4)
	add.l Local.PlanBytes(a4), d1
	bcs.w failed
	addq.l #1, d1
	bcs.w failed
	andi.l #$fffffffe, d1
	move.l d1, d0
	lea PLANS(a6), a0
	jsr memory.reserve
	bne.w failed
	tst.l Local.KeywordNew(a4)
	beq.w copyPlan
	move.l Local.KeywordOffset(a4), d0
	add.l Local.KeywordBytes(a4), d0
	bcs.w failed
	lea KEYWORDS(a6), a0
	jsr memory.reserve
	bne.w failed
	move.l Local.Keyword(a4), d0
	lsl.l #5, d0
	movea.l Frame.Views(a5), a2
	adda.l d0, a2
	movea.l Frame.Arena(a5), a0
	adda.l abi.TokenView.LiteralOffset(a2), a0
	movea.l KEYWORDS+memory.Block.Pointer(a6), a1
	adda.l Local.KeywordOffset(a4), a1
	move.l Local.KeywordBytes(a4), d0
	bsr.w copy
copyPlan
	movea.l Frame.CompileOutput(a5), a0
	movea.l PLANS+memory.Block.Pointer(a6), a1
	adda.l Local.PlanOffset(a4), a1
	move.l Local.PlanBytes(a4), d0
	bsr.w copy
	moveq #abi.OK, d0
	rts
failed
	moveq #STORAGE_FAILURE, d0
	rts
	.bend  ; reserve

; A0/A1=source/destination,D0=checked bytes. Clobbers A0/A1/D0/CCR.
copy	.block
	.include "../../platform/copy_bytes.i"
	.bend  ; copy
	.endsection
	.endmodule
