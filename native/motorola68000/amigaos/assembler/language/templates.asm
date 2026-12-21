; Preparation-only macro, segment and external templates over numeric records.
; Bodies/default expressions use records and IDs; explicit textual substitution
; retains its bounded spelling bytes in a separate preparation-only pool.
; @opforge-owner: opforge.assembler.language.templates
	.module opforge.assembler.language.templates
	.cpu 68020
	.use opforge.assembler.symbols.lexical_store as lexical
	.include "../../debug/memory_telemetry.i"
	.use opforge.platform.memory as memory
	.use opforge.assembler.language.macro_plans as plans
	.use opforge.assembler.language.macro_fragments as fragments
	.use opforge.packages.format as package
	.use opforge.vm.prvm.packed_branch as branches
	.use opforge.vm.prvm.packed_text as text
	.use opforge.vm.prvm.packed_loop as loops
	.use opforge.vm.prvm.abi as abi
	.use opforge.assembler.layout.state as pkgstate
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.language.template_index as index
	.use opforge.assembler.language.named_arguments as named
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.capture as sourceCapture
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.expression as closedExpression
	.use opforge.vm.exprvm.runtime as closedVm
	.pub
ARG_LIMIT = 192
TEXT_LIMIT = 192
PARAM_LIMIT = 9
PROVIDER = sourceCapture.PROVIDER
LIST_BYTE = 1
LIST_WORD = 2
LIST_LONG = 3
LIST_EXPR = 4
LIST_IDENT = 5
SCALAR_EXPR = 6; final statement operand, validated without evaluation
DEPTH_LIMIT = 64
TOKEN_PLAN = source.MACRO_PLAN
TOKEN_LINE_PLAN = source.LINE_PLAN
TOKEN_OPTIONAL_LINE_PLAN = source.OPTIONAL_LINE_PLAN; owned recipe used only for lexical consumers
LEXICAL_FOR_STATEMENTS = 2; only a potential statement invocation needs facets
LINE_PLAN_BIT = source.LINE_PLAN_BIT
LINE_PLAN_FLAG = source.LINE_PLAN_FLAG
TEXT_SCRATCH = 42; private placeholder-consumer scratch, never a writer record
ACTION_REGULAR = 0
ACTION_CONSUMED = 1
ACTION_INVOKE = 2
INVOKE_BIT = 0
CAPTURE_BIT = 1
ALL_ACTIVE = (1<<INVOKE_BIT)+(1<<CAPTURE_BIT)
ROLE_CALL = 1
ROLE_MACRO = 2
ROLE_SEGMENT = 3
ValueToken	.struct
Kind	.byte ?
Identity	.word ?
Qualifier	.byte ?
	.endstruct
State	.struct
Count	.word ?
Open	.word ?
Skipping	.word ?
Used	.long ?
Depth	.word ?
CallLabel	.long ?
CallLabelPresent	.word ?
Serial	.word ?
Invocation	.long ?  ; shared by all template kinds, independent of lexical scope
RawBytes	.word ?
TextOffset	.word ?
HeaderParen	.word ?
Plans	.long ?
ParserContext	.long ?
GeneratedPlan	.long ?
ActivePlan	.long ?
Package	.long ?  ; session capsule supplies shared core directive identities
FragmentLine	.long ?  ; VM-owned whole-line expansion callback
Floor	.word ?  ; source cursor protects suspended parent invocation frames
RecordDepth	.word ?  ; invocation owning the last returned body record
AuthoredLine	.word ?  ; body provenance retained for preparation diagnostics
RecordOffset	.long ?  ; numeric body offset, never a pointer
ListingSlice	.long ?
ListingKey	.long ?
Origin	.long ?  ; opaque application source identity
Syntax	.long ?  ; source profile or provider role of the current row
ExternalCount	.word ?  ; private carriers, independent of the macro index
ExternalOpen	.word ?
NeedLexical	.word ?  ; caller requests lexical facets for generated body lines
LexicalReady	.word ?  ; successful FragmentLine for the returned record only
InheritedLabelPresent	.word ?
InheritedLabel	.long ?  ; numeric caller label appended to the returned record
DisplayName	.long ?
DisplayNameBytes	.long ?
DisplayNameToken	.long ?
DisplayStorage	.res plans.DISPLAY_NAME_LIMIT+1
CallNameBytes	.long ?
CallNameStorage	.res plans.DISPLAY_NAME_LIMIT+1
ListingBuffer	.long ?  ; optional caller-owned expansion spelling
ListingSource	.long ?  ; physical input or the last generated row
ListingBytes	.long ?
ListingLine	.long ?
CaptureBody	.long ?  ; preparation callback, borrowed for the current replay
Locals	.res memory.Block.Used+4
LocalChoices	.res memory.Block.Used+4
LayoutSlot	.long ?  ; destination for a prepared statement-time write
LayoutValue	.long ?
LayoutCheck	.word ?  ; initializer presence is checked during layout
LayoutBranch	.word ?  ; optional test lowered to an ordinary runtime guard
LayoutTest	.word ?
Indents	.res memory.Block.Used+4
	.endstruct
CallFrame	.struct
Definition	.word ?
External	.word ?  ; zero internal Def/index, one private carrier
Cursor	.long ?
ArgBytes	.word ?
ArgCount	.word ?  ; supplied arguments, excluding omitted defaults
TextOnly	.word ?  ; bit per capture lacking an unquoted token representation
ArgEnd0	.word ?
ArgEnd1	.word ?
ArgEnd2	.word ?
ArgEnd3	.word ?
ArgEnd4	.word ?
ArgEnd5	.word ?
ArgEnd6	.word ?
ArgEnd7	.word ?
ArgEnd8	.word ?
CallLine	.word ?
CallOrigin	.long ?
CallSyntax	.long ?  ; restored when returning to the enclosing invocation
CallLabel	.long ?
CallLabelPresent	.word ?
CallPhase	.word ?
CallName	.word ?  ; source ID records the invocation scope origin
TokenKind	.word ?  ; current original body token, before substitution
PreviousToken	.word ?  ; postfix member context belongs to captured source
PostfixKey	.word ?  ; carry an already-recognized dot-key suffix
ListingLine	.long ?
ListingSuppressed	.word ?  ; the caller's authored row replaces this expansion
Slice	.long ?
IndentStart	.long ?
IndentEnd	.long ?
BodyHandle	.long ?  ; replay-owned capture identity, independent of scalar arguments
LocalBase	.long ?  ; first invocation-owned row in the local arena
IdentList	.word ?  ; start of the final spelling plus one, zero if absent
IdentBody	.long ?  ; saved cursor immediately after the lexical opener
IdentDepth	.word ?  ; nested ordinary .for envelopes
Ident	.res fragments.ITERATOR_BYTES
LoopFloor	.word ?  ; macro calls only rebind iterators opened in their body
Invocation	.long ?  ; stable across nested calls and body rows
Argument	.byte ?
	.endstruct
TEXT_PAREN = CallFrame.Argument+ARG_LIMIT
TEXT_BYTES = TEXT_PAREN+2
TEXT_END0 = TEXT_BYTES+2
TEXT = TEXT_END0+PARAM_LIMIT*2
SIDE_BYTES = TEXT+TEXT_LIMIT
FULL_BYTES = SIDE_BYTES+2
FULL_TEXT = FULL_BYTES+2
CALL_NAME_BYTES = FULL_TEXT+252
CALL_NAME_TEXT = CALL_NAME_BYTES+4
FRAME_BYTES = CALL_NAME_TEXT+plans.DISPLAY_NAME_LIMIT+1
Def	.struct
Name	.word ?
Parameter	.word ?
Parameter1	.word ?
Parameter2	.word ?
Parameter3	.word ?
Parameter4	.word ?
Parameter5	.word ?
Parameter6	.word ?
Parameter7	.word ?
Parameter8	.word ?
DefaultStart0	.long ?
DefaultStart1	.long ?
DefaultStart2	.long ?
DefaultStart3	.long ?
DefaultStart4	.long ?
DefaultStart5	.long ?
DefaultStart6	.long ?
DefaultStart7	.long ?
DefaultStart8	.long ?
DefaultEnd0	.long ?
DefaultEnd1	.long ?
DefaultEnd2	.long ?
DefaultEnd3	.long ?
DefaultEnd4	.long ?
DefaultEnd5	.long ?
DefaultEnd6	.long ?
DefaultEnd7	.long ?
DefaultEnd8	.long ?
TextStart0	.long ?
TextStart1	.long ?
TextStart2	.long ?
TextStart3	.long ?
TextStart4	.long ?
TextStart5	.long ?
TextStart6	.long ?
TextStart7	.long ?
TextStart8	.long ?
TextEnd0	.long ?
TextEnd1	.long ?
TextEnd2	.long ?
TextEnd3	.long ?
TextEnd4	.long ?
TextEnd5	.long ?
TextEnd6	.long ?
TextEnd7	.long ?
TextEnd8	.long ?
First	.long ?
Last	.long ?
Kind	.word ?
ParamCount	.word ?
HeaderPlan	.long ?
Origin	.long ?  ; definition source identity, never a path or pointer
Syntax	.long ?  ; copied into and validated in closed template images
Flags	.long ?  ; preparation-only body availability, never serialized
BodyParameter	.long ?  ; final List<Instruction> formal, one-based; zero for scalar templates
DataList	.long ?  ; data element kind for the final ordinary argument
	.endstruct
DEF_BYTES = Def.DataList+4
STATE_CORE_BYTES = State.Indents+memory.Block.Used+4
LISTING_SUFFIX_BYTES = 9
LISTING_LABEL_BYTES = plans.DISPLAY_NAME_LIMIT+1
LISTING_LABEL_ONLY_KEY = -3
FRAGMENT_LEXICAL = 0
FRAGMENT_DISPLAY = 1
FRAGMENT_LABELED = 2
KIND_SEGMENT = 0
KIND_MACRO = 1
KIND_EXTERNAL = 2
BODY_UNAVAILABLE = 1
BLOCK_BYTES = memory.Block.Used+4
DEFS = STATE_CORE_BYTES
DEFAULTS = DEFS+BLOCK_BYTES
DEFAULT_TEXT = DEFAULTS+BLOCK_BYTES
BODY = DEFAULT_TEXT+BLOCK_BYTES
DEFAULT_USED = DEFAULTS+memory.Block.Used
DEFAULT_TEXT_USED = DEFAULT_TEXT+memory.Block.Used
EXTERNALS = BODY+BLOCK_BYTES
FRAMES = EXTERNALS+BLOCK_BYTES
COMPOSITE_TEXT = FRAMES+DEPTH_LIMIT*FRAME_BYTES
HEADER_FRAME = COMPOSITE_TEXT+256
CANDIDATES = HEADER_FRAME+FRAME_BYTES
SCRATCH_BYTES = CANDIDATES+index.SCRATCH_BYTES
	.priv
CALL_PENDING = 0; segment/external first record may inherit the caller label
CALL_OPEN = 1; macro lexical scope opener is next
CALL_BODY = 2; ordinary body records follow the opener/first labeled record
CALL_CLOSE = 3; macro lexical scope closer is next
CALL_DONE = 4; invocation has no remaining record
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.include "template_external.i"
	.include "template_dependencies.i"
	.include "template_unavailable.i"
	.priv
	.include "template_line_recipe.i"
	.include "template_display_name.i"

; A1=borrowed spelling,D1=length,A2=pool. D0/CCR=status,D2/D3=pool offsets.
; A1/A2/D1 advance. An empty span leaves Used unchanged.
appendBytes	.block
	move.l memory.Block.Used(a2), d2
	move.l d2, d3
	add.l d1, d3
	bcs.w bad
	movem.l a0, -(sp)
	movea.l a2, a0
	move.l d3, d0
	jsr memory.reserve
	movea.l (sp)+, a0
	bne.w bad
	move.l d3, memory.Block.Used(a2)
	movea.l memory.Block.Pointer(a2), a2
	adda.l d2, a2
copy
	tst.l d1
	beq.w good
	move.b (a1)+, (a2)+
	subq.l #1, d1
	bra.w copy
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; appendBytes

	.include "template_listing.i"
	.include "template_publication.i"
	.pub

; A0=caller-owned zero-initialized state, or a previously begun session.
; Frees prior pools and clears definitions for a new assembly session.
; D0/CCR=zero; other registers preserved.
begin	.block
	bsr.w finish
	move.l a0, -(sp)
	adda.l #CANDIDATES, a0
	jsr index.begin
	movea.l (sp)+, a0
	clr.w State.Count(a0)
	clr.w State.ExternalCount(a0)
	clr.w State.ExternalOpen(a0)
	clr.w State.NeedLexical(a0)
	bsr.w clearLexicalRecord
	clr.l State.ListingBuffer(a0)
	clr.l EXTERNALS+memory.Block.Used(a0)
	clr.w State.Open(a0)
	clr.w State.Skipping(a0)
	clr.l State.Used(a0)
	clr.w State.Depth(a0)
	clr.w State.Floor(a0)
	clr.w State.RecordDepth(a0)
	clr.w State.AuthoredLine(a0)
	clr.l State.RecordOffset(a0)
	clr.l State.Origin(a0)
	clr.l State.Syntax(a0)
	clr.l DEFAULT_USED(a0)
	clr.l DEFAULT_TEXT_USED(a0)
	clr.l DEFS+memory.Block.Used(a0)
	clr.l BODY+memory.Block.Used(a0)
	clr.l State.CallLabel(a0)
	clr.w State.CallLabelPresent(a0)
	clr.w State.Serial(a0)
	clr.l State.Invocation(a0)
	moveq #0, d0
	rts
	.bend  ; begin

; A0=state. Release all session-owned pools before caller scratch is freed.
; D0/CCR=zero; other registers preserved. Safe on zero-initialized state.
finish	.block
	movem.l a0, -(sp)
	lea State.Indents(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Locals(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.LocalChoices(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea DEFS(a0), a0
	jsr memory.release
	adda.l #BLOCK_BYTES, a0
	jsr memory.release
	adda.l #BLOCK_BYTES, a0
	jsr memory.release
	adda.l #BLOCK_BYTES, a0
	jsr memory.release
	adda.l #BLOCK_BYTES, a0
	jsr memory.release
	movea.l (sp)+, a0
	move.l a0, -(sp)
	adda.l #CANDIDATES, a0
	jsr index.finish
	movea.l (sp)+, a0
	moveq #0, d0
	rts
	.bend  ; finish

; A0=state. A definition cannot cross a physical source boundary.
; D0/CCR=status; other registers preserved. Definitions remain reusable.
endFile	.block
	moveq #0, d0
	tst.w State.Depth(a0)
	bne.w bad
	tst.w State.Open(a0)
	bne.w bad
	tst.w State.ExternalOpen(a0)
	bne.w bad
	tst.w State.Skipping(a0)
	beq.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; endFile

; Classify bound statement identity before selecting a macro VM program.
; A0=packed record,A1=scope state,A2=template state. D0/CCR=0 ordinary,
; 1 known/body call,2 macro header,3 segment header. Preserves others.
role	.block
	moveq #0, d0
	bra.w classifyRole
	.bend

; Same numeric record inputs as role; never classify a deferred body call.
; Used when a package permits an already-declared template to shadow its head.
knownRole	.block
	moveq #-1, d0
	bra.w classifyRole
	.bend

	.priv
classifyRole	.block
	movem.l d1-d6/a0-a4, -(sp)
	moveq #0, d6
	moveq #0, d2  ; failed candidate attempts, including an exhausted lookup
	.MEMORY_TEMPLATE_WORK #0, #1
	movea.l a0, a3
	movea.l a1, a4
	move.l d0, d5  ; negative queries forbid deferred body calls
	moveq #0, d3
	move.b (a3), d3
	addq.l #1, d3
	cmpi.l #9, d3
	blo.w none
	lea 4(a3), a1
	cmpi.b #1, (a1)
	bhi.w leadingDot
	; The packed writer marks indented names as heads, never entry labels.
	btst #0, source.RecordHeader.Flags(a3)
	bne.w none
	cmpi.l #13, d3
	blo.w none
	moveq #0, d0
	move.w 1(a1), d0
	cmp.w layout.State.Base(a4), d0
	blo.w packageHead
	ori.l #1, d5
packageHead
	addq.l #4, a1
	cmpi.b #5, (a1)
	bne.w dot
	cmpi.l #14, d3
	blo.w none
	addq.l #1, a1
	bra.w dot
leadingDot
	ori.l #1, d5
dot
	cmpi.b #7, (a1)
	bne.w none
	; An unresolved composed head still needs the ordinary captured call plan.
	cmpi.b #source.COMPOSITE, 1(a1)
	beq.w body
	cmpi.b #1, 1(a1)
	bhi.w none
	moveq #0, d4
	move.w 2(a1), d4
	tst.b 4(a1)
	bne.w lookup
	; Scoped names cannot be package core identities.
	cmp.w layout.State.Base(a4), d4
	bhs.w scopeDirective
	movea.l State.Package(a2), a3
	; Core directives never acquire invocation spelling or argument plans.
	; Their numeric identities are shared package metadata, not target grammar.
	lea package.Header.CpuDirective(a3), a3
	moveq #5, d1
coreDirective
	cmp.w (a3)+, d4
	beq.w none
	dbra d1, coreDirective
	movea.l State.Package(a2), a3
	cmp.w package.Header.AlignDirective(a3), d4
	beq.w none
	cmp.w package.Header.ResDirective(a3), d4
	beq.w none
	cmp.w package.Header.DsDirective(a3), d4
	beq.w none
	cmp.w package.Header.EmitDirective(a3), d4
	beq.w none
	cmp.w package.Header.FillDirective(a3), d4
	beq.w none
	; Package loop envelopes preserve contextual grammar identities. They
	; must not acquire call recipes that relex their RHS without the loop head.
	movem.l d1-d2/a0-a1, -(sp)
	movea.l a3, a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	move.l d3, d0
	jsr loops.classify
	cmpi.l #abi.PRVM_LOOP_ORDINARY, d0
	movem.l (sp)+, d1-d2/a0-a1
	bne.w none
	; Package-selected conditional heads never become template body calls.
	movem.l d1/a1, -(sp)
	movea.l a3, a1
	adda.l package.Header.BranchPlan(a1), a1
	move.l d3, d0
	jsr branches.classify
	tst.w d1
	movem.l (sp)+, d1/a1
	bne.w none
	; Text directives retain their statement envelope during whole-line
	; substitution; treating them as deferred calls loses encoding-name roles.
	movem.l d1/a0, -(sp)
	movea.l a3, a0
	move.l package.Header.TextPlanBytes(a0), d0
	adda.l package.Header.TextPlan(a0), a0
	move.l d4, d1
	jsr text.headAction
	tst.l d1
	movem.l (sp)+, d1/a0
	bne.w none
	; Package state directives are ordinary statements even inside templates.
	movem.l a0/a2, -(sp)
	movea.l a3, a2
	move.l d4, d0
	jsr pkgstate.find
	movem.l (sp)+, a0/a2
	tst.l d0
	beq.w none
scopeDirective
	move.l d4, d0
	movea.l a4, a0
	jsr scopes.classifyDirective
	cmpi.l #scopes.KEY_MACRO, d0
	beq.w macro
	cmpi.l #scopes.KEY_SEGMENT, d0
	beq.w segment
	tst.l d0
	bne.w none
lookup
	.MEMORY_TEMPLATE_WORK #1, #1
	moveq #0, d2
	move.l d4, d0
	movea.l a4, a0
	jsr scopes.templateKey
	bne.w body
	move.l d1, d0
	movea.l a2, a0
	adda.l #CANDIDATES, a0
	jsr index.first
	move.w d1, d3
next
	tst.w d3
	beq.w alias
	moveq #0, d0
	move.w d3, d0
	subq.w #1, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a2), a3
	adda.l d0, a3
	cmpi.w #KIND_EXTERNAL, Def.Kind(a3)
	beq.w candidateMiss
	move.l d4, d0
	moveq #0, d1
	move.w Def.Name(a3), d1
	movea.l a4, a0
	jsr scopes.templateCandidate
	bne.w candidateMiss
	moveq #1, d6
	tst.b 4(a1)
	bne.w imported  ; qualify through the shared template route
	move.l d4, d0
	jsr scopes.templateDistance
	bne.w candidateMiss
	.MEMORY_TEMPLATE_WORK #3, #1
	bra.w call
candidateMiss
	addq.w #1, d2
	move.w d3, d1
	movea.l a2, a0
	adda.l #CANDIDATES, a0
	jsr index.next
	move.w d1, d3
	bra.w next
alias
	tst.b d6
	bne.w imported
	move.l d4, d0
	movea.l a4, a0
	move.l a1, -(sp)
	movea.l a2, a1
	bsr.w aliasDefinition
	movea.l (sp)+, a1
	bne.w body
imported
	lea 1(a1), a0
	movea.l a4, a1
	jsr scopes.probeTemplate
	bne.w body
	move.l d1, d0
	movea.l a2, a0
	adda.l #CANDIDATES, a0
	bsr.w findInternal
	tst.w d1
	beq.w body
	.MEMORY_TEMPLATE_WORK #3, #1
	bra.w call
body
	tst.l d5
	bmi.w none
	tst.w State.Open(a2)
	beq.w none
	tst.w d5
	beq.w none
call
	moveq #ROLE_CALL, d0
	bra.w done
macro
	moveq #ROLE_MACRO, d0
	bra.w done
segment
	moveq #ROLE_SEGMENT, d0
	bra.w done
none
	moveq #0, d0
done
	.MEMORY_TEMPLATE_WORK #2, d2
	movem.l (sp)+, d1-d6/a0-a4
	tst.l d0
	rts
	.bend  ; classifyRole
	.pub

; A0=scope,A1=templates,D0=call ID. Read-only exact-definition hint for
; a selected rename whose leaf differs. D0/CCR=status,D1=index cursor.
; This does not confer visibility; line still calls scopes.resolveTemplate.
aliasDefinition	.block
	movem.l a0-a1, -(sp)
	jsr scopes.templateAliasTarget
	bne.w done
	move.l d1, d0
	movea.l a1, a0
	adda.l #CANDIDATES, a0
	bsr.w findInternal
	tst.w d1
	beq.w missing
	moveq #0, d0
	bra.w done
missing
	moveq #1, d0
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; aliasDefinition

; A0=raw writer record,A1=template state,A2=scope state,D0=activity bits.
; INVOKE_BIT selects runtime calls; CAPTURE_BIT selects template preparation.
; D0/CCR=status,D1=ACTION_*; other registers preserved.
; Invoke action queues body records for next. The caller must drain them before
; another line; expanded records go directly to normal scope/prepare handling.
line	.block
	movem.l d2-d7/a0-a6, -(sp)
	move.l a2, -(sp)  ; scope survives parameter/default parsing
	movea.l a0, a5
	movea.l a1, a6
	movea.l a2, a4
	move.l d0, d7
	moveq #ACTION_REGULAR, d1
	moveq #0, d6
	move.b (a5), d6
	addq.w #1, d6
	cmpi.w #4, d6
	blo.w bad
	move.w d6, State.RawBytes(a6)
	movea.l a5, a0
	move.l d6, d0
	bsr.w validateBodyPlan
	bne.w bad
	clr.w State.TextOffset(a6)
	clr.l State.ActivePlan(a6)
	clr.w State.HeaderParen(a6)
	move.b 1(a5), d0
	andi.b #$60, d0
	beq.w noCallText
	moveq #0, d0
	move.b -1(a5, d6.w), d0
	cmpi.w #3, d0
	blo.w bad
	move.w d6, d2
	sub.w d0, d2
	cmpi.w #4, d2
	blo.w bad
	lea 0(a5, d2.w), a0
	cmpi.w #source.PLAN_TOKEN_BYTES, d0
	bne.w bad
	cmpi.b #TOKEN_LINE_PLAN, source.PlanToken.Kind(a0)
	beq.w lineRecipe
	cmpi.b #TOKEN_OPTIONAL_LINE_PLAN, source.PlanToken.Kind(a0)
	beq.w lineRecipe
	cmpi.b #TOKEN_PLAN, source.PlanToken.Kind(a0)
	bne.w bad
	bsr.w loadActivePlan
	bne.w bad
lineRecipe
	move.w d2, State.TextOffset(a6)
	move.w d2, d6
noCallText
	lea 0(a5, d6.w), a3
	lea 4(a5), a2
	clr.w State.CallLabelPresent(a6)
	clr.l State.CallNameBytes(a6)
	; Preprocessor-hidden body rows cannot open or close template definitions.
	; In particular, an operand named .macro/.segment is still hidden text.
	tst.w State.Open(a6)
	beq.w visibleBody
	btst #CAPTURE_BIT, d7
	beq.w consumed
visibleBody
	; Packed indentation excludes both name-first headers and entry labels.
	btst #0, source.RecordHeader.Flags(a5)
	bne.w directiveName
	; A name-first header has a four-byte name followed by .segment/.macro.
	cmpi.w #13, d6
	blo.w directive
	cmpi.b #1, (a2)
	bhi.w directive
	cmpi.b #7, 4(a2)
	bne.w directive
	cmpi.b #1, 5(a2)
	bhi.w directive
	tst.b 8(a2)
	bne.w directive
	moveq #0, d0
	move.w 6(a2), d0
	movea.l a4, a0
	jsr scopes.classifyDirective
	cmpi.l #scopes.KEY_SEGMENT, d0
	beq.w segmentHeader
	cmpi.l #scopes.KEY_MACRO, d0
	beq.w macroHeader
directive
	; A call may carry one numeric entry-label token, with an optional colon.
	cmpi.w #13, d6
	blo.w directiveName
	cmpi.b #1, (a2)
	bhi.w directiveName
	movea.l a2, a1
	addq.l #4, a1
	cmpi.b #5, (a1)
	bne.w labelDirective
	addq.l #1, a1
labelDirective
	cmpi.b #7, (a1)
	bne.w directiveName
	move.l (a2), State.CallLabel(a6)
	move.w #1, State.CallLabelPresent(a6)
	bsr.w rememberCallName
	movea.l a1, a2
directiveName
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #5, d0
	blo.w ordinary
	cmpi.b #7, (a2)
	bne.w ordinary
	cmpi.b #1, 1(a2)
	bhi.w ordinary
	tst.b 4(a2)
	bne.w qualifiedCall
	moveq #0, d0
	move.w 2(a2), d0
	movea.l a4, a0
	jsr scopes.classifyDirective
	cmpi.l #scopes.KEY_ENDSEGMENT, d0
	beq.w closeSegment
	cmpi.l #scopes.KEY_ENDMACRO, d0
	beq.w closeMacro
	cmpi.l #scopes.KEY_SEGMENT, d0
	beq.w directiveHeader
	cmpi.l #scopes.KEY_MACRO, d0
	beq.w directiveMacroHeader
	cmpi.l #scopes.KEY_SPLICE, d0
	blo.w qualifiedCall
	cmpi.l #scopes.KEY_ENDGUARD, d0
	bls.w ordinary
qualifiedCall
	tst.w State.Open(a6)
	bne.w capture
	tst.w State.Skipping(a6)
	bne.w consumed
	btst #INVOKE_BIT, d7
	beq.w ordinary
	.MEMORY_TEMPLATE_WORK #4, #1
	move.w 2(a2), d5
	; A foreign template may call a private helper in its defining module.
	; Within this module the leaf alone cannot distinguish lexical shadows.
	move.w layout.State.TemplateOwner(a4), d0
	beq.w ordinaryLookup
	cmp.w layout.MODULE_STATE+modules.State.Active(a4), d0
	beq.w ordinaryLookup
	tst.b 4(a2)
	bne.w ordinaryLookup
	bsr.w privateHelper
	beq.w call
ordinaryLookup
	moveq #0, d4
	moveq #-1, d3
	moveq #0, d2  ; read-only candidate before mutable import lookup
	move.w #$ffff, d6
	moveq #0, d0
	move.w d5, d0
	movea.l a4, a0
	jsr scopes.templateKey
	bne.w ordinary
	move.l d1, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.first
	move.w d1, d7
findCall
	tst.w d7
	beq.w selectedCall
	.MEMORY_TEMPLATE_WORK #5, #1
	move.w d7, d4
	subq.w #1, d4
	moveq #0, d0
	move.w d4, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a6), a1
	adda.l d0, a1
	cmpi.w #KIND_EXTERNAL, Def.Kind(a1)
	beq.w nextCall
	moveq #0, d0
	move.w d5, d0
	moveq #0, d1
	move.w Def.Name(a1), d1
	movea.l a4, a0
	jsr scopes.templateCandidate
	bne.w nextCall
	moveq #1, d2
	tst.b 4(a2)
	bne.w resolveImportedCall
	moveq #0, d0
	move.w d5, d0
	moveq #0, d1
	move.w Def.Name(a1), d1
	movea.l a4, a0
	jsr scopes.templateDistance
	bne.w nextCall
	cmp.w d6, d1
	bhs.w nextCall
	move.w d1, d6
	move.w d4, d3
	tst.w d6
	beq.w selectedCall
nextCall
	move.w d7, d1
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.next
	move.w d1, d7
	bra.w findCall
selectedCall
	tst.w d3
	bpl.w chosenCall
	tst.w d2
	bne.w resolveImportedCall
	moveq #0, d0
	move.w d5, d0
	movea.l a4, a0
	movea.l a6, a1
	bsr.w aliasDefinition
	beq.w resolveImportedCall
	; A stored provider has no candidate until its selected facet is admitted.
	tst.l layout.State.DependencyResolve(a4)
	beq.w ordinary
resolveImportedCall
	lea 1(a2), a0
	movea.l (sp), a1
	tst.w layout.State.PreviewBinding(a1)
	beq.w resolveActive
	jsr scopes.probeTemplate
	bra.w resolvedCall
resolveActive
	bsr.w resolveCall
resolvedCall
	bne.w ordinary
	move.l d1, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	bsr.w findInternal
	tst.w d1
	beq.w ordinary
	move.w d1, d4
	subq.w #1, d4
	bra.w call
chosenCall
	move.w d3, d4
	bra.w call
directiveHeader
	moveq #KIND_SEGMENT, d2
	bra.w directiveParameters
directiveMacroHeader
	moveq #KIND_MACRO, d2
directiveParameters
	move.w #2, State.HeaderParen(a6)
	; The parenthesized header contains only bare parameter names and commas.
	cmpi.w #15, d6
	blo.w bad
	cmpi.b #1, 5(a2)
	bhi.w bad
	tst.b 8(a2)
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, 9(a2)
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a3)
	bne.w bad
	move.w 6(a2), d5
	lea 10(a2), a1
	lea -1(a3), a2
	bra.w checkedHeader
segmentHeader
	moveq #KIND_SEGMENT, d2
	bra.w header
macroHeader
	moveq #KIND_MACRO, d2
header
	clr.w State.HeaderParen(a6)
	move.w 1(a2), d5
	lea 9(a2), a1
	movea.l a3, a2
checkedHeader
	.MEMORY_TEMPLATE_WORK #9, #1
	tst.w State.ExternalOpen(a6)
	bne.w bad
	tst.w State.Open(a6)
	bne.w bad
	tst.w State.Skipping(a6)
	bne.w bad
	btst #CAPTURE_BIT, d7
	beq.w skipDefinition
	moveq #0, d0
	move.w d5, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.find
	tst.w d1
	bne.w bad
	moveq #0, d4
	move.w State.Count(a6), d4
newDefinition
	bsr.w reserveDefinition
	bne.w bad
	movea.l (sp), a1
	bsr.w bindHeaderPlan
	bne.w bad
parametersDone
	movea.l (sp), a1
	moveq #1, d3
	bsr.w publishDefinition
	bne.w bad
	bra.w consumed
skipDefinition
	move.w #1, State.Skipping(a6)
	bra.w consumed
closeSegment
	moveq #KIND_SEGMENT, d2
	bra.w close
closeMacro
	moveq #KIND_MACRO, d2
close
	cmpi.w #9, d6
	bne.w bad
	tst.w State.Skipping(a6)
	beq.w closeOpen
	clr.w State.Skipping(a6)
	bra.w consumed
closeOpen
	move.w State.Open(a6), d4
	beq.w bad
	subq.w #1, d4
	mulu.w #DEF_BYTES, d4
	movea.l DEFS+memory.Block.Pointer(a6), a0
	adda.l d4, a0
	cmp.w Def.Kind(a0), d2
	bne.w bad
	move.l State.Used(a6), d0
	; Empty definitions still open and close their invocation scope. The cursor
	; owner emits those envelopes even when First equals Last.
	move.l State.Used(a6), Def.Last(a0)
	clr.w State.Open(a6)
	bra.w consumed
capture
	; Store the complete raw record; offsets in Def survive relocation.
	btst #CAPTURE_BIT, d7
	beq.w consumed
	.MEMORY_TEMPLATE_WORK #8, #1
	moveq #0, d6
	move.w State.RawBytes(a6), d6
	bsr.w storeBody
	bne.w bad
	bra.w consumed
call
	.MEMORY_TEMPLATE_WORK #6, #1
	move.l d4, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	tst.l Def.Flags(a0)
	bne.w bad
	cmpi.w #DEPTH_LIMIT, State.Depth(a6)
	bhs.w bad
	tst.w State.CallLabelPresent(a6)
	beq.w callSyntax
	btst #0, 1(a5)
	bne.w bad
callSyntax
	moveq #0, d2  ; internal Def/index carrier
	bsr.w startCall
	bne.w bad
	movea.l (sp), a1  ; explicit caller scope for named formal matching
	move.w layout.State.LoopDepth(a1), CallFrame.LoopFloor(a4)
	bsr.w bindCallPlan
	bne.w bad
	moveq #0, d1
	move.w CallFrame.ArgCount(a4), d1
	move.w d4, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	move.w d1, d7
fillOmitted
	cmpi.w #PARAM_LIMIT, d7
	bhs.w argumentsBound
	cmp.w Def.ParamCount(a0), d7
	bhs.w omittedEnd
	move.w d7, d0
	lsl.w #2, d0
	moveq #0, d3
	move.l Def.DefaultStart0(a0, d0.w), d3
	moveq #0, d6
	move.l Def.DefaultEnd0(a0, d0.w), d6
	sub.l d3, d6
	beq.w omittedEnd
	moveq #0, d2
	move.w CallFrame.ArgBytes(a4), d2
	add.l d6, d2
	cmpi.l #ARG_LIMIT, d2
	bhi.w bad
	movea.l DEFAULTS+memory.Block.Pointer(a6), a1
	adda.l d3, a1
	lea CallFrame.Argument(a4), a2
	adda.w CallFrame.ArgBytes(a4), a2
copyDefault
	move.b (a1)+, (a2)+
	subq.l #1, d6
	bne.w copyDefault
	move.w d2, CallFrame.ArgBytes(a4)
	moveq #0, d3
	move.l Def.TextStart0(a0, d0.w), d3
	moveq #0, d6
	lea Def.TextEnd0(a0), a1
	move.l 0(a1, d0.w), d6
	sub.l d3, d6
	beq.w bad
	moveq #0, d2
	move.w TEXT_BYTES(a4), d2
	add.l d6, d2
	cmpi.l #TEXT_LIMIT, d2
	bhi.w bad
	movea.l DEFAULT_TEXT+memory.Block.Pointer(a6), a1
	adda.l d3, a1
	lea TEXT(a4), a2
	adda.w TEXT_BYTES(a4), a2
copyDefaultText
	move.b (a1)+, (a2)+
	subq.l #1, d6
	bne.w copyDefaultText
	move.w d2, TEXT_BYTES(a4)
omittedEnd
	move.w d7, d0
	add.w d0, d0
	move.w CallFrame.ArgBytes(a4), CallFrame.ArgEnd0(a4, d0.w)
	lea TEXT_END0(a4), a1
	move.w TEXT_BYTES(a4), 0(a1, d0.w)
	addq.w #1, d7
	bra.w fillOmitted
argumentsBound
	tst.l State.ListingBuffer(a6)
	beq.w queue
	bsr.w saveListingCall
	bne.w bad
queue
	moveq #0, d1
	move.w 2(a5), d1
	bsr.w queueCall
	moveq #ACTION_INVOKE, d1
	bra.w ok
ordinary
	tst.w State.Open(a6)
	bne.w capture
	tst.w State.Skipping(a6)
	bne.w consumed
	tst.w State.TextOffset(a6)
	beq.w ordinaryReady
	move.w State.TextOffset(a6), d0
	subq.w #1, d0
	move.b d0, (a5)
	andi.b #$df, 1(a5)
ordinaryReady
	.MEMORY_TEMPLATE_WORK #7, #1
	moveq #ACTION_REGULAR, d1
	bra.w ok
consumed
	moveq #ACTION_CONSUMED, d1
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
	moveq #ACTION_REGULAR, d1
done
	addq.l #4, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts

	.priv
; A0=call-name token,A1=scope,A5=raw record,A6=state. D0/status,D1=target.
; Only line's selected active-call boundary may enter here: next has returned,
; no definition/body pointer is live, and the resolver cannot execute templates.
; Park numeric invocation frames while the ordinary installer owns an idle
; session. Appended pools/counts survive; execution resumes on either outcome.
resolveCall	.block
	movem.l d2/a0-a1, -(sp)
	move.w State.Depth(a6), d2
	clr.w State.Depth(a6)
	jsr scopes.resolveTemplate
	move.w d2, State.Depth(a6)
	tst.l d0
	bne.w done
	; Capsule plans may relocate the arena. Reacquire this record's borrowed
	; plan before argument binding; the raw token retains its stable handle.
	tst.l State.ActivePlan(a6)
	beq.w ready
	moveq #0, d0
	move.w State.TextOffset(a6), d0
	lea 0(a5, d0.l), a0
	bsr.w loadActivePlan
	bra.w done
ready
	moveq #0, d0
done
	movem.l (sp)+, d2/a0-a1
	tst.l d0
	rts
	.bend  ; resolveCall

; A0=validated plan token,A6=state. D0/CCR=status; other registers preserved.
loadActivePlan	.block
	movem.l d1/a0-a1, -(sp)
	move.l source.PlanToken.Handle(a0), d1
	movea.l State.Plans(a6), a0
	jsr plans.resolve
	bne.w done
	move.l a1, State.ActivePlan(a6)
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; loadActivePlan
	.pub

	; VM rows select packed and spelling spans. These helpers only bind/copy.
; A0=definition,A1=scope,A5=record,A6=state. Preserve caller registers except status.
bindHeaderPlan	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l a1, -(sp)
	movea.l a0, a3
	move.l State.ActivePlan(a6), d0
	beq.w bad
	movea.l d0, a4
	movea.l State.Plans(a6), a1
	sub.l memory.Block.Pointer(a1), d0
	addq.l #1, d0
	move.l d0, Def.HeaderPlan(a3)
	lea plans.HEADER_BYTES(a4), a1
	move.l plans.Row.Aux1(a1), d7
	cmpi.l #PARAM_LIMIT, d7
	bhi.w bad
	move.w d7, Def.ParamCount(a3)
	clr.l Def.BodyParameter(a3)
	lea plans.ROW_BYTES(a1), a4
	moveq #0, d6
next
	cmp.l d7, d6
	bhs.w good
	cmpi.w #10, plans.Row.Kind(a4)
	bne.w bad
	move.l plans.Row.PackedStart(a4), d0
	move.l plans.Row.PackedEnd(a4), d1
	sub.l d0, d1
	cmpi.l #4, d1
	bne.w bad
	lea 0(a5, d0.l), a1
	cmpi.b #1, (a1)
	bhi.w bad
	move.l d6, d0
	add.w d0, d0
	move.w 1(a1), Def.Parameter(a3, d0.w)
	move.l plans.Row.Aux0(a4), d0
	cmpi.l #-1, d0
	beq.w defaultValue
	moveq #0, d1
	move.w State.RawBytes(a6), d1
	subq.l #source.NAME_TOKEN_BYTES, d1
	cmp.l d1, d0
	bhi.w bad
	; Scalar type names keep their ordinary parameter behavior.
	move.l plans.Row.PackedStart(a4), d1
	sub.l d0, d1
	cmpi.l #source.NAME_TOKEN_BYTES, d1
	beq.w defaultValue
	cmpi.l #2*source.NAME_TOKEN_BYTES+2, d1
	bne.w bad
	lea 0(a5, d0.l), a1
	movea.l (sp), a0
	lea ListName, a2
	moveq #4, d2
	bsr.w matchTypeName
	bne.w bad
	lea source.NAME_TOKEN_BYTES+1(a1), a1
	move.l d6, d0
	addq.l #1, d0
	cmp.l d7, d0
	bne.w bad
	cmpi.l #-1, plans.Row.Aux1(a4)
	bne.w bad
	lea InstructionName, a2
	moveq #11, d2
	bsr.w matchTypeName
	bne.w dataList
	move.l d7, Def.BodyParameter(a3)
	bra.w defaultValue
dataList
	lea DataNames, a2
	moveq #LIST_BYTE, d3
nextType
	moveq #4, d2
	bsr.w matchTypeName
	beq.w matchedList
	addq.l #4, a2
	addq.l #1, d3
	cmpi.l #LIST_EXPR, d3
	bls.w nextType
	lea IdentName, a2
	moveq #5, d2
	bsr.w matchTypeName
	bne.w bad
	moveq #LIST_IDENT, d3
matchedList
	move.l d3, Def.DataList(a3)
defaultValue
	move.l plans.Row.Aux1(a4), d0
	cmpi.l #-1, d0
	beq.w advance
	movea.l State.ActivePlan(a6), a1
	cmp.l plans.Plan.Count(a1), d0
	bhs.w bad
	lsl.l #5, d0
	lea plans.HEADER_BYTES(a1, d0.l), a2
	cmpi.w #11, plans.Row.Kind(a2)
	bne.w bad
	move.l plans.Row.PackedStart(a2), d0
	move.l plans.Row.PackedEnd(a2), d1
	sub.l d0, d1
	lea 0(a5, d0.l), a1
	movea.l a2, a0
	lea DEFAULTS(a6), a2
	bsr.w appendBytes
	bne.w bad
	move.l d6, d0
	lsl.w #2, d0
	move.l d2, Def.DefaultStart0(a3, d0.w)
	move.l d3, Def.DefaultEnd0(a3, d0.w)
	movea.l a0, a2
	move.l plans.Row.SpellingStart(a2), d0
	move.l plans.Row.SpellingEnd(a2), d1
	sub.l d0, d1
	movea.l State.Plans(a6), a1
	movea.l memory.Block.Pointer(a1), a1
	adda.l d0, a1
	lea DEFAULT_TEXT(a6), a2
	bsr.w appendBytes
	bne.w bad
	move.l d6, d0
	lsl.w #2, d0
	move.l d2, Def.TextStart0(a3, d0.w)
	lea Def.TextEnd0(a3), a2
	move.l d3, 0(a2, d0.w)
advance
	addq.l #1, d6
	adda.l #plans.ROW_BYTES, a4
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #4, sp
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; bindHeaderPlan

; A0=scope,A1=bound type token,A2=lowercase name,D2=length.
; D0/CCR=zero on an exact leaf match. Other registers preserved.
matchTypeName	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l a2, d6
	move.l d2, d7
	movea.l a0, a3
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a1)
	bhi.w bad
	tst.b source.NameToken.Qualifier(a1)
	bne.w bad
	moveq #0, d0
	move.w source.NameToken.Id(a1), d0
	sub.w layout.State.Base(a3), d0
	bcs.w bad
	cmp.w layout.State.Count(a3), d0
	bhs.w bad
	lea layout.LEXICAL_STATE(a3), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	bne.w bad
	lea LexicalEntry, a2
	move.l records.Entry.Name(a2), d0
	moveq #0, d1
	move.w records.Entry.Length(a2), d1
	move.l d1, d3
	lea layout.LEXICAL_STATE(a3), a0
	lea LexicalName, a1
	jsr lexical.copyName
	bne.w bad
	lea LexicalName, a1
	moveq #0, d2
	moveq #0, d4
leaf
	cmp.l d3, d2
	bhs.w compare
	cmpi.b #'.', 0(a1, d2.w)
	bne.w next
	move.l d2, d4
	addq.l #1, d4
next
	addq.l #1, d2
	bra.w leaf
compare
	sub.l d4, d3
	cmp.l d7, d3
	bne.w bad
	adda.l d4, a1
	movea.l d6, a2
	move.l d7, d2
	subq.l #1, d2
character
	move.b (a1)+, d3
	ori.b #$20, d3
	cmp.b (a2)+, d3
	bne.w bad
	dbra d2, character
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; matchTypeName

; A0=definition,A1=scope,A4=invocation frame,A5=record,A6=state.
; D0=status; others preserved. Named calls share the explicit named transport.
bindCallPlan	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l State.ActivePlan(a6), d0
	beq.w bad
	movea.l d0, a3
	lea plans.HEADER_BYTES(a3), a3
	move.l plans.Row.Aux1(a3), d7
	tst.l Def.DataList(a0)
	bne.w namedBinding
	tst.l Def.BodyParameter(a0)
	bne.w namedBinding
	cmpi.l #PARAM_LIMIT, d7
	bhi.w bad
	tst.l d7
	beq.w positional
namedBinding
	bsr.w bindOrdinaryNamed
	bne.w done
	tst.l d1
	bne.w good
positional
	move.w d7, CallFrame.ArgCount(a4)
	clr.w CallFrame.ArgBytes(a4)
	clr.w TEXT_BYTES(a4)
	movea.l State.Plans(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	move.l plans.Row.SpellingStart(a3), d0
	move.l plans.Row.SpellingEnd(a3), d2
	sub.l d0, d2
	cmpi.l #251, d2
	bhi.w bad
	move.w d2, FULL_BYTES(a4)
	lea 0(a0, d0.l), a1
	lea FULL_TEXT(a4), a2
full
	tst.l d2
	beq.w arguments
	move.b (a1)+, (a2)+
	subq.l #1, d2
	bra.w full
arguments
	adda.l #plans.ROW_BYTES, a3
	moveq #0, d1
next
	cmp.l d7, d1
	bhs.w good
	cmpi.w #9, plans.Row.Kind(a3)
	bne.w bad
	move.l plans.Row.PackedStart(a3), d0
	lea 0(a5, d0.l), a1
	move.l plans.Row.PackedEnd(a3), d0
	lea 0(a5, d0.l), a0
	bsr.w appendArgument
	bne.w bad
	move.l plans.Row.SpellingStart(a3), d0
	move.l plans.Row.SpellingEnd(a3), d2
	sub.l d0, d2
	moveq #0, d3
	move.w TEXT_BYTES(a4), d3
	add.l d2, d3
	cmpi.l #TEXT_LIMIT, d3
	bhi.w bad
	movea.l State.Plans(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	lea 0(a0, d0.l), a0
	lea TEXT(a4), a1
	adda.w TEXT_BYTES(a4), a1
copyArgumentSpelling
	tst.l d2
	beq.w textDone
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bra.w copyArgumentSpelling
textDone
	move.w d3, TEXT_BYTES(a4)
	move.w d1, d0
	subq.w #1, d0
	add.w d0, d0
	lea TEXT_END0(a4), a0
	move.w d3, 0(a0, d0.w)
	adda.l #plans.ROW_BYTES, a3
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; bindCallPlan

	.bend  ; line

	.include "templates_data_lists.i"
	.include "templates_ident.i"
	.include "templates_named.i"
	.include "templates_named_call.i"
	.include "templates_bodies.i"
	.include "templates_locals.i"
	.include "templates_groups.i"
	.pub

CURSOR_NEXT = 2
; A0=state,D0=0 view / 1 seek / CURSOR_NEXT,D1=body offset for seek.
; D0/CCR=status,D1=current or next offset,D2=body end,D3=invocation depth.
; Other registers preserved. Only the currently returning invocation is seekable.
cursor	.block
	movem.l d4/a1-a2, -(sp)
	move.l d0, d4
	moveq #0, d3
	move.w State.Depth(a0), d3
	beq.w bad
	cmp.w State.RecordDepth(a0), d3
	bne.w bad
	move.l d3, d0
	subq.l #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a0), a1
	adda.l d0, a1
	bsr.w frameDefinition
	move.l Def.Last(a2), d2
	tst.l d4
	beq.w view
	cmpi.l #CURSOR_NEXT, d4
	beq.w nextOffset
	cmpi.l #1, d4
	bne.w bad
	cmp.l Def.First(a2), d1
	blo.w bad
	cmp.l d2, d1
	bhi.w bad
	move.l d1, CallFrame.Cursor(a1)
view
	move.l State.RecordOffset(a0), d1
	bra.w ready
nextOffset
	move.l CallFrame.Cursor(a1), d1
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d4/a1-a2
	tst.l d0
	rts
	.bend  ; cursor

; A0=state. D0=nonzero when the returning invocation does not contribute
; authored lines. The current frame supplies its normal spelling regardless.
listingSuppressed	.block
	move.l a1, -(sp)
	bsr.w listingFrame
	beq.w done
	moveq #0, d0
	move.w CallFrame.ListingSuppressed(a1), d0
done
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; listingSuppressed

; A0=state just after queuing a nested call after the authored cutoff.
; D0=1 when its caller contributes one authored call line, otherwise zero.
suppressListingCall	.block
	move.l a1, -(sp)
	moveq #0, d0
	cmpi.w #2, State.Depth(a0)
	blo.w done
	bsr.w listingFrame
	beq.w done
	move.w #1, CallFrame.ListingSuppressed(a1)
	moveq #0, d0
	tst.w CallFrame.ListingSuppressed-FRAME_BYTES(a1)
	bne.w done
	moveq #1, d0
done
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; suppressListingCall

	.priv
; A0=state. D0/CCR=zero if no frame; otherwise A1=active frame.
listingFrame	.block
	moveq #0, d0
	move.w State.Depth(a0), d0
	beq.w done
	subq.w #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a0), a1
	adda.l d0, a1
	moveq #1, d0
done
	rts
	.bend  ; listingFrame

	.pub
AUTHORED_STATE_BYTES = DEFS

; A0=state,A1=AUTHORED_STATE_BYTES disjoint snapshot. Protect suspended frames
; and suspend listing writes while borrowing the shared invocation traversal.
beginAuthored	.block
	movem.l d0/a0-a1, -(sp)
	exg a0, a1
	move.l #AUTHORED_STATE_BYTES, d0
	bsr.w savePreview
	move.w State.Depth(a1), State.Floor(a1)
	clr.l State.ListingBuffer(a1)
	clr.l State.ListingLine(a1)
	move.w #1, State.NeedLexical(a1)
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; beginAuthored

; Same arguments as beginAuthored. Restore all transient template state.
endAuthored	.block
	move.l d0, -(sp)
	move.l #AUTHORED_STATE_BYTES, d0
	bsr.w savePreview
	move.l (sp)+, d0
	rts
	.bend  ; endAuthored

CursorSnapshot	.struct
State	.res DEFS
Frame	.res FRAME_BYTES
Mode	.word ?
.endstruct
PREVIEW_BYTES = CursorSnapshot.Mode+2
PREVIEW_CAPTURE = 2

; Same inputs as preview; force lexical output and also return D3=authored
; line and D4=origin for the materialized row.
previewForCapture	.block
	moveq #PREVIEW_CAPTURE, d2
	bra.w preview
	.bend  ; previewForCapture
; A0=state,A1=disjoint output,A2=scope,D1=body offset,D2=force lexical recipes.
; D0/CCR=status,D1=next body offset,D2=lexical rows ready. Other registers preserved.
; Uses the existing substitution owner, restoring all invocation state.
preview	.block
	movem.l d3-d7/a0-a6, -(sp)
	suba.l #PREVIEW_BYTES, sp
	movea.l sp, a5
	movea.l a0, a6
	movea.l a1, a3
	movea.l a2, a4
	move.w d2, CursorSnapshot.Mode(a5)
	move.l d1, d7
	moveq #0, d0
	move.w State.Depth(a6), d0
	beq.w bad
	subq.l #1, d0
	move.l d0, d6
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a6), a2
	adda.l d0, a2
	movea.l a2, a1
	lea CursorSnapshot.Frame(a5), a0
	move.l #FRAME_BYTES, d0
	bsr.w savePreview
	movea.l a6, a1
	lea CursorSnapshot.State(a5), a0
	move.l #DEFS, d0
	bsr.w savePreview
	clr.l State.ListingBuffer(a6)
	tst.l d2
	beq.w seekBody
	clr.l State.ListingLine(a6)
	move.w #1, State.NeedLexical(a6)
seekBody
	move.l d7, CallFrame.Cursor(a2)
	move.w #CALL_BODY, CallFrame.CallPhase(a2)
	move.w d6, State.Floor(a6)
	movea.l a6, a0
	movea.l a3, a1
	movea.l a4, a2
	bsr.w next
	move.l d0, d5
	moveq #0, d2
	move.w State.LexicalReady(a6), d2
	cmpi.w #PREVIEW_CAPTURE, CursorSnapshot.Mode(a5)
	bne.w restoreFrame
	moveq #0, d0
	move.w State.AuthoredLine(a6), d0
	move.l d0, PREVIEW_BYTES(sp)  ; capture returns the saved D3/D4 positions
	move.l State.Origin(a6), PREVIEW_BYTES+4(sp)
restoreFrame
	move.l d6, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a6), a2
	adda.l d0, a2
	move.l CallFrame.Cursor(a2), d7
	movea.l a2, a0
	lea CursorSnapshot.Frame(a5), a1
	move.l #FRAME_BYTES, d0
	bsr.w savePreview
	movea.l a6, a0
	lea CursorSnapshot.State(a5), a1
	move.l #DEFS, d0
	bsr.w savePreview
	move.l d7, d1
	move.l d5, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.l #PREVIEW_BYTES, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; preview
	.priv
; A0=destination,A1=source,D0=bytes. Preserve pointers and other registers.
savePreview	.block
	movem.l a0-a1, -(sp)
words
	cmpi.l #4, d0
	blo.w tail
	move.l (a1)+, (a0)+
	subq.l #4, d0
	bra.w words
tail
	tst.l d0
	beq.w done
	move.b (a1)+, (a0)+
	subq.l #1, d0
	bra.w tail
done
	movem.l (sp)+, a0-a1
	rts
	.bend  ; savePreview
	.pub

	.priv
NextLocal	.struct
Scope	.long ?
Session	.long ?
Output	.long ?
Line	.long ?
Origin	.long ?
	.endstruct
NEXT_LOCAL_BYTES = NextLocal.Origin+4
	.pub

; A0=template state,A1=distinct 256-byte output,A2=scope state.
; D0/CCR=status;
; D1=expanded raw record length, zero when the queued call is exhausted.
; Ordinary source lines use the invocation line; explicit errors retain their
; authored body origin and line. Other registers preserved.
; NeedLexical selects optional recipes. LexicalReady and inherited label metadata
; describe only this successful record; next clears them even on exhaustion/error.
next	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	clr.l State.ListingSlice(a6)
	bsr.w clearLexicalRecord
	suba.w #NEXT_LOCAL_BYTES, sp
	move.l a6, NextLocal.Session(sp)
	move.l a2, NextLocal.Scope(sp)
	move.l a1, NextLocal.Output(sp)
	clr.l NextLocal.Line(sp)
	clr.l NextLocal.Origin(sp)
nextFrame
	moveq #0, d1
	movea.l NextLocal.Session(sp), a0
	move.w State.Depth(a0), d0
	cmp.w State.Floor(a0), d0
	bls.w noFrames
	subq.w #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a0), a6
	adda.l d0, a6
	movea.l a6, a1
	bsr.w frameDefinition
	movea.l a2, a4
	move.l CallFrame.Slice(a6), State.ListingSlice(a0)
	move.l Def.Origin(a4), State.Origin(a0)
	move.l Def.Syntax(a4), State.Syntax(a0)
	cmpi.w #KIND_MACRO, Def.Kind(a4)
	bne.w bodyRecord
	cmpi.w #CALL_OPEN, CallFrame.CallPhase(a6)
	beq.w macroOpen
	cmpi.w #CALL_CLOSE, CallFrame.CallPhase(a6)
	beq.w macroClose
	cmpi.w #CALL_DONE, CallFrame.CallPhase(a6)
	beq.w exhausted
bodyRecord
	movea.l NextLocal.Session(sp), a0
	bsr.w clearLexicalRecord
	moveq #0, d0
	move.l CallFrame.Cursor(a6), d0
	cmp.l Def.Last(a4), d0
	blo.w bodyAvailable
	tst.w CallFrame.Ident+fragments.Iterator.NameBytes(a6)
	bne.w bad
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	beq.w externalExhausted
	tst.w Def.Kind(a4)
	bne.w finishMacro
	tst.w CallFrame.IdentList(a6)
	bne.w externalExhausted
	cmp.l Def.First(a4), d0
	beq.w externalExhausted  ; an empty segment can still declare its call label
	bra.w exhausted
finishMacro
	move.w #CALL_CLOSE, CallFrame.CallPhase(a6)
	bra.w macroClose
bodyAvailable
	movea.l NextLocal.Session(sp), a3
	move.l Def.Origin(a4), NextLocal.Origin(sp)
	move.l d0, State.RecordOffset(a3)
	move.l d0, State.ListingKey(a3)
	move.w State.Depth(a3), State.RecordDepth(a3)
	movea.l BODY+memory.Block.Pointer(a3), a3
	adda.l d0, a3
	moveq #0, d5
	move.b (a3), d5
	addq.w #1, d5
	move.l d0, d2
	add.l d5, d2
	cmp.l Def.Last(a4), d2
	bhi.w bad
	move.l d0, d7
	movea.l a3, a0
	move.l d5, d0
	bsr.w validateBodyPlan
	bne.w bad
	move.w source.RecordHeader.Line(a3), NextLocal.Line+2(sp)
	move.l d7, d0
	move.l d2, CallFrame.Cursor(a6)
	tst.w CallFrame.IdentList(a6)
	beq.w checkLabel
	movea.l NextLocal.Session(sp), a0
	bsr.w identIteration
	bmi.w bad
	bne.w bodyRecord
	move.l d7, d0
checkLabel
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	bne.w substantive
	tst.w CallFrame.CallPhase(a6)  ; CALL_PENDING
	bne.w substantive
	tst.w CallFrame.CallLabelPresent(a6)
	beq.w substantive
	cmpi.w #source.RECORD_HEADER_BYTES, d5
	beq.w bodyRecord
substantive
	movea.l NextLocal.Session(sp), a0
	tst.l State.ListingBuffer(a0)
	beq.w bodyPlan
	move.l State.ListingBuffer(a0), State.ListingSource(a0)
	moveq #0, d0
	move.w source.RecordHeader.Line(a3), d0
	move.l d0, State.ListingLine(a0)
bodyPlan
	lea 0(a3, d5.w), a2
	clr.w SIDE_BYTES(a6)
	btst #LINE_PLAN_BIT, 1(a3)
	beq.w tokenBody
	cmpi.w #source.RECORD_HEADER_BYTES+source.PLAN_TOKEN_BYTES, d5
	blo.w bad
	tst.w CallFrame.Ident+fragments.Iterator.NameBytes(a6)
	bne.w requiredRecipe
	cmpi.b #TOKEN_OPTIONAL_LINE_PLAN, source.PlanToken.Kind-source.PLAN_TOKEN_BYTES(a2)
	bne.w requiredRecipe
	movea.l NextLocal.Session(sp), a0
	tst.w State.NeedLexical(a0)
	beq.w optionalListing
	cmpi.w #LEXICAL_FOR_STATEMENTS, State.NeedLexical(a0)
	bne.w requiredRecipe
	; Only ordinary macros and segments already support numeric replay
	; without statements. Statement captures and list iterators may
	; need lexical expansion even with a literal directive head.
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	beq.w requiredRecipe
	tst.l Def.DataList(a4)
	bne.w requiredRecipe
	tst.l Def.BodyParameter(a4)
	bne.w requiredRecipe
	; An optional numeric record with a fixed package dot head cannot
	; invoke a statement. Use the existing packed expansion, including
	; ordinary operand substitution. Dynamic heads still need the recipe.
	tst.l State.ListingLine(a0)
	bne.w requiredRecipe
	tst.w CallFrame.CallLabelPresent(a6)
	bne.w requiredRecipe
	cmpi.w #source.RECORD_HEADER_BYTES+abi.PRVM_PACKED_DOT_BYTES+source.PLAN_TOKEN_BYTES, d5
	blo.w requiredRecipe
	lea source.RECORD_HEADER_BYTES(a3), a1
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a1)
	bne.w requiredRecipe
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, 1(a1)
	bhi.w requiredRecipe
	tst.b 4(a1)
	bne.w requiredRecipe
	moveq #0, d0
	move.w 2(a1), d0
	movea.l NextLocal.Scope(sp), a1
	cmp.w layout.State.Base(a1), d0
	bhs.w requiredRecipe
	; A formal can replace even a package name. Query it in exactly
	; the same scope as emitRecord before taking the numeric path.
	move.l a6, -(sp)
	movea.l a0, a6
	movea.l a1, a0
	movea.l (sp), a1
	bsr.w hasFormal
	movea.l (sp)+, a6
	bne.w requiredRecipe
	movea.l NextLocal.Session(sp), a0
optionalListing
	tst.l State.ListingLine(a0)
	beq.w optionalRecipe
	move.l d7, d0
	bsr.w entryLabelPending
	bne.w requiredRecipe  ; the first line includes the caller's authored label
optionalRecipe
	move.l source.PlanToken.Handle-source.PLAN_TOKEN_BYTES(a2), d1
	bsr.w bodyDisplayName
	bne.w bad
	tst.l State.ListingLine(a0)
	beq.w optionalReady
	bsr.w renderListingBody
	bne.w bad
optionalReady
	suba.w #source.PLAN_TOKEN_BYTES, a2
	bra.w bodyTextReady
requiredRecipe
	movea.l NextLocal.Session(sp), a0
	move.l d7, d0
	bsr.w emitRecipe
	bne.w bad
	tst.l d1
	beq.w bodyRecord
	bra.w emitted
tokenBody
	tst.l State.ListingLine(a0)
	bne.w bad  ; listing replay retains a recipe for every template body row
	btst #5, 1(a3)
	beq.w bodyTextReady
	moveq #0, d0
	move.b -1(a2), d0
	cmpi.w #source.PLAN_TOKEN_BYTES, d0
	bne.w bad
	movea.l a2, a0
	suba.w d0, a0
	cmpa.l a3, a0
	bls.w bad
	cmpi.b #TOKEN_PLAN, source.PlanToken.Kind(a0)
	bne.w bad
	move.w d0, SIDE_BYTES(a6)
	movea.l a0, a2
	move.l source.PlanToken.Handle(a2), d1
	movea.l NextLocal.Session(sp), a0
	bsr.w bodyDisplayName
	bne.w bad
bodyTextReady
	movea.l NextLocal.Session(sp), a0
	movea.l NextLocal.Scope(sp), a1
	bsr.w emitRecord
	bne.w bad
emitted
	movea.l NextLocal.Session(sp), a0
	movea.l NextLocal.Output(sp), a1
	move.l NextLocal.Line(sp), d2
	move.l NextLocal.Origin(sp), d3
	move.w d2, State.AuthoredLine(a0)
	bsr.w retainErrorOrigin
	bra.w done
macroOpen
	movea.l NextLocal.Session(sp), a0
	move.l #-1, State.ListingKey(a0)
	movea.l NextLocal.Scope(sp), a1
	bsr.w emitOpen
	bne.w bad
	bra.w done
macroClose
	movea.l NextLocal.Session(sp), a0
	move.l #-2, State.ListingKey(a0)
	movea.l NextLocal.Scope(sp), a1
	bsr.w emitClose
	bne.w bad
	bra.w done
externalExhausted
	; Caller-scope templates have no envelopes. Preserve an entry label even
	; when their body contains no records, and emit it exactly once.
	tst.w CallFrame.CallPhase(a6)  ; CALL_PENDING
	bne.w exhausted
	move.w #CALL_DONE, CallFrame.CallPhase(a6)
	tst.w CallFrame.CallLabelPresent(a6)
	beq.w exhausted
	move.b #8, (a5)
	clr.b 1(a5)
	move.w CallFrame.CallLine(a6), 2(a5)
	move.l CallFrame.CallLabel(a6), 4(a5)
	movea.l NextLocal.Session(sp), a0
	bsr.w publishInheritedLabel
	tst.w Def.Kind(a4)
	beq.w emptyListing
	tst.l State.ListingBuffer(a0)
	beq.w emptyLabelReady
emptyListing
	move.l #LISTING_LABEL_ONLY_KEY, State.ListingKey(a0)
	move.l CallFrame.CallOrigin(a6), State.Origin(a0)
	move.l CallFrame.ListingLine(a6), State.ListingLine(a0)
	move.l State.DisplayName(a0), State.ListingSource(a0)
	move.l State.DisplayNameBytes(a0), State.ListingBytes(a0)
emptyLabelReady
	move.b #5, 8(a5)
	moveq #9, d1
	moveq #0, d0
	bra.w done
exhausted
	movea.l NextLocal.Session(sp), a0
	tst.l State.ListingBuffer(a0)
	beq.w popFrame
	move.l CallFrame.IndentStart(a6), State.Indents+memory.Block.Used(a0)
popFrame
	move.l CallFrame.CallSyntax(a6), State.Syntax(a0)
	move.l CallFrame.LocalBase(a6), State.Locals+memory.Block.Used(a0)
	subq.w #1, State.Depth(a0)
	bne.w nextFrame
noFrames
	movea.l NextLocal.Session(sp), a0
	clr.l State.ListingSlice(a0)
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
	movea.l NextLocal.Session(sp), a0
	bsr.w clearLexicalRecord
	clr.w State.Depth(a0)
	clr.l State.Locals+memory.Block.Used(a0)
	moveq #0, d1
done
	adda.w #NEXT_LOCAL_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; next

	.priv
; A0=session,A1=successful output,D1=bytes,D2=authored line,D3=origin.
; Only explicit source errors retain authored coordinates; ordinary expansion
; records keep their invocation coordinates. Registers preserved; CCR unspecified.
retainErrorOrigin	.block
	movem.l d0-d3/a0-a3, -(sp)
	cmpi.l #branches.Record.Operand, d1
	blo.w done
	movea.l State.Package(a0), a3
	move.l a3, d0
	beq.w done
	movea.l a1, a2
	adda.l d1, a2
	lea source.RECORD_HEADER_BYTES(a1), a1
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a1)
	beq.w head
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a1)
	bhi.w done
	addq.l #source.NAME_TOKEN_BYTES, a1
	cmpa.l a2, a1
	bhs.w done
	cmpi.b #abi.PRVM_TOKEN_KIND_COLON, (a1)
	bne.w head
	addq.l #1, a1
head
	move.l a2, d0
	sub.l a1, d0
	cmpi.l #1+source.NAME_TOKEN_BYTES, d0
	blo.w done
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a1)+
	bne.w done
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a1)
	bhi.w done
	tst.b source.NameToken.Qualifier(a1)
	bne.w done
	move.w source.NameToken.Id(a1), d0
	cmp.w package.Header.ErrorDirective(a3), d0
	beq.w retain
	cmp.w package.Header.WarningDirective(a3), d0
	bne.w done
retain
	; Recover the output base from the complete extent, independent of labels.
	suba.l d1, a2
	move.w d2, source.RecordHeader.Line(a2)
	move.l d3, State.Origin(a0)
done
	movem.l (sp)+, d0-d3/a0-a3
	rts
	.bend  ; retainErrorOrigin
	.pub
; A0=template state. D0/CCR=physical origin of this record's immediate
; invocation, or zero outside a live template. Other registers preserved.
callerOrigin	.block
	movem.l d1/a1, -(sp)
	moveq #0, d0
	moveq #0, d1
	move.w State.Depth(a0), d1
	cmp.w State.Floor(a0), d1
	bls.w done
	cmp.w State.RecordDepth(a0), d1
	bne.w done
	subq.w #1, d1
	mulu.w #FRAME_BYTES, d1
	lea FRAMES(a0), a1
	adda.l d1, a1
	move.l CallFrame.CallOrigin(a1), d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; callerOrigin

; A0=template state. D0/status, A1=current frame, D1=stable definition
; identity in separate internal/external namespaces. Other registers kept.
listingInvocation	.block
	movem.l d2/a2, -(sp)
	moveq #0, d0
	move.w State.Depth(a0), d0
	beq.w bad
	subq.l #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a0), a1
	adda.l d0, a1
	bsr.w frameDefinition
	moveq #0, d1
	move.w CallFrame.Definition(a1), d1
	bset #31, d1  ; distinct from every physical origin
	tst.w CallFrame.External(a1)
	beq.w internal
	bset #30, d1  ; private carriers have a separate definition index
	bra.w ready
internal
	cmpi.w #KIND_MACRO, Def.Kind(a2)
	beq.w ready
	cmpi.w #KIND_SEGMENT, Def.Kind(a2)
	bne.w bad
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a2
	tst.l d0
	rts
	.bend  ; listingInvocation

; A0=state,A2=visitor,A3=visitor context. Visit the immediate spelling of the
; already queued template, without forming or looking up a nested record.
; Visitor A0=context,A1=borrowed spelling,D0=bytes,D1=stable body key;
; D0/CCR=status with all other registers kept. This routine keeps all registers.
visitListingInvocation	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a2, a6
	bsr.w listingInvocation
	bne.w done
	movea.l a1, a4
	move.l State.ListingSource(a5), -(sp)
	move.l State.ListingBytes(a5), -(sp)
	move.l State.ListingLine(a5), -(sp)
	movea.l a5, a0
	movea.l a4, a1
	bsr.w frameDefinition
	move.l Def.First(a2), d6
	move.l Def.Last(a2), d7
	cmpi.w #KIND_MACRO, Def.Kind(a2)
	beq.w bodyReady
	cmp.l d7, d6
	bne.w bodyReady
	tst.w CallFrame.CallLabelPresent(a4)
	beq.w bodyReady
	lea CALL_NAME_TEXT(a4), a1
	move.l a1, State.ListingSource(a5)
	move.l CALL_NAME_BYTES(a4), State.ListingBytes(a5)
	moveq #LISTING_LABEL_ONLY_KEY, d5
	bsr.w visit
	bra.w restore
bodyReady
	movea.l a2, a4
	cmpi.w #KIND_MACRO, Def.Kind(a4)
	bne.w bodyRow
	moveq #-1, d5
	lea BlockWord, a1
	moveq #5, d0
	bsr.w boundary
	bne.w restore
bodyRow
	bsr.w visitListingBody
	bne.w restore
closer
	moveq #0, d0
	cmpi.w #KIND_MACRO, Def.Kind(a4)
	bne.w restore
	moveq #-2, d5
	lea EndblockWord, a1
	moveq #8, d0
	bsr.w boundary
	bra.w restore
bad
	moveq #1, d0
restore
	move.l (sp)+, State.ListingLine(a5)
	move.l (sp)+, State.ListingBytes(a5)
	move.l (sp)+, State.ListingSource(a5)
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
boundary
	move.l a6, -(sp)
	move.l a3, -(sp)
	moveq #0, d1
	move.w State.Depth(a5), d1
	subq.l #1, d1
	mulu.w #FRAME_BYTES, d1
	lea FRAMES(a5), a6
	adda.l d1, a6
	movea.l a5, a0
	bsr.w renderListingBoundary
	movea.l (sp)+, a3
	movea.l (sp)+, a6
visit
	bra.w visitListingRow
	.bend  ; visitListingInvocation

; As visitListingInvocation, for an exact range of the current body.
; D1=start,D2=exclusive end. No synthetic call boundaries are emitted.
visitListingExtent	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a2, a6
	move.l d1, d6
	move.l d2, d7
	bsr.w listingFrame
	beq.w bad
	bsr.w frameDefinition
	movea.l a2, a4
	cmp.l Def.First(a4), d6
	blo.w bad
	cmp.l Def.Last(a4), d7
	bhi.w bad
	move.l State.ListingSource(a5), -(sp)
	move.l State.ListingBytes(a5), -(sp)
	move.l State.ListingLine(a5), -(sp)
	bsr.w visitListingBody
	move.l (sp)+, State.ListingLine(a5)
	move.l (sp)+, State.ListingBytes(a5)
	move.l (sp)+, State.ListingSource(a5)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; visitListingExtent

	.priv
; A3=visitor context,A4=definition,A5=template state,A6=visitor.
; D6/D7=bounded body extent. D0/status; D1/D4-D6/A0-A2 scratch.
visitListingBody	.block
next
	cmp.l d7, d6
	beq.w good
	bhi.w bad
	movea.l BODY+memory.Block.Pointer(a5), a2
	adda.l d6, a2
	moveq #0, d4
	move.b (a2), d4
	addq.l #1, d4
	move.l d6, d0
	add.l d4, d0
	cmp.l d7, d0
	bhi.w bad
	btst #LINE_PLAN_BIT, source.RecordHeader.Flags(a2)
	beq.w bad
	cmpi.l #source.RECORD_HEADER_BYTES+source.PLAN_TOKEN_BYTES, d4
	blo.w bad
	lea -source.PLAN_TOKEN_BYTES(a2, d4.l), a2
	move.l source.PlanToken.Handle(a2), d1
	move.l d6, d5
	move.l a6, -(sp)
	move.l a4, -(sp)
	movea.l State.ParserContext(a5), a0
	movea.l a4, a2
	moveq #0, d0
	move.w State.Depth(a5), d0
	subq.l #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a5), a4
	adda.l d0, a4
	movea.l State.FragmentLine(a5), a6
	moveq #FRAGMENT_DISPLAY, d0
	jsr (a6)
	bne.w fragmentReady
	cmpi.w #KIND_MACRO, Def.Kind(a2)
	beq.w bodyRendered
	cmp.l Def.First(a2), d6
	bne.w bodyRendered
	tst.w CallFrame.CallLabelPresent(a4)
	beq.w bodyRendered
	movea.l State.ListingSource(a5), a1
	move.l State.ListingBytes(a5), d0
	jsr segmentSpelling
	move.l a1, State.ListingSource(a5)
	move.l d0, State.ListingBytes(a5)
bodyRendered
	moveq #0, d0
fragmentReady
	movea.l (sp)+, a4
	movea.l (sp)+, a6
	tst.l d0
	bne.w done
	bsr.w visitListingRow
	bne.w done
	add.l d4, d6
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; visitListingBody

visitListingRow	.block
	movea.l a3, a0
	movea.l State.ListingSource(a5), a1
	move.l State.ListingBytes(a5), d0
	move.l d5, d1
	jmp (a6)
	.bend  ; visitListingRow

EmitLocal	.struct
Scope	.long ?
Session	.long ?
.endstruct
EMIT_LOCAL_BYTES = EmitLocal.Session+4

; A0=session,A1=scope,A2=body end,A3=body record,A4=definition,A5=output,
; A6=invocation. D0/CCR=status,D1=expanded record bytes; clobbers D2-D7/A0-A5.
; Owns its scope/session stack pair. One bounded token loop retains caller/default
; origins, iterator and postfix precedence; no parent stack offsets are borrowed.
emitRecord	.block
	move.l a0, -(sp)
	move.l a1, -(sp)
	move.w #-1, CallFrame.TokenKind(a6)
	clr.w CallFrame.PostfixKey(a6)
	lea 256(a5), a1
	move.w (a3)+, (a5)+
	andi.b #$ff-LINE_PLAN_FLAG, -1(a5)
	move.w CallFrame.CallLine(a6), (a5)+
	addq.l #2, a3  ; source line is replaced by the invocation line
	movea.l EmitLocal.Session(sp), a0
	move.l State.RecordOffset(a0), d0
	bsr.w entryLabelPending
	beq.w tokens
	; The first body record cannot already declare an entry label.
	cmpa.l a2, a3
	beq.w attachLabel
	cmpi.b #1, (a3)
	bhi.w attachLabel
	lea 4(a3), a0
	cmpa.l a2, a0
	bhs.w bodyEntryCheck
	cmpi.b #5, (a0)
	beq.w bad
bodyEntryCheck
	btst #0, -3(a3)
	bne.w attachLabel
	cmpa.l a2, a0
	bhs.w bad
	cmpi.b #34, (a0)
	bne.w bad
attachLabel
	movea.l a5, a0
	addq.l #5, a0
	cmpa.l a1, a0
	bhi.w bad
	; The generated entry label starts in column one even when the body is indented.
	andi.b #$fe, -3(a5)
	move.l CallFrame.CallLabel(a6), (a5)+
	movea.l EmitLocal.Session(sp), a0
	bsr.w publishInheritedLabel
	move.b #5, (a5)+
	move.w #CALL_BODY, CallFrame.CallPhase(a6)
tokens
	cmpa.l a2, a3
	beq.w complete
	moveq #0, d0
	move.b (a3), d0
	move.w CallFrame.TokenKind(a6), CallFrame.PreviousToken(a6)
	move.w d0, CallFrame.TokenKind(a6)
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, d0
	beq.w tokenContextReady
	clr.w CallFrame.PostfixKey(a6)
tokenContextReady
	moveq #1, d4
	cmpi.b #1, d0
	bls.w name
	cmpi.b #2, d0
	beq.w number
	cmpi.b #source.TOKEN_WIDE_NUMBER, d0
	beq.w wideNumber
	cmpi.b #source.TOKEN_BINARY_BYTES, d0
	beq.w binaryToken
	cmpi.b #3, d0
	beq.w stringToken
	cmpi.b #source.COMPOSITE, d0
	beq.w compositeToken
	cmpi.b #source.TOKEN_AT, d0
	beq.w atParameter
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, d0
	bne.w copyToken
	; Retain original postfix context even when this key is a formal that
	; substitutes before a later, nonformal key in the same member chain.
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, CallFrame.PreviousToken(a6)
	beq.w postfixContext
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_BRACKET, CallFrame.PreviousToken(a6)
	beq.w postfixContext
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, CallFrame.PreviousToken(a6)
	bne.w dotContextReady
postfixContext
	move.w #1, CallFrame.PostfixKey(a6)
dotContextReady
	lea 2(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	; Copy the dot alone; the next iteration owns composite expansion.
	cmpi.b #source.COMPOSITE, 1(a3)
	beq.w copyToken
	cmpi.b #source.TOKEN_AT, 1(a3)
	beq.w allArguments
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_BRACE, 1(a3)
	beq.w bracedParameter
	moveq #5, d4
	moveq #5, d5
	lea 5(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	cmpi.b #1, 1(a3)
	bhi.w positionalParameter
	tst.b 4(a3)
	bne.w copyToken
	move.w 2(a3), d0
	moveq #0, d7
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	bne.w findParameter
	move.w Def.ParamCount(a4), d7
	subq.w #1, d7
findParameter
	tst.w d7
	bmi.w copyToken
	cmp.w Def.ParamCount(a4), d7
	bhs.w copyToken
	move.w d7, d6
	add.w d6, d6
	movem.l d1/a0, -(sp)
	move.w Def.Parameter(a4, d6.w), d1
	movea.l EmitLocal.Scope+8(sp), a0
	bsr.w parameterEqual
	movem.l (sp)+, d1/a0
	beq.w substituteParameter
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	bne.w findParameterForward
	subq.w #1, d7
	bra.w findParameter
findParameterForward
	addq.w #1, d7
	bra.w findParameter
positionalParameter
	cmpi.b #source.TOKEN_WIDE_NUMBER, 1(a3)
	beq.w widePositionalParameter
	cmpi.b #2, 1(a3)
	bne.w bad
	lea 6(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	moveq #6, d4
	moveq #6, d5
	move.l 2(a3), d7
	subq.l #1, d7
	cmpi.l #PARAM_LIMIT, d7
	bhs.w copyToken
	bra.w substituteParameter
bracedParameter
	lea 7(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	cmpi.b #1, 2(a3)
	bhi.w bad
	tst.b 5(a3)
	bne.w copyToken
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, 6(a3)
	bne.w bad
	moveq #7, d4
	moveq #7, d5
	move.w 3(a3), d0
	moveq #0, d7
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	bne.w findBracedParameter
	move.w Def.ParamCount(a4), d7
	subq.w #1, d7
findBracedParameter
	tst.w d7
	bmi.w copyToken
	cmp.w Def.ParamCount(a4), d7
	bhs.w copyToken
	move.w d7, d6
	add.w d6, d6
	movem.l d1/a0, -(sp)
	move.w Def.Parameter(a4, d6.w), d1
	movea.l EmitLocal.Scope+8(sp), a0
	bsr.w parameterEqual
	movem.l (sp)+, d1/a0
	beq.w substituteParameter
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	bne.w findBracedParameterForward
	subq.w #1, d7
	bra.w findBracedParameter
findBracedParameterForward
	addq.w #1, d7
	bra.w findBracedParameter
atParameter
	lea 2(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	cmpi.b #source.TOKEN_WIDE_NUMBER, 1(a3)
	beq.w widePositionalParameter
	moveq #6, d4
	moveq #6, d5
	lea 6(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	cmpi.b #2, 1(a3)
	bne.w copyToken
	move.l 2(a3), d7
	subq.l #1, d7
	cmpi.l #PARAM_LIMIT, d7
	bhs.w copyToken
	bra.w substituteParameter
widePositionalParameter
	moveq #source.WIDE_NUMBER_BYTES+1, d4
	move.w d4, d5
	lea source.WIDE_NUMBER_BYTES+1(a3), a0
	cmpa.l a2, a0
	bhi.w bad
	; Positional indices remain bounded scalars; preserve oversized tokens.
	tst.l source.WideNumberToken.High+1(a3)
	bne.w copyToken
	move.l source.WideNumberToken.Low+1(a3), d7
	subq.l #1, d7
	cmpi.l #PARAM_LIMIT, d7
	bhs.w copyToken
substituteParameter
	move.w CallFrame.TextOnly(a6), d0
	btst d7, d0
	bne.w bad
	move.l d7, d0
	addq.l #1, d0
	cmp.l Def.BodyParameter(a4), d0
	beq.w bodyArgument
	move.w d7, d0
	add.w d0, d0
	moveq #0, d6
	tst.w d0
	beq.w argumentStart
	subq.w #2, d0
	move.w CallFrame.ArgEnd0(a6, d0.w), d6
	addq.w #2, d0
argumentStart
	moveq #0, d4
	move.w CallFrame.ArgEnd0(a6, d0.w), d4
	sub.w d6, d4
	beq.w advanceArgument
	movea.l a5, a0
	adda.w d4, a0
	cmpa.l a1, a0
	bhi.w bad
	lea CallFrame.Argument(a6), a0
	adda.w d6, a0
	bsr.w substitutedDisplayName
	move.l a2, -(sp)
	movea.l EmitLocal.Scope+4(sp), a2
	bsr.w argumentTokens
	movea.l (sp)+, a2
	bne.w bad
	bra.w advanceArgument
bodyArgument
	; Named and positional typed formals share one local lexical reference.
	lea 1+source.NAME_TOKEN_BYTES(a5), a0
	cmpa.l a1, a0
	bhi.w bad
	add.w d7, d7
	move.b #abi.PRVM_TOKEN_KIND_DOT, (a5)+
	clr.b (a5)+
	move.w Def.Parameter(a4, d7.w), (a5)+
	clr.b (a5)+
advanceArgument
	adda.w d5, a3
	bra.w tokens
allArguments
	; Recreate only the supplied list. Defaults are absent from Rust's .@.
	tst.w CallFrame.TextOnly(a6)
	bne.w bad
	moveq #0, d7
	moveq #0, d6
allArgumentNext
	cmp.w CallFrame.ArgCount(a6), d7
	bhs.w allArgumentDone
	tst.w d7
	beq.w allArgumentFirst
	cmpa.l a1, a5
	bhs.w bad
	move.b #abi.PRVM_TOKEN_KIND_COMMA, (a5)+
allArgumentFirst
	move.w d7, d0
	add.w d0, d0
	moveq #0, d4
	move.w CallFrame.ArgEnd0(a6, d0.w), d4
	sub.w d6, d4
	movea.l a5, a0
	adda.w d4, a0
	cmpa.l a1, a0
	bhi.w bad
	lea CallFrame.Argument(a6), a0
	adda.w d6, a0
	tst.w d4
	beq.w allArgumentAdvance
	move.l a2, -(sp)
	movea.l EmitLocal.Scope+4(sp), a2
	bsr.w argumentTokens
	movea.l (sp)+, a2
	bne.w bad
allArgumentAdvance
	move.w d7, d0
	add.w d0, d0
	move.w CallFrame.ArgEnd0(a6, d0.w), d6
	addq.w #1, d7
	bra.w allArgumentNext
allArgumentDone
	addq.l #2, a3
	bra.w tokens
name
	moveq #4, d4
	bra.w copyToken
number
	moveq #source.NUMBER_BYTES, d4
	bra.w copyToken
wideNumber
	moveq #source.WIDE_NUMBER_BYTES, d4
	bra.w copyToken
binaryToken
	movem.l d1-d2/a0-a1, -(sp)
	movea.l a3, a0
	movea.l a2, a1
	jsr payloads.binary
	move.l d2, d4
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	bne.w bad
	bra.w copyToken

stringToken
	; Body strings require a raw line recipe, consumed by emitRecipe before
	; token emission. Reject only on expansion; unused bodies remain inert.
	tst.w SIDE_BYTES(a6)
	beq.w bad
	; Generated calls use their captured original-spelling recipe, not a
	; second substitution pass over an already decoded string token.
	moveq #0, d4
	move.b 1(a3), d4
	addq.w #2, d4
	bra.w copyToken
copyToken
	movea.l a3, a0
	adda.w d4, a0
	cmpa.l a2, a0
	bhi.w bad
	movea.l a5, a0
	adda.w d4, a0
	cmpa.l a1, a0
	bhi.w bad
	cmpi.b #1, (a3)
	bls.w rebindToken
	cmpi.b #7, (a3)
	bne.w copyBytes
	cmpi.w #1, d4
	beq.w copyBytes
	bra.w rebindToken
rebindToken
	; Body names predate iterator creation. Segments inherit the caller scope.
	; A macro gains its own iterators after entry, without capturing a caller's
	; equally named iterator or rebinding declaration heads.
	tst.w Def.Kind(a4)
	beq.w iterator
	cmpi.w #KIND_MACRO, Def.Kind(a4)
	bne.w ordinaryRebind
	tst.w CallFrame.PreviousToken(a6)
	bmi.w ordinaryRebind
	movea.l EmitLocal.Scope(sp), a0
	move.w layout.State.LoopDepth(a0), d0
	cmp.w CallFrame.LoopFloor(a6), d0
	bls.w ordinaryRebind
iterator
	cmpi.b #1, ValueToken.Kind(a3)
	bhi.w ordinaryRebind
	moveq #0, d0
	move.w ValueToken.Identity(a3), d0
	moveq #0, d1
	move.b ValueToken.Qualifier(a3), d1
	movea.l EmitLocal.Scope(sp), a0
	bsr.w replayIterator
	tst.l d0
	beq.w writeName
ordinaryRebind
	cmpi.b #7, (a3)
	bne.w rebindName
	cmpi.b #2, 1(a3)
	beq.w copyBytes
	cmpi.b #source.TOKEN_WIDE_NUMBER, 1(a3)
	beq.w copyBytes
	bra.w rebindDot
rebindName
	moveq #0, d0
	move.w 1(a3), d0
	moveq #0, d1
	move.b 3(a3), d1
	bra.w bindBodyName
rebindDot
	; Shared writer bindings already gave postfix keys their global identity.
	; Formal substitution above has priority, matching Rust's macro rules.
	tst.w CallFrame.PostfixKey(a6)
	bne.w copyBytes
	moveq #0, d0
	move.w 2(a3), d0
	moveq #0, d1
	move.b 4(a3), d1
bindBodyName
	movea.l EmitLocal.Scope(sp), a0
	jsr scopes.rebindLocal
	bne.w bad
	move.l a5, d0
	add.l d4, d0
	cmp.l a1, d0
	bhi.w bad
	cmpi.b #7, (a3)
	beq.w writeDot
writeName
	move.b (a3)+, (a5)+
	move.w d1, (a5)+
	addq.l #2, a3
	move.b (a3)+, (a5)+
	bra.w tokens
writeDot
	move.w (a3)+, (a5)+
	move.w d1, (a5)+
	addq.l #2, a3
	move.b (a3)+, (a5)+
	bra.w tokens
copyBytes
	move.b (a3)+, (a5)+
	subq.w #1, d4
	bne.w copyBytes
	bra.w tokens
compositeToken
	move.l a1, -(sp)  ; preserve output limit across the helper call
	move.l a4, -(sp)  ; preserve definition cursor
	movea.l EmitLocal.Session+8(sp), a0
	movea.l EmitLocal.Scope+8(sp), a1
	exg a2, a3  ; recipe start and bounded body-record end
	movea.l a6, a4  ; invocation frame
	movea.l 4(sp), a6  ; output limit
	jsr expandComposite
	movea.l a4, a6
	exg a2, a3
	movea.l (sp)+, a4
	movea.l (sp)+, a1
	tst.l d0
	bne.w bad
	adda.l d1, a3
	bra.w tokens
complete
	movea.l EmitLocal.Session(sp), a0
	bsr.w finishRecord
	bra.w returned
bad
	moveq #1, d0
	moveq #0, d1
returned
	adda.w #EMIT_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; emitRecord

; A0=session,A2=body end,A4=definition,A5=output,A6=invocation,D0=body offset.
; D0/CCR=status,D1=record bytes (zero for a consumed blank external recipe).
; Clobbers D2-D7/A0-A4. A zero length asks next to fetch the following body record.
; Lexical and inherited-label facets are published only for this emitted record.
emitRecipe	.block
	move.l a0, -(sp)
	move.l source.PlanToken.Handle-source.PLAN_TOKEN_BYTES(a2), d1
	bsr.w entryLabelPending
	movea.l (sp), a0
	move.l State.FragmentLine(a0), d0
	beq.w bad
	movea.l d0, a3
	moveq #FRAGMENT_LEXICAL, d0
	tst.w d2
	beq.w fragmentDispatch
	tst.l State.ListingLine(a0)
	beq.w fragmentDispatch
	moveq #FRAGMENT_LABELED, d0
	move.w #CALL_BODY, CallFrame.CallPhase(a6)
	clr.w d2  ; the tokenizer will see the prefixed label
fragmentDispatch
	movea.l State.ParserContext(a0), a0
	movea.l a5, a1
	movea.l a4, a2
	movea.l a6, a4
	jsr (a3)
	tst.l d0
	bne.w bad
	movea.l (sp), a0
	move.w #1, State.LexicalReady(a0)
	tst.w d2
	beq.w returned
	moveq #0, d3
	move.b (a5), d3
	addq.l #1, d3
	cmpi.l #source.RECORD_HEADER_BYTES, d3
	bne.w fragmentNotEmpty
	movea.l a2, a4  ; FragmentLine receives the definition in A2
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	bne.w fragmentEmptyLabel
	moveq #0, d1
	bra.w returned
fragmentEmptyLabel
	lea source.RECORD_HEADER_BYTES(a5), a3
	bra.w fragmentAttachLabel
fragmentNotEmpty
	cmpi.l #5, d3
	blo.w bad
	movea.l a5, a3
	adda.l d3, a3
	lea 4(a5), a0
	cmpa.l a3, a0
	bhs.w bad
	cmpi.b #1, (a0)
	bhi.w fragmentAttachLabel
	lea 4(a0), a1
	cmpa.l a3, a1
	bhs.w fragmentEntryCheck
	cmpi.b #5, (a1)
	beq.w bad
fragmentEntryCheck
	btst #0, 1(a5)
	bne.w fragmentAttachLabel
	cmpa.l a3, a1
	bhs.w bad
	cmpi.b #34, (a1)
	bne.w bad
fragmentAttachLabel
	move.l d3, d4
	addq.l #5, d4
	cmpi.l #256, d4
	bhi.w bad
	movea.l a3, a0
	lea 5(a3), a1
	move.l d3, d6
	subq.l #4, d6
	beq.w fragmentShifted
fragmentShift
	move.b -(a0), -(a1)
	subq.l #1, d6
	bne.w fragmentShift
fragmentShifted
	move.l CallFrame.CallLabel(a6), 4(a5)
	movea.l (sp), a0
	bsr.w publishInheritedLabel
	move.b #5, 8(a5)
	andi.b #$fe, 1(a5)
	subq.l #1, d4
	move.b d4, (a5)
	addq.l #1, d4
	move.l d4, d1
	move.w #CALL_BODY, CallFrame.CallPhase(a6)
	bra.w returned
bad
	moveq #1, d0
	moveq #0, d1
returned
	addq.l #4, sp
	tst.l d0
	rts
	.bend  ; emitRecipe

; A4=definition,A6=invocation,D0=body offset. D2/CCR=entry-label pending.
; A lexical loop opener is consumed. In such segments, track publication
; as for statements so the first emitted row inherits the label exactly once.
entryLabelPending	.block
	moveq #0, d2
	tst.w CallFrame.CallLabelPresent(a6)
	beq.w done
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	beq.w external
	tst.w Def.Kind(a4)
	bne.w done
	tst.w CallFrame.IdentList(a6)
	bne.w external
	cmp.l Def.First(a4), d0
	beq.w pending
	bra.w done
external
	tst.w CallFrame.CallPhase(a6)  ; CALL_PENDING
	bne.w done
pending
	moveq #1, d2
done
	tst.l d2
	rts
	.bend  ; entryLabelPending

; A0=session,A1=scope,A5=output,A6=invocation. D0/CCR=status,D1=record bytes;
; clobbers D2-D5/A0-A3. Emit the macro's lexical scope opener and caller label.
emitOpen	.block
	move.l a0, -(sp)
	move.l a1, -(sp)
	tst.w CallFrame.CallLabelPresent(a6)
	beq.w syntheticLabel
	move.l CallFrame.CallLabel(a6), d5
	bra.w openerDirective
syntheticLabel
	movea.l EmitLocal.Session(sp), a0
	addq.w #1, State.Serial(a0)
	beq.w bad
	move.w State.Serial(a0), d0
	lea 240(a5), a0
	move.b #1, (a0)+
	moveq #3, d2
syntheticNibble
	move.w d0, d3
	lsr.w #8, d3
	lsr.w #4, d3
	andi.w #15, d3
	addi.b #16, d3
	move.b d3, (a0)+
	lsl.w #4, d0
	dbra d2, syntheticNibble
	lea 240(a5), a0
	moveq #5, d0
	movea.l EmitLocal.Scope(sp), a1
	jsr scopes.bind
	bne.w bad
	moveq #0, d5
	move.w d1, d5
	lsl.l #8, d5
openerDirective
	lea BlockWord, a0
	moveq #5, d0
	movea.l EmitLocal.Scope(sp), a1
	jsr scopes.bind
	bne.w bad
	move.b #13, (a5)
	clr.b 1(a5)
	tst.w CallFrame.CallLabelPresent(a6)
	bne.w openerFlagsReady
	move.b #scopes.LEXICAL_BLOCK, 1(a5)
openerFlagsReady
	move.w CallFrame.CallLine(a6), 2(a5)
	move.l d5, 4(a5)
	move.b #5, 8(a5)
	move.b #7, 9(a5)
	clr.b 10(a5)
	move.w d1, 11(a5)
	clr.b 13(a5)
	tst.w CallFrame.CallLabelPresent(a6)
	beq.w openerLabelReady
	movea.l EmitLocal.Session(sp), a0
	bsr.w publishInheritedLabel
openerLabelReady
	movea.l EmitLocal.Session(sp), a0
	lea BlockWord, a1
	moveq #5, d0
	bsr.w renderListingBoundary
	move.w #CALL_BODY, CallFrame.CallPhase(a6)
	moveq #14, d1
	moveq #0, d0
	bra.w returned
bad
	moveq #1, d0
	moveq #0, d1
returned
	adda.w #EMIT_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; emitOpen

; Same inputs/results as emitOpen. Close the scope and advance invocation phase.
; Clobbers D2-D3/A0-A3.
emitClose	.block
	move.l a0, -(sp)
	move.l a1, -(sp)
	lea EndblockWord, a0
	moveq #8, d0
	movea.l EmitLocal.Scope(sp), a1
	jsr scopes.bind
	bne.w bad
	move.b #8, (a5)
	clr.b 1(a5)
	tst.w CallFrame.CallLabelPresent(a6)
	bne.w closerFlagsReady
	move.b #scopes.LEXICAL_BLOCK, 1(a5)
closerFlagsReady
	move.w CallFrame.CallLine(a6), 2(a5)
	move.b #7, 4(a5)
	clr.b 5(a5)
	move.w d1, 6(a5)
	clr.b 8(a5)
	movea.l EmitLocal.Session(sp), a0
	lea EndblockWord, a1
	moveq #8, d0
	bsr.w renderListingBoundary
	move.w #CALL_DONE, CallFrame.CallPhase(a6)
	moveq #9, d1
	moveq #0, d0
	bra.w returned
bad
	moveq #1, d0
	moveq #0, d1
returned
	adda.w #EMIT_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; emitClose

; Emit bounded actual/default argument tokens in the invocation scope,
; matching textual substitution. Qualified/package/encoding identities retain
; their existing rebinder policy. Caller preflights unchanged total byte length.
; A0=argument,D4=bytes,A5=destination,A2=scope. D0=status; A0/A5 advance and
; D4 becomes zero on success. Other registers preserved.
; @opforge-owner: opforge.assembler.language.templates
; @opforge-role: delegation
argumentTokens	.block
	movem.l d1-d3/d5-d7/a1-a4/a6, -(sp)
	movea.l a2, a6
next
	tst.w d4
	beq.w good
	moveq #0, d0
	move.b (a0), d0
	cmpi.b #1, d0
	bhi.w value
	cmpi.w #4, d4
	blo.w bad
	moveq #0, d0
	move.w 1(a0), d0
	moveq #0, d1
	move.b 3(a0), d1
	move.l a0, -(sp)
	movea.l a6, a0
	jsr scopes.rebindArgument
	movea.l (sp)+, a0
	bne.w bad
	move.b (a0)+, (a5)+
	move.w d1, (a5)+
	addq.l #2, a0
	move.b (a0)+, (a5)+
	subq.w #4, d4
	bra.w next
value
	moveq #1, d6
	cmpi.b #2, d0
	beq.w numberToken
	cmpi.b #source.TOKEN_WIDE_NUMBER, d0
	beq.w wideNumberToken
	cmpi.b #source.TOKEN_BINARY_BYTES, d0
	beq.w bytesToken
	cmpi.b #3, d0
	bne.w tokenReady
bytesToken
	cmpi.w #2, d4
	blo.w bad
	moveq #0, d6
	move.b 1(a0), d6
	addq.w #2, d6
	bra.w tokenReady
numberToken
	moveq #source.NUMBER_BYTES, d6
	bra.w tokenReady
wideNumberToken
	moveq #source.WIDE_NUMBER_BYTES, d6
tokenReady
	cmp.w d6, d4
	blo.w bad
	sub.w d6, d4
copyToken
	move.b (a0)+, (a5)+
	subq.w #1, d6
	bne.w copyToken
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/d5-d7/a1-a4/a6
	tst.l d0
	rts
	.bend  ; argumentTokens

; A0=session,A1=output limit,A2=body end,A4=definition,A5=output cursor,
; A6=invocation. D0/CCR=status,D1=record bytes; clobbers D2-D3/A0-A3.
; Finish the numeric record or clone its captured plan before generated parsing.
; Input output-limit and cursor belong to this expansion, not the public frame.
finishRecord	.block
	moveq #0, d2
	move.w SIDE_BYTES(a6), d2
	beq.w completeLength
	movea.l a2, a3
	move.l 1(a3), d1
	move.l d1, d3
	bsr.w copyCapturedCall
	bne.w bad
	move.l State.GeneratedPlan(a0), d0
	beq.w bad
	movea.l d0, a3
	movea.l a0, a2
	adda.l #HEADER_FRAME, a2
	moveq #0, d2
	move.b 1(a2), d2
	addq.l #2, a2
	lea -256(a1), a1
	move.l a5, d1
	sub.l a1, d1
	move.l d1, d0
	subq.w #1, d0
	move.b d0, (a1)
	andi.b #$df, 1(a1)
	move.l d2, d1
	movea.l State.ParserContext(a0), a0
	jsr (a3)
	bne.w bad
	moveq #0, d0
	rts
completeLength
	movea.l a1, a0
	suba.w #256, a0
	move.l a5, d1
	sub.l a0, d1
	move.l d1, d0
	subq.w #1, d0
	move.b d0, (a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; finishRecord

	.priv
; A1..A0 is one nonempty argument in the source record. Append its packed
; tokens and record its cumulative end offset. A4=frame,D1=current count.
; D0/CCR=status,D1 increments on success; clobbers D6/A1-A2.
appendArgument	.block
	move.l a0, d0
	sub.l a1, d0
	bne.w nonempty
	tst.w CallFrame.External(a4)
	beq.w argumentBad
nonempty
	cmpi.w #PARAM_LIMIT, d1
	bhs.w argumentBad
	moveq #0, d6
	move.w CallFrame.ArgBytes(a4), d6
	add.l d0, d6
	cmpi.l #ARG_LIMIT, d6
	bhi.w argumentBad
	lea CallFrame.Argument(a4), a2
	adda.w CallFrame.ArgBytes(a4), a2
	tst.l d0
	beq.w argumentStored
argumentCopy
	move.b (a1)+, (a2)+
	subq.l #1, d0
	bne.w argumentCopy
argumentStored
	move.w d6, CallFrame.ArgBytes(a4)
	move.w d1, d0
	add.w d0, d0
	move.w d6, CallFrame.ArgEnd0(a4, d0.w)
	addq.w #1, d1
	moveq #0, d0
	rts
argumentBad
	moveq #1, d0
	rts

	.bend  ; appendArgument

; A6=state,D4=next zero-based definition index. D0/CCR=status,A0=cleared Def.
; Other registers preserved. Reserve does not publish Count or index chains.
reserveDefinition	.block
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.reserveNext
	bne.w done
	lea DEFS(a6), a0
	bsr.w reserveRow
done
	rts
	.bend  ; reserveDefinition

; A0=private Def block,D4=next index. D0/status,A0=cleared row; others kept.
; The reserved row remains unpublished until its owner increments its count.
reserveRow	.block
	movem.l d1-d2/a1-a2, -(sp)
	movea.l a0, a2
	cmpi.w #65535, d4
	beq.w bad
	moveq #0, d0
	move.w d4, d0
	addq.l #1, d0
	mulu.w #DEF_BYTES, d0
	move.l d0, d2
	jsr memory.reserve
	bne.w bad
	move.l d2, memory.Block.Used(a2)
	moveq #0, d0
	move.w d4, d0
	mulu.w #DEF_BYTES, d0
	movea.l memory.Block.Pointer(a2), a0
	adda.l d0, a0
	movea.l a0, a1
	move.w #DEF_BYTES/4-1, d1
clear
	clr.l (a1)+
	dbra d1, clear
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d1-d2/a1-a2
	tst.l d0
	rts
	.bend  ; reserveRow

; A6=state,A0=unpublished Def,A1=scope,D4=index,D5=name,D2=kind,
; D3=declare facet flag. D0/CCR=status; other registers preserved.
; A successful publication appends exactly one Node and opens the new body.
publishDefinition	.block
	movem.l d1/a0-a2, -(sp)
	movea.l a0, a2
	tst.l d3
	beq.w declared
	subq.l #4, sp
	clr.b (sp)
	move.w d5, 1(sp)
	clr.b 3(sp)
	movea.l sp, a0
	jsr scopes.declareTemplate
	addq.l #4, sp
	bne.w bad
declared
	move.l State.Origin(a6), Def.Origin(a2)
	move.l State.Syntax(a6), Def.Syntax(a2)
	move.w d5, Def.Name(a2)
	move.l State.Used(a6), Def.First(a2)
	move.l State.Used(a6), Def.Last(a2)
	move.w d2, Def.Kind(a2)
	moveq #0, d0
	move.w d5, d0
	movea.l a1, a0
	jsr scopes.templateKey
	bne.w bad
	moveq #0, d0
	move.w d5, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.add
	bne.w bad
	addq.w #1, State.Count(a6)
	move.w State.Count(a6), State.Open(a6)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; publishDefinition

; A6=state,A5=record,D6=record bytes. D0/CCR=status; others preserved.
; Complete records share the relocatable BODY pool for every template kind.
storeBody	.block
	movem.l d1-d2/a0-a1, -(sp)
	movea.l a5, a0
	move.l d6, d0
	bsr.w validateBodyPlan
	bne.w bad
	move.l State.Used(a6), d2
	move.l d2, d0
	add.l d6, d0
	bcs.w bad
	move.l d0, d1
	lea BODY(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l BODY+memory.Block.Pointer(a6), a0
	adda.l d2, a0
	movea.l a5, a1
	move.l d6, d2
copy
	move.b (a1)+, (a0)+
	subq.l #1, d2
	bne.w copy
	move.l d1, State.Used(a6)
	move.l d1, BODY+memory.Block.Used(a6)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; storeBody

	; A0=state,A1=call frame. A2=descriptor; other registers preserved.
; Private carriers and indexed macro/segment definitions share the cursor engine.
frameDefinition	.block
	move.l d0, -(sp)
	moveq #0, d0
	move.w CallFrame.Definition(a1), d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a0), a2
	tst.w CallFrame.External(a1)
	beq.w selected
	movea.l EXTERNALS+memory.Block.Pointer(a0), a2
selected
	adda.l d0, a2
	move.l (sp)+, d0
	rts
	.bend  ; frameDefinition

; A6=state,D4=definition index,D5=call name,D2=external boolean.
; D0/CCR=status,A4=next frame,
; A0=Def,D5=formal count; others preserved. Does not publish invocation depth.
startCall	.block
	cmpi.l #-1, State.Invocation(a6)
	beq.w bad
	cmpi.w #DEPTH_LIMIT, State.Depth(a6)
	bhs.w bad
	moveq #0, d0
	move.w State.Depth(a6), d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a6), a4
	adda.l d0, a4
	clr.w CallFrame.IdentList(a4)
	clr.w CallFrame.Ident+fragments.Iterator.NameBytes(a4)
	move.w d4, CallFrame.Definition(a4)
	move.w d2, CallFrame.External(a4)
	move.w d5, CallFrame.CallName(a4)
	move.l State.CallLabel(a6), CallFrame.CallLabel(a4)
	move.w State.CallLabelPresent(a6), CallFrame.CallLabelPresent(a4)
	clr.l CallFrame.ListingLine(a4)
	clr.w CallFrame.ListingSuppressed(a4)
	clr.l CallFrame.Slice(a4)
	bsr.w frameCallName
	movem.l a1-a2, -(sp)
	movea.l a6, a0
	movea.l a4, a1
	bsr.w frameDefinition
	movea.l a2, a0
	movem.l (sp)+, a1-a2
	move.w Def.ParamCount(a0), d5
	clr.w CallFrame.ArgBytes(a4)
	clr.w CallFrame.ArgCount(a4)
	clr.w CallFrame.TextOnly(a4)
	clr.l CallFrame.BodyHandle(a4)
	move.l State.Locals+memory.Block.Used(a6), CallFrame.LocalBase(a4)
	clr.w TEXT_PAREN(a4)
	clr.w TEXT_BYTES(a4)
	clr.w FULL_BYTES(a4)
	movem.l d1/a1, -(sp)
	lea CallFrame.ArgEnd0(a4), a1
	moveq #PARAM_LIMIT-1, d1
clearPacked
	clr.w (a1)+
	dbra d1, clearPacked
	lea TEXT_END0(a4), a1
	moveq #PARAM_LIMIT-1, d1
clearText
	clr.w (a1)+
	dbra d1, clearText
	movem.l (sp)+, d1/a1
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_BAD, d0
	rts
	.bend  ; startCall

; A6=state,A4=bound frame,A0=Def,D1=call line. No failure; other registers
; preserved. CCR unspecified. Only macros receive lexical scope envelopes.
queueCall	.block
	move.l Def.First(a0), CallFrame.Cursor(a4)
	clr.w CallFrame.CallPhase(a4)  ; CALL_PENDING
	cmpi.w #KIND_MACRO, Def.Kind(a0)
	bne.w queued
	move.w #CALL_OPEN, CallFrame.CallPhase(a4)
queued
	move.w d1, CallFrame.CallLine(a4)
	move.l State.Origin(a6), CallFrame.CallOrigin(a4)
	move.l State.Syntax(a6), CallFrame.CallSyntax(a4)
	addq.l #1, State.Invocation(a6)
	move.l State.Invocation(a6), CallFrame.Invocation(a4)
	addq.w #1, State.Depth(a6)
	rts
	.bend  ; queueCall

; A0=index state,D0=exact name. D1=internal definition cursor or zero.
; Other registers preserved; CCR reflects D1. Only internal Def rows are indexed.
findInternal	.block
	jmp index.find
	.bend  ; findInternal

; A0=scope,D0=unqualified body name,D1=header formal. CCR=equal/missing;
; all registers preserved. Field keys may bind globally while header formals
; bind lexically; template substitution owns their preparation-time leaf match.
parameterEqual	.block
	cmp.w d1, d0
	beq.w done
	move.l d0, -(sp)
	jsr scopes.templateLeafEqual
	movem.l (sp)+, d0
done
	rts
	.bend  ; parameterEqual

; A0=session,A4=definition,A6=invocation,D1=captured handle.
; D0/CCR=status; preserves other registers. Scratch frame lives on the stack.
copyCapturedCall	.block
	movem.l d1-d3/a0-a3, -(sp)
	suba.w #fragments.FRAME_BYTES, sp
	movea.l sp, a3
	move.l State.Plans(a0), fragments.Frame.Arena(a3)
	move.l d1, fragments.Frame.Plan(a3)
	move.l Def.HeaderPlan(a4), fragments.Frame.Header(a3)
	moveq #0, d2
	move.w Def.ParamCount(a4), d2
	move.l d2, fragments.Frame.FormalCount(a3)
	lea TEXT(a6), a1
	move.l a1, fragments.Frame.Text(a3)
	lea CallFrame.Ident(a6), a1
	move.l a1, fragments.Frame.Iterator(a3)
	lea TEXT_END0(a6), a1
	move.l a1, fragments.Frame.TextEnds(a3)
	moveq #0, d2
	move.w TEXT_BYTES(a6), d2
	move.l d2, fragments.Frame.TextBytes(a3)
	lea FULL_TEXT(a6), a1
	move.l a1, fragments.Frame.Full(a3)
	moveq #0, d2
	move.w FULL_BYTES(a6), d2
	move.l d2, fragments.Frame.FullBytes(a3)
	move.l CallFrame.Invocation(a6), fragments.Frame.Invocation(a3)
	movea.l a0, a2
	adda.l #HEADER_FRAME, a2
	move.b #TEXT_SCRATCH, (a2)
	lea 2(a2), a1
	move.l a1, fragments.Frame.Output(a3)
	move.l #252, fragments.Frame.Capacity(a3)
	movea.l a3, a0
	cmpi.w #KIND_EXTERNAL, Def.Kind(a4)
	beq.w lastNamed
	jsr fragments.run
	bra.w bound
lastNamed
	jsr fragments.runLastNamed
bound
	bne.w done
	move.l fragments.Frame.Used(a3), d2
	move.b d2, 1(a2)
	move.l d2, d3
	addq.w #3, d3
	move.b d3, 2(a2, d2.l)
	moveq #0, d0
done
	adda.w #fragments.FRAME_BYTES, sp
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; copyCapturedCall

; Expand a composite recipe from an invocation frame. A0=session,A1=scope,
; A2=recipe,A3=record end,A4=call frame,A5=output,A6=output end.
; D0/CCR=status,D1=consumed bytes,A5 advances; other registers preserved.
expandComposite	.block
	movem.l d2-d7/a0-a4/a6, -(sp)
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #4, d0
	blo.w bad
	moveq #0, d1
	move.b 1(a2), d1
	addq.l #2, d1
	cmp.l d1, d0
	blo.w bad
	move.l d1, -(sp)
	move.l a2, d7
	add.l d1, d7
	bcs.w badLocal
	moveq #0, d5
	move.b 2(a2), d5
	moveq #0, d6
	move.b 3(a2), d6
	lea 4(a2), a2
	adda.l #COMPOSITE_TEXT, a0
	movea.l a0, a3
	moveq #0, d4
fragment
	tst.w d6
	beq.w fragmentsDone
	move.l a2, d0
	cmp.l d7, d0
	bhs.w badLocal
	moveq #0, d2
	move.b (a2)+, d2
	tst.w d2
	beq.w literalFragment
	cmpi.w #9, d2
	bhi.w badLocal
	bra.w positionalFragment
literalFragment
	move.l a2, d0
	cmp.l d7, d0
	bhs.w badLocal
	moveq #0, d3
	move.b (a2)+, d3
	move.l a2, d0
	add.l d3, d0
	bcs.w badLocal
	cmp.l d7, d0
	bhi.w badLocal
	move.l d4, d0
	add.l d3, d0
	cmpi.l #255, d0
	bhi.w badLocal
	move.l d0, d4
	tst.w d3
	beq.w nextFragment
copyLiteralFragment
	move.b (a2)+, (a0)+
	subq.w #1, d3
	bne.w copyLiteralFragment
	bra.w nextFragment
positionalFragment
	subq.w #1, d2
	move.w d2, d3
	add.w d3, d3
	moveq #0, d0
	move.l a0, -(sp)
	lea TEXT_END0(a4), a0
	move.w 0(a0, d3.w), d0
	tst.w d3
	beq.w firstArgument
	subq.w #2, d3
	moveq #0, d1
	move.w 0(a0, d3.w), d1
	sub.l d1, d0
	bra.w argumentLength
firstArgument
	moveq #0, d1
argumentLength
	movea.l (sp)+, a0
	tst.l d0
	beq.w badLocal
	move.l d0, d3
	move.l d4, d0
	add.l d3, d0
	cmpi.l #255, d0
	bhi.w badLocal
	move.l d0, d4
	move.l a2, -(sp)
	lea TEXT(a4), a2
	adda.l d1, a2
copyArgumentText
	move.b (a2)+, (a0)+
	subq.w #1, d3
	bne.w copyArgumentText
	movea.l (sp)+, a2
nextFragment
	subq.w #1, d6
	bra.w fragment
fragmentsDone
	move.l a2, d0
	cmp.l d7, d0
	bne.w badLocal
	tst.w d4
	beq.w badLocal
	cmpi.w #3, d5
	beq.w stringResult
	cmpi.w #1, d5
	bhi.w badLocal
	move.l a6, d0
	sub.l a5, d0
	cmpi.l #4, d0
	blo.w badLocal
	movea.l a3, a0
	move.l d4, d0
	jsr scopes.bind
	bne.w badLocal
	move.b #0, (a5)+
	move.w d1, d0
	lsr.w #8, d0
	move.b d0, (a5)+
	move.b d1, (a5)+
	move.b d2, (a5)+
	bra.w success
stringResult
	cmpi.w #250, d4
	bhi.w badLocal
	move.l a6, d0
	sub.l a5, d0
	move.l d4, d1
	addq.l #2, d1
	cmp.l d1, d0
	blo.w badLocal
	move.b #3, (a5)+
	move.b d4, (a5)+
	movea.l a3, a0
stringResultCopy
	move.b (a0)+, (a5)+
	subq.w #1, d4
	bne.w stringResultCopy
success
	moveq #0, d0
	bra.w doneLocal
badLocal
	moveq #1, d0
doneLocal
	move.l (sp)+, d1
done
	movem.l (sp)+, d2-d7/a0-a4/a6
	tst.l d0
	rts
bad
	moveq #1, d0
	moveq #0, d1
	bra.w done
	.bend  ; expandComposite
BlockWord
	.byte "block"
EndblockWord
	.byte "endblock"
	.align 2  ; the next module shares this instruction section
; A0=scope,D0=source identity,D1=qualifier. Resolve only active bare iterators.
; D0/CCR=0 matched,1 absent; D1=temporary identity on match. Others preserved.
; Definition-scope values and dot-prefixed syntax keep their existing binding.
replayIterator	.block
	movem.l d2-d4/a0-a3, -(sp)
	tst.l d1
	bne.w absent
	movea.l a0, a1
	tst.w layout.State.LoopDepth(a1)
	beq.w absent
	sub.w layout.State.Base(a1), d0
	bcs.w absent
	cmp.w layout.State.Count(a1), d0
	bhs.w absent
	move.l a1, -(sp)
	movem.l a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a1), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	movem.l (sp)+, a0-a1
	lea LexicalEntry, a2
	movea.l (sp)+, a1
	bne.w absent
	moveq #0, d2
	move.w records.Entry.Leaf(a2), d2
	moveq #0, d0
	move.w records.Entry.Length(a2), d0
	sub.l d2, d0
	beq.w absent
	movem.l d0-d1/a1, -(sp)
	moveq #0, d1
	move.w records.Entry.Length(a2), d1
	move.l records.Entry.Name(a2), d0
	lea layout.LEXICAL_STATE(a1), a0
	lea LexicalName, a1
	jsr lexical.copyName
	lea LexicalName, a0
	adda.l d2, a0
	movem.l (sp)+, d0-d1/a1
	bne.w absent
	jsr scopes.probeIterator
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a0-a3
	tst.l d0
	rts
	.bend  ; replayIterator
	.endsection
	.section data, kind=data
ListName	.byte "list"
DataNames	.byte "bytewordlongexpr"
IdentName	.byte "ident"
InstructionName	.byte "instruction"
LocalNameExpected	.byte "Expected a local name without a leading dot", 0
LocalInitializerExpected	.byte ".let requires an initializer", 0
LocalSyntax	.byte "Expected a structured local declaration or assignment", 0
LocalValueExpected	.byte "Expected a captured instruction list or node", 0
LocalDuplicate	.byte ".let name is already bound in this scope", 0
LocalUndeclared	.byte ".assign requires a declared structured macro local", 0
LocalImmutable	.byte "Cannot assign to an immutable structured macro local", 0
LocalDeferred	.byte "Structured macro locals require a selected source branch", 0
LocalUnset	.byte "Structured macro local is unset", 0
LocalMissingEndguard	.byte "Missing .endguard for .guardlet", 0
LocalIssetSyntax	.byte "Expected .isset(name)", 0
	.endsection
	.section bss, kind=bss
; Accessor scratch is consumed before any callback; no Entry view escapes.
LexicalEntry	.res byte, records.ENTRY_BYTES
LexicalName	.res byte, records.NAME_BYTES
	.endsection
	.endmodule
