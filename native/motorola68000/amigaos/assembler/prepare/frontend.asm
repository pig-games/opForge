; Streaming line tokenization and numeric lowering. Scratch is caller-owned and
; bounded; no source text enters packed records.
; @opforge-owner: opforge.assembler.prepare.frontend
	.module opforge.assembler.prepare.frontend
	.use opforge.assembler.prepare.output_metadata as outputMetadata
	.use opforge.assembler.prepare.state_directives as stateOptions
	.use opforge.assembler.layout.state as packageState
	.use opforge.assembler.prepare.name_observations as nameObservations
	.use opforge.assembler.prepare.name_source as nameSource
	.use opforge.assembler.prepare.syntax_view as syntaxView
	.use opforge.assembler.prepare.sections as sections
	.cpu 68020
	.use opforge.assembler.symbols.lexical_store as lexical
	.include "../../debug/memory_telemetry.i"
	.include "../../debug/capture_telemetry.i"
	.use opforge.packages.format as package
	.use opforge.packages.source_import as profileImport
	.use opforge.packages.source_translation as translation
	.use opforge.packages.names as names
	.use opforge.assembler.source.records as writer
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.source.occurrences as occurrences
	.use opforge.assembler.symbols.members as members
	.use opforge.assembler.prepare.member_syntax as memberSyntax
	.use opforge.assembler.prepare.prepare as prepare
	.use opforge.assembler.prepare.operand_surface as operand_surface
	.use opforge.assembler.prepare.operand_binding as operand_binding
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.prepare.data as data_prepare
	.use opforge.assembler.prepare.metadata as metadata
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.binding_records as binding_records
	.use opforge.assembler.language.structs as structs
	.use opforge.assembler.language.conditionals as conditionals
	.use opforge.assembler.source.defines as defines
	.use opforge.assembler.language.templates as templates
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.source.paths as paths
	.use opforge.assembler.language.macro_plans as macro_plans
	.use opforge.assembler.language.statement_heads as statement_heads
	.use opforge.assembler.language.statement_session as statement_session
	.use opforge.assembler.language.statement_execution as statement_execution
	.use opforge.assembler.language.statements as statements
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.symbols.preparation_values as preparationValues
	.use opforge.assembler.layout.block_index as blocks
	.use opforge.assembler.modules.bindings as modules
	.use opforge.platform.memory as memory
	.use opforge.vm.tkvm.runtime as tokenizer
	.use opforge.vm.tkvm.abi as tokens
	.use opforge.vm.tkvm.fragments as fragment_tokenizer
	.use opforge.assembler.language.macro_fragments as fragment_binding
	.use opforge.vm.tkvm.control as control
	.use opforge.assembler.prepare.tokenizer_capsule as tokenizer_capsule
	.use opforge.vm.prvm.macro_runtime as macro_runtime
	.use opforge.vm.prvm.macro_fragments as fragments
	.use opforge.vm.prvm.packed_file as file_parser
	.use opforge.assembler.language.declaration as declaration
	.use opforge.vm.prvm.packed_declaration as declaration_parser
	.use opforge.vm.prvm.packed_loop as loop_parser
	.use opforge.vm.prvm.runtime as parser_runtime
	.use opforge.vm.prvm.abi as parser_abi
	.use opforge.assembler.language.text_names as textNames
	.use opforge.vm.prvm.packed_text as text
	.include "../../debug/hotspot_telemetry.i"
	.pub
OCCURRENCE_NAME_BYTES = 255
OCCURRENCE_LIMIT = 2
Projection	.struct
Source	.long ?
Id	.word ?
Length	.word ?
Role	.byte ?
Visibility	.byte ?
Flags	.word ?
	.endstruct
PROJECTION_BYTES = Projection.Flags+2
DIAGNOSTIC_SPELLING_BYTES = 64
Frame	.struct
; Group longword inputs/state before word flags to retain aligned field access.
Package	.long ?  ; active validated immutable full BS54 capsule
SwitchPackage	.long ?  ; optional A0=current package,D0=CPU name ID -> D0/CCR=status,A1=next package
; SwitchPackage preserves all other registers and returns a validated immutable capsule.
Source	.long ?
SourceBytes	.long ?
Output	.long ?
Capacity	.long ?
Used	.long ?
NameCount	.long ?
Scratch	.long ?
FileInclude	.long ?  ; optional preparation callback, A0=Frame,A1=PRVM file plan
Origin	.long ?  ; opaque application source identity for file callbacks
FileOrigin	.long ?  ; selected file operand base; defaults to Origin
FileSearch	.long ?  ; selected file-operand search policy
AssetSearch	.long ?  ; optional per-origin search authorization callback
Metadata	.long ?  ; optional metadata.Config, retained outside execution records
SourceControl	.long ?  ; optional normalized active-record source-control callback
SourceCursor	.long ?  ; caller-owned captured cursor view/seek callback
SourcePeek	.long ?  ; transient capture view callback, D0=preview mode
ListingInvocation	.long ?  ; optional replay callback, A0=Frame,D0=nested
CaptureMode	.long ?  ; CAPTURE_* candidate retention policy
PreserveSource	.long ?  ; optional listing spelling, independent of grammar capture
LexerStatus	.long ?  ; failed physical-line TKVM status, otherwise zero
LexerOffset	.long ?  ; zero-based physical source offset for that failure
SourceContext	.long ?  ; borrowed source.replay.State, transient callbacks only
SourceControlContext	.long ?  ; borrowed source.control.State; independent traversal owner
PackageChanged	.word ?  ; optional template recipes rebind after a CPU switch
RootFile	.word ?  ; current source belongs to the entry file (includes inherit it)
SourcePending	.word ?  ; selected source request awaits caller cursor ownership
SourceOwned	.word ?  ; current cursor was acquired by an active source include
ExpansionFloor	.word ?  ; protect suspended parent template frames
SourceIteration	.word ?  ; selected preparation iteration flattens runtime controls
AsciiName	.word ?  ; global source-origin encoding identity
PetsciiName	.word ?
MetadataScope	.word ?  ; zero lets sequential replay discover the scope
EnableOccurrences	.word ?  ; retained map provenance requested by sink owner
OccurrenceCount	.word ?
OccurrenceRole	.word ?
OccurrenceVisibility	.word ?
OccurrenceScope	.word ?
OccurrenceNamedHead	.word ?
Occurrences	.res OCCURRENCE_LIMIT*PROJECTION_BYTES
OccurrenceNames	.res OCCURRENCE_LIMIT*OCCURRENCE_NAME_BYTES
StructName	.res OCCURRENCE_NAME_BYTES+1
StructNameBytes	.word ?
StructVisibility	.word ?
OmitListingRow	.word ?  ; this replayed line belongs to a captured template definition
HiddenListingRow	.long ?  ; zero displays, positive credits hidden input, negative hides only
ListingIncludeExtent	.word ?  ; selected authored loop contains a source include
ListingAuthoredTail	.word ?  ; borrowed from the current module's listing replay
ListingCallCredits	.long ?  ; authored nested call rows awaiting publication
WarningAnchors	.word ?  ; count in the frontend warning observation buffer
AdditiveRoles	.word ?  ; bound operand proof for the current record
UpdateRoles	.word ?
DiagnosticTemplate	.word ?  ; one-based package template offset, zero when absent
DiagnosticLength	.word ?
DiagnosticSpelling	.res DIAGNOSTIC_SPELLING_BYTES
DeferredCpu	.word ?  ; a retained conditional may switch packages during layout
ResolveLibrary	.long ?
VisitLibraryNamespace	.long ?
CaptureBody	.long ?  ; optional front/actual/kind -> replay-owned handle
PendingSplice	.long ?  ; selected splice waits for cursor/scope suspension
PendingLocal	.long ?  ; queued private capture-slot write before this record
PendingLocalValue	.long ?
PendingLocalCheck	.word ?
PendingLocalLine	.word ?  ; authored initializer line
PendingStructuredSplice	.long ?  ; private slot and candidate cursor
PendingStructuredChoices	.long ?
PendingTextReadCount	.word ?
PendingTextReadLine	.word ?
PendingTextReads	.res 32*2  ; base slots referenced by this authored row
GeneratedGroupRecipes	.word ?  ; this open definition can generate a grouped actual
GeneratedGroupReserved	.word ?
PreparationDiagnostic	.long ?  ; text retained through preparation failure
PreparationDiagnosticLine	.long ?  ; authored source line for that diagnostic
PreparationDiagnosticOrigin	.long ?  ; authored application source identity
QueryBody	.long ?  ; optional source replay count/node/property query
PreparationTextBytes	.long ?  ; -1 for static NUL text, otherwise exact bytes
PreparationText	.res writer.MAX_LINE  ; owned literal for a selected .error
	.endstruct
	.pub
METADATA_FOREIGN = -1
METADATA_ROOT = 1
FRAME_BYTES = (Frame.PreparationText+writer.MAX_LINE+3)&$fffffffc
STRUCTURED_CHECK_UNSET = templates.LAYOUT_CHECK_UNSET
STRUCTURED_CHECK_SLOT = templates.LAYOUT_CHECK_SLOT
BODY_COUNT = 0
BODY_NODE = 1
BODY_MNEMONIC = 2
BODY_TEXT = 3
CAPTURE_ORDINARY = 0
CAPTURE_BODY = 1
CAPTURE_INACTIVE = 2
PREP_DECLARATION = 1
PREP_CONDITIONAL = 2
PREP_CONFIGURATION = 3
PREP_OPERAND_ROLES = 4
PREP_SCOPE = 5
PREP_FILE = 6
PREP_DATA = 7
PREP_EXPRESSION = 8
PREP_WRITER = 9
PREP_TEMPLATE = 10
PREP_FRAGMENT_BIND = 11
PREP_FRAGMENT_SUFFIX = 12
PREP_FRAGMENT_APPEND = 13
PREP_STATEMENT_STORE = 14
PREP_STATEMENT_CALL = 15
; Last attempted preparation boundary, observed only by the existing gated
; failure/progress macros. It has no release storage or runtime updates.
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_PREPARATION_PROGRESS
	.section bss, kind=bss
PreparationStage	.res long, 1
; Two diagnostic-only pointers followed by the bounded raw writer prefix.
PreparationInput	.res byte, PREPARATION_POSITION_BYTES
; Scalars only: retain owner-boundary evidence after capture/stack cleanup.
CapturedPlanRole	.res long, 1
CapturedPlanLineStatus	.res long, 1
CapturedPlanLineHandle	.res long, 1
CapturedPlanBytes	.res long, 1
CapturedPlanUsedBefore	.res long, 1
CapturedPlanBindStatus	.res long, 1
CapturedPlanBoundHandle	.res long, 1
CapturedPlanUsedAfter	.res long, 1
CapturedPlanSelectedHandle	.res long, 1
	.endsection
.endif
.endif
.endif
	.pub
	.priv
HEADER_BYTES = package.HEADER_BYTES
PROGRAM = 0
PROGRAM_BYTES = 4
PACKAGE_BASE = 8
DICTIONARY_COUNT = 12
LINE_NUMBER = DICTIONARY_COUNT+4
DICTIONARY_CAPACITY = LINE_NUMBER+4
CAPTURE_RECORD = DICTIONARY_CAPACITY+4
BOUND_FLAGS = CAPTURE_RECORD+4; scalar flags survive releasing the capture borrow
PROFILE_NAMES = BOUND_FLAGS+4
PROFILE_SEARCH = PROFILE_NAMES+memory.Block.Used+4
PROFILE_LINE = PROFILE_SEARCH+memory.Block.Used+4
PROFILE_END = PROFILE_LINE+memory.Block.Used+4
CODE_END = PROFILE_END+4
LINE_FRAME = CODE_END+4
TOKENS = LINE_FRAME+writer.FRAME_BYTES
TOKEN_CAPACITY = 64
LEXICAL_BYTES = 1024
; Preserve the lexical budget plus copied number spellings and u64 metadata.
NUMBER_BYTES = 2*LEXICAL_BYTES+TOKEN_CAPACITY*8
; Recipe copies and literal-fragment framing are bounded by lexical work.
COMPOSED_BYTES = 3*LEXICAL_BYTES+TOKEN_CAPACITY*4
LEXEME_BYTES = NUMBER_BYTES+COMPOSED_BYTES
PACKED_MAP = TOKENS+TOKEN_CAPACITY*20
LEXEMES = (PACKED_MAP+(TOKEN_CAPACITY+1)*2+3)&$fffffffc
; Keep directly addressed regions below signed d16 displacement limits.
GRAMMAR_NAME = LEXEMES+LEXEME_BYTES
PACKAGE_BUCKETS = GRAMMAR_NAME+4
	.pub
MACRO_REQUEST = PACKAGE_BUCKETS+256*4
; Owned arenas following the packed request retain their long alignment.
; Template keys/exposure frames require four-byte-aligned owner addresses.
MACRO_EVENTS = (MACRO_REQUEST+parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE+3)&$fffffffc
MACRO_PLANS = MACRO_EVENTS+64*parser_abi.PRVM_RESULT_RECORD_SIZE
MACRO_FRAME = MACRO_PLANS+macro_plans.STATE_BYTES
MACRO_RECIPES = MACRO_FRAME+macro_plans.FRAME_BYTES
PREPARED_LINE = MACRO_RECIPES+64*parser_abi.PRVM_RESULT_RECORD_SIZE
SCOPE_STATE = PREPARED_LINE+256
CONDITION_STATE = SCOPE_STATE+scopes.SCRATCH_BYTES
TEMPLATE_STATE = CONDITION_STATE+conditionals.SCRATCH_BYTES
EXPRESSION_WORK = (TEMPLATE_STATE+templates.SCRATCH_BYTES+3)&$fffffffc
TEXT_NAME_BUFFER = EXPRESSION_WORK+expression.WORKSPACE_BYTES
STATEMENT_HEAD_NAMES = TEXT_NAME_BUFFER+layout.NAME_BYTES
STATEMENT_STATE = STATEMENT_HEAD_NAMES+statement_heads.CACHE_BYTES
STATEMENT_EXECUTION = STATEMENT_STATE+statement_session.STATE_BYTES
OUTPUT_LEXICAL = STATEMENT_EXECUTION+statement_execution.STATE_BYTES
NAME_FACTS = OUTPUT_LEXICAL+outputMetadata.LEXICAL_BYTES
RAW_SOURCE = NAME_FACTS+4
RAW_BYTES = RAW_SOURCE+4
RAW_START = RAW_BYTES+4
RAW_CODE_END = RAW_START+4
RAW_LINE = RAW_CODE_END+4+templates.LISTING_LABEL_BYTES
WARNING_OBSERVATIONS = (RAW_LINE+fragment_tokenizer.MAX_BYTES+templates.LISTING_SUFFIX_BYTES+1)&$fffffffe
SCRATCH_BYTES = WARNING_OBSERVATIONS+2+prepare.OBSERVATION_LIMIT*prepare.OBSERVATION_BYTES
	.priv
FRAGMENT_REQUEST = fragment_binding.FRAME_BYTES
FRAGMENT_VIEWS = FRAGMENT_REQUEST+fragment_tokenizer.FRAME_BYTES
FRAGMENT_SCRATCH = FRAGMENT_VIEWS+64*fragment_binding.FRAGMENT_BYTES
Generated	.struct
Source	.res 256
Record	.res writer.MAX_LINE
Count	.long ?
HeadEnd	.long ?
Label	.long ?  ; packed label offset, or -1
	.endstruct
GENERATED_PREFIX_BYTES = 3
GENERATED_PREFIX_TOKENS = 2
GENERATED_BYTES = Generated.Label+4
	.priv
; The head policy inspects at most two logical TKVM records. A composed recipe
; occupies one logical record, and the three boundary entries map PRVM's cursor
; back to the physical token array used by the writer.
HEAD_REQUEST = 0
HEAD_RESULTS = HEAD_REQUEST+parser_abi.PRVM_REQUEST_FRAME_SIZE
HEAD_DIAGNOSTIC = HEAD_RESULTS+3*parser_abi.PRVM_RESULT_RECORD_SIZE
HEAD_RESUME = HEAD_DIAGNOSTIC+64
HEAD_EXPR = HEAD_RESUME+512
HEAD_FRAME_BYTES = HEAD_EXPR+parser_abi.PRVM_EXPR_REQUEST_RECORD_SIZE
HEAD_TOKENS = 0
HEAD_MAP = HEAD_TOKENS+2*parser_abi.PRVM_TOKEN_RECORD_SIZE
HEAD_TEMPLATE = HEAD_MAP+8
HEAD_WORK_BYTES = HEAD_TEMPLATE+2
CALL_TOKENS = 0
CALL_MAP = CALL_TOKENS+TOKEN_CAPACITY*parser_abi.PRVM_TOKEN_RECORD_SIZE
CALL_VIEW_BYTES = CALL_MAP+(TOKEN_CAPACITY+1)*2
; Package nodes hold capsule-relative entries and scratch-relative chain links.
Node	.struct
Entry	.long ?
Next	.long ?
	.endstruct
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=frontend Frame,A1=validated owned capture.Record. D0/CCR=statement
; status,D1=shared A8 role. Other registers preserved. Acquisition examines
; lexical metadata only, before source identities or declarations exist.
captureStatementRole	.block
	movem.l d2/a0-a2, -(sp)
	suba.w #statement_heads.FRAME_BYTES, sp
	move.l Frame.Package(a0), statement_heads.Frame.Package(sp)
	movea.l Frame.Scratch(a0), a2
	adda.l #STATEMENT_HEAD_NAMES, a2
	move.l a2, statement_heads.Frame.Names(sp)
	lea capture.HEADER_BYTES(a1), a2
	move.l a2, statement_heads.Frame.Tokens(sp)
	moveq #0, d2
	move.b capture.Record.Count(a1), d2
	move.l d2, statement_heads.Frame.Count(sp)
	mulu.w #tokenizer.TOKEN_RECORD_SIZE, d2
	adda.l d2, a2
	move.l a2, statement_heads.Frame.Lexemes(sp)
	move.l capture.Record.LexemeBytes(a1), statement_heads.Frame.LexemeBytes(sp)
	movea.l sp, a0
	jsr statement_heads.classify
	adda.w #statement_heads.FRAME_BYTES, sp
	tst.l d0
	movem.l (sp)+, d2/a0-a2
	rts
	.bend  ; captureStatementRole

; A0=frontend Frame,A1=validated capture.Record,D0.W=template depth.
; D0/CCR=status,D1=physical head index. Reuse the package head policy without
; binding names or touching the session's active writer frame.
captureHead	.block
	movem.l d2/a0-a2/a5, -(sp)
	movea.l a0, a5
	suba.w #writer.FRAME_BYTES, sp
	lea capture.HEADER_BYTES(a1), a2
	move.l a2, writer.Frame.Tokens(sp)
	moveq #0, d2
	move.b capture.Record.Count(a1), d2
	move.l d2, writer.Frame.Count(sp)
	mulu.w #writer.TOKEN_BYTES, d2
	move.l d2, writer.Frame.TokenBytes(sp)
	adda.l d2, a2
	move.l a2, writer.Frame.Lexemes(sp)
	move.l capture.Record.LexemeBytes(a1), writer.Frame.LexemeBytes(sp)
	move.w capture.Record.Line(a1), writer.Frame.SourceLine(sp)
	movea.l sp, a0
	bsr.w selectHeadPolicy
	bne.w done
	moveq #0, d1
	move.w writer.Frame.HeadToken(sp), d1
done
	adda.w #writer.FRAME_BYTES, sp
	movem.l (sp)+, d2/a0-a2/a5
	tst.l d0
	rts
	.bend  ; captureHead

; A0=writer record,A1=scope,A2=conditional state,A3=authoring frontend or
; zero for numeric-only expansion. D0/D1 as conditionals.line. Use the
; physical operand before package aliases or lexical interning change it.
selectConditional	.block
	clr.w conditionals.State.AuthoredDefine(a2)
	cmpa.w #0, a3
	beq.w numeric
	cmpi.b #12, (a0)
	bne.w numeric
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, writer.RECORD_HEADER_BYTES(a0)
	bne.w numeric
	movem.l a0-a4, -(sp)
	movea.l Frame.Scratch(a3), a4
	cmpi.l #3, LINE_FRAME+writer.Frame.Count(a4)
	bne.w restore
	lea TOKENS+2*writer.TOKEN_BYTES(a4), a3
	cmpi.w #writer.TOKEN_NAME_MAX, writer.Token.Kind(a3)
	bhi.w restore
	move.l writer.Token.Length(a3), d1
	move.l writer.Token.Offset(a3), d0
	lea LEXEMES(a4), a3
	adda.l d0, a3
	btst #capture.PRIOR_BIT, BOUND_FLAGS(a4)
	beq.w normalDefine
	; A command-line definition also satisfies a prior-name guard,
	; even when its replacement is zero. Keep .declared lexical.
	movem.l d1/a0-a1, -(sp)
	move.l d1, d0
	movea.l a3, a0
	jsr defines.lookup
	movem.l (sp)+, d1/a0-a1
	beq.w lexicalGuard
	moveq #2, d0
	bra.w selected
lexicalGuard
	jsr conditionals.priorDeclaration
	bra.w selected
normalDefine
	jsr defines.enabled
	beq.w restore
	move.l d1, d0
	movea.l a3, a0
	jsr defines.lookup
	addq.w #1, d0
selected
	move.w d0, conditionals.State.AuthoredDefine(a2)
restore
	movem.l (sp)+, a0-a4
numeric
	jmp conditionals.line
	.bend  ; selectConditional

; Compute scratch including one offset-chain node per catalog dictionary slot.
; A0=readable capsule header; D0=status, D1=bytes on success; CCR=D0.
; Other registers preserved. The dictionary count must fit its capsule and reserve.
scratchSize	.block
	movem.l d2, -(sp)
	cmpi.l #package.MAGIC, package.Header.Magic(a0)
	bne.w bad
	move.l package.Header.Bytes(a0), d2
	cmpi.l #HEADER_BYTES, d2
	blo.w bad
	subi.l #HEADER_BYTES, d2
	tst.l package.Header.Dictionary(a0)
	bpl.w rawEntries
	subi.l #package.SHARED_DICTIONARY_BYTES, d2
	bcs.w bad
	lsr.l #1, d2
	bra.w dictionaryCount
rawEntries
	lsr.l #3, d2
dictionaryCount
	move.l package.Header.DictionaryCount(a0), d1
	cmp.l d2, d1
	bhi.w bad
	cmp.l package.Header.DictionaryCapacity(a0), d1
	bhi.w bad
	move.l package.Header.DictionaryCapacity(a0), d1
	cmpi.l #$1fffffff, d1
	bhi.w bad
	lsl.l #3, d1
	addi.l #SCRATCH_BYTES, d1
	bcs.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2
	rts
	.bend  ; scratchSize
; Begin a streaming frontend session. A0=Frame borrowing a validated immutable
; full BS54 capsule until finish; the owner must not truncate it meanwhile.
; Scratch is scratchSize bytes of caller-owned aligned, zero-initialized memory
; (or a prior session ended with finish). D0=0 success, 1 invalid.
; Resets symbols and source-line numbering. Preserves other registers; CCR=D0.
begin	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.PreparationDiagnostic(a5)
	clr.l Frame.PreparationDiagnosticLine(a5)
	clr.l Frame.PreparationDiagnosticOrigin(a5)
	clr.l Frame.LexerStatus(a5)
	clr.l Frame.LexerOffset(a5)
	clr.w Frame.DiagnosticTemplate(a5)
	clr.l Frame.Used(a5)
	clr.l Frame.NameCount(a5)
	clr.w Frame.PackageChanged(a5)
	clr.l Frame.PendingSplice(a5)
	clr.l Frame.PendingLocal(a5)
	clr.l Frame.PendingStructuredSplice(a5)
	clr.w Frame.PendingTextReadCount(a5)
	clr.w Frame.GeneratedGroupRecipes(a5)
	clr.w Frame.DeferredCpu(a5)
	clr.w Frame.SourcePending(a5)
	clr.w Frame.SourceOwned(a5)
	clr.w Frame.ExpansionFloor(a5)
	clr.w Frame.SourceIteration(a5)
	clr.w Frame.OccurrenceCount(a5)
	clr.w Frame.StructNameBytes(a5)
	movea.l Frame.Scratch(a5), a6
	move.l a6, d0
	beq.w failed
	move.l a6, d0
	andi.l #3, d0
	bne.w failed
	clr.l CAPTURE_RECORD(a6)
	movea.l Frame.Package(a5), a0
	move.l a0, d0
	beq.w failed
	bsr.w scratchSize
	bne.w failed
	move.l package.Header.DictionaryCapacity(a0), DICTIONARY_CAPACITY(a6)
	movea.l a0, a4
	bsr.w configure
	bne.w failed
	movea.l a6, a0
	adda.l #STATEMENT_STATE, a0
	jsr statement_session.begin
	movea.l a6, a0
	adda.l #STATEMENT_EXECUTION, a0
	jsr statement_execution.begin
	bne.w failed
	lea SCOPE_STATE(a6), a0
	movea.l Frame.Package(a5), a1
	moveq #0, d0
	move.w package.Header.NameCount(a1), d0
	moveq #0, d1
	move.w package.Header.EndDirective(a1), d1
	jsr scopes.begin
	bne.w failed
	lea AsciiSpelling, a0
	moveq #5, d0
	movea.l a6, a1
	bsr.w bindTextName
	bne.w failed
	move.w d1, Frame.AsciiName(a5)
	lea PetsciiSpelling, a0
	moveq #7, d0
	movea.l a6, a1
	bsr.w bindTextName
	bne.w failed
	move.w d1, Frame.PetsciiName(a5)
	lea SCOPE_STATE(a6), a0
	adda.l #scopes.SCRATCH_BYTES, a0
	jsr conditionals.begin
	bne.w failed
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.begin
	bne.w failed
	lea MACRO_PLANS(a6), a0
	jsr macro_plans.begin
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	lea MACRO_PLANS(a6), a1
	move.l a1, templates.State.Plans(a0)
	move.l #generatedPlan, templates.State.GeneratedPlan(a0)
	move.l #fragmentLine, templates.State.FragmentLine(a0)
	tst.l Frame.PreserveSource(a5)
	beq.w readyTemplateBuffer
	movea.l a6, a1
	adda.l #RAW_LINE, a1
	move.l a1, templates.State.ListingBuffer(a0)
readyTemplateBuffer
	bsr.w attachPackage
	move.l #1, LINE_NUMBER(a6)
	lea SCOPE_STATE(a6), a0
	jsr scopes.count
	move.l d0, Frame.NameCount(a5)
	movea.l a5, a0
	bsr.w checkLexicalSession
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; begin
; A0=frontend Frame,A1=external u16 table,D0=table capacity in bytes.
; Copy immutable member keys indexed by actual symbol ID; no allocation/binding.
; D0/CCR=status. Other registers preserved; Frame.NameCount refreshed.
copyMemberKeys	.block
	movem.l d1-d5/a0-a3, -(sp)
	movea.l a0, a3
	movea.l Frame.Scratch(a3), a2
	lea SCOPE_STATE(a2), a2
	moveq #0, d1
	move.w layout.State.Base(a2), d1
	moveq #0, d2
	move.w layout.State.Count(a2), d2
	move.l d1, d3
	add.l d2, d3
	move.l d3, Frame.NameCount(a3)
	add.l d3, d3
	cmp.l d3, d0
	blo.w bad
	move.l a1, d0
	beq.w bad
	movea.l a1, a0
	move.l d1, d4
reserved
	tst.l d4
	beq.w entries
	move.w #$ffff, (a0)+
	subq.l #1, d4
	bra.w reserved
entries
	moveq #0, d5
copy
	tst.l d2
	beq.w ok
	move.l a0, -(sp)
	move.l d5, d0
	movem.l a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a2), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	movem.l (sp)+, a0-a1
	lea LexicalEntry, a1
	movea.l (sp)+, a0
	bne.w bad
	move.w binding_records.Entry.MemberId(a1), (a0)+
	addq.l #1, d5
	subq.l #1, d2
	bra.w copy
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0-a3
	tst.l d0
	rts
	.bend  ; copyMemberKeys

; A0=frontend Frame,A1=configured values Owner. Copy finalized numeric plans.
; D0/CCR=status; all other registers preserved. Call before frontend release.
exportBindings	.block
	movem.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #SCOPE_STATE, a0
	jsr scopes.exportBindings
	movem.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; exportBindings

; A0=frontend Frame,A1=configured values Owner. Copy retained schemas.
; D0/CCR=status; others preserved. Seeds outlive all preparation metadata.
exportSeeds	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #SCOPE_STATE+layout.VALUE_STATE, a0
	jsr preparationValues.exportSeeds
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; exportSeeds

; A0=Frame,A1=file basename,D0=name bytes. Enter file-derived module ownership
; before lowering physical lines. D0/CCR=status; other registers preserved.
beginFileDerived	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	move.l d0, d7
	clr.l Frame.Used(a5)
	clr.w Frame.OccurrenceCount(a5)
	lea SCOPE_STATE(a6), a0
	jsr scopes.beginFileDerived
	bne.w done
	move.l d1, d4
	lea SCOPE_STATE(a6), a0
	jsr scopes.count
	move.l d0, Frame.NameCount(a5)
	tst.w Frame.EnableOccurrences(a5)
	beq.w good
	move.l d7, d1
	moveq #occurrences.NAMED_SCOPE, d5
	bsr.w derivedOccurrence
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; beginFileDerived

; A0=Frame. Close a file-derived module still active at physical EOF.
; D0/CCR=status; other registers preserved. Used can publish a map carrier.
endFileDerived	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	clr.l Frame.Used(a5)
	clr.w Frame.OccurrenceCount(a5)
	movea.l a6, a0
	adda.l #STATEMENT_STATE, a0
	jsr statement_session.endFile
	bne.w done
	move.w SCOPE_STATE+layout.MODULE_STATE+modules.State.FileDerived(a6), d7
	lea SCOPE_STATE(a6), a0
	jsr scopes.endFileDerived
	bne.w done
	tst.w d7
	beq.w good
	tst.w Frame.EnableOccurrences(a5)
	beq.w good
	moveq #0, d1
	moveq #0, d4
	moveq #occurrences.SCOPE_EXIT, d5
	bsr.w derivedOccurrence
good
	; The last unmarked module boundary is published by replay, never
	; by a child include or the end of a capture batch.
	lea SCOPE_STATE+scopes.SECTION_STATE(a6), a1
	tst.w sections.State.AutoClose(a1)
	beq.w success
	move.l Frame.Capacity(a5), d0
	cmpi.l #5, d0
	blo.w invalid
	movea.l Frame.Output(a5), a0
	move.w LINE_NUMBER+2(a6), writer.RecordHeader.Line(a0)
	jsr sections.closeAutomatic
	move.l d0, Frame.Used(a5)
success
	moveq #0, d0
	bra.w done
invalid
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; endFileDerived
; Set the physical source line before lowering a line from an included file.
; A0=active Frame, D0=1..65535. D0/CCR=status; other registers preserved.
setLine	.block
	movem.l d1/a1, -(sp)
	movea.l Frame.Scratch(a0), a1
	move.l a1, d1
	beq.w invalidLine
	tst.l d0
	beq.w invalidLine
	cmpi.l #65535, d0
	bhi.w invalidLine
	move.l d0, LINE_NUMBER(a1)
	moveq #0, d0
	bra.w lineSet
invalidLine
	moveq #1, d0
lineSet
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; setLine
; Lower one caller-bounded line. A0=the session Frame; Source excludes its line
; ending and Output has per-line packed-record capacity. D0=0 success, 1 failure.
; Used is this line's packed byte count; NameCount is the next free identifier.
; Preserves other registers; CCR reflects D0. Used=0 on failure.
line	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.LexerStatus(a5)
	clr.l Frame.LexerOffset(a5)
	clr.w Frame.DiagnosticTemplate(a5)
	clr.l Frame.Used(a5)
	movea.l Frame.Scratch(a5), a6
	move.l a6, d0
	beq.w failed
	cmpi.l #65535, LINE_NUMBER(a6)
	bhi.w failed
	movea.l Frame.Source(a5), a0
	move.l Frame.SourceBytes(a5), d0
	bmi.w failed
	move.l a0, d1
	add.l d0, d1
	bcs.w failed
	movea.l Frame.Output(a5), a4
	move.l Frame.Capacity(a5), d1
	beq.w failed
	move.l a4, d2
	add.l d1, d2
	bcs.w failed
	clr.l CAPTURE_RECORD(a6)
	bsr.w tokenizeLine
	bne.w failed
	bsr.w lowerTokens
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; line

; A0=session,A1=capture.Frame with Arena=caller-owned memory.Block.
; Capture unbound TKVM rows, opaque spelling and raw whole-line PRVM recipes
; without binding names or advancing scope/template/graph/line state. D0/CCR=status,D1=record handle;
; other registers preserved. Source is used only here, never by replayLine.
captureLine	.block
	.HOTSPOT_ENTER #HOTSPOT_CAPTURE_LINE
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #0
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.LexerStatus(a5)
	clr.l Frame.LexerOffset(a5)
	movea.l a1, a4
	movea.l Frame.Scratch(a5), a6
	move.l a6, d0
	beq.w bad
	cmpi.l #65535, LINE_NUMBER(a6)
	bhi.w bad
	bsr.w tokenizeLine
	bne.w bad
	lea TOKENS(a6), a0
	move.l a0, capture.Frame.Tokens(a4)
	move.l d1, capture.Frame.Count(a4)
	move.l d1, LINE_FRAME+writer.Frame.Count(a6)
	lea LEXEMES(a6), a0
	move.l a0, capture.Frame.Lexemes(a4)
	move.l d3, capture.Frame.LexemeBytes(a4)
	move.l Frame.SourceBytes(a5), capture.Frame.SourceBytes(a4)
	move.l Frame.Origin(a5), capture.Frame.Origin(a4)
	move.l LINE_NUMBER(a6), capture.Frame.Line(a4)
	move.w Frame.RootFile(a5), capture.Frame.RootFile(a4)
	clr.w capture.Frame.Reserved(a4)
	bsr.w captureCandidates
	bne.w bad
	movea.l a4, a0
	jsr capture.create
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_CAPTURE_LINE
	rts
	.bend  ; captureLine

; A0=session,A1=record resolved by capture.resolve under the caller's live lease.
; Replay owned tokens through contextual binding and ordinary semantic consumers.
; No original source is read or re-tokenized. D0/CCR=status; other regs preserved.
; Frame.Used/NameCount and nextExpansion retain the direct line API contract.
replayLine	.block
	.HOTSPOT_ENTER #HOTSPOT_REPLAY_LINE
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #0
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.Used(a5)
	clr.w Frame.DiagnosticTemplate(a5)
	clr.w Frame.WarningAnchors(a5)
	clr.w Frame.OmitListingRow(a5)
	clr.w Frame.ListingIncludeExtent(a5)
	movea.l Frame.Scratch(a5), a6
	move.l a6, d0
	beq.w bad
	movea.l a1, a4
	.HOTSPOT_COUNT_IF_EQ_BYTE capture.Record.Count(a4), #0, HOTSPOT_REPLAY_EMPTY_RECORDS, #1
	move.l capture.Record.LexemeBytes(a4), d3
	cmpi.l #LEXEME_BYTES, d3
	bhi.w bad
	move.l Frame.Source(a5), -(sp)
	move.l Frame.SourceBytes(a5), -(sp)
	clr.l Frame.Source(a5)
	clr.l Frame.SourceBytes(a5)
	move.l a4, CAPTURE_RECORD(a6)
	move.l capture.Record.CodeEnd(a4), CODE_END(a6)
	moveq #0, d1
	move.w capture.Record.Line(a4), d1
	move.l d1, LINE_NUMBER(a6)
	move.l capture.Record.Origin(a4), Frame.Origin(a5)
	moveq #0, d1
	move.b capture.Record.SourceFlags(a4), d1
	andi.w #capture.ROOT_FILE, d1
	move.w d1, Frame.RootFile(a5)
	moveq #0, d1
	move.b capture.Record.Count(a4), d1
	move.l d1, d0
	mulu.w #20, d0
	lea capture.HEADER_BYTES(a4), a0
	lea TOKENS(a6), a1
	bsr.w copyCaptureBytes
	lea LEXEMES(a6), a1
	move.l d3, d0
	bsr.w copyCaptureBytes
	moveq #0, d1
	move.b capture.Record.Count(a4), d1
	bsr.w lowerTokens
	clr.l CAPTURE_RECORD(a6)
	move.l (sp)+, Frame.SourceBytes(a5)
	move.l (sp)+, Frame.Source(a5)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_REPLAY_LINE
	rts
	.bend  ; replayLine

Preview	.struct
Output	.long ?
Used	.long ?
Origin	.long ?
Names	.long ?
Line	.long ?
Root	.word ?
FirstBound	.word ?
FirstExplicit	.word ?
BindingMode	.word ?
.endstruct
PREVIEW_BYTES = Preview.BindingMode+2
PEEK_NUMERIC = 0
PEEK_PLACEMENT = 1
PEEK_AUTHORED_CALL = 2

; A0=session,A1=capture block,D1=handle,A2=disjoint MAX_LINE destination.
; Bind a numeric preview without executing semantics. D0/CCR=status,A1=preview,
; D1=bytes. Other registers preserved. Names may be interned by the binder;
; no scope, template, graph or known-value action is performed.
previewCapture	.block
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w capturedPreview
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; previewCapture

; A0=session,A1=capture block,D1=handle,A2=disjoint MAX_LINE destination.
; D0/status,D2=authored lines replacing the call,D3=source cutoff boolean.
; Borrow the capture for the initial argument plan. Acquisition is never run.
previewAuthoredCall	.block
	moveq #PEEK_AUTHORED_CALL, d2
	bra.w capturedPreview
	.bend  ; previewAuthoredCall

; Same ABI as previewCapture. Lower only a physical .place with known exact
; geometry names. The lexical borrow ends before returning to the capture owner.
previewCapturedPlace	.block
	move.l d2, -(sp)
	moveq #1, d2
	bsr.w capturedPreview
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; previewCapturedPlace

	.priv
; D2 selects a numeric preview or a scoped placement preview.
capturedPreview	.block
	.HOTSPOT_ENTER #HOTSPOT_CAPTURE_PREVIEW
	movem.l d4-d7/a0/a2-a6, -(sp)
	move.l d2, -(sp)
	move.l d3, -(sp)
	suba.w #PREVIEW_BYTES, sp
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	move.l a2, d7
	move.l Frame.Output(a5), Preview.Output(sp)
	move.l Frame.Used(a5), Preview.Used(sp)
	move.l Frame.Origin(a5), Preview.Origin(sp)
	move.l Frame.NameCount(a5), Preview.Names(sp)
	move.l LINE_NUMBER(a6), Preview.Line(sp)
	move.w Frame.RootFile(a5), Preview.Root(sp)
	move.w SCOPE_STATE+layout.State.FirstBound(a6), Preview.FirstBound(sp)
	move.w SCOPE_STATE+layout.State.FirstExplicit(a6), Preview.FirstExplicit(sp)
	move.w SCOPE_STATE+layout.State.PreviewBinding(a6), Preview.BindingMode(sp)
	move.w #1, SCOPE_STATE+layout.State.PreviewBinding(a6)
	move.l a2, Frame.Output(a5)
	cmpi.l #PEEK_PLACEMENT, d2
	beq.w placement
	bsr.w bindCapture
	bne.w bound
	cmpi.l #PEEK_AUTHORED_CALL, PREVIEW_BYTES+4(sp)
	bne.w bound
	bsr.w authoredCapture
	move.l d2, PREVIEW_BYTES+4(sp)
	move.l d3, PREVIEW_BYTES(sp)
	bra.w bound
placement
	bsr.w previewPlace
bound
	move.l d0, d6
	move.l Frame.Used(a5), d1
	move.l Preview.Output(sp), Frame.Output(a5)
	move.l Preview.Used(sp), Frame.Used(a5)
	move.l Preview.Origin(sp), Frame.Origin(a5)
	move.l Preview.Names(sp), Frame.NameCount(a5)
	move.l Preview.Line(sp), LINE_NUMBER(a6)
	move.w Preview.Root(sp), Frame.RootFile(a5)
	move.w Preview.BindingMode(sp), SCOPE_STATE+layout.State.PreviewBinding(a6)
	move.w Preview.FirstBound(sp), SCOPE_STATE+layout.State.FirstBound(a6)
	move.w Preview.FirstExplicit(sp), SCOPE_STATE+layout.State.FirstExplicit(a6)
	movea.l d7, a1
	move.l d6, d0
	adda.w #PREVIEW_BYTES, sp
	move.l (sp)+, d3
	move.l (sp)+, d2
	movem.l (sp)+, d4-d7/a0/a2-a6
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_CAPTURE_PREVIEW
	rts
	.bend  ; capturedPreview

; A5=session,A6=scratch,A1=capture block,D1=handle. The owned writer,
; lexical rows and bound identities already describe the call.
; D0/status,D2=count,D3=cutoff. No execution or provider admission.
authoredCapture	.block
	move.l a0, -(sp)
	movea.l a1, a0
	jsr capture.resolve
	bne.w done
	moveq #PEEK_NUMERIC, d0
	bsr.w authoredCall
done
	movea.l (sp)+, a0
	rts
	.bend  ; authoredCapture

; A5=session,A6=scratch,D0=PEEK_* mode. Physical seed is A1=resolved capture.
; Generated seed is D1=body offset. D0/status,D2=count,D3=cutoff.
; D1=next body offset on success for a generated seed.
authoredCall	.block
	movem.l d4-d7/a0-a4, -(sp)
	move.l d0, d7
	move.l CAPTURE_RECORD(a6), -(sp)
	move.l a1, CAPTURE_RECORD(a6)
	lea MACRO_PLANS(a6), a0
	move.l memory.Block.Used(a0), -(sp)
	; The parent record's retained source may already be borrowed for display.
	suba.w #WARNING_OBSERVATIONS-RAW_SOURCE, sp
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	movea.l sp, a1
	move.l #WARNING_OBSERVATIONS-RAW_SOURCE, d0
	bsr.w copyCaptureBytes
	suba.w #templates.AUTHORED_STATE_BYTES, sp
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l sp, a1
	jsr templates.beginAuthored
	move.l Frame.Origin(a5), templates.State.Origin(a0)
	tst.l d7
	bne.w generatedSeed
	bsr.w selectSourceSyntax
	bsr.w initialPlan
	bne.w restore
	clr.l CAPTURE_RECORD(a6)
	bra.w seedReady
generatedSeed
	clr.l CAPTURE_RECORD(a6)
	bsr.w clearRawSource
	movea.l Frame.Output(a5), a1
	lea SCOPE_STATE(a6), a2
	moveq #1, d2
	jsr templates.preview
	bne.w restore
	move.l d1, d7
	tst.l d2
	beq.w seedReady
	bsr.w planExpandedCall
	bne.w restore
seedReady
	moveq #-1, d5  ; the invocation replaces one authored source line
	moveq #0, d6
	bra.w invoke
fetch
	bsr.w clearRawSource
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l Frame.Output(a5), a1
	lea SCOPE_STATE(a6), a2
	jsr templates.next
	bne.w restore
	tst.l d1
	beq.w counted
	tst.l d6
	bne.w credit
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	movea.l a6, a2
	adda.l #TEMPLATE_STATE, a2
	jsr templates.knownRole
	cmpi.l #templates.ROLE_CALL, d0
	bne.w classify
	tst.w templates.State.LexicalReady(a2)
	beq.w invoke
	bsr.w planExpandedCall
	bne.w restore
invoke
	movea.l Frame.Output(a5), a0
	movea.l a6, a1
	adda.l #TEMPLATE_STATE, a1
	lea SCOPE_STATE(a6), a2
	moveq #templates.ALL_ACTIVE, d0
	jsr templates.line
	bne.w restore
	cmpi.l #templates.ACTION_INVOKE, d1
	beq.w fetch
	moveq #1, d0
	bra.w restore
classify
	movea.l Frame.Output(a5), a1
	moveq #0, d1
	move.b writer.RecordHeader.Flags(a1), d1
	move.l d1, d0
	andi.w #writer.FLAG_PLAN, d0
	beq.w classifyFileRow
	; Normal template dispatch strips a call plan on ordinary rows.
	; This preview owns the scratch row, so expose the same operand extent.
	movea.l a1, a2
	moveq #0, d0
	move.b writer.RecordHeader.Length(a2), d0
	addq.l #1, d0
	cmpi.l #writer.RECORD_HEADER_BYTES+writer.PLAN_TOKEN_BYTES, d0
	blo.w credit
	adda.l d0, a1
	lea 1-writer.PLAN_TOKEN_BYTES(a1), a0
	cmpi.b #writer.MACRO_PLAN, -1(a0)
	bne.w credit
	moveq #writer.MACRO_PLAN, d0
	jsr payloads.plan
	bne.w credit
	subq.b #writer.PLAN_TOKEN_BYTES, writer.RecordHeader.Length(a2)
	andi.b #$ff-writer.FLAG_PLAN, writer.RecordHeader.Flags(a2)
	movea.l a2, a1
classifyFileRow
	movea.l a5, a0
	jsr classifyFile
	bne.w credit  ; only valid authored include syntax establishes the cutoff
	cmpi.l #parser_abi.FILE_ACTION_SOURCE, d1
	bne.w credit
	moveq #1, d6
credit
	addq.l #1, d5
	bvc.w fetch
	moveq #1, d0
	bra.w restore
counted
	move.l d7, d1
	move.l d5, d2
	move.l d6, d3
	moveq #0, d0
restore
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l sp, a1
	jsr templates.endAuthored
	adda.w #templates.AUTHORED_STATE_BYTES, sp
	move.l d0, d4
	movea.l sp, a0
	movea.l a6, a1
	adda.l #RAW_SOURCE, a1
	move.l #WARNING_OBSERVATIONS-RAW_SOURCE, d0
	bsr.w copyCaptureBytes
	adda.w #WARNING_OBSERVATIONS-RAW_SOURCE, sp
	move.l (sp)+, MACRO_PLANS+memory.Block.Used(a6)
	move.l (sp)+, CAPTURE_RECORD(a6)
	move.l d4, d0
	movem.l (sp)+, d4-d7/a0-a4
	tst.l d0
	rts
	.bend  ; authoredCall

; A0=Front,A1=capture block,D1=handle,A5=Front,A6=scratch,A2=writer buffer.
; The surrounding preview owns Frame restoration; no selected lexical borrow
; may be active during this call. D0/CCR=status; private scratch registers.
previewPlace	.block
	lea SCOPE_STATE(a6), a3
	lea scopes.SECTION_STATE(a3), a4
	tst.l sections.State.OutputLexical(a4)
	bne.w bad
	bsr.w bindCapture
	bne.w bad
	movea.l a1, a0
	jsr capture.resolve
	bne.w bad
	move.l a1, d3
	movea.l Frame.Output(a5), a0
	movea.l a3, a1
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_PLACE, d0
	bne.w bad
	move.l CAPTURE_RECORD(a6), -(sp)
	move.l d3, CAPTURE_RECORD(a6)
	bsr.w configureOutputLexical
	move.l (sp)+, CAPTURE_RECORD(a6)
	tst.l d0
	bne.w clearBorrow
	movea.l a4, a2
	jsr sections.previewPlace
	tst.l d0
	bne.w clearBorrow
	move.l #writer.PLACE_RECORD_BYTES, Frame.Used(a5)
	bra.w clearBorrow
bad
	moveq #1, d0
	; A pre-existing borrow was never touched.
	rts
clearBorrow
	clr.l sections.State.OutputLexical(a4)
	tst.l d0
	rts
	.bend  ; previewPlace

	.pub
; A0=session,A1=capture memory.Block,D1=record handle. Materialize only the
; writer record with the current binder. No plans/templates/scope semantics or
; line advancement. D0/CCR=status; other registers preserved. Used/NameCount
; are outputs. Configuration owners select records before calling this entry.
bindCapture	.block
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #0
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.Used(a5)
	movea.l Frame.Scratch(a5), a6
	move.l a6, d0
	beq.w bad
	movea.l a1, a0
	jsr capture.resolve
	bne.w bad
	movea.l a1, a4
	move.l capture.Record.LexemeBytes(a4), d3
	cmpi.l #LEXEME_BYTES, d3
	bhi.w bad
	moveq #0, d1
	move.w capture.Record.Line(a4), d1
	move.l d1, LINE_NUMBER(a6)
	move.l capture.Record.Origin(a4), Frame.Origin(a5)
	moveq #0, d1
	move.b capture.Record.SourceFlags(a4), d1
	move.b d1, BOUND_FLAGS(a6)
	andi.w #capture.ROOT_FILE, d1
	move.w d1, Frame.RootFile(a5)
	moveq #0, d0
	move.b capture.Record.Count(a4), d0
	mulu.w #20, d0
	lea capture.HEADER_BYTES(a4), a0
	lea TOKENS(a6), a1
	bsr.w copyCaptureBytes
	lea LEXEMES(a6), a1
	move.l d3, d0
	bsr.w copyCaptureBytes
	move.l Frame.Source(a5), -(sp)
	move.l Frame.SourceBytes(a5), -(sp)
	clr.l Frame.Source(a5)
	clr.l Frame.SourceBytes(a5)
	moveq #0, d1
	move.b capture.Record.Count(a4), d1
	btst #capture.SYNTAX_BIT, BOUND_FLAGS(a6)
	beq.w write
	move.l CAPTURE_RECORD(a6), -(sp)
	move.l a4, CAPTURE_RECORD(a6)
	bsr.w profileCall
	move.l (sp)+, CAPTURE_RECORD(a6)
	tst.l d0
	bne.w written
write
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_WRITER
	bsr.w writeTokens
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w written
	move.l d1, Frame.Used(a5)
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_DECLARATION
	jsr declaration.normalize
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w written
	moveq #0, d1
	move.b (a0), d1
	addq.l #1, d1
	move.l d1, Frame.Used(a5)
	lea SCOPE_STATE(a6), a0
	jsr scopes.count
	move.l d0, Frame.NameCount(a5)
	moveq #0, d0
written
	move.l (sp)+, Frame.SourceBytes(a5)
	move.l (sp)+, Frame.Source(a5)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; bindCapture

; Same selected-capture ABI as bindCapture, with an original lexical borrow for
; synchronous configuration dispatch. The configuration owner clears the borrow
; on advance/error; the pure binder remains available for acquisition/previews.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: facade
bindCaptureWithSyntax	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	move.l a6, d0
	beq.w noScratch
	clr.l SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
	bsr.w bindCapture
	bne.w bad
	movea.l a1, a0
	jsr capture.resolve
	bne.w bad
	move.l CAPTURE_RECORD(a6), -(sp)
	move.l a1, CAPTURE_RECORD(a6)
	moveq #-1, d0
	bsr.w configureOutputLexical
	move.l (sp)+, CAPTURE_RECORD(a6)
	tst.l d0
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	clr.l SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
noScratch
	clr.l Frame.Used(a5)
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; bindCaptureWithSyntax

; A0=active frontend. A1=borrowed physical record or zero during expansion.
; No view survives the active replay callback. Registers and CCR preserved.
physicalCapture	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	movea.l CAPTURE_RECORD(a0), a1
	movea.l (sp)+, a0
	rts
	.bend  ; physicalCapture
	.priv

; A0=owned capture input,A1=disjoint scratch destination,D0=bytes.
; D0/A0/A1 scratch; CCR unspecified. Copy exactly D0 bytes, including tails.
copyCaptureBytes	.block
	.CAPTURE_COPY d0
	jmp capture.copyBytes
	.bend  ; copyCaptureBytes

; A4=capture request,A5=session,A6=scratch. Only whole-line fragment
; candidates run at acquisition; call/header grammar waits for contextual replay.
captureCandidates	.block
	.HOTSPOT_ENTER #HOTSPOT_CANDIDATE_ACQUISITION
	movem.l d1-d7/a0-a4, -(sp)
	cmpi.l #CAPTURE_INACTIVE, Frame.CaptureMode(a5)
	bne.w selected
	move.l #capture.LINE_ABSENT, capture.Frame.LineStatus(a4)
	clr.l capture.Frame.RecipeCount(a4)
	moveq #0, d0
	bsr.w captureSpelling
	bra.w restored
selected
	; Body replay can inspect any nonempty row. Its recipe is unconditional,
	; so token candidate scans and numeric overlap cannot affect admission.
	moveq #capture.LINE_ABSENT, d5
	moveq #0, d6
	cmpi.l #CAPTURE_BODY, Frame.CaptureMode(a5)
	bne.w ordinary
	tst.l Frame.PreserveSource(a5)
	bne.w plainBody
	tst.l capture.Frame.Count(a4)
	beq.w lineReady
plainBody
	moveq #FRAGMENT_NONE, d0
	bra.w lineSelected
ordinary
	; Acquire raw recipes for the same VM-token predicate used on replay.
	lea TOKENS(a6), a0
	move.l capture.Frame.Count(a4), d0
	bsr.w bodyFragmentCandidate
	tst.l d0
	bne.w lineSelected
	; Capture unresolved named formals before contextual binding. Replay
	; still selects their recipe only when its numeric envelope requires it.
	lea TOKENS(a6), a0
	move.l capture.Frame.Count(a4), d0
	bsr.w namedFragmentCandidate
	tst.l d0
	beq.w lineReady
lineSelected
	move.l d0, d2  ; candidate role survives until fragment selection
lineCandidate
	bsr.w captureCandidate
	bne.w bad
	tst.l d7
	beq.w lineReady
	moveq #capture.LINE_INVALID, d5  ; retained fragment plans require valid recipes
lineReady
	move.l d5, capture.Frame.LineStatus(a4)
	move.l d6, capture.Frame.RecipeCount(a4)
	bsr.w captureSpelling
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
restored
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_CANDIDATE_ACQUISITION
	rts
	.bend  ; captureCandidates

; A4=capture request,A5=session,A6=scratch. Retain opaque suffix bytes;
; head-selection failure conservatively retains all code, without publishing an error.
; D0/CCR=status; other registers preserved. Spelling is borrowed until create.
captureSpelling	.block
	movem.l d1-d7/a0-a3, -(sp)
	clr.l capture.Frame.Head(a4)
	clr.l capture.Frame.HeadBytes(a4)
	move.l CODE_END(a6), capture.Frame.CodeEnd(a4)
	move.l CODE_END(a6), d7
	move.l d7, d6
	move.l capture.Frame.Count(a4), d1
	move.l capture.Frame.LexemeBytes(a4), d3
	bsr.w configureWriter
	moveq #0, d0  ; preserve the full spelling before a body role is known
	bsr.w selectHeadPolicy
	bne.w wholeCode
	bsr.w captureHeadSpelling
	bne.w captureSpellingBad
	moveq #0, d0
	move.w writer.Frame.HeadToken(a0), d0
	tst.l capture.Frame.Count(a4)
	beq.w suffixReady
	cmpi.w #tokens.KIND_REGISTER, TOKENS+writer.Token.Kind(a6)
	bhi.w headExtentReady
	; Column labels and indented assignments may publish declarations.
	tst.w d0
	bne.w wholeCode
	cmpi.l #2, capture.Frame.Count(a4)
	blo.w headExtentReady
	move.w TOKENS+writer.TOKEN_BYTES+writer.Token.Kind(a6), d1
	cmpi.w #tokens.KIND_DOT, d1
	beq.w wholeCode
	cmpi.w #tokens.KIND_OP_EQ, d1
	beq.w wholeCode
	cmpi.w #tokens.KIND_QUESTION, d1
	beq.w wholeCode
headExtentReady
	cmp.l capture.Frame.Count(a4), d0
	bhs.w suffixReady
	mulu.w #writer.TOKEN_BYTES, d0
	lea TOKENS(a6), a1
	adda.l d0, a1
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a1)
	bne.w suffixReady
	; Advance past the dot and the complete logical name, including its recipe.
	adda.w #writer.TOKEN_BYTES, a1
	lea TOKENS(a6), a2
	move.l capture.Frame.Count(a4), d0
	mulu.w #writer.TOKEN_BYTES, d0
	adda.l d0, a2
	cmpa.l a2, a1
	bhs.w wholeCode
	moveq #1, d0
	move.w writer.Token.Reserved(a1), d1
	andi.w #tokenizer.TOKEN_RECIPE_INVALID, d1
	bne.w wholeCode
	move.w writer.Token.Reserved(a1), d1
	andi.w #tokenizer.TOKEN_RECIPE_VALID, d1
	beq.w headExtent
	move.l writer.Token.Offset(a1), d1
	add.l writer.Token.Length(a1), d1
	bcs.w wholeCode
	cmp.l capture.Frame.LexemeBytes(a4), d1
	bhs.w wholeCode
	lea LEXEMES(a6), a0
	moveq #0, d0
	move.b 0(a0, d1.l), d0
	beq.w wholeCode
headExtent
	mulu.w #writer.TOKEN_BYTES, d0
	adda.l d0, a1
	cmpa.l a2, a1
	bhi.w wholeCode
	beq.w suffixReady
	move.l writer.Token.Start(a1), d6
	subq.l #1, d6
	bcs.w wholeCode
	cmp.l d7, d6
	bls.w suffixReady
wholeCode
	moveq #0, d6
suffixReady
	cmpi.l #capture.LINE_READY, capture.Frame.LineStatus(a4)
	beq.w wholeSource
	tst.l Frame.PreserveSource(a5)
	bne.w wholeSource
	cmpi.l #CAPTURE_BODY, Frame.CaptureMode(a5)
	bne.w selectedSuffix
	tst.l capture.Frame.Count(a4)
	beq.w selectedSuffix
	; Lazy inspection can still read a body row with no usable recipe.
	moveq #0, d6
	bra.w selectedSuffix
wholeSource
	moveq #0, d6
	move.l Frame.SourceBytes(a5), d7
selectedSuffix
	move.l d6, capture.Frame.CopyStart(a4)
	sub.l d6, d7
	move.l d7, capture.Frame.CopyBytes(a4)
	movea.l Frame.Source(a5), a0
	adda.l d6, a0
	move.l a0, capture.Frame.Spelling(a4)
	moveq #0, d0
	bra.w captureSpellingDone
captureSpellingBad
	moveq #1, d0
captureSpellingDone
	movem.l (sp)+, d1-d7/a0-a3
	rts
	.bend  ; captureSpelling

; A0=configured writer,A4=capture request,A5=frontend,A6=scratch.
; Retain only the exact authored head range while physical Source exists.
; D0/CCR=status; other registers preserved. Blank/label-only rows have no head.
captureHeadSpelling	.block
	movem.l d1-d3/a0-a2, -(sp)
	moveq #0, d1
	move.w writer.Frame.HeadToken(a0), d1
	cmp.l capture.Frame.Count(a4), d1
	bhs.w good
	mulu.w #writer.TOKEN_BYTES, d1
	lea TOKENS(a6), a1
	adda.l d1, a1
	move.l writer.Token.Start(a1), d1
	subq.l #1, d1
	bcs.w bad
	move.l CODE_END(a6), d2
	cmp.l Frame.SourceBytes(a5), d2
	bhi.w bad
	cmp.l d2, d1
	bhi.w bad
	movea.l Frame.Source(a5), a1
	adda.l d1, a1
	move.l a1, capture.Frame.Head(a4)
	sub.l d1, d2
	moveq #0, d1
next
	cmp.l d2, d1
	bhs.w measured
	cmpi.b #32, 0(a1, d1.l)
	bls.w measured
	addq.l #1, d1
	bra.w next
measured
	cmpi.l #writer.MAX_LINE-1, d1
	bhi.w bad
	move.l d1, capture.Frame.HeadBytes(a4)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; captureHeadSpelling

; A4=capture request,A5=session,A6=scratch. Retain a whole-line candidate.
; D5=descriptor status,D6=compact recipe count,D7=recipe status;
; D0/CCR=allocation/capture status. Other registers preserved.
captureCandidate	.block
	movem.l d1-d4/a0-a4, -(sp)
	moveq #0, d6
	moveq #0, d7
	; The entire physical line is the root. No packed map or plan root
	; is consumed until a replay operation asks for the complete plan.
	move.l d2, d5
	lea MACRO_FRAME(a6), a0
	movea.l Frame.Source(a5), a2
	move.l Frame.SourceBytes(a5), d2
	lea macro_runtime.capture, a3
	bsr.w requestFragments
	bne.w failedRecipes
	move.l macro_plans.Frame.RecipeCount(a0), d6
	movea.l macro_plans.Frame.RecipeEvents(a0), a1
	move.l a1, capture.Frame.Recipes(a4)
	cmpi.l #FRAGMENT_NUMERIC, d5
	bne.w candidateReady
	; Only ordinary numeric candidates inspect the rows at acquisition.
	lea MACRO_EVENTS(a6), a2
	movea.l a1, a0
	move.l d6, d0
	jsr fragments.expand
	moveq #0, d1
	move.l capture.Frame.Count(a4), d2
	bsr.w numericSuffixOverlap
	tst.l d0
	beq.w candidateReady
	moveq #capture.LINE_ABSENT, d5
	moveq #0, d6
	bra.w ready
failedRecipes
	moveq #capture.LINE_INVALID, d5
	moveq #0, d6
	bra.w ready
candidateReady
	moveq #capture.LINE_READY, d5
ready
	moveq #0, d0
	movem.l (sp)+, d1-d4/a0-a4
	rts
	.bend  ; captureCandidate

; A5=session,A6=scratch. Existing TKVM is the only physical-line lexer.
; D0/CCR=status,D1=token count,D3=lexeme bytes; other registers preserved.
tokenizeLine	.block
	.HOTSPOT_ENTER #HOTSPOT_TOKENIZE
	movem.l d2/d4-d7/a0-a4, -(sp)
	movea.l Frame.Source(a5), a0
	move.l Frame.SourceBytes(a5), d0
	bmi.w bad
	move.l a0, d1
	add.l d0, d1
	bcs.w bad
	lea TOKENS(a6), a1
	lea LEXEMES(a6), a2
	movea.l PROGRAM(a6), a3
	moveq #TOKEN_CAPACITY, d1
	move.l #LEXEME_BYTES, d2
	move.l PROGRAM_BYTES(a6), d3
	.MEMORY_STAGE #2
	jsr tokenizer.tkvmRun68000
	move.l d4, CODE_END(a6)
	tst.l d0
	beq.w tokenized
	move.l d0, Frame.LexerStatus(a5)
	move.l d2, Frame.LexerOffset(a5)
	bra.w bad
tokenized
	.MEMORY_STAGE #3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/d4-d7/a0-a4
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_TOKENIZE
	rts
	.bend  ; tokenizeLine

; A6=scratch. Set the current physical profile from the resolved record.
; Direct lines start in the built-in notation. Generated rows use the
; definition profile selected by templates.next instead. Registers preserved.
selectSourceSyntax	.block
	movem.l d0/a0, -(sp)
	move.l CAPTURE_RECORD(a6), d0
	beq.w selected
	movea.l d0, a0
	moveq #0, d0
	move.b capture.Record.SourceFlags(a0), d0
selected
	move.b d0, BOUND_FLAGS(a6)
	andi.w #capture.SYNTAX_MASK, d0
	lsr.w #capture.SYNTAX_BIT, d0
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	move.l d0, templates.State.Syntax(a0)
	movem.l (sp)+, d0/a0
	rts
	.bend  ; selectSourceSyntax
	.include "frontend_profile.i"

; A5=session,A6=scratch,D1=token count,D3=lexeme bytes. Bind only now.
; D0/CCR=status; other registers preserved.
lowerTokens	.block
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_WRITER
	movem.l d1-d7/a0-a6, -(sp)
	bsr.w selectSourceSyntax
	clr.l SCOPE_STATE+layout.State.DeclarationFlags(a6)
	clr.w SCOPE_STATE+scopes.SECTION_STATE+sections.State.Profile(a6)
	btst #capture.SYNTAX_BIT, BOUND_FLAGS(a6)
	beq.w ordinaryLine
	bsr.w profileSearch
	bmi.w failed
	bne.w emptyPrepared
	move.l d3, -(sp)
	bsr.w profileCall
	beq.w project
	addq.l #4, sp
	bra.w failed
project
	move.l (sp)+, d0
	bsr.w projectProfileLine
	bne.w failed
ordinaryLine
	bsr.w noteGeneratedGroup
	.MEMORY_STAGE #3
	lea SCOPE_STATE(a6), a0
	jsr scopes.startLine
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_FRAGMENT_BIND
	bsr.w retainedFragmentBody
	bne.w failed
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_WRITER
	tst.l d2
	bne.w templateDispatch
	bsr.w writeTokens
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w failed
	.MEMORY_DETAIL_BEGIN #1
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_TEMPLATE
	bsr.w initialPlan
	.MEMORY_DETAIL_END #1
	bne.w failed
	.MEMORY_DETAIL_BEGIN #4
	bsr.w fragmentLinePlan
	.MEMORY_DETAIL_END #4
	bne.w failed
templateDispatch
	movea.l a6, a1
	adda.l #TEMPLATE_STATE, a1
	clr.l templates.State.DisplayName(a1)
	clr.l templates.State.DisplayNameBytes(a1)
	clr.l templates.State.DisplayNameToken(a1)
	bsr.w setTemplateCallSpelling
	move.l Frame.Origin(a5), templates.State.Origin(a1)
	bsr.w templateListingInput
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_STATEMENT_STORE
	bsr.w statementLine
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w failed
	cmpi.w #statements.ACTION_CONSUMED, d1
	beq.w statementConsumed
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_STATEMENT_CALL
	bsr.w statementInvoke
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w failed
	cmpi.w #statement_execution.ACTION_EXPANDED, d1
	beq.w templateExpanded
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_TEMPLATE
	movea.l Frame.Output(a5), a0
	movea.l a6, a1
	adda.l #TEMPLATE_STATE, a1
	lea SCOPE_STATE(a6), a2
	bsr.w setBodyReplay
	bsr.w templateActivity
	.MEMORY_DETAIL_BEGIN #5
	jsr templates.line
	.MEMORY_DETAIL_END #5
	bne.w failed
	clr.l templates.State.ListingLine(a1)
	cmpi.w #templates.ACTION_CONSUMED, d1
	beq.w templateConsumed
	cmpi.w #templates.ACTION_INVOKE, d1
	bne.w process
templateExpanded
	tst.l Frame.PreserveSource(a5)
	beq.w expansionReady
	move.w #1, Frame.OmitListingRow(a5)
expansionReady
	moveq #0, d0
	bsr.w observeListingInvocation
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l Frame.Output(a5), a1
	lea SCOPE_STATE(a6), a2
	.MEMORY_DETAIL_BEGIN #6
	bsr.w nextTemplate
	.MEMORY_DETAIL_END #6
	bne.w failed
	tst.l d1
	beq.w emptyPrepared
	bsr.w expandRecord
	bne.w failed
	tst.l Frame.PendingSplice(a5)
	bne.w expansionPublished
	tst.l Frame.PendingLocal(a5)
	bne.w expansionPublished
	tst.l Frame.PendingStructuredSplice(a5)
	bne.w expansionPublished
	tst.w Frame.PendingTextReadCount(a5)
	bne.w expansionPublished
	tst.w Frame.SourcePending(a5)
	bne.w expansionPublished  ; suspended include owns the next publication
	tst.l Frame.HiddenListingRow(a5)
	bne.w expansionPublished  ; a selected control may publish only a count
	tst.l Frame.Used(a5)
	beq.w emptyPrepared
expansionPublished
	addq.l #1, LINE_NUMBER(a6)
	moveq #0, d0
	bra.w done
process
	movea.l a5, a3
	bsr.w processRecord
	bne.w failed
	addq.l #1, LINE_NUMBER(a6)
	moveq #0, d0
	bra.w done
statementConsumed
	clr.l templates.State.ListingLine(a1)
templateConsumed
	; Rust omits template definitions from the display sequence.
	move.w #1, Frame.OmitListingRow(a5)
emptyPrepared
	movea.l Frame.Output(a5), a0
	move.b #3, (a0)
	clr.b 1(a0)
	bra.w process
failed
	moveq #1, d0
done
	tst.l d0
	bne.w checked
	movea.l a5, a0
	bsr.w checkLexicalSession
	tst.l d0
	beq.w checked
	clr.l Frame.Used(a5)
checked
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; lowerTokens

; A0=writer Frame,A1=output rows,A2=boundary map,D0=logical row limit,
; D1=physical prefix end whose TKVM recipes are collapsed. Other rows are copied.
; D0/CCR=status,D1=logical count; other registers preserved. No names are bound.
logicalTokenView	.block
	movem.l d2-d7/a0-a4, -(sp)
	move.l d1, -(sp)
	move.l d0, d3
	movea.l a0, a4
	movea.l a2, a3
	movea.l a1, a2
	move.l writer.Frame.Count(a4), d7
	cmpi.l #TOKEN_CAPACITY, d7
	bhi.w bad
	move.l d7, d0
	mulu.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, d0
	cmp.l writer.Frame.TokenBytes(a4), d0
	bhi.w bad
	movea.l writer.Frame.Tokens(a4), a1
	clr.l d5
	clr.l d6
	clr.w (a3)+
next
	cmp.l d3, d5
	bcc.w ready
	cmp.l d7, d6
	bcc.w ready
	moveq #1, d4
	cmp.l (sp), d6
	bcc.w copy
	move.w writer.Token.Reserved(a1), d0
	andi.w #tokenizer.TOKEN_RECIPE_INVALID, d0
	bne.w bad
	move.w writer.Token.Reserved(a1), d0
	andi.w #tokenizer.TOKEN_RECIPE_VALID, d0
	beq.w copy
	move.l writer.Token.Offset(a1), d0
	cmp.l writer.Frame.LexemeBytes(a4), d0
	bhi.w bad
	move.l writer.Frame.LexemeBytes(a4), d1
	sub.l d0, d1
	move.l writer.Token.Length(a1), d2
	cmp.l d1, d2
	bhi.w bad
	sub.l d2, d1
	cmpi.l #2, d1
	blo.w bad
	add.l d2, d0
	movea.l writer.Frame.Lexemes(a4), a0
	moveq #0, d4
	move.b 0(a0, d0.l), d4
	beq.w bad
	move.l d7, d0
	sub.l d6, d0
	cmp.l d0, d4
	bhi.w bad
copy
	move.l writer.Token.Kind(a1), d0
	move.l d0, writer.Token.Kind(a2)
	move.l writer.Token.Start(a1), d0
	move.l d0, writer.Token.Start(a2)
	move.l writer.Token.End(a1), d0
	move.l d0, writer.Token.End(a2)
	move.l writer.Token.Offset(a1), d0
	move.l d0, writer.Token.Offset(a2)
	move.l writer.Token.Length(a1), d0
	move.l d0, writer.Token.Length(a2)
	move.l d4, d0
	subq.l #1, d0
	mulu.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, d0
	move.l writer.Token.End(a1, d0.l), d1
	move.l d1, writer.Token.End(a2)
	add.l d4, d6
	move.w d6, (a3)+
	addq.l #1, d5
	adda.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, a2
	add.l #parser_abi.PRVM_TOKEN_RECORD_SIZE, d0
	adda.l d0, a1
	bra.w next
ready
	move.l d5, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	addq.l #4, sp
	movem.l (sp)+, d2-d7/a0-a4
	tst.l d0
	rts
	.bend  ; logicalTokenView

; A0=initialized writer Frame,A5=session. Run package PRVM over the unbound
; logical prefix and pass its physical head index to the generic writer.
; D0/CCR=status,D1=record bytes; preserves other registers.
writeWithHeadPolicy	.block
	bsr.w selectLiveHead
	bne.w done
	bsr.w resolveAttachedHead
	jsr writer.writeLine
done
	tst.l d0
	rts
	.bend  ; writeWithHeadPolicy

; A0=configured writer Frame,A5=session,A6=scratch. Resolve only a contiguous
; physical instruction-head spelling witnessed by a qualified package row.
; Preserve all registers; no source-symbol bindings or token rewrites.
resolveAttachedHead	.block
	movem.l d0-d5/a0-a4, -(sp)
	movea.l a0, a4
	clr.l writer.Frame.AttachedHead(a4)
	moveq #0, d4
	move.w writer.Frame.HeadToken(a4), d4
	move.l writer.Frame.Count(a4), d0
	cmpi.l #2, d0
	blo.w done
	subq.l #2, d0
	cmp.l d0, d4
	bhi.w done
	move.l d4, d0
	mulu.w #writer.TOKEN_BYTES, d0
	movea.l writer.Frame.Tokens(a4), a2
	adda.l d0, a2
	lea writer.TOKEN_BYTES(a2), a3
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a2)
	bne.w done
	tst.w d4
	beq.w identifier
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind-writer.TOKEN_BYTES(a2)
	beq.w done
identifier
	move.w writer.Token.Reserved(a2), d0
	andi.w #tokenizer.TOKEN_RECIPE_VALID+tokenizer.TOKEN_RECIPE_INVALID, d0
	bne.w done
	cmpi.w #tokens.KIND_OP_PLUS, writer.Token.Kind(a3)
	bne.w done
	move.w writer.Token.Reserved(a3), d0
	andi.w #tokenizer.TOKEN_RECIPE_VALID+tokenizer.TOKEN_RECIPE_INVALID, d0
	bne.w done
	move.l writer.Token.End(a2), d0
	cmp.l writer.Token.Start(a3), d0
	bne.w done
	cmpi.l #1, writer.Token.Length(a3)
	bne.w done
	move.l writer.Token.Offset(a2), d4
	move.l writer.Frame.LexemeBytes(a4), d0
	sub.l d4, d0
	bcs.w done
	move.l writer.Token.Length(a2), d5
	beq.w done
	; Leave one readable byte for the punctuation after the identifier.
	cmp.l d0, d5
	bhs.w done
	move.l d4, d0
	add.l d5, d0
	cmp.l writer.Token.Offset(a3), d0
	bne.w done
	movea.l writer.Frame.Lexemes(a4), a0
	adda.l d4, a0
	move.l d5, d0
	addq.l #1, d0
	movea.l a6, a1
	bsr.w lookupPackage
	bne.w done
	tst.b d2
	beq.w done
	movea.l Frame.Package(a5), a2
	move.l package.Header.RowCount(a2), d4
	adda.l package.Header.Rows(a2), a2
row
	tst.l d4
	beq.w done
	cmp.w package.Row.Name(a2), d1
	bne.w next
	cmp.b package.Row.Qualifier(a2), d2
	beq.w found
next
	adda.w #package.ROW_BYTES, a2
	subq.l #1, d4
	bra.w row
found
	; A separate present bit lets name zero and any byte qualifier round-trip.
	andi.l #$ff, d2
	ori.w #$100, d2
	swap d2
	move.w d1, d2
	move.l d2, writer.Frame.AttachedHead(a4)
done
	movem.l (sp)+, d0-d5/a0-a4
	rts
	.bend  ; resolveAttachedHead

; A0=writer Frame,A5=session,A6=scratch. Replay owns the live template state.
selectLiveHead	.block
	move.l a0, -(sp)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.hasOpen
	movea.l (sp)+, a0
	bra.w selectHeadPolicy
	.bend  ; selectLiveHead

; A0=writer Frame,D0.W=template depth. Select the head using the package PRVM policy;
; no writer or binder runs. D0/CCR=status; other registers except D1 preserved.
selectHeadPolicy	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #HEAD_WORK_BYTES, sp
	move.w d0, HEAD_TEMPLATE(sp)
	movea.l a0, a4
	lea HEAD_TOKENS(sp), a1
	lea HEAD_MAP(sp), a2
	moveq #2, d0
	move.l writer.Frame.Count(a4), d1
	bsr.w logicalTokenView
	bne.w headBad
	move.l d1, d5
	movea.l Frame.Package(a5), a0
	move.l package.Header.HeadPolicyBytes(a0), d0
	adda.l package.Header.HeadPolicy(a0), a0
	lea HEAD_TOKENS(sp), a1
	move.l writer.Frame.LexemeBytes(a4), d1
	move.l d5, d3
	jsr parser_runtime.headCursor
	tst.l d0
	bpl.w selected
	; Only a different policy needs result, diagnostic and resume storage.
	suba.w #HEAD_FRAME_BYTES, sp
	lea HEAD_REQUEST(sp), a0
	movea.l a0, a1
	moveq #parser_abi.PRVM_REQUEST_FRAME_SIZE/4-1, d0
headClear
	clr.l (a1)+
	dbra d0, headClear
	clr.w (a1)
	move.l #parser_abi.PRVM_MAGIC_OPRP, parser_abi.PRVM_FRAME_MAGIC(a0)
	move.w #parser_abi.PRVM_REQUEST_FRAME_SIZE, parser_abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #parser_abi.PRVM_ENTRY_KIND_OPASM_STATEMENT, parser_abi.PRVM_FRAME_ENTRY_KIND(a0)
	moveq #0, d0
	move.w writer.Frame.SourceLine(a4), d0
	move.l d0, parser_abi.PRVM_FRAME_LINE_NUM(a0)
	lea HEAD_FRAME_BYTES+HEAD_TOKENS(sp), a1
	move.l a1, parser_abi.PRVM_FRAME_TOKEN_PTR(a0)
	move.l d5, parser_abi.PRVM_FRAME_TOKEN_COUNT(a0)
	move.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, parser_abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a0)
	move.l writer.Frame.Lexemes(a4), d0
	move.l d0, parser_abi.PRVM_FRAME_LEXEME_PTR(a0)
	move.l writer.Frame.LexemeBytes(a4), d0
	move.l d0, parser_abi.PRVM_FRAME_LEXEME_LEN(a0)
	movea.l Frame.Package(a5), a1
	move.l package.Header.HeadPolicy(a1), d0
	adda.l d0, a1
	move.l a1, parser_abi.PRVM_FRAME_PROGRAM_PTR(a0)
	movea.l Frame.Package(a5), a1
	move.l package.Header.HeadPolicyBytes(a1), d0
	move.l d0, parser_abi.PRVM_FRAME_PROGRAM_LEN(a0)
	lea HEAD_RESULTS(sp), a1
	move.l a1, parser_abi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #3*parser_abi.PRVM_RESULT_RECORD_SIZE, parser_abi.PRVM_FRAME_RESULT_CAPACITY(a0)
	lea HEAD_DIAGNOSTIC(sp), a1
	move.l a1, parser_abi.PRVM_FRAME_DIAGNOSTIC_PTR(a0)
	move.l #64, parser_abi.PRVM_FRAME_DIAGNOSTIC_CAPACITY(a0)
	lea HEAD_RESUME(sp), a1
	move.l a1, parser_abi.PRVM_FRAME_RESUME_PTR(a0)
	move.l #512, parser_abi.PRVM_FRAME_RESUME_CAPACITY(a0)
	lea HEAD_EXPR(sp), a1
	move.l a1, parser_abi.PRVM_FRAME_EXPR_REQUEST_PTR(a0)
	move.l #parser_abi.PRVM_EXPR_REQUEST_RECORD_SIZE, parser_abi.PRVM_FRAME_EXPR_REQUEST_SIZE(a0)
	move.l #16, parser_abi.PRVM_FRAME_STEP_BUDGET(a0)
	moveq #parser_abi.PRVM_REQUEST_FRAME_SIZE, d0
	jsr parser_runtime.prvmRun68000
	adda.w #HEAD_FRAME_BYTES, sp
selected
	tst.l d0
	bne.w headBad
	cmp.l d5, d2
	bhi.w headBad
	add.w d2, d2
	lea HEAD_MAP(sp), a1
	move.w 0(a1, d2.w), d2
	bne.w publish
	; An indented name may declare a template outside a body. Inside one,
	; .macro and .segment can instead be parameters of an instruction.
	cmpi.l #3, writer.Frame.Count(a4)
	blo.w publish
	movea.l writer.Frame.Tokens(a4), a1
	cmpi.w #tokens.KIND_DOT, writer.TOKEN_BYTES+writer.Token.Kind(a1)
	bne.w publish
	move.w HEAD_TEMPLATE(sp), d3
	bsr.w namedDeclaration
publish
	move.w d2, writer.Frame.HeadToken(a4)
	moveq #0, d0
	bra.w headDone
headBad
	moveq #1, d0
	moveq #0, d1
headDone
	adda.w #HEAD_WORK_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; selectHeadPolicy

; A4=validated writer frame, A1=first of at least three tokens, D2=0, D3.W=template depth.
; Return D2=1 for a name-first declaration. D0-D1/A0-A2 and CCR scratch.
namedDeclaration	.block
	cmpi.w #tokens.KIND_REGISTER, writer.Token.Kind(a1)
	bhi.w done
	adda.w #2*writer.TOKEN_BYTES, a1
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a1)
	bne.w done
	move.l writer.Token.Offset(a1), d0
	move.l writer.Frame.LexemeBytes(a4), d1
	sub.l d0, d1
	bcs.w done
	cmp.l writer.Token.Length(a1), d1
	blo.w done
	movea.l writer.Frame.Lexemes(a4), a0
	adda.l d0, a0
	move.l writer.Token.Length(a1), d0
	lea Headers(pc), a1
	tst.w d3
	beq.w next
	lea Scalars(pc), a1
next
	moveq #0, d1
	move.b (a1)+, d1
	beq.w done
	cmp.l d0, d1
	bne.w advance
	movea.l a0, a2
compare
	move.b (a2)+, d2
	ori.b #32, d2
	cmp.b (a1)+, d2
	bne.w mismatch
	subq.l #1, d1
	bne.w compare
	moveq #1, d2
	rts
mismatch
	moveq #0, d2
	subq.l #1, d1
advance
	adda.l d1, a1
	bra.w next
done
	rts
Headers	.byte 5, "macro", 7, "segment"
Scalars	.byte 5, "const", 3, "var", 3, "set", 0
	.align 2
	.bend  ; namedDeclaration

; A5=session,A6=scratch,D1=count,D3=lexeme bytes. Write current lexical
; rows with current binder; no semantic processing or source parsing.
; D0/CCR=status,D1=writer record bytes; other registers preserved.
writeTokens	.block
	.HOTSPOT_ENTER #HOTSPOT_PACKED_WRITE
	movem.l d2-d7/a0-a6, -(sp)
	bsr.w configureWriter
	.MEMORY_DETAIL_BEGIN #0
	bsr.w writeWithHeadPolicy
	.MEMORY_DETAIL_END #0
	bne.w failed
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_PACKED_WRITE
	rts
	.bend  ; writeTokens

; A0=TKVM rows,D0=count. Retain possible named substitution recipes
; after the leading head tokens. This is capture metadata, not value binding.
; D0/CCR=FRAGMENT_STRING or zero; other registers preserved.
namedFragmentCandidate	.block
	movem.l d1-d2/a0, -(sp)
	move.l d0, d1
	cmpi.l #4, d1
	blo.w ordinary
	adda.w #2*tokenizer.TOKEN_RECORD_SIZE, a0
	subq.l #2, d1
next
	cmpi.l #2, d1
	blo.w ordinary
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a0)
	bne.w advance
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind+tokenizer.TOKEN_RECORD_SIZE(a0)
	beq.w selected
advance
	adda.w #tokenizer.TOKEN_RECORD_SIZE, a0
	subq.l #1, d1
	bra.w next
selected
	moveq #FRAGMENT_STRING, d0
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; namedFragmentCandidate

; A5=session,A6=scratch,D1=TKVM count,D3=lexeme bytes.
; A0=writer Frame. Configure its borrowed input without writing or binding.
; Other registers except D0 preserved; CCR unspecified.
configureWriter	.block
	movem.l a1, -(sp)
	lea LINE_FRAME(a6), a0
	lea TOKENS(a6), a1
	move.l a1, writer.Frame.Tokens(a0)
	move.l #64*20, writer.Frame.TokenBytes(a0)
	move.l d1, writer.Frame.Count(a0)
	lea LEXEMES(a6), a1
	move.l a1, writer.Frame.Lexemes(a0)
	move.l d3, writer.Frame.LexemeBytes(a0)
	move.l Frame.Output(a5), writer.Frame.Output(a0)
	move.l Frame.Capacity(a5), writer.Frame.Capacity(a0)
	move.l #bind, writer.Frame.Binder(a0)
	move.l a6, writer.Frame.Context(a0)
	move.l LINE_NUMBER(a6), d0
	move.w d0, writer.Frame.SourceLine(a0)
	move.l Frame.Source(a5), writer.Frame.Source(a0)
	move.l Frame.SourceBytes(a5), writer.Frame.SourceBytes(a0)
	movea.l Frame.Package(a5), a1
	move.w package.Header.CpuDirective(a1), writer.Frame.NameDirective(a0)
	move.l package.Header.StatePlan(a1), d0
	beq.w noStatePlan
	add.l a1, d0
noStatePlan
	move.l d0, writer.Frame.StatePlan(a0)
	move.l package.Header.TextPlan(a1), d0
	add.l a1, d0
	move.l d0, writer.Frame.TextPlan(a0)
	move.l package.Header.TextPlanBytes(a1), writer.Frame.TextPlanBytes(a0)
	move.w package.Header.ResDirective(a1), writer.Frame.WidthDirective(a0)
	move.w package.Header.EmitDirective(a1), writer.Frame.DataWidthDirective(a0)
	move.w package.Header.FillDirective(a1), writer.Frame.FillWidthDirective(a0)
	clr.w writer.Frame.HeadToken(a0)
	clr.l writer.Frame.AttachedHead(a0)
	move.l #bindMember, writer.Frame.MemberBinder(a0)
	lea PACKED_MAP(a6), a1
	move.l a1, writer.Frame.PackedMap(a0)
	movea.l (sp)+, a1
	rts
	.bend  ; configureWriter

	.include "frontend_unique.i"
FRAGMENT_UNIQUE = 4
FRAGMENT_NONE = 0
FRAGMENT_NUMERIC = 1
FRAGMENT_STRING = 2
FRAGMENT_COMPOSED = 3; VM-invalid name annotation may require whole-line substitution
; A0=TKVM rows,D0=count. D0/CCR=body fragment candidate role; other regs kept.
; Numeric suffixes and invalid composed annotations require a positional span
; check later. All candidate kinds and annotations come from TKVM.
bodyFragmentCandidate	.block
	movem.l d1-d2/a0, -(sp)
	move.l d0, d1
	moveq #FRAGMENT_NONE, d2
candidate
	tst.l d1
	beq.w done
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a0)
	bne.w annotations
	bsr.w invocationToken
	beq.w annotations
	moveq #FRAGMENT_UNIQUE, d2
	bra.w done
annotations
	move.w writer.Token.Reserved(a0), d0
	andi.w #tokenizer.TOKEN_RECIPE_INVALID, d0
	bne.w composedCandidate
	cmpi.w #tokens.KIND_STRING, writer.Token.Kind(a0)
	beq.w stringCandidate
	cmpi.w #tokens.KIND_NUMBER, writer.Token.Kind(a0)
	bne.w next
	cmpi.l #1, writer.Token.Length(a0)
	bhi.w numericCandidate
	cmpi.l #2, d1
	blo.w next
	move.w writer.Token.Kind+writer.TOKEN_BYTES(a0), d0
	cmpi.w #tokens.KIND_DOT, d0
	beq.w numericCandidate
	cmpi.w #tokens.KIND_OP_RANGE, d0
	bne.w next
numericCandidate
	tst.l d2
	bne.w next
	moveq #FRAGMENT_NUMERIC, d2
next
	adda.w #tokenizer.TOKEN_RECORD_SIZE, a0
	subq.l #1, d1
	bra.w candidate
stringCandidate
	cmpi.l #FRAGMENT_COMPOSED, d2
	beq.w next
	moveq #FRAGMENT_STRING, d2
	bra.w next
composedCandidate
	moveq #FRAGMENT_COMPOSED, d2
	bra.w next
done
	move.l d2, d0
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; bodyFragmentCandidate

; A5=session,A6=scratch,D1=TKVM count,D3=lexeme bytes.
; D0/CCR=status,D2=1 retained body / 0 ordinary; other registers preserved.
; Whole-line positional recipes own suffixes inside numeric or composed tokens.
; Select them before an unexpanded operand reaches the ordinary writer. Only
; the package-selected numeric head is bound; operands belong to FragmentLine.
retainedFragmentBody	.block
	movem.l d1/d3-d7/a0-a4, -(sp)
	move.l d1, d7
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.hasOpen
	beq.w ordinary
	lea TOKENS(a6), a0
	move.l d7, d0
	bsr.w bodyFragmentCandidate
	cmpi.l #FRAGMENT_UNIQUE, d0
	bne.w checkSuffix
	; Even a label or head can be composed from the invocation name.
	; Retain the complete line before any unexpanded name can be bound.
	moveq #0, d1
	bsr.w configureWriter
	jsr writer.writeLine
	bne.w bad
	move.l d7, LINE_FRAME+writer.Frame.Count(a6)
	lea PACKED_MAP(a6), a1
	move.l d7, d0
emptyMap
	move.w d1, (a1)+
	dbra d0, emptyMap
	tst.l CAPTURE_RECORD(a6)
	beq.w invocationPhysical
	bsr.w capturedLineRecipe
	bra.w invocationReady
invocationPhysical
	bsr.w physicalLineRecipe
invocationReady
	bne.w bad
	bsr.w markInvocation
	bne.w bad
	bra.w createPhysical
checkSuffix
	cmpi.l #FRAGMENT_NUMERIC, d0
	beq.w candidateReady
	cmpi.l #FRAGMENT_COMPOSED, d0
	bne.w ordinary
candidateReady
	move.l d0, d4
	moveq #0, d6
	move.l CAPTURE_RECORD(a6), d0
	beq.w physical
	movea.l d0, a1
	tst.l capture.Record.LineStatus(a1)
	bne.w ordinary
retainedProof
	moveq #1, d6  ; selected retained input, independent of recipe count
	movea.l a6, a2
	adda.l #MACRO_RECIPES, a2
	jsr capture.expandRecipes
	moveq #0, d1
	move.l d7, d2
	bsr.w retainedSuffixOverlap
	move.l d0, d5
	cmpi.l #macro_plans.RECIPE_INVALID, d5
	beq.w bad
	tst.l d5
	bne.w ordinary
	bra.w selected
physical
	; The physical entry uses the same PRVM recipe capture as retained input.
	move.l d7, LINE_FRAME+writer.Frame.Count(a6)
	bsr.w physicalLineRecipe
	bne.w ordinary
	move.l macro_plans.Frame.RecipeCount(a0), d0
	movea.l macro_plans.Frame.RecipeEvents(a0), a0
	moveq #0, d1
	move.l d7, d2
	bsr.w retainedSuffixOverlap
	tst.l d0
	bne.w ordinary
selected
	move.l d7, d1
	bsr.w configureWriter
	bsr.w selectLiveHead
	bne.w bad
	bsr.w resolveAttachedHead
	moveq #0, d4
	move.w writer.Frame.HeadToken(a0), d4
	cmp.l d7, d4
	bhi.w bad
	beq.w noHead
	move.l d4, d0
	mulu.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, d0
	lea TOKENS(a6), a1
	adda.l d0, a1
	addq.l #1, d4
	tst.l writer.Frame.AttachedHead(a0)
	bne.w twoHeadTokens
	cmpi.w #parser_abi.PRVM_TOKEN_KIND_DOT, writer.Token.Kind(a1)
	bne.w headReady
twoHeadTokens
	addq.l #1, d4
	bra.w headReady
noHead
	clr.l d4
headReady
	cmp.l d7, d4
	bhi.w bad
	lea LINE_FRAME(a6), a0
	move.l d4, writer.Frame.Count(a0)
	jsr writer.writeLine
	bne.w bad
	; Retained operands have no packed representation yet. Their lexical
	; boundaries map to the numeric head frontier until fragment expansion.
	lea PACKED_MAP(a6), a1
	move.l d4, d0
	add.l d0, d0
	adda.l d0, a1
	move.l d7, d0
	sub.l d4, d0
mapTail
	move.w d1, (a1)+
	dbra d0, mapTail
	move.l d7, LINE_FRAME+writer.Frame.Count(a6)
	; Known/body calls and template headers keep their existing call/header
	; descriptor owner. This path supplies ordinary retained body recipes.
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	movea.l a6, a2
	adda.l #TEMPLATE_STATE, a2
	jsr templates.role
	tst.l d0
	bne.w ordinary
	tst.l d6
	beq.w createPhysical
	moveq #0, d4
	bsr.w createCapturedRecipe
	bne.w bad
	bra.w append
createPhysical
	lea MACRO_FRAME(a6), a0
	jsr macro_plans.create
	bne.w bad
append
	lea LINE_FRAME(a6), a0
	jsr writer.appendPlan
	bne.w bad
	movea.l Frame.Output(a5), a0
	andi.b #$ff-writer.FLAG_PLAN, writer.RecordHeader.Flags(a0)
	ori.b #templates.LINE_PLAN_FLAG, writer.RecordHeader.Flags(a0)
	move.b #templates.TOKEN_LINE_PLAN, writer.PlanToken.Kind-writer.PLAN_TOKEN_BYTES(a0, d1.l)
	moveq #1, d2
	moveq #0, d0
	bra.w done
ordinary
	moveq #0, d2
	moveq #0, d0
	bra.w done
bad
	moveq #0, d2
	moveq #1, d0
done
	movem.l (sp)+, d1/d3-d7/a0-a4
	tst.l d0
	rts
	.bend  ; retainedFragmentBody

SUFFIX_MATCHED = 0
SUFFIX_ABSENT = 1
SUFFIX_INVALID = 2
; Capture required substitution recipes and optional invocation facets.
; Known nested calls keep their existing call recipes until that consumer moves.
; Token kind is a VM result; no placeholder or quote grammar is inspected here.
fragmentLinePlan	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a6, a2
	adda.l #TEMPLATE_STATE, a2
	movea.l a2, a0
	jsr templates.hasOpen
	beq.w ready
	jsr templates.openDef
	bne.w bad
	move.l a1, d0
	beq.w ready
	move.l templates.Def.BodyParameter(a1), d6
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr templates.role
	tst.l d0
	beq.w bodyLine
	cmpi.l #templates.ROLE_CALL, d0
	bne.w ready
	tst.l d6
	bne.w lexicalCallBody
	tst.l Frame.PreserveSource(a5)
	bne.w lexicalCallBody
	tst.w Frame.GeneratedGroupRecipes(a5)
	bne.w lexicalCallBody
	; A formal can produce the final .block marker only when expanded.
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr templates.typedCall
	beq.w ready
	move.w #1, Frame.GeneratedGroupRecipes(a5)
lexicalCallBody
	moveq #0, d7  ; the generated call needs its full binding recipe
	bra.w capture
bodyLine
	movea.l Frame.Output(a5), a0
	cmpi.b #writer.RECORD_HEADER_BYTES-1, writer.RecordHeader.Length(a0)
	bne.w substantive
	tst.l Frame.PreserveSource(a5)
	beq.w ready
	bra.w optionalCapture
substantive
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr scopes.statementRole
	bsr.w requiresLexicalView
	bne.w requiredLexical
	bsr.w structuredStateHead
	beq.w requiredLexical
	bsr.w declarationGuard
	beq.w requiredLexical
	lea TOKENS(a6), a0
	move.l LINE_FRAME+writer.Frame.Count(a6), d0
	bsr.w bodyFragmentCandidate
	tst.l d0
	bne.w candidateReady
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	jsr nameObservations.demand
	bne.w bad
	tst.l d1
	beq.w textNameCandidate
requiredLexical
	moveq #FRAGMENT_STRING, d0
	bra.w candidateReady
textNameCandidate
	; Encoding-name formals must be rebound after textual substitution,
	; even when the original line contains no string literal.
	bsr.w textNameBody
	tst.l d0
	beq.w optionalCapture
candidateReady
	moveq #0, d7
	cmpi.l #FRAGMENT_NUMERIC, d0
	bne.w capture
	moveq #1, d7  ; numeric candidates still require recipe overlap proof
	move.l CAPTURE_RECORD(a6), d0
	beq.w capture
	movea.l d0, a0
	cmpi.l #capture.LINE_ABSENT, capture.Record.LineStatus(a0)
	bne.w capture
	tst.l capture.Record.RecipeCount(a0)
	bne.w bad
	bra.w optionalCapture  ; numeric text may still be a future statement capture
optionalCapture
	movea.l Frame.Output(a5), a0
	btst #5, writer.RecordHeader.Flags(a0)
	bne.w ready  ; a retained call plan already owns this line
	moveq #2, d7  ; optional facets; no substitution requires retokenization
capture
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_FRAGMENT_BIND
	tst.l CAPTURE_RECORD(a6)
	beq.w physicalCapture
	moveq #0, d4  ; retained whole-line fragment recipe
	bsr.w createCapturedRecipe
	bne.w bad
	bra.w selectedBodyPlan
physicalCapture
	.MEMORY_TEMPLATE_WORK #11, #1
	bsr.w physicalLineRecipe
	bne.w bad
	bsr.w addTemplatePlanSpelling
	jsr macro_plans.create
	bne.w bad
selectedBodyPlan
	tst.l d7
	beq.w appendCaptured
	cmpi.l #2, d7
	beq.w optionalHeadPlan
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_FRAGMENT_SUFFIX
	bsr.w numericSuffixPlan
	cmpi.l #SUFFIX_ABSENT, d0
	bne.w suffixSelected
	moveq #2, d7
	bra.w optionalHeadPlan
suffixSelected
	tst.l d0
	bne.w bad
	bra.w appendCaptured
optionalHeadPlan
	bsr.w substitutedHeadPlan
	cmpi.l #SUFFIX_ABSENT, d0
	beq.w appendCaptured
	tst.l d0
	bne.w bad
	moveq #0, d7  ; actual head substitution requires the existing raw recipe
appendCaptured
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_FRAGMENT_APPEND
	lea LINE_FRAME(a6), a0
	jsr writer.appendPlan
	bne.w bad
	movea.l Frame.Output(a5), a0
	andi.b #$ff-writer.FLAG_PLAN, writer.RecordHeader.Flags(a0)
	ori.b #templates.LINE_PLAN_FLAG, writer.RecordHeader.Flags(a0)
	move.b #templates.TOKEN_LINE_PLAN, writer.PlanToken.Kind-writer.PLAN_TOKEN_BYTES(a0, d1.l)
	cmpi.l #2, d7
	bne.w ready
	move.b #templates.TOKEN_OPTIONAL_LINE_PLAN, writer.PlanToken.Kind-writer.PLAN_TOKEN_BYTES(a0, d1.l)
	bra.w ready
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; fragmentLinePlan

; A5=frontend,A6=scratch,D1=TKVM count. Remember an authored trailing .block
; even when the eventual typed callee is not bound until expansion.
; A definition without grouped actuals retains the ordinary numeric call path.
noteGeneratedGroup	.block
	movem.l d0-d2/a0-a1, -(sp)
	lea TEMPLATE_STATE(a6), a0
	jsr templates.hasOpen
	bne.w body
	clr.w Frame.GeneratedGroupRecipes(a5)
	bra.w done
body
	tst.w Frame.GeneratedGroupRecipes(a5)
	bne.w done
	cmpi.l #4, d1
	blo.w done
	move.l d1, d0
	subq.l #2, d0
	mulu.w #writer.TOKEN_BYTES, d0
	lea TOKENS(a6), a1
	adda.l d0, a1
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a1)
	bne.w done
	adda.w #writer.TOKEN_BYTES, a1
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a1)
	bne.w done
	lea LEXEMES(a6), a0
	adda.l writer.Token.Offset(a1), a0
	move.l writer.Token.Length(a1), d0
	jsr scopes.classifySpelling
	cmpi.l #scopes.KEY_BLOCK, d0
	bne.w done
	move.w #1, Frame.GeneratedGroupRecipes(a5)
done
	movem.l (sp)+, d0-d2/a0-a1
	rts
	.bend  ; noteGeneratedGroup

; A5=session,A6=scratch. Return FRAGMENT_STRING for a shared text-name
; envelope with a named first-operand formal, otherwise zero. Use the writer's
; numeric head frontier and TKVM token kinds, never spelling lookup.
; D0/CCR=result; other registers preserved.
textNameBody	.block
	movem.l d1-d3/a0-a1, -(sp)
	moveq #0, d0
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d0
	addq.l #2, d0
	move.l d0, d2
	addq.l #2, d2
	cmp.l LINE_FRAME+writer.Frame.Count(a6), d2
	bhi.w ordinary
	move.l d0, d2
	mulu.w #tokenizer.TOKEN_RECORD_SIZE, d2
	lea TOKENS(a6), a0
	adda.l d2, a0
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a0)
	bne.w ordinary
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind+tokenizer.TOKEN_RECORD_SIZE(a0)
	bne.w ordinary
	add.l d0, d0
	lea PACKED_MAP(a6), a1
	moveq #0, d1
	move.w 0(a1, d0.l), d1
	cmp.l Frame.Capacity(a5), d1
	bhi.w ordinary
	move.l d1, d0
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	move.l package.Header.TextPlanBytes(a1), d1
	adda.l package.Header.TextPlan(a1), a1
	jsr text.nameRole
	tst.l d0
	bne.w ordinary
	cmpi.l #1, d1
	bne.w ordinary
	moveq #FRAGMENT_STRING, d0
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; textNameBody

HeadQuery	.struct
Binding	.res fragment_binding.FRAME_BYTES
Source	.long ?
Bytes	.long ?
Start	.long ?
.endstruct
HEAD_QUERY_BYTES = HeadQuery.Start+4
; Query the producer's current borrowed whole-line MacroFrame. No owned plan
; is required, and no recipe is retained for an absent substitution. D0 returns
; MATCHED0/ABSENT1/INVALID2; other registers preserved. The existing selected
; head supplies the frontier; the fragment owner alone matches formal spelling.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: delegation
substitutedHeadPlan	.block
	movem.l d1-d7/a0-a4, -(sp)
	suba.w #HEAD_QUERY_BYTES, sp
	movea.l sp, a4
	; Recipe-typed composed heads retain expandComposite/generatedPlan.
	; This is the writer's selected numeric frontier, not source spelling.
	moveq #0, d0
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d0
	cmp.l LINE_FRAME+writer.Frame.Count(a6), d0
	bhs.w prospectiveHead
	add.l d0, d0
	lea PACKED_MAP(a6), a0
	moveq #0, d1
	move.w 0(a0, d0.l), d1
	movea.l Frame.Output(a5), a0
	moveq #0, d0
	move.b writer.RecordHeader.Length(a0), d0
	subq.l #1, d0  ; at least two bytes remain at the selected head
	bcs.w prospectiveHead
	cmp.l d0, d1
	bhi.w prospectiveHead
	cmpi.b #tokens.KIND_DOT, 0(a0, d1.l)
	bne.w prospectiveHead
	cmpi.b #writer.COMPOSITE, 1(a0, d1.l)
	beq.w absent
prospectiveHead
	lea MACRO_PLANS(a6), a0
	move.l a0, fragment_binding.Frame.Arena(a4)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.openDef
	bne.w invalid
	move.l templates.Def.HeaderPlan(a1), fragment_binding.Frame.Header(a4)
	moveq #0, d0
	move.w templates.Def.ParamCount(a1), d0
	move.l d0, fragment_binding.Frame.FormalCount(a4)
	moveq #0, d4
	cmpi.w #templates.KIND_EXTERNAL, templates.Def.Kind(a1)
	bne.w policyReady
	moveq #fragment_binding.MODE_LAST_NAMED, d4
policyReady
	move.l LINE_FRAME+writer.Frame.Count(a6), d2
	beq.w absent
	moveq #0, d0
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d0
	cmp.l d2, d0
	bhi.w invalid
	bne.w selectedHead
	move.l d2, d0
	subq.l #1, d0  ; unresolved head: the selected frontier is the whole line
selectedHead
	move.l d0, d3
	mulu.w #writer.TOKEN_BYTES, d0
	lea TOKENS(a6), a0
	adda.l d0, a0
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a0)
	bne.w frontier
	addq.l #1, d3
	cmp.l d2, d3
	bhs.w frontier
	adda.w #writer.TOKEN_BYTES, a0  ; include the selected dot-head leaf
frontier
	move.l writer.Token.End(a0), d5
	subq.l #1, d5  ; source columns and recipe offsets use different bases
	lea MACRO_FRAME(a6), a2
	move.l macro_plans.Frame.RecipeCount(a2), d7
	beq.w absent
	movea.l macro_plans.Frame.Events(a2), a0
	move.l macro_plans.Row.SpellingStart(a0), d6
	move.l d6, HeadQuery.Start(a4)
	move.l macro_plans.Row.SpellingEnd(a0), d1
	sub.l d6, d1
	bcs.w invalid
	move.l d1, HeadQuery.Bytes(a4)
	sub.l macro_plans.Frame.SpellingStart(a2), d6
	bcs.w invalid
	move.l d6, d0
	add.l d1, d0
	bcs.w invalid
	cmp.l macro_plans.Frame.SourceBytes(a2), d0
	bhi.w invalid
	move.l macro_plans.Frame.Source(a2), d0
	beq.w invalid
	add.l d6, d0
	bcs.w invalid
	move.l d0, HeadQuery.Source(a4)
	add.l d1, d0
	bcs.w invalid
	movea.l macro_plans.Frame.RecipeEvents(a2), a0
	move.l d7, d0
	jsr macro_plans.validateRecipeRows
	bne.w invalid
	movea.l macro_plans.Frame.RecipeEvents(a2), a3
	sub.l HeadQuery.Start(a4), d5
	bcs.w invalid
next
	tst.l d7
	beq.w absent
	move.w macro_plans.Row.Kind(a3), d3
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_POSITIONAL, d3
	beq.w substitution
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_SUPPLIED_LIST, d3
	beq.w substitution
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_NAMED, d3
	bne.w advance
substitution
	cmp.l macro_plans.Row.SpellingStart(a3), d5
	bls.w advance
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_NAMED, d3
	bne.w matched
	move.l macro_plans.Row.Aux0(a3), d2
	move.l macro_plans.Row.Aux1(a3), d0
	sub.l d2, d0
	movea.l HeadQuery.Source(a4), a1
	adda.l d2, a1
	movea.l a4, a0
	move.l d4, d1
	jsr fragment_binding.resolveName
	bne.w invalid
	tst.l d1
	bpl.w matched
advance
	adda.w #macro_plans.ROW_BYTES, a3
	subq.l #1, d7
	bra.w next
matched
	moveq #SUFFIX_MATCHED, d0
	bra.w done
absent
	moveq #SUFFIX_ABSENT, d0
	bra.w done
invalid
	moveq #SUFFIX_INVALID, d0
done
	adda.w #HEAD_QUERY_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; substitutedHeadPlan

; D1=owned whole-line plan,A6=scratch. D0/CCR=0 when a PRVM positional
; substitution joins a suffix across a numeric token,1 absent,2 invalid plan.
; Other registers preserved; malformed owned plans never select packed fallback.
; Lexical concatenation is selected by VM spans, never marker spelling.
numericSuffixPlan	.block
	movem.l d1-d7/a0-a3, -(sp)
	lea MACRO_PLANS(a6), a0
	jsr macro_plans.recipeView
recipeReady
	cmpi.l #macro_plans.RECIPE_ABSENT, d0
	beq.w absent
	tst.l d0
	bne.w invalid
	movea.l a1, a0
	move.l d1, d0
	move.l d2, d1
	move.l LINE_FRAME+writer.Frame.Count(a6), d2
	bsr.w numericSuffixOverlap
	bra.w done
absent
	moveq #SUFFIX_ABSENT, d0
	bra.w done
invalid
	moveq #SUFFIX_INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; numericSuffixPlan

; A0=validated PRVM recipes,D0=count,D1=spelling base,D2=TKVM count,
; A6=scratch. D0/CCR=SUFFIX_MATCHED/ABSENT; other regs preserved.
; Used before publication and after binding; only VM spans select concatenation.
numericSuffixOverlap	.block
	move.l d3, -(sp)
	moveq #FRAGMENT_NUMERIC, d3
	bsr.w fragmentSuffixOverlap
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; numericSuffixOverlap

; Same proof ABI, D4=retained numeric/composed candidate role. Preserve D3.
retainedSuffixOverlap	.block
	move.l d3, -(sp)
	move.l d4, d3
	bsr.w fragmentSuffixOverlap
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; retainedSuffixOverlap

; Existing span proof with D3 selecting the VM-owned token annotation/class.
fragmentSuffixOverlap	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l d0, d7
	move.l d1, d6
	movea.l a0, a2
recipe
	tst.l d7
	beq.w absent
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_POSITIONAL, macro_plans.Row.Kind(a2)
	bne.w nextRecipe
	move.l macro_plans.Row.SpellingEnd(a2), d5
	sub.l d6, d5
	lea TOKENS(a6), a3
	move.l d2, d4
numericToken
	tst.l d4
	beq.w nextRecipe
	cmpi.l #FRAGMENT_COMPOSED, d3
	beq.w composedToken
	cmpi.w #tokens.KIND_NUMBER, writer.Token.Kind(a3)
	bne.w nextNumericToken
	bra.w tokenSelected
composedToken
	move.w writer.Token.Reserved(a3), d0
	andi.w #tokenizer.TOKEN_RECIPE_INVALID, d0
	beq.w nextNumericToken
tokenSelected
	move.l writer.Token.Start(a3), d0
	subq.l #1, d0  ; TKVM columns are one-based, recipe spans zero-based
	cmp.l d0, d5
	bls.w nextNumericToken
	move.l writer.Token.End(a3), d0
	subq.l #1, d0
	cmp.l d0, d5
	blo.w matched
	bne.w nextNumericToken
	cmpi.l #FRAGMENT_NUMERIC, d3
	bne.w nextNumericToken
	cmpi.l #2, d4
	blo.w nextNumericToken
	; A following adjacent dot can join with a substituted identifier.
	addq.l #1, d0
	cmp.l writer.Token.Start+writer.TOKEN_BYTES(a3), d0
	bne.w nextNumericToken
	move.w writer.Token.Kind+writer.TOKEN_BYTES(a3), d0
	cmpi.w #tokens.KIND_DOT, d0
	beq.w matched
	cmpi.w #tokens.KIND_OP_RANGE, d0
	beq.w matched
nextNumericToken
	adda.w #tokenizer.TOKEN_RECORD_SIZE, a3
	subq.l #1, d4
	bra.w numericToken
nextRecipe
	adda.w #macro_plans.ROW_BYTES, a2
	subq.l #1, d7
	bra.w recipe
matched
	moveq #SUFFIX_MATCHED, d0
	bra.w done
absent
	moveq #SUFFIX_ABSENT, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; fragmentSuffixOverlap

; A0=session,A1=output,A2=definition,A4=invocation,D1=owned recipe handle.
; Bind fragments, then let TKVM alone materialize and lex their logical stream.
; Returns only a packed line. No original/expanded text enters writer interfaces.
FragmentBindingPolicy	.struct
BindingMode	.word ?
SpellingMode	.word ?
.endstruct
FRAGMENT_BINDING_POLICY_BYTES = FragmentBindingPolicy.SpellingMode+2

fragmentLine	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	suba.w #FRAGMENT_BINDING_POLICY_BYTES, sp
	move.w d0, FragmentBindingPolicy.SpellingMode(sp)
	move.w SCOPE_STATE+layout.State.PreviewBinding(a6), FragmentBindingPolicy.BindingMode(sp)
	; Substitution still interns stable numeric names in inactive records,
	; but only selected records may publish semantic reference metadata.
	movea.l a6, a0
	adda.l #CONDITION_STATE, a0
	tst.w conditionals.State.Active(a0)
	bne.w bindingReady
	move.w #1, SCOPE_STATE+layout.State.PreviewBinding(a6)
bindingReady
	move.l a1, -(sp)
	suba.w #FRAGMENT_SCRATCH, sp
	movea.l sp, a0
	lea MACRO_PLANS(a6), a3
	move.l a3, fragment_binding.Frame.Arena(a0)
	move.l d1, fragment_binding.Frame.Plan(a0)
	move.l templates.Def.HeaderPlan(a2), fragment_binding.Frame.Header(a0)
	moveq #0, d0
	move.w templates.Def.ParamCount(a2), d0
	move.l d0, fragment_binding.Frame.FormalCount(a0)
	lea templates.TEXT(a4), a3
	move.l a3, fragment_binding.Frame.Text(a0)
	lea templates.CallFrame.Ident(a4), a3
	move.l a3, fragment_binding.Frame.Iterator(a0)
	lea templates.TEXT_END0(a4), a3
	move.l a3, fragment_binding.Frame.TextEnds(a0)
	moveq #0, d0
	move.w templates.TEXT_BYTES(a4), d0
	move.l d0, fragment_binding.Frame.TextBytes(a0)
	lea templates.FULL_TEXT(a4), a3
	move.l a3, fragment_binding.Frame.Full(a0)
	moveq #0, d0
	move.w templates.FULL_BYTES(a4), d0
	move.l d0, fragment_binding.Frame.FullBytes(a0)
	move.l templates.CallFrame.Invocation(a4), fragment_binding.Frame.Invocation(a0)
	tst.w FRAGMENT_SCRATCH+4+FragmentBindingPolicy.SpellingMode(sp)
	beq.w lexicalFragments
	movea.l a6, a3
	adda.l #RAW_LINE, a3
	move.l a3, fragment_binding.Frame.Output(a0)
	move.l #fragment_tokenizer.MAX_BYTES, fragment_binding.Frame.Capacity(a0)
	cmpi.w #templates.KIND_EXTERNAL, templates.Def.Kind(a2)
	beq.w statementText
	jsr fragment_binding.run
	bra.w textReady
statementText
	jsr fragment_binding.runLastNamed
textReady
	bne.w bad
	movea.l fragment_binding.Frame.Output(a0), a1
	move.l fragment_binding.Frame.Used(a0), d0
	cmpi.w #templates.FRAGMENT_DISPLAY, FRAGMENT_SCRATCH+4+FragmentBindingPolicy.SpellingMode(sp)
	beq.w publishText
	bsr.w tokenizeLabeledTemplate
	bne.w bad
	bra.w publishRaw
lexicalFragments
	lea FRAGMENT_VIEWS(sp), a3
	move.l a3, fragment_binding.Frame.Output(a0)
	move.l #64*fragment_binding.FRAGMENT_BYTES, fragment_binding.Frame.Capacity(a0)
	cmpi.w #templates.KIND_EXTERNAL, templates.Def.Kind(a2)
	bne.w ordinaryFragments
	jsr fragment_binding.runFragmentsLastNamed
	bra.w fragmentsReady
ordinaryFragments
	jsr fragment_binding.runFragments
fragmentsReady
	bne.w bad
	lea FRAGMENT_REQUEST(sp), a0
	move.l a3, fragment_tokenizer.Frame.Fragments(a0)
	move.l d2, fragment_tokenizer.Frame.Count(a0)
	move.l d1, fragment_tokenizer.Frame.InputBytes(a0)
	lea TOKENS(a6), a3
	move.l a3, fragment_tokenizer.Frame.Tokens(a0)
	move.l #TOKEN_CAPACITY, fragment_tokenizer.Frame.TokenCapacity(a0)
	lea LEXEMES(a6), a3
	move.l a3, fragment_tokenizer.Frame.Lexemes(a0)
	move.l #LEXEME_BYTES, fragment_tokenizer.Frame.LexemeCapacity(a0)
	move.l PROGRAM(a6), fragment_tokenizer.Frame.Program(a0)
	move.l PROGRAM_BYTES(a6), fragment_tokenizer.Frame.ProgramBytes(a0)
	movea.l a6, a1
	adda.l #RAW_LINE, a1
	move.l #fragment_tokenizer.MAX_BYTES, d0
	jsr fragment_tokenizer.runWithSource
	bne.w bad
	movea.l a6, a1
	adda.l #RAW_LINE, a1
	move.l FRAGMENT_REQUEST+fragment_tokenizer.Frame.InputBytes(sp), d2
publishRaw
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	move.l a1, (a0)
	move.l d2, 4(a0)
	clr.l 8(a0)
	move.l d4, RAW_CODE_END-RAW_SOURCE(a0)
	move.l d2, d0
	bsr.w publishTemplateListing
	lea SCOPE_STATE(a6), a0
	jsr scopes.startLine
	bsr.w configureWriter
	move.l FRAGMENT_SCRATCH(sp), writer.Frame.Output(a0)
	move.l #256, writer.Frame.Capacity(a0)
	move.w templates.CallFrame.CallLine(a4), writer.Frame.SourceLine(a0)
	clr.l writer.Frame.Source(a0)
	clr.l writer.Frame.SourceBytes(a0)
	bsr.w writeWithHeadPolicy
	bra.w done
publishText
	bsr.w publishTemplateListing
	moveq #0, d0
	bra.w done
bad
	bsr.w clearRawSource
	moveq #1, d0
	moveq #0, d1
done
	adda.w #FRAGMENT_SCRATCH+4, sp
	move.w FragmentBindingPolicy.BindingMode(sp), SCOPE_STATE+layout.State.PreviewBinding(a6)
	adda.w #FRAGMENT_BINDING_POLICY_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; fragmentLine

; Parse only the contextually selected call/header role from retained lexical rows.
; A5=session frame,A6=scratch. D0/CCR=status; other registers preserved.
initialPlan	.block
	movem.l d1-d7/a0-a4, -(sp)
	bsr.w templateActivity
	beq.w ready
	move.l d0, d5
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	movea.l a6, a2
	adda.l #TEMPLATE_STATE, a2
	jsr templates.role
	tst.l d0
	bne.w roleSelected
	; An expanded typed call can share a package directive's spelling.
	; Select its bound template before discarding the lexical argument plan.
	movea.l a2, a0
	jsr templates.hasCapturedBody
	beq.w ready
	movea.l Frame.Output(a5), a0
	jsr templates.typedCall
	beq.w ready
	moveq #templates.ROLE_CALL, d0
roleSelected
	move.l d0, d4
	cmpi.l #templates.ROLE_CALL, d4
	beq.w callPlan
	btst #templates.CAPTURE_BIT, d5
	beq.w ready
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	cmp.w Frame.SourceIteration(a5), d0
	bne.w bad
	bra.w ordinaryPlan
callPlan
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.hasOpen
	bne.w bodyPlan
	btst #templates.INVOKE_BIT, d5
	beq.w ready
	bra.w ordinaryPlan
bodyPlan
	btst #templates.CAPTURE_BIT, d5
	beq.w ready
	tst.l Frame.PreserveSource(a5)
	bne.w ready  ; fragmentLinePlan owns full spelling for nested template calls
	move.l CAPTURE_RECORD(a6), d0
	beq.w physicalHead
	movea.l d0, a0
	cmpi.l #capture.LINE_ABSENT, capture.Record.LineStatus(a0)
	beq.w ordinaryPlan
	bsr.w capturedLineRecipe
	bra.w headRecipeReady
physicalHead
	bsr.w physicalLineRecipe
headRecipeReady
	bne.w bad
	bsr.w substitutedHeadPlan
	cmpi.l #SUFFIX_ABSENT, d0
	beq.w ordinaryPlan
	tst.l d0
	bne.w bad
	lea MACRO_FRAME(a6), a0
	jsr macro_plans.create
	bne.w bad
	lea LINE_FRAME(a6), a0
	jsr writer.appendPlan
	bne.w bad
	movea.l Frame.Output(a5), a0
	andi.b #$ff-writer.FLAG_PLAN, writer.RecordHeader.Flags(a0)
	ori.b #templates.LINE_PLAN_FLAG, writer.RecordHeader.Flags(a0)
	move.b #templates.TOKEN_LINE_PLAN, writer.PlanToken.Kind-writer.PLAN_TOKEN_BYTES(a0, d1.l)
	bra.w ready
ordinaryPlan
	bsr.w sourceDescriptors
	bne.w bad
	lea MACRO_FRAME(a6), a0
	move.l d1, macro_plans.Frame.Count(a0)
	lea MACRO_PLANS(a6), a1
	move.l a1, macro_plans.Frame.Arena(a0)
	lea MACRO_EVENTS(a6), a1
	move.l a1, macro_plans.Frame.Events(a0)
	bsr.w planSpelling
	lea PACKED_MAP(a6), a1
	move.l a1, macro_plans.Frame.PackedMap(a0)
	move.l LINE_FRAME+writer.Frame.Count(a6), macro_plans.Frame.TokenCount(a0)
	clr.l macro_plans.Frame.RecipeEvents(a0)
	clr.l macro_plans.Frame.RecipeCount(a0)
	movea.l a6, a1
	adda.l #TEMPLATE_STATE, a1
	move.l a0, -(sp)
	movea.l a1, a0
	jsr templates.hasOpen
	movea.l (sp)+, a0
	beq.w planReady
	cmpi.l #1, d4
	bne.w planReady
	bsr.w captureFragments
	bne.w bad
	bsr.w addTemplatePlanSpelling
planReady
	jsr macro_plans.create
	bne.w bad
	lea LINE_FRAME(a6), a0
	jsr writer.appendPlan
	bne.w bad
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; initialPlan

; A1=template state. Borrow this frame's source replay and suspension depth.
setBodyReplay	.block
	move.l Frame.CaptureBody(a5), templates.State.CaptureBody(a1)
	move.w Frame.ExpansionFloor(a5), templates.State.Floor(a1)
	rts
	.bend  ; setBodyReplay

; A5=frontend,A6=scratch. D0/CCR=status, leave ordinary records untouched.
; Layout slots publish their candidates under runtime selection envelopes.
scheduleSplice	.block
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	movea.l a6, a2
	adda.l #TEMPLATE_STATE, a2
	jsr templates.spliceBody
	beq.w reference
	cmpi.l #templates.SPLICE_NAME_EXPECTED, d0
	bne.w done
	lea ExpectedSpliceName, a0
	move.l a0, d1
	movea.l a2, a0
	bsr.w retainLocalFailure
	bra.w done
reference
	tst.l d1
	beq.w ordinary
	tst.l Frame.CaptureBody(a5)
	beq.w bad
	tst.l d1
	bmi.w layoutSplice
	move.l d1, Frame.PendingSplice(a5)
	bra.w ordinary
layoutSplice
	bclr #templates.LAYOUT_LOCAL_BIT, d1
	move.l d1, Frame.PendingStructuredSplice(a5)
	move.l d2, Frame.PendingStructuredChoices(a5)
ordinary
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; scheduleSplice
ExpectedSpliceName	.byte "Expected .splice .name", 0
	.align 2

	.include "frontend_structured.i"
	.include "frontend_generated_capture.i"
	.include "frontend_structured_layout.i"

	.pub
; A0=frontend,D0=candidate cursor. D0/status,D1=handle,D2=next.
nextStructuredChoice	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.nextChoice
	movea.l (sp)+, a0
	rts
	.bend  ; nextStructuredChoice

; A0=frontend. D0/CCR=status; other registers preserved.
enterStructuredLayout	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	moveq #0, d0
	move.w SCOPE_STATE+layout.State.LoopDepth(a0), d0
	adda.l #CONDITION_STATE, a0
	jsr conditionals.enterStructuredReplay
	movea.l (sp)+, a0
	rts
	.bend  ; enterStructuredLayout

; A0=frontend. D0/CCR=status; other registers preserved.
leaveStructuredLayout	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #CONDITION_STATE, a0
	jsr conditionals.leaveStructuredReplay
	movea.l (sp)+, a0
	rts
	.bend  ; leaveStructuredLayout

	.priv

; D0=zero for optional openers, one for ordinary local directives.
; A2=conditional state, D1=selected source. D0/CCR=status,D2=result.
; Preserve D1 and live writer/conditional addresses.
prepareStructuredLocal	.block
	movem.l d1/d3-d4/a0-a3, -(sp)
	move.l d0, d3
	movea.l a2, a3
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.hasCapturedBody
	beq.w ordinary
	movea.l a0, a2
	moveq #0, d2
	tst.l d1
	beq.w testRetained
	bset #templates.LOCAL_SELECTED_BIT, d2
testRetained
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	cmp.w Frame.SourceIteration(a5), d0
	beq.w testBranch
	bset #templates.LOCAL_REPEATED_BIT, d2
testBranch
	tst.w conditionals.State.Deferred(a3)
	beq.w select
	bset #templates.LOCAL_DEFERRED_BIT, d2
select
	moveq #0, d1
	move.w conditionals.State.Depth(a3), d1
	add.w conditionals.State.Deferred(a3), d1
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	tst.l d3
	bne.w local
	jsr templates.optionalLine
	bne.w localFailure
	move.w d2, conditionals.State.OptionalTruth(a3)
	bsr.w queueStructuredWrite
	move.w templates.State.LayoutBranch(a2), d4
	beq.w good
	moveq #STRUCTURED_PRESENT, d0
	cmpi.w #templates.LAYOUT_GUARD, d4
	beq.w branchReady
	moveq #STRUCTURED_IF_PRESENT, d0
branchReady
	moveq #0, d1
	move.w templates.State.LayoutTest(a2), d1
	move.w #1, conditionals.State.LayoutOptional(a3)
	movea.l a5, a0
	bsr.w writeStructuredBranch
	bra.w done
local
	jsr templates.localLine
	bne.w localFailure
	bsr.w queueStructuredWrite
	tst.l d2
	beq.w ordinary
	tst.l Frame.PreserveSource(a5)
	beq.w good
	move.l #-1, Frame.HiddenListingRow(a5)
	bra.w good
ordinary
	moveq #0, d2
good
	moveq #0, d0
	bra.w done
localFailure
	movea.l a2, a0
	bsr.w retainLocalFailure
done
	movem.l (sp)+, d1/d3-d4/a0-a3
	tst.l d0
	rts
	.bend  ; prepareStructuredLocal

; A2=template session,A5=frontend. A queued write precedes its guard record.
queueStructuredWrite	.block
	tst.l templates.State.LayoutSlot(a2)
	beq.w done
	move.l templates.State.LayoutSlot(a2), Frame.PendingLocal(a5)
	move.l templates.State.LayoutValue(a2), Frame.PendingLocalValue(a5)
	move.w templates.State.LayoutCheck(a2), Frame.PendingLocalCheck(a5)
	move.w templates.State.AuthoredLine(a2), Frame.PendingLocalLine(a5)
done
	rts
	.bend  ; queueStructuredWrite

; A2=live conditional state. D0/CCR=status. Preserve D1 selection and
; writer/conditional addresses. An arm switch may keep a pending guard binding.
expireBranchLocals	.block
	moveq #0, d0
	tst.w conditionals.State.LocalBoundary(a2)
	beq.w done
	movem.l d1/d3/a0-a2, -(sp)
	moveq #0, d3
	move.w conditionals.State.LocalBoundary(a2), d3
	moveq #templates.PRUNE_ARM, d2
	move.w conditionals.State.Depth(a2), d0
	add.w conditionals.State.Deferred(a2), d0
	cmp.w d0, d3
	beq.w prune
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr scopes.statementRole
	moveq #templates.PRUNE_CLOSE, d2
	cmpi.l #scopes.KEY_ENDGUARD, d0
	bne.w prune
	moveq #templates.PRUNE_ENDGUARD, d2
prune
	move.l d3, d1
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.pruneLocals
	beq.w pruned
	bsr.w retainLocalFailure
pruned
	movem.l (sp)+, d1/d3/a0-a2
done
	tst.l d0
	rts
	.bend  ; expireBranchLocals

; A0=template session,D1=optional static text. D0/CCR=failure.
retainLocalFailure	.block
	tst.l d1
	beq.w failed
	move.l d1, Frame.PreparationDiagnostic(a5)
	move.l #-1, Frame.PreparationTextBytes(a5)
	move.l Frame.Origin(a5), Frame.PreparationDiagnosticOrigin(a5)
	moveq #0, d0
	move.w templates.State.AuthoredLine(a0), d0
	move.l d0, Frame.PreparationDiagnosticLine(a5)
failed
	moveq #1, d0
	rts
	.bend  ; retainLocalFailure

; A5=frontend,A6=scratch. D0/CCR=0 ordinary or layout-owned,1 explicit
; source failure. Other registers preserved. A selected .error must stop
; preparation before a later rejected record can replace its message.
checkSourceError	.block
	movem.l d1-d2/a0-a3, -(sp)
	tst.w CONDITION_STATE+conditionals.State.Deferred(a6)
	bne.w ordinary
	tst.w CONDITION_STATE+conditionals.State.Uncertain(a6)
	bne.w ordinary
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	cmp.w Frame.SourceIteration(a5), d0
	bne.w ordinary
	movea.l Frame.Output(a5), a0
	jsr scopes.directiveHead
	bne.w ordinary
	tst.b parser_abi.PackedDot.Name+parser_abi.PackedName.Qualifier(a2)
	bne.w ordinary
	movea.l Frame.Package(a5), a1
	cmp.w package.Header.ErrorDirective(a1), d1
	bne.w ordinary
	moveq #0, d0
	move.b writer.RecordHeader.Length(a0), d0
	addq.l #1, d0
	lea 0(a0, d0.l), a1
	lea parser_abi.PRVM_PACKED_DOT_BYTES(a2), a0
	jsr payloads.errorLiteral
	bne.w done
	lea Frame.PreparationText(a5), a1
	move.l a1, Frame.PreparationDiagnostic(a5)
	move.l d1, Frame.PreparationTextBytes(a5)
	move.l Frame.Origin(a5), Frame.PreparationDiagnosticOrigin(a5)
	movea.l Frame.Output(a5), a2
	moveq #0, d2
	move.w writer.RecordHeader.Line(a2), d2
	move.l d2, Frame.PreparationDiagnosticLine(a5)
	tst.l d1
	beq.w rejected
copy
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w copy
rejected
	moveq #1, d0
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a3
	tst.l d0
	rts
	.bend  ; checkSourceError

; A6=scratch. D0/CCR: templates.line activity bits. Other registers preserved.
templateActivity	.block
	move.l a0, -(sp)
	movea.l a6, a0
	adda.l #CONDITION_STATE, a0
	tst.w conditionals.State.Active(a0)
	beq.w preprocessor
	moveq #templates.ALL_ACTIVE, d0
	bra.w done
preprocessor
	jsr conditionals.preprocessorActive
	lsl.l #templates.CAPTURE_BIT, d0
done
	movea.l (sp)+, a0
	rts
	.bend  ; templateActivity

; A5=session,A6=scratch. Create the final plan from retained raw recipes
; after the replay writer has rebound names in current scope.
; D0/CCR=status,D1=normal handle; others kept.
createCapturedRecipe	.block
	.HOTSPOT_ENTER #HOTSPOT_PLAN_BIND
	movem.l d2-d7/a0-a4, -(sp)
	movea.l CAPTURE_RECORD(a6), a4
	.ASSEMBLY_FAILURE_STAGE CapturedPlanRole, d4
	.ASSEMBLY_FAILURE_STAGE CapturedPlanLineStatus, capture.Record.LineStatus(a4)
	.ASSEMBLY_FAILURE_STAGE CapturedPlanLineHandle, capture.Record.RecipeCount(a4)
	.ASSEMBLY_FAILURE_STAGE CapturedPlanBytes, #0
	.ASSEMBLY_FAILURE_STAGE CapturedPlanUsedBefore, MACRO_PLANS+memory.Block.Used(a6)
	.ASSEMBLY_FAILURE_STAGE CapturedPlanBindStatus, #-1
	.ASSEMBLY_FAILURE_STAGE CapturedPlanBoundHandle, #0
	.ASSEMBLY_FAILURE_STAGE CapturedPlanUsedAfter, MACRO_PLANS+memory.Block.Used(a6)
	.ASSEMBLY_FAILURE_STAGE CapturedPlanSelectedHandle, capture.Record.RecipeCount(a4)
	bsr.w capturedLineRecipe
	bne.w bad
	bsr.w addTemplatePlanSpelling
	move.l macro_plans.Frame.RecipeCount(a0), d2
	mulu.w #parser_abi.PRVM_RESULT_RECORD_SIZE, d2
	.ASSEMBLY_FAILURE_STAGE CapturedPlanBytes, d2
	jsr macro_plans.create
	.ASSEMBLY_FAILURE_STAGE CapturedPlanBindStatus, d0
	.ASSEMBLY_FAILURE_STAGE CapturedPlanBoundHandle, d1
	.ASSEMBLY_FAILURE_STAGE CapturedPlanUsedAfter, MACRO_PLANS+memory.Block.Used(a6)
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a4
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_PLAN_BIND
	rts
	.bend  ; createCapturedRecipe

; Preparation-only counterpart of createCapturedRecipe. Returns the existing
; whole-line MacroFrame in A0; no plan arena mutation or borrowed view survives
; its caller's decision. Other registers preserved; D0/CCR=status.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: delegation
capturedLineRecipe	.block
	movem.l d1-d3/a1-a4, -(sp)
	movea.l CAPTURE_RECORD(a6), a4
	tst.l capture.Record.LineStatus(a4)
	bne.w bad
	bsr.w initLineRecipe
	move.l capture.Record.SourceBytes(a4), macro_plans.Row.SpellingEnd+MACRO_EVENTS(a6)
	movea.l a0, a3
	movea.l a4, a1
	movea.l a6, a2
	adda.l #MACRO_RECIPES, a2
	jsr capture.expandRecipes
	move.l a0, macro_plans.Frame.RecipeEvents(a3)
	move.l d0, macro_plans.Frame.RecipeCount(a3)
	jsr capture.spellingView
	move.l a0, macro_plans.Frame.Source(a3)
	move.l d0, macro_plans.Frame.SourceBytes(a3)
	move.l d1, macro_plans.Frame.SpellingStart(a3)
	movea.l a3, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a1-a4
	tst.l d0
	rts
	.bend  ; capturedLineRecipe

; A5=session,A6=scratch. Capture a whole physical line through the shared
; fragment PRVM. A0=initialized macro Frame,D0/CCR=status; others preserved.
; Packed offsets are bound only after the selected numeric head is written.
physicalLineRecipe	.block
	bsr.w initLineRecipe
	bsr.w captureFragments
	rts
	.bend  ; physicalLineRecipe

; Initialize the common zeroed whole-line root and current packed binding.
; A0=macro frame; all other registers preserved, CCR unspecified.
initLineRecipe	.block
	movem.l d0/a1, -(sp)
	lea MACRO_EVENTS(a6), a1
	movea.l a1, a0
	moveq #macro_plans.ROW_BYTES/4-1, d0
clearRow
	clr.l (a0)+
	dbra d0, clearRow
	move.w #parser_abi.PRVM_RESULT_MACRO_LINE, macro_plans.Row.Kind(a1)
	move.l LINE_FRAME+writer.Frame.Count(a6), macro_plans.Row.PackedEnd(a1)
	tst.l macro_plans.Row.PackedEnd(a1)
	bne.w tokensReady
	move.l #-1, macro_plans.Row.Aux2(a1)  ; a blank line has no token zero
tokensReady
	move.l Frame.SourceBytes(a5), macro_plans.Row.SpellingEnd(a1)
	lea MACRO_FRAME(a6), a0
	move.l a1, macro_plans.Frame.Events(a0)
	move.l #1, macro_plans.Frame.Count(a0)
	lea MACRO_PLANS(a6), a1
	move.l a1, macro_plans.Frame.Arena(a0)
	move.l Frame.Source(a5), macro_plans.Frame.Source(a0)
	move.l Frame.SourceBytes(a5), macro_plans.Frame.SourceBytes(a0)
	clr.l macro_plans.Frame.SpellingStart(a0)
	lea PACKED_MAP(a6), a1
	move.l a1, macro_plans.Frame.PackedMap(a0)
	move.l LINE_FRAME+writer.Frame.Count(a6), macro_plans.Frame.TokenCount(a0)
	movem.l (sp)+, d0/a1
	rts
	.bend  ; initLineRecipe

; A0=macro plan frame,A5=session,A6=scratch. Supply the owned opaque view.
; Other registers preserved; CCR unspecified.
planSpelling	.block
	movem.l d0-d1/a1-a2, -(sp)
	movea.l a0, a2
	movea.l CAPTURE_RECORD(a6), a1
	move.l a1, d0
	bne.w captured
	move.l Frame.Source(a5), macro_plans.Frame.Source(a2)
	move.l CODE_END(a6), macro_plans.Frame.SourceBytes(a2)
	clr.l macro_plans.Frame.SpellingStart(a2)
	bra.w done
captured
	jsr capture.spellingView
	move.l a0, macro_plans.Frame.Source(a2)
	move.l d1, macro_plans.Frame.SpellingStart(a2)
	move.l capture.Record.CodeEnd(a1), d0
	sub.l d1, d0
	move.l d0, macro_plans.Frame.SourceBytes(a2)
done
	movea.l a2, a0
	movem.l (sp)+, d0-d1/a1-a2
	rts
	.bend  ; planSpelling

; A0=macro descriptor request. Opaque bytes are copied only by macro_plans.
; Other registers preserved; CCR unspecified.
descriptorSpelling	.block
	movem.l d0-d1/a1-a2, -(sp)
	movea.l a0, a2
	movea.l CAPTURE_RECORD(a6), a1
	move.l a1, d0
	bne.w captured
	move.l Frame.Source(a5), parser_abi.PRVM_FRAME_SOURCE_PTR(a2)
	move.l CODE_END(a6), parser_abi.PRVM_FRAME_SOURCE_LEN(a2)
	clr.l parser_abi.PRVM_MACRO_FRAME_SPELLING_START(a2)
	bra.w done
captured
	jsr capture.spellingView
	move.l a0, parser_abi.PRVM_FRAME_SOURCE_PTR(a2)
	move.l d1, parser_abi.PRVM_MACRO_FRAME_SPELLING_START(a2)
	move.l capture.Record.CodeEnd(a1), d0
	sub.l d1, d0
	move.l d0, parser_abi.PRVM_FRAME_SOURCE_LEN(a2)
done
	movea.l a2, a0
	movem.l (sp)+, d0-d1/a1-a2
	rts
	.bend  ; descriptorSpelling

; A5=session,A6=scratch,D4=trusted selected call/header role. Shared PRVM
; consumes lexical rows and numeric bounds; spelling is an opaque copy view.
; D0/CCR=status,D1=event count; other registers preserved.
sourceDescriptors	.block
	movem.l d2-d7/a0-a4, -(sp)
	suba.w #CALL_VIEW_BYTES, sp
	lea MACRO_REQUEST(a6), a0
	movea.l a0, a1
	moveq #parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE/4-1, d0
clearRequest
	clr.l (a1)+
	dbra d0, clearRequest
	move.l #parser_abi.PRVM_MAGIC_OPRP, parser_abi.PRVM_FRAME_MAGIC(a0)
	move.w #parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE, parser_abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #parser_abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, parser_abi.PRVM_FRAME_ENTRY_KIND(a0)
	move.l LINE_NUMBER(a6), parser_abi.PRVM_FRAME_LINE_NUM(a0)
	bsr.w descriptorSpelling
	move.w d4, parser_abi.PRVM_MACRO_FRAME_SELECTED_ROLE(a0)
	cmpi.l #4, d4
	bne.w selectedRole
	move.w #1, parser_abi.PRVM_MACRO_FRAME_SELECTED_ROLE(a0)
	clr.l parser_abi.PRVM_FRAME_SOURCE_PTR(a0)
	clr.l parser_abi.PRVM_MACRO_FRAME_SPELLING_START(a0)
	move.l LINE_FRAME+writer.Frame.Count(a6), d0
	beq.w outputSourceEmpty
	mulu.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, d0
	lea TOKENS(a6), a1
	move.l writer.Token.End-parser_abi.PRVM_TOKEN_RECORD_SIZE(a1, d0.l), d0
	subq.l #1, d0
outputSourceEmpty
	lea MACRO_REQUEST(a6), a0
	move.l d0, parser_abi.PRVM_FRAME_SOURCE_LEN(a0)
selectedRole
	lea TOKENS(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_TOKEN_PTR(a0)
	move.l LINE_FRAME+writer.Frame.Count(a6), parser_abi.PRVM_FRAME_TOKEN_COUNT(a0)
	move.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, parser_abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a0)
	lea LEXEMES(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_LEXEME_PTR(a0)
	move.l LINE_FRAME+writer.Frame.LexemeBytes(a6), parser_abi.PRVM_FRAME_LEXEME_LEN(a0)
	cmpi.l #4, d4
	beq.w descriptorCall
	cmpi.l #1, d4
	bne.w descriptorTokensReady
descriptorCall
	; Reuse the head-policy projection only through the selected call head.
	; Operand rows retain their physical grammar and opaque spelling.
	lea LINE_FRAME(a6), a0
	lea CALL_TOKENS(sp), a1
	lea CALL_MAP(sp), a2
	moveq #TOKEN_CAPACITY, d0
	moveq #0, d1
	move.w writer.Frame.HeadToken(a0), d1
	addq.l #2, d1  ; selected dot and its composed name
	move.l d1, d3
	bsr.w logicalTokenView
	bne.w bad
	lea MACRO_REQUEST(a6), a0
	move.l a1, parser_abi.PRVM_FRAME_TOKEN_PTR(a0)
	move.l d1, parser_abi.PRVM_FRAME_TOKEN_COUNT(a0)
	move.l d1, d7
	; A composed head's spelling is unresolved. Like generatedPlan's .x,
	; this grammar-only name never enters the writer or scope binder.
	move.b #'x', GRAMMAR_NAME(a6)
	move.l #LEXEME_BYTES+1, parser_abi.PRVM_FRAME_LEXEME_LEN(a0)
normalizeHead
	tst.l d7
	beq.w descriptorTokensReady
	moveq #0, d0
	move.w (a2), d0
	cmp.l d3, d0
	bcc.w descriptorTokensReady
	move.w writer.Token.Reserved(a1), d0
	andi.w #tokenizer.TOKEN_RECIPE_VALID, d0
	beq.w nextHead
	clr.l writer.Token.Kind(a1)
	move.l #LEXEME_BYTES, writer.Token.Offset(a1)
	move.l #1, writer.Token.Length(a1)
nextHead
	adda.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, a1
	addq.l #2, a2
	subq.l #1, d7
	bra.w normalizeHead
descriptorTokensReady
	lea MACRO_REQUEST(a6), a0
	cmpi.l #4, d4
	bne.w packageDescriptors
	lea DirectiveOperandProgram, a1
	move.l a1, parser_abi.PRVM_FRAME_PROGRAM_PTR(a0)
	move.l #DIRECTIVE_OPERAND_BYTES, parser_abi.PRVM_FRAME_PROGRAM_LEN(a0)
	bra.w descriptorProgramReady
packageDescriptors
	movea.l Frame.Package(a5), a1
	move.l package.Header.MacroCall(a1), d1
	move.l package.Header.MacroCallBytes(a1), d2
	cmpi.l #1, d4
	beq.w selectedProgram
	move.l package.Header.MacroHeader(a1), d1
	move.l package.Header.MacroHeaderBytes(a1), d2
selectedProgram
	adda.l d1, a1
	move.l a1, parser_abi.PRVM_FRAME_PROGRAM_PTR(a0)
	move.l d2, parser_abi.PRVM_FRAME_PROGRAM_LEN(a0)
descriptorProgramReady
	lea MACRO_EVENTS(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #64*parser_abi.PRVM_RESULT_RECORD_SIZE, parser_abi.PRVM_FRAME_RESULT_CAPACITY(a0)
	move.l #65536, parser_abi.PRVM_FRAME_STEP_BUDGET(a0)
	moveq #parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE, d0
	.MEMORY_TEMPLATE_WORK #10, #1
	jsr macro_runtime.run
	bne.w bad
	cmpi.l #4, d4
	beq.w restoreDescriptorMap
	cmpi.l #1, d4
	bne.w done
restoreDescriptorMap
	; Restore the physical ordinals expected by the existing packed map.
	move.l d1, d7
	lea MACRO_EVENTS(a6), a1
	lea CALL_MAP(sp), a2
mapDescriptor
	move.l macro_plans.Row.PackedStart(a1), d0
	add.l d0, d0
	moveq #0, d2
	move.w 0(a2, d0.l), d2
	move.l d2, macro_plans.Row.PackedStart(a1)
	move.l macro_plans.Row.PackedEnd(a1), d0
	add.l d0, d0
	move.w 0(a2, d0.l), d2
	move.l d2, macro_plans.Row.PackedEnd(a1)
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_LINE, macro_plans.Row.Kind(a1)
	bne.w nextDescriptor
	move.l macro_plans.Row.Aux2(a1), d0
	cmpi.l #-1, d0
	beq.w nextDescriptor
	add.l d0, d0
	move.w 0(a2, d0.l), d2
	move.l d2, macro_plans.Row.Aux2(a1)
nextDescriptor
	adda.w #macro_plans.ROW_BYTES, a1
	subq.l #1, d7
	bne.w mapDescriptor
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #CALL_VIEW_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a4
	tst.l d0
	rts
	.bend  ; sourceDescriptors

; Cache package-selected fragments only for nested calls captured in a template.
; A0=initial plan frame,A5=session,A6=scratch. D0/CCR=status; preserves others.
captureFragments	.block
	movem.l d1-d2/a1-a3, -(sp)
	movea.l macro_plans.Frame.Events(a0), a1
	move.l macro_plans.Row.SpellingStart(a1), d1
	move.l macro_plans.Row.SpellingEnd(a1), d2
	sub.l d1, d2
	movea.l macro_plans.Frame.Source(a0), a2
	sub.l macro_plans.Frame.SpellingStart(a0), d1
	adda.l d1, a2
	lea macro_runtime.run, a3
	bsr.w requestFragments
	movem.l (sp)+, d1-d2/a1-a3
	rts
	.bend  ; captureFragments

; A2/D2=source span,A3=macro_runtime service. As captureFragments otherwise.
requestFragments	.block
	.include "frontend_fragment_req.i"
	.bend  ; requestFragments

; A0=session,A1=complete packed call,A2=expanded argument spelling,D1=bytes.
; One TKVM pass and the ordinary package macro descriptor program select every
; argument. The fixed numeric head/label stay bound; only operands are rewritten.
; D0/CCR=status,D1=record bytes including its new plan handle; others preserved.
generatedPlan	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.l #GENERATED_BYTES, sp
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a3
	move.l d1, d6
	movea.l Frame.Scratch(a5), a6
	cmpi.l #256-GENERATED_PREFIX_BYTES, d6
	bhi.w bad
	; Validate only the fixed bound prefix, never argument syntax. A leading
	; numeric label may have a colon and may have been inherited by a segment.
	moveq #0, d7
	move.b writer.RecordHeader.Length(a4), d7
	addq.l #1, d7
	cmpi.l #writer.RECORD_HEADER_BYTES+parser_abi.PRVM_PACKED_DOT_BYTES, d7
	blo.w bad
	move.l #-1, Generated.Label(sp)
	lea writer.RECORD_HEADER_BYTES(a4), a0
	cmpi.b #writer.TOKEN_NAME_MAX, (a0)
	bhi.w head
	move.l #writer.RECORD_HEADER_BYTES, Generated.Label(sp)
	adda.w #writer.NAME_TOKEN_BYTES, a0
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_COLON, (a0)
	bne.w head
	addq.l #1, a0
head
	move.l a0, d5
	sub.l a4, d5
	add.l #parser_abi.PRVM_PACKED_DOT_BYTES, d5
	cmp.l d7, d5
	bhi.w bad
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, (a0)
	bne.w bad
	cmpi.b #writer.TOKEN_NAME_MAX, parser_abi.PackedDot.Name(a0)
	bhi.w bad
	move.l d5, Generated.HeadEnd(sp)
	; This temporary grammar head is never passed to the name binder. Keeping
	; the same lexical rows for packing and descriptors removes ordinal merging.
	lea Generated.Source(sp), a0
	move.b #'.', (a0)+
	move.b #'x', (a0)+
	move.b #' ', (a0)+
	movea.l a3, a1
	move.l d6, d0
copySpelling
	tst.l d0
	beq.w lex
	move.b (a1)+, (a0)+
	subq.l #1, d0
	bra.w copySpelling
lex
	lea Generated.Source(sp), a0
	move.l d6, d0
	addq.l #GENERATED_PREFIX_BYTES, d0
	lea TOKENS(a6), a1
	moveq #TOKEN_CAPACITY, d1
	lea LEXEMES(a6), a2
	move.l #LEXEME_BYTES, d2
	movea.l PROGRAM(a6), a3
	move.l PROGRAM_BYTES(a6), d3
	movem.l d4-d7/a4-a6, -(sp)
	jsr tokenizer.tkvmRun68000
	move.l d4, CODE_END(a6)
	movem.l (sp)+, d4-d7/a4-a6
	tst.l d0
	bne.w bad
	cmpi.l #GENERATED_PREFIX_TOKENS, d1
	blo.w bad
	move.l d1, Generated.Count(sp)
	bsr.w configureWriter
	addi.l #GENERATED_PREFIX_TOKENS*writer.TOKEN_BYTES, writer.Frame.Tokens(a0)
	subi.l #GENERATED_PREFIX_TOKENS*writer.TOKEN_BYTES, writer.Frame.TokenBytes(a0)
	subq.l #GENERATED_PREFIX_TOKENS, writer.Frame.Count(a0)
	addq.l #GENERATED_PREFIX_TOKENS*2, writer.Frame.PackedMap(a0)
	lea Generated.Record(sp), a1
	move.l a1, writer.Frame.Output(a0)
	move.l #writer.MAX_LINE, writer.Frame.Capacity(a0)
	move.w writer.RecordHeader.Line(a4), writer.Frame.SourceLine(a0)
	clr.l writer.Frame.Source(a0)
	clr.l writer.Frame.SourceBytes(a0)
	jsr writer.writeValues
	bne.w bad
	sub.l #writer.RECORD_HEADER_BYTES, d1
	move.l Generated.HeadEnd(sp), d5
	move.l d5, d7
	add.l d1, d7
	cmpi.l #writer.MAX_LINE, d7
	bhi.w bad
	lea Generated.Record+writer.RECORD_HEADER_BYTES(sp), a0
	lea 0(a4, d5.l), a1
copyPacked
	tst.l d1
	beq.w map
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bra.w copyPacked
map
	; Writer maps include the end sentinel and shared starts for composite
	; recipes. Translate that complete slice into the already-bound call.
	lea PACKED_MAP(a6), a0
	move.w #writer.RECORD_HEADER_BYTES, (a0)+
	move.l d5, d0
	sub.l #writer.NAME_TOKEN_BYTES, d0
	move.w d0, (a0)+
	sub.l #writer.RECORD_HEADER_BYTES, d5
	move.l Generated.Count(sp), d0
	subq.l #GENERATED_PREFIX_TOKENS, d0
mapArgument
	add.w d5, (a0)+
	dbra d0, mapArgument
	lea MACRO_REQUEST(a6), a0
	movea.l a0, a1
	moveq #parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE/4-1, d0
clearRequest
	clr.l (a1)+
	dbra d0, clearRequest
	move.l #parser_abi.PRVM_MAGIC_OPRP, parser_abi.PRVM_FRAME_MAGIC(a0)
	move.w #parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE, parser_abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #parser_abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, parser_abi.PRVM_FRAME_ENTRY_KIND(a0)
	lea Generated.Source(sp), a1
	move.l a1, parser_abi.PRVM_FRAME_SOURCE_PTR(a0)
	addq.l #GENERATED_PREFIX_BYTES, d6
	move.l CODE_END(a6), parser_abi.PRVM_FRAME_SOURCE_LEN(a0)
	move.w #1, parser_abi.PRVM_MACRO_FRAME_SELECTED_ROLE(a0)
	lea TOKENS(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_TOKEN_PTR(a0)
	move.l Generated.Count(sp), parser_abi.PRVM_FRAME_TOKEN_COUNT(a0)
	move.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, parser_abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a0)
	lea LEXEMES(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_LEXEME_PTR(a0)
	move.l LINE_FRAME+writer.Frame.LexemeBytes(a6), parser_abi.PRVM_FRAME_LEXEME_LEN(a0)
	movea.l Frame.Package(a5), a1
	move.l package.Header.MacroCallBytes(a1), parser_abi.PRVM_FRAME_PROGRAM_LEN(a0)
	adda.l package.Header.MacroCall(a1), a1
	move.l a1, parser_abi.PRVM_FRAME_PROGRAM_PTR(a0)
	lea MACRO_EVENTS(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #64*parser_abi.PRVM_RESULT_RECORD_SIZE, parser_abi.PRVM_FRAME_RESULT_CAPACITY(a0)
	move.l #65536, parser_abi.PRVM_FRAME_STEP_BUDGET(a0)
	moveq #parser_abi.PRVM_MACRO_REQUEST_FRAME_SIZE, d0
	jsr macro_runtime.run
	bne.w bad
	lea MACRO_FRAME(a6), a0
	move.l d1, macro_plans.Frame.Count(a0)
	lea MACRO_EVENTS(a6), a1
	move.l a1, macro_plans.Frame.Events(a0)
	cmpi.l #-1, Generated.Label(sp)
	beq.w noLabel
	clr.l macro_plans.Row.Aux2(a1)  ; map[0] retains the actual numeric label
noLabel
	lea MACRO_PLANS(a6), a1
	move.l a1, macro_plans.Frame.Arena(a0)
	lea Generated.Source(sp), a1
	move.l a1, macro_plans.Frame.Source(a0)
	move.l d6, macro_plans.Frame.SourceBytes(a0)
	clr.l macro_plans.Frame.SpellingStart(a0)
	lea PACKED_MAP(a6), a1
	move.l a1, macro_plans.Frame.PackedMap(a0)
	move.l Generated.Count(sp), macro_plans.Frame.TokenCount(a0)
	clr.l macro_plans.Frame.RecipeEvents(a0)
	clr.l macro_plans.Frame.RecipeCount(a0)
	movea.l a6, a1
	adda.l #TEMPLATE_STATE, a1
	move.l a0, -(sp)
	movea.l a1, a0
	jsr templates.hasOpen
	movea.l (sp)+, a0
	beq.w create
	bsr.w captureFragments
	bne.w bad
create
	jsr macro_plans.create
	bne.w bad
	lea LINE_FRAME(a6), a0
	move.l a4, writer.Frame.Output(a0)
	move.l #writer.MAX_LINE, writer.Frame.Capacity(a0)
	move.w d7, writer.Frame.Used(a0)
	jsr writer.appendPlan
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	adda.l #GENERATED_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; generatedPlan

; Emit the next already-tokenized line of a pending segment invocation.
; A0=Frame. Used=0 when the invocation is exhausted; the physical source
; line counter remains at the following line. D0/CCR=status.
	.pub
; A0=session. D0=current template depth; other registers preserved. CCR unspecified.
expansionDepth	.block
	move.l a1, -(sp)
	movea.l Frame.Scratch(a0), a1
	moveq #0, d0
	adda.l #TEMPLATE_STATE, a1
	move.w templates.State.Depth(a1), d0
	movea.l (sp)+, a1
	rts
	.bend  ; expansionDepth

EXPANSION_NEXT = templates.CURSOR_NEXT
; A0=session,D0=cursor operation,D1=seek offset. Same outputs as templates.cursor.
; Active template source owns its body cursor; parent invocations remain suspended.
expansionCursor	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.cursor
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; expansionCursor

; A0=session,A1=numeric preview. D0=nonzero for an exactly grouped typed
; template actual. Preview dispatch has no invocation or capture side effects.
groupedCall	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	movea.l a1, a0
	lea SCOPE_STATE(a2), a1
	adda.l #TEMPLATE_STATE, a2
	jsr templates.groupedCall
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; groupedCall

; A0=session,A1=numeric writer. D0=existing template role, no semantic action.
templateRole	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	movea.l a1, a0
	lea SCOPE_STATE(a2), a1
	adda.l #TEMPLATE_STATE, a2
	jsr templates.role
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; templateRole

; A0=session,D0=PEEK_NUMERIC or PEEK_AUTHORED_CALL,D1=template body offset,
; A2=disjoint MAX_LINE output. D0/CCR=status,A1=preview,D1=next body offset.
; Authored mode returns D2=net authored credit,D3=source cutoff.
; No semantic scope action; shared template substitution and binder own the view.
previewExpansion	.block
	movem.l d4-d7/a0/a2-a6, -(sp)
	movem.l d2-d3, -(sp)
	suba.w #PREVIEW_BYTES, sp
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	move.l a2, d7
	move.l Frame.Output(a5), Preview.Output(sp)
	move.l Frame.Used(a5), Preview.Used(sp)
	move.l Frame.Origin(a5), Preview.Origin(sp)
	move.l Frame.NameCount(a5), Preview.Names(sp)
	move.l LINE_NUMBER(a6), Preview.Line(sp)
	move.w Frame.RootFile(a5), Preview.Root(sp)
	move.w SCOPE_STATE+layout.State.FirstBound(a6), Preview.FirstBound(sp)
	move.w SCOPE_STATE+layout.State.FirstExplicit(a6), Preview.FirstExplicit(sp)
	move.w SCOPE_STATE+layout.State.PreviewBinding(a6), Preview.BindingMode(sp)
	move.w #1, SCOPE_STATE+layout.State.PreviewBinding(a6)
	move.l a2, Frame.Output(a5)
	tst.l d0
	bne.w authored
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l a2, a1
	lea SCOPE_STATE(a6), a2
	moveq #0, d2
	jsr templates.preview
	bra.w restore
authored
	bsr.w authoredCall
	move.l d2, PREVIEW_BYTES(sp)
	move.l d3, PREVIEW_BYTES+4(sp)
restore
	move.l d0, d6
	move.l Preview.Output(sp), Frame.Output(a5)
	move.l Preview.Used(sp), Frame.Used(a5)
	move.l Preview.Origin(sp), Frame.Origin(a5)
	move.l Preview.Names(sp), Frame.NameCount(a5)
	move.l Preview.Line(sp), LINE_NUMBER(a6)
	move.w Preview.Root(sp), Frame.RootFile(a5)
	move.w Preview.BindingMode(sp), SCOPE_STATE+layout.State.PreviewBinding(a6)
	move.w Preview.FirstBound(sp), SCOPE_STATE+layout.State.FirstBound(a6)
	move.w Preview.FirstExplicit(sp), SCOPE_STATE+layout.State.FirstExplicit(a6)
	movea.l d7, a1
	move.l d6, d0
	adda.w #PREVIEW_BYTES, sp
	movem.l (sp)+, d2-d3
	movem.l (sp)+, d4-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; previewExpansion

; A0=session. A1=current preparation scope; other registers preserved.
scopeState	.block
	movea.l Frame.Scratch(a0), a1
	adda.l #SCOPE_STATE, a1
	rts
	.bend  ; scopeState

; A0=session. A1=current conditional state; other registers preserved.
conditionalState	.block
	movea.l Frame.Scratch(a0), a1
	adda.l #CONDITION_STATE, a1
	rts
	.bend  ; conditionalState

; A0=session. A1/D0=borrowed generated spelling and size, D1=display line
; (zero before/after expansion), D4=source origin. The view expires on the next frontend call.
listingView	.block
	movea.l Frame.Scratch(a0), a1
	adda.l #TEMPLATE_STATE, a1
	move.l templates.State.ListingBytes(a1), d0
	move.l templates.State.ListingLine(a1), d1
	move.l templates.State.Origin(a1), d4
	movea.l templates.State.ListingSource(a1), a1
	rts
	.bend  ; listingView

; A0=session. D1=generated slice,D2=body record key. Others kept.
listingRecord	.block
	move.l a1, -(sp)
	movea.l Frame.Scratch(a0), a1
	adda.l #TEMPLATE_STATE, a1
	move.l templates.State.ListingSlice(a1), d1
	move.l templates.State.ListingKey(a1), d2
	movea.l (sp)+, a1
	rts
	.bend  ; listingRecord

; A0=session. D0/CCR=status,D1=definition identity,A1=invocation borrow.
listingInvocation	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.listingInvocation
	movea.l (sp)+, a0
	rts
	.bend  ; listingInvocation

; A1=borrowed invocation,D1=validated replay listing slice.
setListingInvocation	.block
	move.l d1, templates.CallFrame.Slice(a1)
	rts
	.bend  ; setListingInvocation

; A0=session,A2=visitor,A3=visitor context. Other registers are preserved.
visitListingInvocation	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.visitListingInvocation
	movea.l (sp)+, a0
	rts
	.bend  ; visitListingInvocation

; As visitListingInvocation, with D1/D2 the current template body extent.
visitListingExtent	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.visitListingExtent
	movea.l (sp)+, a0
	rts
	.bend  ; visitListingExtent

; A0=session. A1=borrowed (prepared offset, column) word pairs, D0=count.
; The current frontend publication owns this view until the next record.
listingAnchors	.block
	moveq #0, d0
	move.w Frame.WarningAnchors(a0), d0
	movea.l Frame.Scratch(a0), a1
	adda.l #WARNING_OBSERVATIONS+2, a1
	rts
	.bend  ; listingAnchors

; A0=session. D0/CCR=nonzero for a generated invocation that only displays.
listingSuppressed	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.listingSuppressed
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; listingSuppressed

nextExpansion	.block
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_TEMPLATE
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.Used(a5)
	clr.w Frame.DiagnosticTemplate(a5)
	clr.w Frame.WarningAnchors(a5)
	clr.l Frame.HiddenListingRow(a5)
	clr.w Frame.ListingIncludeExtent(a5)
	tst.l Frame.PendingSplice(a5)
	bne.w nextDone
	tst.l Frame.PendingLocal(a5)
	bne.w nextDone
	tst.l Frame.PendingStructuredSplice(a5)
	bne.w nextDone
	tst.w Frame.PendingTextReadCount(a5)
	bne.w nextDone
	tst.w Frame.SourcePending(a5)
	bne.w nextDone
	movea.l Frame.Scratch(a5), a6
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l Frame.Output(a5), a1
	lea SCOPE_STATE(a6), a2
	bsr.w nextTemplate
	bne.w nextFailed
	tst.l d1
	beq.w nextDone
	bsr.w expandRecord
	bra.w nextDone
nextFailed
	moveq #1, d0
nextDone
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; nextExpansion

	.priv
; A5=session,D0=nested. Let the listing owner observe the queued invocation.
; Preserve all registers used by template dispatch.
observeListingInvocation	.block
	move.l a1, -(sp)
	movea.l Frame.ListingInvocation(a5), a1
	cmpa.w #0, a1
	beq.w done
	move.l a0, -(sp)
	movea.l a5, a0
	jsr (a1)
	movea.l (sp)+, a0
done
	movea.l (sp)+, a1
	rts
	.bend  ; observeListingInvocation

; A0=template state,A1=output,A2=scope; A5=session.
; Protect parent frames suspended by a selected source cursor. Same ABI as next.
nextTemplate	.block
	bsr.w clearRawSource
	move.l a1, -(sp)
	move.w Frame.ExpansionFloor(a5), templates.State.Floor(a0)
	clr.w templates.State.NeedLexical(a0)
	; The retained numeric body may have been bound under any earlier CPU.
	tst.w Frame.PackageChanged(a5)
	bne.w needLexical
	jsr templates.hasCapturedBody
	bne.w needLexical
	movea.l a6, a1
	adda.l #STATEMENT_STATE, a1
	tst.w statements.State.Count(a1)
	beq.w lexicalModeReady
	tst.l Frame.PreserveSource(a5)
	bne.w needLexical
	move.w #templates.LEXICAL_FOR_STATEMENTS, templates.State.NeedLexical(a0)
	bra.w lexicalModeReady
needLexical
	move.w #1, templates.State.NeedLexical(a0)
lexicalModeReady
	movea.l (sp)+, a1
	jmp templates.next
	.bend  ; nextTemplate

; A5=Frame,A6=Scratch. The output holds one generated packed record.
; Reenter template lookup before ordinary preparation; nested calls push a
; child frame and resume the parent when that child drains.
expandRecord	.block
generatedLoop
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_TEMPLATE
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	lea SCOPE_STATE(a6), a1
	jsr templates.bodyOwner
	bne.w failed
	move.l templates.State.Origin(a0), Frame.Origin(a5)
	lea SCOPE_STATE(a6), a0
	jsr scopes.startLine
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	tst.w templates.State.LexicalReady(a0)
	beq.w templateLookup
	tst.l Frame.PreserveSource(a5)
	bne.w lexicalCallPlan
	jsr templates.hasCapturedBody
	bne.w lexicalCallPlan
	movea.l a0, a2
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr templates.knownRole
	cmpi.l #templates.ROLE_CALL, d0
	bne.w lexicalCall
lexicalCallPlan
	bsr.w planExpandedCall
	bne.w failed
lexicalCall
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l a0, a1
	tst.w templates.State.InheritedLabelPresent(a1)
	bne.w lexicalCallReady
	bsr.w setTemplateCallSpelling
lexicalCallReady
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_STATEMENT_CALL
	bsr.w statementInvokeExpanded
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w failed
	cmpi.w #statement_execution.ACTION_EXPANDED, d1
	beq.w nestedCall
templateLookup
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a2
	movea.l a6, a1
	adda.l #TEMPLATE_STATE, a1
	bsr.w setBodyReplay
	bsr.w templateActivity
	jsr templates.line
	bne.w failed
	tst.w d1
	beq.w prepareGenerated
	cmpi.w #templates.ACTION_INVOKE, d1
	bne.w nextGenerated
nestedCall
	moveq #1, d0
	bsr.w observeListingInvocation
	tst.l Frame.PreserveSource(a5)
	beq.w nextGenerated
	tst.w Frame.ListingAuthoredTail(a5)
	beq.w nextGenerated
	tst.w Frame.SourceOwned(a5)
	bne.w nextGenerated
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.suppressListingCall
	beq.w nextGenerated
	tst.w Frame.SourceIteration(a5)
	bne.w nextGenerated
	add.l d0, Frame.ListingCallCredits(a5)
	bvs.w failed
nextGenerated
	clr.w SCOPE_STATE+layout.State.TemplateOwner(a6)
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_TEMPLATE
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l Frame.Output(a5), a1
	lea SCOPE_STATE(a6), a2
	bsr.w nextTemplate
	bne.w failed
	tst.l d1
	bne.w generatedLoop
	clr.l Frame.Used(a5)
	moveq #0, d0
	rts
prepareGenerated
	clr.w SCOPE_STATE+layout.State.TemplateOwner(a6)
	suba.l a3, a3
	bsr.w processRecord
	bne.w failed
	tst.l Frame.PendingSplice(a5)
	bne.w sourceSuspended
	tst.l Frame.PendingLocal(a5)
	bne.w sourceSuspended
	tst.l Frame.PendingStructuredSplice(a5)
	bne.w sourceSuspended
	tst.w Frame.PendingTextReadCount(a5)
	bne.w sourceSuspended
	tst.w Frame.SourcePending(a5)
	bne.w sourceSuspended
	tst.l Frame.Used(a5)
	bne.w prepared
	tst.l Frame.PreserveSource(a5)
	beq.w nextGenerated  ; streamed actions publish directly
	tst.l Frame.HiddenListingRow(a5)
	beq.w failed
prepared
	moveq #0, d0  ; return status flags after testing the published byte count
	rts
failed
	clr.w SCOPE_STATE+layout.State.TemplateOwner(a6)
	moveq #1, d0
	rts
sourceSuspended
	moveq #0, d0
	rts
	.bend  ; expandRecord

; A5=Frame,A6=Scratch, Frame.Output contains one writer record. Apply the
; normal numeric selection, binding and expression path to original or expanded
; records. This routine does not tokenize source or advance the physical line.
processRecord	.block
	clr.w Frame.DiagnosticTemplate(a5)
	clr.l Frame.HiddenListingRow(a5)
	clr.w Frame.ListingIncludeExtent(a5)
	clr.w Frame.WarningAnchors(a5)
	clr.b SCOPE_STATE+scopes.SECTION_STATE+sections.PENDING_BOUNDARY(a6)
	clr.w Frame.OccurrenceCount(a5)
	clr.l SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
	bsr.w clearNameFacts
	.HOTSPOT_ENTER #HOTSPOT_RECORD_PROCESS
	.HOTSPOT_COUNT HOTSPOT_PROCESS_RECORDS, #1
	clr.l Frame.Used(a5)
	clr.w CONDITION_STATE+conditionals.State.LayoutOptional(a6)
	bsr.w inspectStructuredOperands
	bne.w failed
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_DECLARATION
	movea.l Frame.Output(a5), a0
	.HOTSPOT_COUNT_IF_EQ_BYTE writer.RecordHeader.Length(a0), #writer.RECORD_HEADER_BYTES-1, HOTSPOT_PROCESS_EMPTY_INPUTS, #1
	; Scope-private macro records are not portable declaration requests.
	btst #7, 1(a0)
	bne.w declarationReady
	movea.l Frame.Package(a5), a1
	.HOTSPOT_CALL #HOTSPOT_DECLARATION, declaration.normalize
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w failed
declarationReady
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_CONDITIONAL
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	lea SCOPE_STATE(a6), a2
	adda.l #scopes.SCRATCH_BYTES, a2
	move.w Frame.SourceIteration(a5), conditionals.State.Materializing(a2)
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	cmp.w Frame.SourceIteration(a5), d0
	beq.w sourceGuardMode
	clr.w conditionals.State.Materializing(a2)
sourceGuardMode
	clr.w conditionals.State.OptionalTruth(a2)
	moveq #0, d0
	moveq #0, d1
	move.w conditionals.State.Active(a2), d1
	bsr.w prepareStructuredLocal
	bne.w failed
	.MEMORY_DETAIL_BEGIN #2
	.HOTSPOT_CALL #HOTSPOT_CONDITIONAL, selectConditional
	.MEMORY_DETAIL_END #2
	bne.w failed
	bsr.w expireBranchLocals
	bne.w failed
	moveq #1, d0
	bsr.w prepareStructuredLocal
	bne.w failed
	tst.l d2
	bne.w sourceConsumed
	tst.l d1
	bne.w activeLine
	movea.l Frame.Output(a5), a0
	moveq #0, d0
	move.w conditionals.State.PublishBytes(a2), d0
	beq.w consumedWithoutLabel
	; One consumed control becomes its VM-validated numeric label record.
	; Ordinary binding owns lexical identity, readonly checks and normalization.
	addi.w #writer.RECORD_HEADER_BYTES-1, d0
	move.b d0, (a0)
	clr.b 1(a0)
	bra.w activeLine
consumedWithoutLabel
	.HOTSPOT_COUNT HOTSPOT_CONDITION_CONSUMED, #1
	tst.w conditionals.State.Active(a2)
	bne.w discardRecord
	tst.w conditionals.State.Deferred(a2)
	bne.w inactiveSourceControl
	cmpi.b #writer.RECORD_HEADER_BYTES+writer.NAME_TOKEN_BYTES, (a0)
	blo.w inactiveSourceControl
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, writer.RECORD_HEADER_BYTES(a0)
	beq.w inactiveNamespaceHead
	cmpi.b #writer.TOKEN_NAME_MAX, writer.RECORD_HEADER_BYTES(a0)
	bhi.w inactiveSourceControl
inactiveNamespaceHead
	; Preprocessor-visible namespaces own subsequent lexical binding even
	; while assembler conditions suppress values and output.
	movea.l a2, a0
	jsr conditionals.preprocessorActive
	movea.l Frame.Output(a5), a0
	beq.w inactiveSourceControl
	bsr.w classifyOccurrence
	lea SCOPE_STATE(a6), a1
	jsr scopes.inactiveNamespace
	bne.w failed
	move.w Frame.OccurrenceScope(a5), d0
	cmp.w SCOPE_STATE+layout.State.Current(a6), d0
	beq.w inactiveSourceControl
	bsr.w publishOccurrence
inactiveSourceControl
	tst.l Frame.PreserveSource(a5)
	bne.w observeInactiveSource
	tst.w CONDITION_STATE+conditionals.State.Uncertain(a6)
	beq.w discardRecord
observeInactiveSource
	move.l Frame.SourceControl(a5), d0
	beq.w discardRecord
	movea.l d0, a2
	movea.l a0, a1
	movea.l a5, a0
	jsr (a2)
	bne.w failed
	movea.l Frame.Output(a5), a0
discardRecord
	move.b #3, (a0)
	clr.b 1(a0)
	bra.w conditionReady
activeLine
	movea.l a6, a0
	adda.l #CONDITION_STATE, a0
	move.w conditionals.State.Deferred(a0), SCOPE_STATE+layout.State.Deferred(a6)
	tst.w conditionals.State.Deferred(a0)
	beq.w activePreparation
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr scopes.deferredLine
	bne.w failed
	btst #scopes.LEXICAL_BLOCK_BIT, 1(a0)
	bne.w bindLine
	; Null destination rejects selected metadata before applying any event.
	movea.l Frame.Package(a5), a1
	lea SCOPE_STATE(a6), a2
	suba.l a3, a3
	moveq #0, d1
	.HOTSPOT_CALL #HOTSPOT_METADATA, metadata.check
	bne.w failed
activePreparation
	movea.l Frame.Output(a5), a0
	; Private macro hygiene markers belong to scopes, not portable PRVM records.
	move.b 1(a0), d0
	andi.b #scopes.LEXICAL_BLOCK, d0
	bne.w bindLine
	bsr.w checkSourceError
	bne.w failed
	; Splices suspend after this record so the replay owner can restore lexical
	; caller context and drain the captured source through the ordinary frontend.
	bsr.w scheduleSplice
	bne.w failed
	tst.l Frame.PendingSplice(a5)
	bne.w sourceConsumed
	tst.l Frame.PendingStructuredSplice(a5)
	bne.w sourceConsumed
	; Source selection and body restrictions consume normalized active records.
	move.l Frame.SourceControl(a5), d0
	beq.w sourceControlReady
	movea.l d0, a2
	movea.l a5, a0
	movea.l Frame.Output(a5), a1
	.HOTSPOT_CALL #HOTSPOT_SOURCE_CONTROL, (a2)
	bne.w failed
	tst.l d1
	beq.w sourceControlReady
sourceConsumed
	.HOTSPOT_COUNT HOTSPOT_SOURCE_CONSUMED, #1
	lea SCOPE_STATE(a6), a0
	.HOTSPOT_CALL #HOTSPOT_SCOPE_COUNT, scopes.count
	move.l d0, Frame.NameCount(a5)
	movea.l a5, a0
	bsr.w checkLexicalSession
	bne.w failed
	.HOTSPOT_LEAVE #HOTSPOT_RECORD_PROCESS
	rts
sourceControlReady
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	lea SCOPE_STATE(a6), a2
	movea.l Frame.Metadata(a5), a3
	bsr.w metadataAuthority
	.HOTSPOT_CALL #HOTSPOT_METADATA, metadata.check
	bne.w failed
	tst.l d1
	bne.w conditionReady
bindLine
	bsr.w classifyOccurrence
	movea.l Frame.Output(a5), a0
	; Invocation hygiene is a scope-private record. scopes.line removes its
	; marker before normal label normalization; operand roles do not apply.
	btst #scopes.LEXICAL_BLOCK_BIT, 1(a0)
	bne.w scopeLine
	bsr.w configureOutputLexical
	bne.w failed
	lea SCOPE_STATE(a6), a1
	move.l Frame.Capacity(a5), d0
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_CONFIGURATION
	.HOTSPOT_CALL #HOTSPOT_CONFIGURATION, scopes.configurationStatement
	bne.w failed
	bsr.w normalizeStateRecord
	bne.w failed
	bsr.w bindInstructionLine
	bra.w scopedLine
scopeLine
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_SCOPE
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	move.l Frame.Capacity(a5), d0
	.MEMORY_DETAIL_BEGIN #2
	.HOTSPOT_CALL #HOTSPOT_SCOPE_LINE, scopes.line
	.MEMORY_DETAIL_END #2
scopedLine
	clr.l SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
	tst.l d0
	bne.w failed
	bsr.w publishOccurrence
	movea.l Frame.Output(a5), a0
	moveq #0, d0
	move.b (a0), d0
	cmpi.w #9, d0
	blo.w scalarCaptured
	cmpi.b #writer.TOKEN_STRUCT_DECLARATION, 8(a0)
	beq.w captureValue
	cmpi.b #34, 8(a0)
	beq.w captureValue
	cmpi.b #writer.TOKEN_CONDITIONAL_DECLARATION, 8(a0)
	beq.w captureValue
	cmpi.b #writer.TOKEN_MUTABLE_DECLARATION, 8(a0)
	beq.w captureValue
	cmpi.b #writer.TOKEN_UPDATE_FIRST, 8(a0)
	blo.w scalarCaptured
	cmpi.b #writer.TOKEN_UPDATE_LAST, 8(a0)
	bhi.w scalarCaptured
captureValue
	lea SCOPE_STATE(a6), a1
	.MEMORY_DETAIL_BEGIN #2
	.HOTSPOT_CALL #HOTSPOT_VALUE_CAPTURE, imports.captureValue
	.MEMORY_DETAIL_END #2
	bne.w failed
scalarCaptured
conditionReady
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_FILE
	.MEMORY_DETAIL_BEGIN #3
	.HOTSPOT_BSR #HOTSPOT_FILE_LINE, fileLine
	bne.w failed
	tst.l d1
	bne.w preparedLineDone  ; callback published its numeric data
	.MEMORY_STAGE #4
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	lea SCOPE_STATE(a6), a2
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_DATA
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	cmp.w Frame.SourceIteration(a5), d0
	bne.w dataPrepared
	.HOTSPOT_CALL #HOTSPOT_DATA_PREPARE, data_prepare.check
	bne.w failed
dataPrepared
	bsr.w unwrapCheckedData
	bne.w failed
	movea.l Frame.Output(a5), a0
	lea PREPARED_LINE(a6), a1
	movea.l Frame.Package(a5), a2
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_EXPRESSION
	.MEMORY_PREPARATION_INPUT PreparationInput, Frame.Capacity(a5)
	movea.l a6, a4
	adda.l #CONDITION_STATE, a4
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	sub.w Frame.SourceIteration(a5), d0
	or.w conditionals.State.Deferred(a4), d0
	move.w Frame.UpdateRoles(a5), d3
	swap d3
	move.w Frame.AdditiveRoles(a5), d3
	tst.l Frame.PreserveSource(a5)
	bne.w prepareObserved
	suba.l a4, a4
	.HOTSPOT_CALL #HOTSPOT_EXPRESSION_PREPARE, prepare.lineWithRoles
	bra.w preparedExpression
prepareObserved
	movea.l a6, a4
	adda.l #WARNING_OBSERVATIONS, a4
	.HOTSPOT_CALL #HOTSPOT_EXPRESSION_PREPARE, prepare.lineWithRoles
	bne.w preparedExpression
	tst.w (a4)
	beq.w preparedExpression
	bsr.w activeTemplateSource
	bls.w mapLexicalWarningColumns
	tst.w templates.State.LexicalReady(a0)
	bne.w mapLexicalWarningColumns
	bsr.w mapRenderedWarningColumns
	bra.w preparedExpression
mapLexicalWarningColumns
	bsr.w mapWarningColumns
preparedExpression
	.ASSEMBLY_FAILURE_STAGE PreparationInput+PreparationPosition.Status, d0
	bne.w failed
	lea PREPARED_LINE(a6), a0
	movea.l a6, a1
	adda.l #NAME_FACTS, a1
	move.l Frame.Capacity(a5), d0
	jsr nameObservations.append
	bne.w failed
	.MEMORY_STAGE #0
	lea SCOPE_STATE+scopes.SECTION_STATE+sections.PENDING_BOUNDARY(a6), a2
	move.l d1, d3
	moveq #0, d2
	move.b writer.RecordHeader.Length(a2), d2
	beq.w preparedSize
	addq.l #1, d2
	add.l d2, d3
	bcs.w failed
preparedSize
	cmp.l Frame.Capacity(a5), d3
	bhi.w failed
	.HOTSPOT_ENTER #HOTSPOT_PREPARED_COPY
	lea PREPARED_LINE(a6), a0
	movea.l Frame.Output(a5), a1
	move.l d1, d0
copyPrepared
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyPrepared
	tst.l d2
	beq.w copied
copyBoundary
	move.b (a2)+, (a1)+
	subq.l #1, d2
	bne.w copyBoundary
copied
	.HOTSPOT_LEAVE #HOTSPOT_PREPARED_COPY
	move.l d3, Frame.Used(a5)
	tst.l Frame.SwitchPackage(a5)
	beq.w preparedLineDone
	bsr.w switchPackage
	bne.w failed
preparedLineDone
	.HOTSPOT_COUNT_IF_EQ Frame.Used(a5), #writer.RECORD_HEADER_BYTES, HOTSPOT_PROCESS_EMPTY_OUTPUTS, #1
	lea SCOPE_STATE(a6), a0
	.HOTSPOT_CALL #HOTSPOT_SCOPE_COUNT, scopes.count
	move.l d0, Frame.NameCount(a5)
	moveq #0, d0
	bra.w done
failed
	clr.l SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
	bsr.w clearNameFacts
	moveq #1, d0
done
	tst.l d0
	bne.w checked
	movea.l a5, a0
	bsr.w checkLexicalSession
checked
	tst.l d0
	beq.w checkedOk
	clr.l Frame.Used(a5)
checkedOk
	.MEMORY_DETAIL_END #3
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_RECORD_PROCESS
	rts
	.bend  ; processRecord

WarningProjection	.struct
Source	.long ?
SourceBytes	.long ?
Output	.long ?
Capacity	.long ?
CodeEnd	.long ?
LexerStatus	.long ?
LexerOffset	.long ?
FirstBound	.word ?
FirstExplicit	.word ?
Binding	.word ?
SavedWriter	.res writer.FRAME_BYTES
Packed	.res writer.MAX_LINE
	.endstruct
WARNING_PROJECTION_BYTES = WarningProjection.Packed+writer.MAX_LINE

; A0=template state, A5=frontend, A6=scratch. The byte directive produced
; anchor observations but its optional numeric recipe did not retain TKVM
; rows. Recover the map from the already rendered spelling in a disjoint
; writer buffer, without an acquisition or semantic preparation step.
; D0/CCR=0, other registers kept. An unavailable map leaves no caret.
mapRenderedWarningColumns	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l templates.State.ListingSource(a0), d4
	beq.w done
	move.l templates.State.ListingBytes(a0), d5
	beq.w done
	suba.w #WARNING_PROJECTION_BYTES, sp
	movea.l sp, a3
	move.l Frame.Source(a5), WarningProjection.Source(a3)
	move.l Frame.SourceBytes(a5), WarningProjection.SourceBytes(a3)
	move.l Frame.Output(a5), WarningProjection.Output(a3)
	move.l Frame.Capacity(a5), WarningProjection.Capacity(a3)
	move.l Frame.LexerStatus(a5), WarningProjection.LexerStatus(a3)
	move.l Frame.LexerOffset(a5), WarningProjection.LexerOffset(a3)
	move.l CODE_END(a6), WarningProjection.CodeEnd(a3)
	move.w SCOPE_STATE+layout.State.FirstBound(a6), WarningProjection.FirstBound(a3)
	move.w SCOPE_STATE+layout.State.FirstExplicit(a6), WarningProjection.FirstExplicit(a3)
	move.w SCOPE_STATE+layout.State.PreviewBinding(a6), WarningProjection.Binding(a3)
	lea LINE_FRAME(a6), a0
	lea WarningProjection.SavedWriter(a3), a1
	move.l #writer.FRAME_BYTES, d0
	bsr.w copyCaptureBytes
	move.l d4, Frame.Source(a5)
	move.l d5, Frame.SourceBytes(a5)
	lea WarningProjection.Packed(a3), a0
	move.l a0, Frame.Output(a5)
	move.l #writer.MAX_LINE, Frame.Capacity(a5)
	move.w #1, SCOPE_STATE+layout.State.PreviewBinding(a6)
	bsr.w tokenizeLine
	bne.w restore
	bsr.w writeTokens
	bne.w restore
	bsr.w mapWarningColumns
restore
	lea WarningProjection.SavedWriter(a3), a0
	lea LINE_FRAME(a6), a1
	move.l #writer.FRAME_BYTES, d0
	bsr.w copyCaptureBytes
	move.w WarningProjection.Binding(a3), SCOPE_STATE+layout.State.PreviewBinding(a6)
	move.w WarningProjection.FirstBound(a3), SCOPE_STATE+layout.State.FirstBound(a6)
	move.w WarningProjection.FirstExplicit(a3), SCOPE_STATE+layout.State.FirstExplicit(a6)
	move.l WarningProjection.CodeEnd(a3), CODE_END(a6)
	move.l WarningProjection.LexerStatus(a3), Frame.LexerStatus(a5)
	move.l WarningProjection.LexerOffset(a3), Frame.LexerOffset(a5)
	move.l WarningProjection.Capacity(a3), Frame.Capacity(a5)
	move.l WarningProjection.Output(a3), Frame.Output(a5)
	move.l WarningProjection.SourceBytes(a3), Frame.SourceBytes(a5)
	move.l WarningProjection.Source(a3), Frame.Source(a5)
	adda.w #WARNING_PROJECTION_BYTES, sp
done
	movem.l (sp)+, d1-d7/a0-a4
	moveq #0, d0
	rts
	.bend  ; mapRenderedWarningColumns

; Resolve packed anchor offsets while the originating TKVM tokens still live.
; The head token may start after a label added by contextual preparation.
mapWarningColumns	.block
	movem.l d1-d7/a0-a4, -(sp)
	moveq #0, d7
	move.w (a4)+, d7
	move.w d7, Frame.WarningAnchors(a5)
	moveq #0, d6
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d6
	move.l LINE_FRAME+writer.Frame.Count(a6), d5
	lea PACKED_MAP(a6), a2
	moveq #0, d4
	move.l d6, d1
	add.l d1, d1
	move.w 0(a2, d1.l), d4
	lea TOKENS(a6), a3
next
	moveq #0, d2
	move.w 2(a4), d2
	add.w d4, d2
	moveq #0, d3
	move.l d6, d0
find
	cmp.l d5, d0
	bhs.w store
	move.l d0, d1
	add.l d1, d1
	cmp.w 0(a2, d1.l), d2
	beq.w found
	addq.l #1, d0
	bra.w find
found
	mulu.w #writer.TOKEN_BYTES, d0
	move.l writer.Token.Start(a3, d0.l), d3
store
	move.w d3, 2(a4)
	addq.l #prepare.OBSERVATION_BYTES, a4
	subq.w #1, d7
	bne.w next
	movem.l (sp)+, d1-d7/a0-a4
	moveq #0, d0
	rts
	.bend  ; mapWarningColumns
	.pub
; Publish one already-numeric data record from a preparation-only file callback.
; A0=session,A1=record,D0=bytes. No binding, text parsing or expression compilation
; occurs here. Updates Used; caller then appends Output.
; D0/CCR=status; preserves other registers. Input/output may coincide.
data	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.w Frame.OccurrenceCount(a5)
	clr.w Frame.DiagnosticTemplate(a5)
	cmpi.l #4, d0
	blo.w bad
	cmpi.l #writer.MAX_LINE, d0
	bhi.w bad
	cmp.l Frame.Capacity(a5), d0
	bhi.w bad
	move.l d0, Frame.Used(a5)
	movea.l Frame.Output(a5), a2
copy
	move.b (a1)+, (a2)+
	subq.l #1, d0
	bne.w copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; data
	; A0=session,D0=bound iterator ID,D1/D2=scalar low/high. Prepare its
; numeric initializer through the normal shared assignment expression compiler.
ScalarInitializer	.struct
Length	.byte ?
Flags	.byte ?
Line	.word ?
Name	.res writer.NAME_TOKEN_BYTES
Declaration	.byte ?
Value	.res writer.WIDE_NUMBER_BYTES
.endstruct
SCALAR_INITIALIZER_BYTES = ScalarInitializer.Value+writer.WIDE_NUMBER_BYTES
sourceScalar	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	movea.l Frame.Output(a5), a0
	move.b #SCALAR_INITIALIZER_BYTES-1, ScalarInitializer.Length(a0)
	andi.b #writer.FLAG_INDENT, ScalarInitializer.Flags(a0)
	clr.b ScalarInitializer.Name+writer.NameToken.Kind(a0)
	move.w d0, ScalarInitializer.Name+writer.NameToken.Id(a0)
	clr.b ScalarInitializer.Name+writer.NameToken.Qualifier(a0)
	move.b #writer.TOKEN_CONSTANT_DECLARATION, ScalarInitializer.Declaration(a0)
	move.b #writer.TOKEN_WIDE_NUMBER, ScalarInitializer.Value+writer.WideNumberToken.Kind(a0)
	move.l d2, ScalarInitializer.Value+writer.WideNumberToken.High(a0)
	move.l d1, ScalarInitializer.Value+writer.WideNumberToken.Low(a0)
	lea PREPARED_LINE(a6), a1
	movea.l Frame.Package(a5), a2
	jsr prepare.line
	bne.w done
	; Publish through the shared numeric-data owner so graph spans count the
	; initializer exactly as they count the following selected body records.
	move.l d1, d0
	movea.l a5, a0
	lea PREPARED_LINE(a6), a1
	bsr.w data
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; sourceScalar

; A0=session,A1=numeric writer. D0/CCR=status,D1=selected action (0 absent).
; Read-only classification through the same FilePlan owner; no I/O callback.
classifyFile	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	move.l Frame.Output(a5), -(sp)
	move.l a1, Frame.Output(a5)
	bsr.w runFilePlan
	move.l (sp)+, Frame.Output(a5)
	tst.l d0
	bne.w done
	tst.l d1
	beq.w done
	move.l MACRO_EVENTS+parser_abi.PRVM_FILE_ACTION(a6), d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; classifyFile

; A0=session,A1=numeric writer. D0/CCR=1 for an authored source include,
; 0 for another record, or -1 for an invalid file plan. Preserves others.
; Validate the selected path only when the source action actually executes.
authoredInclude	.block
	movem.l d1/a0-a3, -(sp)
	movea.l a0, a3
	movea.l a1, a0
	jsr scopes.directiveHead
	bne.w absent
	lea writer.RECORD_HEADER_BYTES(a1), a0
	cmpa.l a0, a2
	bne.w absent
	tst.b writer.NAME_TOKEN_BYTES(a2)
	bne.w absent
	cmpi.b #writer.RECORD_HEADER_BYTES+writer.NAME_TOKEN_BYTES, (a1)
	bls.w absent
	cmpi.b #writer.RECORD_HEADER_BYTES+writer.NAME_TOKEN_BYTES+2, (a1)
	bne.w select
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_STRING, writer.NAME_TOKEN_BYTES+1(a2)
	bne.w select
	tst.b writer.NAME_TOKEN_BYTES+2(a2)
	beq.w absent  ; an empty quoted target is absent
select
	movea.l a3, a0
	move.l d1, d0
	bsr.w selectFileIdentity
	bmi.w done
	cmpi.l #parser_abi.FILE_ACTION_SOURCE, d0
	bne.w absent
	moveq #1, d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a3
	tst.l d0
	rts
	.bend  ; authoredInclude
	.priv
; A5=frontend,A6=scratch,A0=writer,A1=temporary writer.MAX_LINE bytes.
; D0/CCR=status,A0=FilePlan input,D2=path offset adjustment. Other registers
; preserved. Keep authored records immutable; only the selected file operand
; is unwrapped, and its normal FilePlan still validates the resulting string.
fileOperand	.block
	movem.l d1/d3-d7/a1-a4, -(sp)
	move.l Frame.Origin(a5), Frame.FileOrigin(a5)
	clr.l Frame.FileSearch(a5)
	moveq #0, d2
	movea.l a0, a3
	movea.l a1, a4
	jsr scopes.directiveHead
	bne.w unchanged
	move.l d1, d0
	movea.l a5, a0
	bsr.w selectFileIdentity
	move.l d0, d5
	cmpi.l #parser_abi.FILE_ACTION_SOURCE, d0
	beq.w sourceFile
	cmpi.l #parser_abi.FILE_ACTION_BINARY, d0
	bne.w unchanged
	bra.w fileAction
sourceFile
	btst #capture.UNIQUE_BIT, BOUND_FLAGS(a6)
	beq.w fileAction
	move.l #paths.SEARCH_UNIQUE, Frame.FileSearch(a5)
fileAction
	lea 1+writer.NAME_TOKEN_BYTES(a2), a2
	moveq #0, d7
	move.b (a3), d7
	addq.l #1, d7
	lea 0(a3, d7.l), a1
	move.l a1, d0
	sub.l a2, d0
	cmpi.l #1+writer.NAME_TOKEN_BYTES+1+2+1, d0
	blo.w unchanged
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, (a2)
	bne.w unchanged
	cmpi.b #writer.TOKEN_NAME_MAX, 1(a2)
	bhi.w unchanged
	tst.b 1+writer.NameToken.Qualifier(a2)
	bne.w unchanged
	moveq #0, d0
	move.b 1+writer.NameToken.Id(a2), d0
	lsl.w #8, d0
	move.b 2+writer.NameToken.Id(a2), d0
	lea CallerPathSpelling, a0
	moveq #10, d1
	bsr.w wrapperName
	bne.w unchanged
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_OPEN_PAREN, 1+writer.NAME_TOKEN_BYTES(a2)
	bne.w bad
	lea 2+writer.NAME_TOKEN_BYTES(a2), a0
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_STRING, (a0)
	bne.w bad
	moveq #0, d3
	move.b 1(a0), d3
	beq.w bad
	addq.l #2, d3
	lea 0(a0, d3.l), a1
	move.l a1, d0
	sub.l a3, d0
	addq.l #1, d0
	cmp.l d7, d0
	bne.w bad
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_CLOSE_PAREN, (a1)
	bne.w bad
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.callerOrigin
	beq.w bad
	move.l d0, Frame.FileOrigin(a5)
	move.l #paths.SEARCH_LOCAL, Frame.FileSearch(a5)
	; Only an admitted provider can opt into fallback. Binary callers
	; also need a declaration in the caller's own physical file.
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	cmpi.l #capture.PROVIDER, templates.State.Syntax(a0)
	bne.w unwrap
	cmpi.l #parser_abi.FILE_ACTION_SOURCE, d5
	beq.w fallback
	moveq #0, d0
	move.l Frame.FileOrigin(a5), d1
	bsr.w assetSearch
	bne.w unwrap
fallback
	move.l #paths.SEARCH_FALLBACK, Frame.FileSearch(a5)
unwrap
	movea.l a3, a0
	movea.l a4, a1
	move.l a2, d3
	sub.l a3, d3
prefix
	move.b (a0)+, (a1)+
	subq.l #1, d3
	bne.w prefix
	addq.l #2+writer.NAME_TOKEN_BYTES, a0
	moveq #0, d3
	move.b 1(a0), d3
	addq.l #2, d3
string
	move.b (a0)+, (a1)+
	subq.l #1, d3
	bne.w string
	subq.l #2+writer.NAME_TOKEN_BYTES+1, d7
	subq.l #1, d7
	move.b d7, (a4)
	movea.l a4, a0
	moveq #2+writer.NAME_TOKEN_BYTES, d2
	moveq #0, d0
	bra.w done
unchanged
	movea.l a3, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/d3-d7/a1-a4
	tst.l d0
	rts
	.bend  ; fileOperand

; A5=frontend frame,A6=scratch. D0/CCR=status, other registers preserved.
; Scoped call keys are still lexical here. Strip only the outer annotation
; so ordinary list preparation sees each original expression and its bindings.
unwrapCheckedData	.block
	movem.l d1-d3/a0-a4, -(sp)
	movea.l Frame.Output(a5), a0
	jsr scopes.directiveHead
	bne.w ordinary
	movea.l Frame.Package(a5), a1
	cmp.w package.Header.ByteDirective(a1), d1
	beq.w data
	cmp.w package.Header.WordDirective(a1), d1
	beq.w data
	cmp.w package.Header.LongDirective(a1), d1
	bne.w ordinary
data
	lea 1+writer.NAME_TOKEN_BYTES(a2), a2
	moveq #0, d3
	move.b (a0), d3
	lea 0(a0, d3.l), a3  ; last token must be the outer close
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #2+writer.NAME_TOKEN_BYTES, d0
	blo.w ordinary
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, (a2)
	bne.w ordinary
	cmpi.b #writer.TOKEN_NAME_MAX, 1(a2)
	bhi.w ordinary
	tst.b 1+writer.NameToken.Qualifier(a2)
	bne.w ordinary
	moveq #0, d0
	move.w 1+writer.NameToken.Id(a2), d0
	lea CheckedSpelling, a0
	moveq #7, d1
	bsr.w wrapperName
	bne.w ordinary
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_OPEN_PAREN, 1+writer.NAME_TOKEN_BYTES(a2)
	bne.w bad
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_CLOSE_PAREN, (a3)
	bne.w bad
	lea 2+writer.NAME_TOKEN_BYTES(a2), a4
	cmpa.l a3, a4
	bhs.w bad
	move.b #writer.CHECKED_DATA_QUALIFIER, -1(a2)
copy
	move.b (a4)+, (a2)+
	cmpa.l a3, a4
	blo.w copy
	movea.l Frame.Output(a5), a0
	subq.b #3+writer.NAME_TOKEN_BYTES, (a0)
ordinary
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a4
	tst.l d0
	rts
	.bend  ; unwrapCheckedData

; A6=scratch,D0=source name ID,A0/D1=literal spelling/length. D0/CCR=0
; for the exact folded leaf, other registers preserved. Call keys can retain
; lexical scope prefixes. Only the final component identifies the wrapper.
wrapperName	.block
	move.l d4, -(sp)
	moveq #0, d4
	bsr.w leafName
	movem.l (sp)+, d4
	rts
	.bend  ; wrapperName

; Same inputs. Return -1 on a folded match with different case.
exactTemplateName	.block
	move.l d4, -(sp)
	moveq #1, d4
	bsr.w leafName
	movem.l (sp)+, d4
	rts
	.bend  ; exactTemplateName

leafName	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l a0, a3
	move.l d1, d3
	suba.w #binding_records.ENTRY_BYTES+layout.NAME_BYTES, sp
	sub.w SCOPE_STATE+layout.State.Base(a6), d0
	bcs.w bad
	andi.l #$ffff, d0
	lea SCOPE_STATE+layout.LEXICAL_STATE(a6), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d1
	move.w binding_records.Entry.Length(sp), d1
	cmp.w d3, d1
	blo.w bad
	move.l binding_records.Entry.Name(sp), d0
	lea binding_records.ENTRY_BYTES(sp), a1
	jsr lexical.copyName
	bne.w bad
	adda.l d1, a1
	suba.w d3, a1
	cmp.w d3, d1
	beq.w leaf
	cmpi.b #'.', -1(a1)
	bne.w bad
leaf
	movea.l a3, a0
	move.l d3, d0
	bsr.w equal
	bne.w done
	tst.l d4
	beq.w done
exact
	move.b -(a0), d1
	cmp.b -(a1), d1
	bne.w mismatch
	subq.l #1, d3
	bne.w exact
	bra.w done
mismatch
	moveq #-1, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #binding_records.ENTRY_BYTES+layout.NAME_BYTES, sp
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; leafName
runFilePlan	.block
	movem.l d2-d7/a2-a4, -(sp)
	suba.w #writer.MAX_LINE, sp
	movea.l Frame.Output(a5), a0
	movea.l sp, a1
	bsr.w fileOperand
	bne.w done
	movea.l a0, a4
	move.l d2, d4
	lea MACRO_REQUEST(a6), a0
	movea.l a0, a1
	moveq #parser_abi.PRVM_REQUEST_FRAME_SIZE/4-1, d0
clear
	clr.l (a1)+
	dbra d0, clear
	clr.w (a1)
	move.l #parser_abi.PRVM_MAGIC_OPRP, parser_abi.PRVM_FRAME_MAGIC(a0)
	move.w #parser_abi.PRVM_REQUEST_FRAME_SIZE, parser_abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #parser_abi.PRVM_ENTRY_KIND_PACKED_FILE, parser_abi.PRVM_FRAME_ENTRY_KIND(a0)
	move.l a4, parser_abi.PRVM_FRAME_SOURCE_PTR(a0)
	movea.l a4, a1
	moveq #0, d0
	move.b (a1), d0
	addq.l #1, d0
	lea MACRO_REQUEST(a6), a0
	move.l d0, parser_abi.PRVM_FRAME_SOURCE_LEN(a0)
	movea.l Frame.Package(a5), a1
	move.l package.Header.FilePlanBytes(a1), parser_abi.PRVM_FRAME_PROGRAM_LEN(a0)
	adda.l package.Header.FilePlan(a1), a1
	move.l a1, parser_abi.PRVM_FRAME_PROGRAM_PTR(a0)
	lea MACRO_EVENTS(a6), a1
	move.l a1, parser_abi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #parser_abi.PRVM_RESULT_RECORD_SIZE, parser_abi.PRVM_FRAME_RESULT_CAPACITY(a0)
	move.l #1024, parser_abi.PRVM_FRAME_STEP_BUDGET(a0)
	moveq #parser_abi.PRVM_REQUEST_FRAME_SIZE, d0
	jsr macro_runtime.run
	bne.w done
	tst.l d1
	beq.w done
	add.l d4, MACRO_EVENTS+parser_abi.PRVM_FILE_PATH_OFFSET(a6)
done
	adda.w #writer.MAX_LINE, sp
	movem.l (sp)+, d2-d7/a2-a4
	tst.l d0
	rts
	.bend  ; runFilePlan
	.priv
; PRVM selects a file action from active packed records; native code only
; delegates the resulting bounded path/prefix view to caller-owned I/O.
; A5=session,A6=scratch. D0/CCR=status,D1=handled; preserves other registers.
fileLine	.block
	movem.l d2-d7/a0-a4, -(sp)
	movea.l Frame.Output(a5), a0
	moveq #0, d1
	; Scope lowering already reduced this record to a label observation.
	btst #writer.FLAG_DISPLAY_ADDRESS_BIT, writer.RecordHeader.Flags(a0)
	bne.w good
	bsr.w runFilePlan
	bne.w bad
	tst.l d1
	beq.w good
	cmpi.l #1, d1
	bne.w bad
	movea.l a6, a0
	adda.l #CONDITION_STATE, a0
	tst.w conditionals.State.Deferred(a0)
	bne.w bad  ; deferred branches cannot perform preparation-time file I/O
	cmpi.l #parser_abi.FILE_ACTION_SOURCE, MACRO_EVENTS+parser_abi.PRVM_FILE_ACTION(a6)
	bne.w fileSelected
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d0
	cmp.w Frame.SourceIteration(a5), d0
	bne.w bad  ; unmaterialized loop bodies cannot authorize source acquisition
fileSelected
	move.l Frame.FileInclude(a5), d0
	beq.w bad  ; stand-alone frontends must explicitly supply file I/O
	movea.l d0, a2
	movea.l a5, a0
	lea MACRO_EVENTS(a6), a1
	jsr (a2)
	bne.w bad
	clr.l Frame.Used(a5)
	moveq #1, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a4
	tst.l d0
	rts
	.bend  ; fileLine
	.pub
; Finish one source file without discarding identities shared by the session.
; A0=Frame,D0=nonzero to require explicit modules for file content.
; D0/CCR=status, others preserved. Successful EOF resets local lines.
endFile	.block
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_TEMPLATE
	movem.l a0-a2, -(sp)
	movea.l a0, a2
	movea.l Frame.Scratch(a0), a1
	movea.l a1, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.endFile
	bne.w done
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_CONDITIONAL
	lea SCOPE_STATE(a1), a0
	adda.l #scopes.SCRATCH_BYTES, a0
	jsr conditionals.endFile
	bne.w done
	lea SCOPE_STATE(a1), a0
	adda.l #scopes.SCRATCH_BYTES, a0
	jsr conditionals.reset
	bne.w done
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_SCOPE
	lea SCOPE_STATE(a1), a0
	jsr scopes.endFile
	bne.w done
	movea.l a2, a0
	bsr.w checkLexicalSession
	bne.w done
	move.l #1, LINE_NUMBER(a1)
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; endFile
; Finalize scoped identities before lexical scratch is released. A0=Frame,
; A1=packed records,D0=record bytes. D0/CCR=status; other registers preserved.
complete	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	move.l d0, d7
	bsr.w completeBegin
	bne.w done
	movea.l a6, a1
	move.l d7, d0
	bsr.w completeLayouts
	bne.w done
	bsr.w completeLayoutsEnd
	bne.w done
	movea.l a6, a1
	move.l d7, d0
	bsr.w completeOutputs
	bne.w done
	bsr.w completeBindings
	bne.w done
	movea.l a6, a1
	move.l d7, d0
	bsr.w completeRecords
	bne.w done
	bsr.w completeEnd
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; complete

; Staged completion uses the same phases as complete: Begin, all Layouts
; batches, LayoutsEnd, all Outputs batches, Bindings, all Records batches, End.
; A0=Frame throughout; batch APIs additionally take A1=mutable complete records,
; D0=bytes. No batch view survives a call. D0/CCR=status; others preserved.
completeBegin	.block
	movem.l a0-a2, -(sp)
	movea.l a0, a2
	movea.l Frame.Metadata(a0), a0
	jsr metadata.complete
	bne.w done
	movea.l Frame.Scratch(a2), a0
	adda.l #SCOPE_STATE, a0
	jsr scopes.finishBegin
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeBegin

completeLayouts	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	movea.l a1, a0
	lea SCOPE_STATE(a2), a1
	jsr scopes.finishLayouts
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeLayouts

completeLayoutsEnd	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	lea SCOPE_STATE(a2), a0
	jsr scopes.finishLayoutsEnd
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeLayoutsEnd

completeOutputs	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	movea.l a1, a0
	lea SCOPE_STATE(a2), a1
	jsr scopes.finishOutputs
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeOutputs

completeBindings	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	lea SCOPE_STATE(a2), a0
	jsr scopes.finishBindings
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeBindings

completeRecords	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	movea.l a1, a0
	lea SCOPE_STATE(a2), a1
	jsr scopes.finishRecords
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeRecords

completeEnd	.block
	movem.l a0-a2, -(sp)
	movea.l a0, a2
	movea.l Frame.Scratch(a0), a0
	adda.l #SCOPE_STATE, a0
	jsr scopes.finishEnd
	bne.w done
	; Final member acquisition may add identities after the last source line.
	jsr scopes.count
	move.l d0, Frame.NameCount(a2)
	moveq #0, d0
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; completeEnd
; A0=Frame. D0=serialized table/payload bytes,D1=parameter count.
; Other registers preserved. Preparation scratch remains live.
parameterBytes	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #SCOPE_STATE+layout.VALUE_STATE, a0
	jsr preparationValues.parameterBytes
	movea.l (sp)+, a0
	rts
	.bend  ; parameterBytes
; A0=Frame,A1=destination,D0=exact serialized bytes. Copy numeric table and
; immutable payload before scratch release. Compound offsets are payload-relative.
; D0/CCR=status; other registers preserved. No runtime pointers are serialized.
copyParameters	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #SCOPE_STATE+layout.VALUE_STATE, a0
	jsr preparationValues.copyParameters
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; copyParameters
; A0=Frame,A1=ordered prepared records,D0=bytes. Index numeric block spans
; in its independent Block, before lexical scratch is released.
; D0/CCR=status,D1=span count; all other registers preserved.
indexBlocks	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	move.l a2, d1
	beq.w indexBad
	; Retire spelling pages; the numeric index has independent ownership.
	lea SCOPE_STATE+layout.LEXICAL_STATE(a2), a0
	jsr lexical.retireNames
	lea SCOPE_STATE+scopes.INDEX(a2), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l SCOPE_STATE+layout.State.ArenaUsed(a2)
	movea.l a1, a0
	lea SCOPE_STATE+scopes.INDEX(a2), a1
	jsr blocks.index
	bra.w indexDone
indexBad
	moveq #0, d1
	moveq #1, d0
indexDone
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; indexBlocks
; A0=Frame,A1=ordered records,D0=bytes,D1=indexed span count. Select blocks
; from numeric references while the preparation metadata still exists.
; D0/CCR=status; other registers preserved.
selectBlocks	.block
	movem.l d2/a0-a4, -(sp)
	movea.l Frame.Scratch(a0), a2
	movea.l Frame.Package(a0), a4
	movea.l a1, a0
	lea SCOPE_STATE(a2), a2
	movea.l scopes.INDEX+memory.Block.Pointer(a2), a1
	jsr blocks.select
	movem.l (sp)+, d2/a0-a4
	tst.l d0
	rts
	.bend  ; selectBlocks
; A0=already begun Frame with its validated immutable full capsule and live scratch.
; Restore this session's package grammar control after another session ends.
; Rebind template parser callbacks to this Frame after descriptor moves/swaps;
; a copied Frame must be activated before its templates invoke the frontend.
; Does not reset symbols, templates or lexical state. D0/CCR=status;
; other registers preserved. No control-table pointer outlives its package.
activate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a0), a6
	move.l a6, d0
	beq.w bad
	tst.l PROGRAM(a6)
	beq.w bad
	movea.l Frame.Package(a5), a4
	move.l a4, d0
	beq.w bad
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	move.l a5, templates.State.ParserContext(a0)
	bsr.w activateGrammar
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; activate

; End a streaming session. A0=Frame. Clears scratch-resident pointers and resets
; grammar control state before the caller frees scratch. D0=0. Preserves other
; registers; CCR reflects D0.
finish	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #0, d7
	movea.l Frame.Scratch(a0), a6
	move.l a6, d0
	beq.w resetControl
	bsr.w checkLexicalSession
	move.l d0, d7
	movea.l a6, a0
	adda.l #STATEMENT_STATE, a0
	jsr statement_session.finish
	movea.l a6, a0
	adda.l #STATEMENT_EXECUTION, a0
	jsr statement_execution.finish
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.finish
	lea MACRO_PLANS(a6), a0
	jsr macro_plans.finish
	lea SCOPE_STATE(a6), a0
	jsr scopes.release
	lea PROFILE_NAMES(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea PROFILE_SEARCH(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea PROFILE_LINE(a6), a0
	jsr memory.release
	clr.l PROGRAM(a6)
	clr.l PROGRAM_BYTES(a6)
	clr.l PACKAGE_BASE(a6)
	clr.l DICTIONARY_COUNT(a6)
	lea LINE_FRAME(a6), a1
	moveq #10-1, d0
clearFrame
	clr.l (a1)+
	dbra d0, clearFrame
resetControl
	suba.l a0, a0
	suba.l a1, a1
	moveq #0, d0
	moveq #0, d1
	jsr expression.configure
	moveq #-1, d0
	moveq #-1, d1
	jsr expression.configureBuiltins
	moveq #0, d0
	jsr control.tkvmSetStepBudget68000
	moveq #0, d0
	jsr control.setCaseRule
	moveq #0, d0
	moveq #0, d1
	suba.l a0, a0
	jsr control.tkvmSetProgramStateTable68000
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; finish
	.priv
; A5=frontend Frame,A6=preparation scratch. One caller-owned policy spans
; operand proof and scope publication only. Every exit releases the policy.
bindInstructionLine	.block
	movem.l a0-a3, -(sp)
	suba.w #scopes.REFERENCE_POLICY_BYTES, sp
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	move.l Frame.Capacity(a5), d0
	bsr.w observeInstructionNames
	bne.w done
	lea SCOPE_STATE(a6), a2
	movea.l sp, a3
	.MEMORY_DETAIL_BEGIN #2
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_OPERAND_ROLES
	move.l a4, -(sp)
	movea.l a6, a4
	adda.l #NAME_FACTS, a4
	move.l Frame.Capacity(a5), d0
	.HOTSPOT_CALL #HOTSPOT_OPERAND_BIND, operand_binding.lineWithDiagnostic
	movea.l (sp)+, a4
	.MEMORY_DETAIL_END #2
	bne.w done
	tst.l d1
	beq.w publishScope
	moveq #0, d0
	move.w d1, d0
	subq.l #1, d0
	swap d1
	andi.l #$ffff, d1
	movea.l a5, a0
	bsr.w captureDiagnosticSpelling
publishScope
	move.w scopes.ReferencePolicy.Additive(sp), Frame.AdditiveRoles(a5)
	move.w scopes.ReferencePolicy.Update(sp), Frame.UpdateRoles(a5)
	.ASSEMBLY_FAILURE_STAGE PreparationStage, #PREP_SCOPE
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	movea.l sp, a2
	move.l Frame.Capacity(a5), d0
	.MEMORY_DETAIL_BEGIN #2
	.HOTSPOT_CALL #HOTSPOT_SCOPE_LINE, scopes.lineWithReferences
	.MEMORY_DETAIL_END #2
done
	adda.w #scopes.REFERENCE_POLICY_BYTES, sp
	movem.l (sp)+, a0-a3
	tst.l d0
	rts
	.bend  ; bindInstructionLine

	.pub
; A0=frontend,D0=token offset in its current writer record,D1=nonzero
; package template offset. D0/CCR=0 captured,1 unavailable; others kept.
; Borrow source bytes only long enough to copy one bounded diagnostic spelling.
captureDiagnosticSpelling	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Frame.Scratch(a5), a6
	move.l d0, d7
	move.w d1, d4
	beq.w bad
	movea.l Frame.Output(a5), a0
	moveq #0, d0
	move.b writer.RecordHeader.Length(a0), d0
	addq.w #1, d0
	cmp.l d0, d7
	bhs.w bad
	movea.l a0, a1
	adda.w d0, a1
	jsr operand_binding.instructionHead
	bne.w bad
	move.l a0, d3
	sub.l Frame.Output(a5), d3
	sub.l d3, d7
	bcs.w bad
	moveq #0, d6
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d6
	move.l LINE_FRAME+writer.Frame.Count(a6), d5
	cmpi.l #TOKEN_CAPACITY, d5
	bhi.w bad
	cmp.l d5, d6
	bhs.w bad
	lea PACKED_MAP(a6), a2
	move.l d6, d0
	add.l d0, d0
	moveq #0, d1
	move.w 0(a2, d0.l), d1
	add.l d1, d7
find
	cmp.l d5, d6
	bhs.w bad
	move.l d6, d0
	add.l d0, d0
	cmp.w 0(a2, d0.l), d7
	beq.w found
	addq.l #1, d6
	bra.w find
found
	lea TOKENS(a6), a3
	move.l d6, d0
	mulu.w #writer.TOKEN_BYTES, d0
	adda.l d0, a3
	cmpi.w #tokens.KIND_REGISTER, writer.Token.Kind(a3)
	bhi.w bad
	move.l writer.Token.Start(a3), d3
	move.l writer.Token.End(a3), d7
	cmp.w LINE_FRAME+writer.Frame.HeadToken(a6), d6
	bne.w span
	; A qualified unknown head can occupy several joined lexical tokens.
dotted
	addq.l #2, d6
	cmp.l d5, d6
	bhs.w span
	lea writer.TOKEN_BYTES(a3), a4
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a4)
	bne.w span
	cmp.l writer.Token.Start(a4), d7
	bne.w span
	lea writer.TOKEN_BYTES(a4), a3
	cmpi.w #tokens.KIND_REGISTER, writer.Token.Kind(a3)
	bhi.w span
	move.l writer.Token.End(a4), d0
	cmp.l writer.Token.Start(a3), d0
	bne.w span
	move.l writer.Token.End(a3), d7
	bra.w dotted
span
	move.l d3, d6
	bsr.w rawSourceView
	bne.w bad
	move.l d2, d3
	move.l d1, d2
	move.l d6, d0
	move.l d7, d1
	jsr syntaxView.rawSpan
	bne.w bad
	cmpi.l #DIAGNOSTIC_SPELLING_BYTES, d1
	bhi.w bad
	movea.l a1, a0
	lea Frame.DiagnosticSpelling(a5), a1
	move.l d1, d0
	bsr.w copyCaptureBytes
	move.w d1, Frame.DiagnosticLength(a5)
	move.w d4, Frame.DiagnosticTemplate(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureDiagnosticSpelling
	.priv

; Transient facts never survive a source record or failed publication.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: facade
clearNameFacts	.block
	move.l a0, -(sp)
	movea.l a6, a0
	adda.l #NAME_FACTS, a0
	clr.w (a0)
	clr.w Frame.AdditiveRoles(a5)
	clr.w Frame.UpdateRoles(a5)
	movea.l (sp)+, a0
	rts
	.bend  ; clearNameFacts

; Capture source-form boundaries before rewriting, then observe the original
; lexical view after the adapter releases its facet workspace. No name spelling
; is recovered from bound symbols or promoted register identities.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: delegation
observeInstructionNames	.block
	movem.l d1-d7/a0-a4, -(sp)
	suba.w #nameSource.FRAME_BYTES, sp
	movea.l sp, a4
	jsr nameObservations.demand
	bne.w bad
	tst.l d1
	beq.w ordinary
	move.l d1, nameSource.Frame.Demand(a4)
	clr.l nameSource.Frame.Captured(a4)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	tst.w templates.State.Depth(a0)
	beq.w lexicalReady
	tst.w templates.State.LexicalReady(a0)
	beq.w bad
lexicalReady
	lea TOKENS(a6), a0
	move.l a0, nameSource.Frame.Tokens(a4)
	move.l LINE_FRAME+writer.Frame.Count(a6), nameSource.Frame.Count(a4)
	lea LEXEMES(a6), a0
	move.l a0, nameSource.Frame.Lexemes(a4)
	move.l LINE_FRAME+writer.Frame.LexemeBytes(a6), nameSource.Frame.LexemeBytes(a4)
	lea PACKED_MAP(a6), a0
	move.l a0, nameSource.Frame.PackedMap(a4)
	movea.l a6, a0
	adda.l #NAME_FACTS, a0
	move.l a0, nameSource.Frame.Facts(a4)
	movea.l Frame.Output(a5), a0
	move.l a0, nameSource.Frame.Record(a4)
	moveq #0, d0
	move.b (a0), d0
	addq.l #1, d0
	movea.l a0, a1
	adda.l d0, a1
	jsr operand_binding.instructionHead
	tst.l d0
	bne.w bad
	move.l a0, d2
	sub.l Frame.Output(a5), d2
	moveq #0, d0
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d0
	add.l d0, d0
	lea PACKED_MAP(a6), a0
	moveq #0, d1
	move.w 0(a0, d0.l), d1
	sub.l d1, d2
	bmi.w bad
	cmpi.l #writer.NAME_TOKEN_BYTES+1, d2
	bhi.w bad
	move.l d2, nameSource.Frame.PackedBias(a4)
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	lea nameSource.capture, a2
	movea.l a4, a3
	move.l Frame.Capacity(a5), d0
	jsr operand_surface.lineWithVisitor
	bne.w bad
	movea.l a4, a0
	jsr nameSource.collect
	bra.w done
ordinary
	movea.l Frame.Output(a5), a0
	movea.l Frame.Package(a5), a1
	move.l Frame.Capacity(a5), d0
	jsr operand_surface.line
	bra.w done
bad
	moveq #1, d0
done
	adda.w #nameSource.FRAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; observeInstructionNames

	.include "frontend_template_spelling.i"

; Current logical line storage belongs to frontend scratch, never a TKVM
; private frame. Clearing does not change any tokenizer or binding policy.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: facade
clearRawSource	.block
	move.l a0, -(sp)
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	clr.l (a0)+
	clr.l (a0)+
	clr.l (a0)+
	clr.l (a0)
	movea.l (sp)+, a0
	rts
	.bend  ; clearRawSource

; A5=session,A6=scratch. Return A0=template state and compare active depth
; with the floor of this source cursor. LS denotes physical source ownership.
activeTemplateSource	.block
	move.l d0, -(sp)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	move.w templates.State.Depth(a0), d0
	cmp.w Frame.ExpansionFloor(a5), d0
	movem.l (sp)+, d0
	rts
	.bend  ; activeTemplateSource

; A5=session,A6=scratch. D0/status,A0=borrowed source,D1=bytes,D2=origin.
; Physical/retained sources keep their own extent; templates publish the actual
; reconstructed caller-owned line. No spelling is read from policy-folded names.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: delegation
rawSourceView	.block
	movem.l d3/a1, -(sp)
	bsr.w activeTemplateSource
	bls.w physical
	tst.w templates.State.LexicalReady(a0)
	beq.w bad
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	move.l 4(a0), d1
	move.l 8(a0), d2
	movea.l (a0), a0
	bra.w validate
physical
	move.l CAPTURE_RECORD(a6), d0
	beq.w callerSource
	movea.l d0, a1
	jsr capture.spellingView
	move.l d1, d2
	move.l d0, d1
	bra.w validate
callerSource
	movea.l Frame.Source(a5), a0
	move.l Frame.SourceBytes(a5), d1
	moveq #0, d2
validate
	move.l a0, d3
	beq.w bad
	tst.l d1
	beq.w bad
	add.l d1, d3
	bcs.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3/a1
	tst.l d0
	rts
	.bend  ; rawSourceView

; D0=shared directive role. D0/CCR=1 requires original lexical spelling,
; 0 ordinary. Capture and dispatch use the same bounded core policy.
; @opforge-owner: opforge.assembler.prepare.frontend
; @opforge-role: delegation
requiresLexicalView	.block
	cmpi.l #scopes.KEY_EXTERN, d0
	beq.w required
	cmpi.l #scopes.KEY_EXPORT, d0
	beq.w required
	cmpi.l #scopes.KEY_LINKLIB, d0
	beq.w required
	cmpi.l #scopes.KEY_OUTPUT, d0
	beq.w required
	cmpi.l #scopes.KEY_MAPFILE, d0
	beq.w required
	cmpi.l #scopes.KEY_EXPORT_SECTIONS, d0
	beq.w required
	cmpi.l #scopes.KEY_SECTION, d0
	beq.w required
	cmpi.l #scopes.KEY_REGION, d0
	beq.w required
	cmpi.l #scopes.KEY_PLACE, d0
	beq.w required
	cmpi.l #scopes.KEY_PACK, d0
	beq.w required
	cmpi.l #scopes.KEY_USE, d0
	beq.w required
	moveq #0, d0
	rts
required
	moveq #1, d0
	rts
	.bend  ; requiresLexicalView

; A5=Frame. D1=metadata scope authority; physical include provenance still
; applies within the selected source row. All other registers preserved.
metadataAuthority	.block
	moveq #0, d1
	tst.w Frame.RootFile(a5)
	beq.w done
	tst.w Frame.MetadataScope(a5)
	bmi.w done
	beq.w sequential
	moveq #metadata.SCOPE_ROOT, d1
	rts
sequential
	moveq #metadata.SCOPE_ENTRY_FILE, d1
done
	rts
	.bend  ; metadataAuthority

; Install the selected output/geometry borrow before configuration and scope
; dispatch. Typed numeric callers outside this frontend retain borrow zero. Captured
; bodies must regenerate their lexical view through the existing required recipe.
; D0 is the role of this unchanged record in the current scope (zero is
; ordinary), or -1 for a capture or line without a prior lookup.
configureOutputLexical	.block
	movem.l d1-d3/a0-a3, -(sp)
	clr.l SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	tst.l d0
	bpl.w classified
	jsr scopes.statementRole
classified
	cmpi.l #scopes.KEY_MAPFILE, d0
	beq.w metadataOutput
	cmpi.l #scopes.KEY_EXPORT_SECTIONS, d0
	bne.w selectedRole
metadataOutput
	move.l d0, d3
	lea SCOPE_STATE(a6), a2
	movea.l Frame.Metadata(a5), a3
	bsr.w metadataAuthority
	jsr metadata.checkScope
	bne.w bad
	move.l d3, d0
selectedRole
	bsr.w requiresLexicalView
	beq.w ordinary
	moveq #1, d0
	bsr.w borrowOutputLexical
	bne.w bad
	move.l a2, SCOPE_STATE+scopes.SECTION_STATE+sections.State.OutputLexical(a6)
ordinary
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; configureOutputLexical

; A5=frontend,A6=scratch. Canonicalize selected extended state syntax before
; ordinary scoped references process the remaining scalar operands.
normalizeStateRecord	.block
	movem.l d1-d3/a0-a4, -(sp)
	bsr.w structuredStateHead
	bne.w ordinary
	moveq #0, d0
	bsr.w borrowOutputLexical
	bne.w done
	movea.l a2, a0
	movea.l Frame.Output(a5), a1
	movea.l Frame.Package(a5), a2
	lea lookupStateArgument, a3
	movea.l a6, a4
	move.l d2, d0
	move.l Frame.Capacity(a5), d1
	jsr stateOptions.normalize
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a4
	tst.l d0
	rts
	.bend  ; normalizeStateRecord

; A5=frontend. D0/CCR=0 for the selected keyed or positional state head,
; D2=raw prefix bytes. Read-only; A0/A2/D1 scratch.
structuredStateHead	.block
	movea.l Frame.Package(a5), a2
	tst.l package.Header.StatePlan(a2)
	beq.w absent
	movea.l Frame.Output(a5), a0
	jsr scopes.directiveHead
	bne.w absent
	move.l a2, d2
	sub.l a0, d2
	addi.l #writer.NAME_TOKEN_BYTES+1, d2
	movea.l Frame.Package(a5), a2
	move.l d1, d0
	jsr packageState.find
	bne.w absent
	cmpi.w #packageState.POSITIONAL, packageState.Directive.Shape(a0)
	blo.w absent
	moveq #0, d0
	rts
absent
	moveq #1, d0
	rts
	.bend  ; structuredStateHead

; Borrow the frontend's lexical rows and a disjoint copy of its writer record.
; D0 nonzero requires whole source; A2=Lexical on success. State enum atoms can
; use retained lexemes when the capture did not preserve whole source.
borrowOutputLexical	.block
	movem.l d1-d4/a0-a1/a3, -(sp)
	move.l d0, d4
	bsr.w activeTemplateSource
	bls.w available
	tst.w templates.State.LexicalReady(a0)
	beq.w bad
available
	movea.l a6, a2
	adda.l #OUTPUT_LEXICAL, a2
	bsr.w rawSourceView
	beq.w sourceReady
	tst.l d4
	bne.w bad
	suba.l a0, a0
	moveq #0, d1
	moveq #0, d2
sourceReady
	move.l a0, outputMetadata.Lexical.Source(a2)
	move.l d1, outputMetadata.Lexical.SourceBytes(a2)
	move.l d2, outputMetadata.Lexical.SpellingStart(a2)
	move.l a5, outputMetadata.Lexical.Frontend(a2)
	move.w Frame.MetadataScope(a5), outputMetadata.Lexical.ModuleScope(a2)
	move.l Frame.ResolveLibrary(a5), outputMetadata.Lexical.ResolveLibrary(a2)
	move.l Frame.VisitLibraryNamespace(a5), outputMetadata.Lexical.VisitLibraryNamespace(a2)
	move.l #scopes.bindOrigin, outputMetadata.Lexical.BindPrepareName(a2)
	move.l #invokeOutputPrepare, outputMetadata.Lexical.RunPrepare(a2)
	move.l #outputDescriptors, outputMetadata.Lexical.Describe(a2)
	lea TOKENS(a6), a0
	move.l a0, outputMetadata.Lexical.Tokens(a2)
	move.l LINE_FRAME+writer.Frame.Count(a6), outputMetadata.Lexical.TokenCount(a2)
	lea LEXEMES(a6), a0
	move.l a0, outputMetadata.Lexical.Lexemes(a2)
	move.l LINE_FRAME+writer.Frame.LexemeBytes(a6), outputMetadata.Lexical.LexemeBytes(a2)
	lea PACKED_MAP(a6), a0
	move.l a0, outputMetadata.Lexical.PackedMap(a2)
	movea.l Frame.Output(a5), a0
	movea.l a2, a3
	jsr scopes.directiveHead
	bne.w bad
	move.l a2, d2
	sub.l a0, d2
	movea.l a3, a2
	moveq #0, d3
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d3
	add.l d3, d3
	lea PACKED_MAP(a6), a1
	moveq #0, d1
	move.w 0(a1, d3.l), d1
	sub.l d1, d2
	bmi.w bad
	cmpi.l #writer.NAME_TOKEN_BYTES+1, d2
	bhi.w bad
	move.l d2, outputMetadata.Lexical.PackedBias(a2)
	moveq #0, d1
	move.b (a0), d1
	addq.l #1, d1
	move.l d1, outputMetadata.Lexical.Bytes(a2)
	lea outputMetadata.Lexical.Packed(a2), a1
copy
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a1/a3
	tst.l d0
	rts
	.bend  ; borrowOutputLexical

; A0=output lexical view,A1=scope,A2=call-name token,A3=named argument rows,
; D0=count,D1=call line. The template owner copies all inputs before returning.
invokeOutputPrepare	.block
	movem.l a0/a4, -(sp)
	movea.l outputMetadata.Lexical.Frontend(a0), a4
	movea.l Frame.Scratch(a4), a0
	adda.l #TEMPLATE_STATE, a0
	move.l Frame.Origin(a4), templates.State.Origin(a0)
	jsr templates.invokeNamed
	movem.l (sp)+, a0/a4
	tst.l d0
	rts
	.bend  ; invokeOutputPrepare

; A0=borrowed OutputLexical. D0/status,D1=count,A1=descriptor rows;
; all other registers preserved. No record or spelling outlives this call.
outputDescriptors	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	movea.l outputMetadata.Lexical.Frontend(a0), a5
	movea.l Frame.Scratch(a5), a6
	moveq #4, d4
	bsr.w sourceDescriptors
	lea MACRO_EVENTS(a6), a1
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; outputDescriptors

; A0=frontend Frame. D0/CCR=sticky lexical/dependency status; others kept.
; Check before publication or release so boolean fallbacks cannot hide failure.
checkLexicalSession	.block
	movem.l a0-a1, -(sp)
	movea.l Frame.Scratch(a0), a1
	move.l a1, d0
	beq.w done
	tst.w SCOPE_STATE+layout.State.DependencyFailed(a1)
	beq.w lexicalStatus
	moveq #1, d0
	bra.w done
lexicalStatus
	lea SCOPE_STATE+layout.LEXICAL_STATE(a1), a0
	jsr lexical.check
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; checkLexicalSession

; A4=validated capsule,A6=scratch. Rebuild the index and head cache in place.
; The caller proves the dictionary fits the reserved catalog capacity.
configure	.block
	movea.l a4, a0
	movea.l a6, a1
	adda.l #STATEMENT_HEAD_NAMES, a1
	jsr statement_heads.configure
	bne.w done
	lea PACKAGE_BUCKETS(a6), a0
	move.l #256-1, d0
clearBuckets
	clr.l (a0)+
	dbra d0, clearBuckets
	movea.l a4, a0
	jsr names.begin
	move.l a4, PACKAGE_BASE(a6)
	move.l package.Header.DictionaryCount(a4), d6
	move.l d6, DICTIONARY_COUNT(a6)
	movea.l a6, a3
	adda.l #SCRATCH_BYTES, a3
dictLoop
	tst.l d6
	beq.w indexDictionary
	jsr names.next
	move.l a2, d2
	sub.l a4, d2
	move.l d2, Node.Entry(a3)
	addq.l #8, a3
	subq.l #1, d6
	bra.w dictLoop
; Insert backwards so duplicate folded spellings retain original first-match order.
indexDictionary
	move.l DICTIONARY_COUNT(a6), d6
indexLoop
	tst.l d6
	beq.w activatePackage
	subq.l #8, a3
	movea.l a4, a2
	adda.l Node.Entry(a3), a2
	moveq #0, d0
	move.w package.DictionaryEntry.Length(a2), d0
	lea package.DICTIONARY_ENTRY_BYTES(a2), a0
	bsr.w hash
	lsl.l #2, d0
	lea PACKAGE_BUCKETS(a6), a1
	adda.l d0, a1
	move.l (a1), Node.Next(a3)
	move.l a3, d0
	sub.l a6, d0
	move.l d0, (a1)
	subq.l #1, d6
	bra.w indexLoop
activatePackage
	bsr.w activateGrammar
done
	tst.l d0
	rts
	.bend  ; configure

; A4=capsule,A6=scratch. Install the active grammar and save the TKVM view.
activateGrammar	.block
	movea.l a4, a0
	adda.l package.Header.ExpressionPlan(a4), a0
	move.l package.Header.ExpressionPlanBytes(a4), d0
	movea.l a6, a1
	adda.l #EXPRESSION_WORK, a1
	move.l #expression.WORKSPACE_BYTES, d1
	jsr expression.configure
	moveq #0, d0
	move.w package.Header.BuiltinLenName(a4), d0
	moveq #0, d1
	move.w package.Header.BuiltinSplitName(a4), d1
	jsr expression.configureBuiltins
	movea.l a4, a0
	jsr tokenizer_capsule.activate
	bne.w done
	move.l a1, PROGRAM(a6)
	move.l d1, PROGRAM_BYTES(a6)
done
	rts
	.bend  ; activateGrammar

; A5=frontend,A6=scratch. Refresh the package borrows of initialized owners.
attachPackage	.block
	movea.l Frame.Package(a5), a1
	lea SCOPE_STATE(a6), a0
	move.w package.Header.EndDirective(a1), layout.State.EndDirective(a0)
	jsr scopes.configureLoops
	adda.l #scopes.STRUCT_STATE, a0
	jsr structs.configure
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	move.l a5, templates.State.ParserContext(a0)
	move.l a1, templates.State.Package(a0)
	rts
	.bend  ; attachPackage

	.pub
; A0=session,A1=numeric preview. D0/CCR nonzero for a possible CPU change,
; including malformed controls to validate if reached. No package activation.
classifyCpuTransition	.block
	movem.l d1/a0-a1, -(sp)
	movea.l Frame.Package(a0), a0
	moveq #0, d1
	move.b writer.RecordHeader.Length(a1), d1
	addq.l #1, d1
	bsr.w cpuTransition
	movem.l (sp)+, d1/a0-a1
	rts
	.bend  ; classifyCpuTransition

	.priv
; A0=package,A1=record,D1=bytes. D0/CCR=0 no change,1 transition,-1 malformed.
; D1 is the canonical target on transition. A1 advances over the record.
cpuTransition	.block
	move.b writer.RecordHeader.Flags(a1), d0
	andi.b #writer.FLAG_LAYOUT+writer.FLAG_OMIT, d0
	bne.w unchanged
	subi.l #writer.RECORD_HEADER_BYTES, d1
	lea writer.RECORD_HEADER_BYTES(a1), a1
	cmpi.l #parser_abi.PRVM_PACKED_LABEL_BYTES, d1
	blo.w unchanged
	cmpi.b #writer.TOKEN_NAME_MAX, parser_abi.PackedName.Kind(a1)
	bhi.w directive
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_COLON, parser_abi.PRVM_PACKED_LABEL_COLON(a1)
	bne.w unchanged
	adda.w #parser_abi.PRVM_PACKED_LABEL_BYTES, a1
	subq.l #parser_abi.PRVM_PACKED_LABEL_BYTES, d1
directive
	cmpi.l #parser_abi.PRVM_PACKED_DOT_BYTES, d1
	blo.w unchanged
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, parser_abi.PackedDot.Kind(a1)
	bne.w unchanged
	cmpi.b #writer.TOKEN_NAME_MAX, parser_abi.PackedDot.Name+parser_abi.PackedName.Kind(a1)
	bhi.w unchanged
	tst.b parser_abi.PackedDot.Name+parser_abi.PackedName.Qualifier(a1)
	bne.w unchanged
	move.w parser_abi.PackedDot.Name+parser_abi.PackedName.Id(a1), d0
	cmp.w package.Header.CpuDirective(a0), d0
	bne.w unchanged
	cmpi.l #parser_abi.PRVM_PACKED_DOT_BYTES+parser_abi.PRVM_PACKED_NAME_BYTES, d1
	bne.w bad
	adda.w #parser_abi.PRVM_PACKED_DOT_BYTES, a1
	cmpi.b #writer.TOKEN_NAME_MAX, parser_abi.PackedName.Kind(a1)
	bhi.w bad
	tst.b parser_abi.PackedName.Qualifier(a1)
	bne.w bad
	moveq #0, d1
	move.w parser_abi.PackedName.Id(a1), d1
	cmp.w package.Header.CpuName(a0), d1
	beq.w unchanged
	moveq #1, d0
	rts
unchanged
	moveq #0, d0
	rts
bad
	moveq #-1, d0
	rts
	.bend  ; cpuTransition

; A5=frontend,A6=scratch. Activate a selected packed CPU control after
; ordinary record preparation, before binding any subsequent record.
; D0/CCR=status; other registers preserved. The directive remains published
; so layout can reset target state at the same position during every pass.
switchPackage	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l Frame.Package(a5), a0
	movea.l Frame.Output(a5), a1
	move.l Frame.Used(a5), d1
	bsr.w cpuTransition
	beq.w unchanged
	bmi.w bad
	move.l d1, d2
	move.w SCOPE_STATE+layout.State.LoopDepth(a6), d1
	sub.w Frame.SourceIteration(a5), d1
	bne.w bad
	tst.w SCOPE_STATE+layout.State.Deferred(a6)
	bne.w retained
	move.l d2, d0
	movea.l Frame.SwitchPackage(a5), a2
	jsr (a2)
	bne.w bad
	move.l a1, d0
	beq.w bad
	cmp.w package.Header.CpuName(a1), d2
	bne.w bad
	movea.l Frame.Package(a5), a0
	move.w package.Header.NameCount(a0), d0
	cmp.w package.Header.NameCount(a1), d0
	bne.w bad
	move.l package.Header.NameDomain(a0), d0
	cmp.l package.Header.NameDomain(a1), d0
	bne.w bad
	move.l package.Header.NameDomainLow(a0), d0
	cmp.l package.Header.NameDomainLow(a1), d0
	bne.w bad
	move.l DICTIONARY_CAPACITY(a6), d0
	cmp.l package.Header.DictionaryCount(a1), d0
	blo.w bad
	movea.l a1, a4
	bsr.w configure
	bne.w bad
	move.l a4, Frame.Package(a5)
	bsr.w attachPackage
	move.w #1, Frame.PackageChanged(a5)
	bra.w unchanged
retained
	; Runtime selection owns this record. Keep binding subsequent source
	; against the current frontend package until a definite switch.
	move.w #1, Frame.DeferredCpu(a5)
unchanged
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	rts
	.bend  ; switchPackage

	.pub
; A0=session,A1=validated immutable capture record. D0/CCR=assignment hint1/0.
; Translate bounded TKVM punctuation or a dictionary name; shared PRVM owns
; operator recognition. The capture remains immutable and unbound.
; All other registers preserved; no binding, values or source mutation.
updateRole	.block
	movem.l d1-d4/a0-a3, -(sp)
	subq.l #8, sp
	movea.l a0, a3
	movea.l a1, a2
	moveq #0, d4
	move.b capture.Record.Count(a1), d4
	cmpi.l #2, d4
	blo.w absent
	lea capture.HEADER_BYTES(a1), a0
	cmpi.w #1, writer.Token.Kind(a0)
	bhi.w absent
	adda.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, a0
	subq.l #1, d4
	cmpi.w #1, writer.Token.Kind(a0)
	bls.w namedOperator
	cmpi.l #3, d4
	bls.w countReady
	moveq #3, d4
countReady
	movea.l sp, a2
	move.l d4, d3
	subq.w #1, d3
kind
	move.w writer.Token.Kind(a0), d0
	cmpi.w #255, d0
	bhi.w absent
	move.b d0, (a2)+
	adda.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, a0
	dbra d3, kind
classify
	movea.l Frame.Package(a3), a1
	move.l package.Header.DeclarationPlan(a1), d0
	adda.l d0, a1
	movea.l sp, a0
	move.l d4, d0
	jsr declaration_parser.classifyAssignment
	bra.w done
namedOperator
	cmpi.l #2, d4
	blo.w absent
	moveq #0, d4
	move.w writer.Token.Kind+parser_abi.PRVM_TOKEN_RECORD_SIZE(a0), d4
	tst.w writer.Token.Reserved(a0)
	bne.w absent
	move.l writer.Token.Offset(a0), d1
	move.l capture.Record.LexemeBytes(a2), d2
	sub.l d1, d2
	bcs.w absent
	move.l writer.Token.Length(a0), d0
	cmp.l d0, d2
	blo.w absent
	moveq #0, d2
	move.b capture.Record.Count(a2), d2
	mulu.w #parser_abi.PRVM_TOKEN_RECORD_SIZE, d2
	adda.l #capture.HEADER_BYTES, a2
	adda.l d2, a2
	adda.l d1, a2
	movea.l a2, a0
	movea.l Frame.Scratch(a3), a1
	bsr.w lookupPackage
	bne.w absent
	tst.l d2
	bne.w absent
	clr.b (sp)
	move.w d1, writer.NameToken.Id(sp)
	clr.b writer.NameToken.Qualifier(sp)
	move.b d4, writer.DECLARATION_MARKER(sp)
	moveq #writer.DECLARATION_VALUE, d4
	bra.w classify
absent
	moveq #0, d0
done
	addq.l #8, sp
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; updateRole
; A0=session,A1=bounded directive leaf,D0=bytes. D0/CCR=declaration role
; (immutable/mutable),0 other. Other registers preserved; dictionary lookup is read-only.
; Configuration selection uses package identity only; PRVM still parses the
; complete declaration after the selected capture record is materialized.
declarationRole	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a2
	movea.l a1, a0
	movea.l Frame.Scratch(a2), a1
	bsr.w lookupPackage
	bne.w absent
	tst.l d2
	bne.w absent
	movea.l Frame.Package(a2), a0
	move.l package.Header.DeclarationPlan(a0), d0
	adda.l d0, a0
	move.l d1, d0
	jsr declaration_parser.selectIdentity
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; declarationRole
; A0=session,A1=bounded directive leaf,D0=bytes. Canonical package loop role.
; Read-only selection shares the PRVM envelope selector; no expression parsing.
loopRole	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a2
	movea.l a1, a0
	movea.l Frame.Scratch(a2), a1
	bsr.w lookupPackage
	bne.w absent
	tst.l d2
	bne.w absent
	movea.l Frame.Package(a2), a1
	move.l package.Header.LoopPlan(a1), d0
	adda.l d0, a1
	move.l d1, d0
	jsr loop_parser.selectIdentity
	bra.w done
absent
	moveq #parser_abi.PRVM_LOOP_ORDINARY, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; loopRole
; A0=session,A1=bounded directive leaf,D0=bytes. Shared file action or zero.
fileRole	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a2
	movea.l a1, a0
	movea.l Frame.Scratch(a2), a1
	bsr.w lookupPackage
	bne.w absent
	tst.l d2
	bne.w absent
	move.l d1, d0
	movea.l a2, a0
	bsr.w selectFileIdentity
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; fileRole

	.priv
; A0=session,D0=directive identity. D0/CCR=action,0 absent,-1 invalid.
; D1 and A0 clobbered.
selectFileIdentity	.block
	movea.l Frame.Package(a0), a0
	move.l package.Header.FilePlanBytes(a0), d1
	adda.l package.Header.FilePlan(a0), a0
	jmp file_parser.selectIdentity
	.bend  ; selectFileIdentity

; Writer's optional member callback: A0=writer.Frame,A1=current token.
; D0=0 member/1 ordinary/2 invalid,D1=base ID,D2=field ID,D3=base qualifier;
; CCR=D0. Preserve D4-D7/A2-A6; inspect only captured lexical storage.
bindMember	.block
	movem.l a2-a3, -(sp)
	movea.l writer.Frame.Context(a0), a2
	movea.l PACKAGE_BASE(a2), a2
	lea lookupPackage, a3
	jsr members.bind
	movem.l (sp)+, a2-a3
	tst.l d0
	rts
	.bend  ; bindMember

; Read-only package dictionary lookup. A0/D0=bounded bytes,A1=scratch.
; D0=0 found/1 absent,D1=name,D2=qualifier,D3=roles; CCR=D0.
; Preserve D4-D7/A2-A6; no source symbols or scope state are touched.
lookupPackage	.block
	moveq #0, d3
	bra.w lookupDictionary
	.bend  ; lookupPackage

; Same dictionary lookup for package-owned state argument spellings.
; This callback preserves the original dictionary-owner borrow in A1.
lookupStateArgument	.block
	movem.l d2-d3/a1, -(sp)
	moveq #-1, d3
	bsr.w lookupDictionary
	movem.l (sp)+, d2-d3/a1
	tst.l d0
	rts
	.bend  ; lookupStateArgument

lookupDictionary	.block
	movem.l d4-d7/a2-a6, -(sp)
	move.l d3, d5
	movea.l a1, a6
	movea.l a0, a2
	move.l d0, d6
	bsr.w hash
	lsl.l #2, d0
	lea PACKAGE_BUCKETS(a6), a1
	move.l 0(a1, d0.l), d7
next
	tst.l d7
	beq.w absent
	movea.l a6, a4
	adda.l d7, a4
	movea.l PACKAGE_BASE(a6), a3
	adda.l Node.Entry(a4), a3
	cmp.w package.DictionaryEntry.Length(a3), d6
	bne.w advance
	movea.l a2, a0
	lea package.DICTIONARY_ENTRY_BYTES(a3), a1
	move.l d6, d0
	bsr.w equal
	bne.w advance
	btst #package.DICTIONARY_STATE_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	sne d0
	cmp.b d5, d0
	bne.w advance
	btst #package.DICTIONARY_CPU_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	bne.w advance
	moveq #0, d1
	move.w package.DictionaryEntry.Name(a3), d1
	moveq #0, d2
	move.b package.DictionaryEntry.Qualifier(a3), d2
	moveq #0, d3
	move.b package.DictionaryEntry.Roles(a3), d3
	moveq #0, d0
	bra.w done
advance
	move.l Node.Next(a4), d7
	bra.w next
absent
	moveq #1, d0
done
	movem.l (sp)+, d4-d7/a2-a6
	tst.l d0
	rts
	.bend  ; lookupDictionary
; Writer callback ABI: lexical bytes A0/D0, D2=leading-name role;
; outputs D1=id,D2=qualifier,D0/status.
; A1=Scratch context. Preserves D3-D7/A2-A6.
bind	.block
	.HOTSPOT_ENTER #HOTSPOT_NAME_BIND
	movem.l d3-d7/a2-a6, -(sp)
	.MEMORY_BIND_SAMPLE_BEGIN
	movea.l a1, a6
	movea.l a3, a5  ; writer cursor before dictionary lookup repurposes A3
	movea.l a0, a2
	move.l d0, d6
	move.l d2, d5
	; The shared writer has already selected the physical statement head.
	; Admit its stored spelling before statement execution tests its row count;
	; retain the ordinary package identity unless a dot-template probe selects it.
	movea.l a6, a4
	adda.l #SCOPE_STATE, a4
	tst.l layout.State.DependencyResolve(a4)
	beq.w headAdmitted
	tst.w layout.State.PreviewBinding(a4)
	bne.w headAdmitted
	adda.l #scopes.IMPORT_STATE, a4
	tst.w imports.COUNT(a4)
	beq.w headAdmitted
	cmpi.l #writer.BIND_ROLE_INLINE_HEAD, d5
	beq.w admitHead
	cmpi.l #2, d5  ; leading-dot directive/template head
	beq.w admitHead
	cmpi.l #1, d5
	bne.w headAdmitted
	tst.w LINE_FRAME+writer.Frame.HeadToken(a6)
	bne.w headAdmitted
admitHead
	movea.l a6, a4
	adda.l #CONDITION_STATE, a4
	tst.w conditionals.State.Active(a4)
	beq.w headAdmitted
	movea.l a6, a4
	adda.l #TEMPLATE_STATE, a4
	tst.w templates.State.Open(a4)
	bne.w headAdmitted
	tst.w templates.State.ExternalOpen(a4)
	bne.w headAdmitted
	tst.w templates.State.Skipping(a4)
	bne.w headAdmitted
	movea.l a6, a4
	adda.l #STATEMENT_STATE, a4
	tst.w statements.State.Open(a4)
	bne.w headAdmitted
	tst.w statements.State.Skipping(a4)
	bne.w headAdmitted
	cmpi.l #2, d5
	beq.w templateHead
	lea SCOPE_STATE(a6), a0
	movea.l a2, a1
	move.l d6, d0
	moveq #1, d1
	jsr imports.admitWildcardHead
	bne.w bad
templateHead
	; Admission may load a provider. Only a dot head that actually matched
	; a package entry needs to ask whether a template shadows that entry.
	movem.l d1-d2/a3, -(sp)
	moveq #0, d0
	bsr.w templateIdentity
	movem.l (sp)+, d1-d2/a3
headAdmitted
	tst.l d2
	beq.w packageName
	cmpi.l #2, d2
	beq.w packageName
	cmpi.l #writer.BIND_ROLE_TEXT_NAME, d2
	beq.w textName
	cmpi.l #writer.BIND_ROLE_WIDTH, d2
	beq.w packageName
	cmpi.l #writer.BIND_ROLE_PACKAGE_NAME, d2
	beq.w packageName
	cmpi.l #writer.BIND_ROLE_STATE_ARGUMENT, d2
	beq.w packageName
	cmpi.l #writer.BIND_ROLE_MEMBER_NAME, d2
	beq.w syntaxMember
	cmpi.l #writer.BIND_ROLE_CALL_NAME, d2
	beq.w syntaxMember
	cmpi.l #writer.BIND_ROLE_INLINE_HEAD, d2
	beq.w packageName
	; writeValues has no declaration frontier. A first-column operand must
	; use ordinary value binding, just like subsequent operands.
	moveq #0, d0
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d0
	cmp.l LINE_FRAME+writer.Frame.Count(a6), d0
	beq.w packageName
	; A leading assignment destination is a declaration even when the
	; body of a template indents it. Package vocabulary such as NAME
	; or VERSION must not turn it into a statement head.
	cmpi.l #tokens.KIND_OP_EQ, LINE_FRAME+writer.Frame.NextKind(a6)
	beq.w findSymbol
	; Column-one names are declarations even when their spelling also occurs
	; in the package dictionary (for example, an `end` branch label).
	movea.l LINE_FRAME+writer.Frame.Output(a6), a4
	btst #0, 1(a4)
	beq.w findSymbol
	movea.l a6, a4
	adda.l #SCOPE_STATE+scopes.STRUCT_STATE, a4
	tst.w structs.State.Active(a4)
	bne.w findSymbol
	movea.l a6, a4
	adda.l #TEMPLATE_STATE, a4
	move.l a0, -(sp)
	movea.l a4, a0
	jsr templates.hasOpen
	movea.l (sp)+, a0
	beq.w packageName
	movea.l LINE_FRAME+writer.Frame.Output(a6), a4
	btst #0, 1(a4)
	beq.w findSymbol
packageName
	movea.l a2, a0
	move.l d6, d0
	bsr.w hash
	move.l d0, d4
	lsl.l #2, d0
	lea PACKAGE_BUCKETS(a6), a1
	move.l 0(a1, d0.l), d7
findPackage
	tst.l d7
	beq.w findSymbol
	movea.l a6, a4
	adda.l d7, a4
	movea.l PACKAGE_BASE(a6), a3
	adda.l Node.Entry(a4), a3
	cmp.w (a3), d6
	bne.w advance
	movea.l a2, a0
	lea 6(a3), a1
	move.l d6, d0
	bsr.w equal
	bne.w advance
	btst #package.DICTIONARY_CPU_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	beq.w regularFacet
	cmpi.l #writer.BIND_ROLE_PACKAGE_NAME, d5
	beq.w entryFound
	bra.w advance
regularFacet
	cmpi.l #writer.BIND_ROLE_PACKAGE_NAME, d5
	bne.w callFacet
	; Detached capsules keep the current CPU in their ordinary dictionary.
	movea.l PACKAGE_BASE(a6), a1
	move.w package.Header.CpuName(a1), d0
	cmp.w package.DictionaryEntry.Name(a3), d0
	bne.w advance
	bra.w entryFound
callFacet
	; Explicit calls and package-generated call envelopes must agree on
	; callee identity. Keep the same spelling available as a user symbol.
	cmpi.b #package.DICTIONARY_OPERAND_CALL, package.DictionaryEntry.Roles(a3)
	bne.w builtinCall
	cmpi.l #writer.BIND_ROLE_CALL_NAME, d5
	beq.w entryFound
	bra.w advance
builtinCall
	cmpi.l #writer.BIND_ROLE_CALL_NAME, d5
	bne.w statePackageEntry
	btst #package.DICTIONARY_BUILTIN_BIT, package.DictionaryEntry.Roles(a3)
	beq.w advance
	bra.w entryFound
statePackageEntry
	cmpi.l #writer.BIND_ROLE_STATE_ARGUMENT, d5
	bne.w ordinaryPackageEntry
	btst #package.DICTIONARY_STATE_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	beq.w advance
	bra.w entryFound
ordinaryPackageEntry
	cmpi.b #package.DICTIONARY_BUILTIN, package.DictionaryEntry.Roles(a3)
	beq.w advance
	btst #package.DICTIONARY_STATE_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	bne.w advance
entryFound
	moveq #0, d1
	move.w 2(a3), d1
	btst #package.DICTIONARY_ASSIGNMENT_WORD_BIT, package.DictionaryEntry.Roles(a3)
	bne.w assignmentWord
ordinaryBoundName
	; Package metadata owns operand identities. Statement-only spellings
	; bind as source symbols when they occur in ordinary value operands.
	cmpi.l #writer.BIND_ROLE_MEMBER_NAME, d5
	beq.w memberBound
	tst.l d5
	bne.w packageBound
	btst #package.DICTIONARY_REGISTER_OR_NAMED_BIT, package.DictionaryEntry.Roles(a3)
	beq.w contextualGrammar
	btst #package.DICTIONARY_LEXICAL_NAMED_BIT, package.DictionaryEntry.Roles(a3)
	bne.w sourceCandidate
	; Value/template operands retain both source and package register facets.
	; Their consuming numeric operand resolves the role after substitution.
	movem.l d1-d2/a0-a2, -(sp)
	movea.l LINE_FRAME+writer.Frame.Output(a6), a0
	movea.l a5, a1
	jsr loop_parser.valueContext
	tst.l d0
	beq.w valueContextReady
	movea.l PACKAGE_BASE(a6), a2
	move.l package.Header.DeclarationPlanBytes(a2), d1
	adda.l package.Header.DeclarationPlan(a2), a2
	jsr declaration_parser.valueContext
valueContextReady
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	beq.w sourceCandidate
	bra.w packageBound
sourceCandidate
	moveq #0, d2
	move.b package.DictionaryEntry.Qualifier(a3), d2
	movem.l d1-d2, -(sp)  ; immutable package facet from the dictionary hit
	moveq #1, d4
	bsr.w sourceName
	bne.w candidateFailed
	move.l d1, -(sp)  ; keep origin ID distinct from its eventual value target
	move.l d1, d0
	move.l 4(sp), d1
	move.l 8(sp), d2
	lea SCOPE_STATE(a6), a0
	jsr scopes.attachRegister
	move.l (sp)+, d1
	adda.w #8, sp
	tst.l d0
	bne.w bad
	moveq #0, d2
	bra.w good
candidateFailed
	adda.w #8, sp
	bra.w bad
assignmentWord
	movem.l d1-d2/a0-a2, -(sp)
	move.l d1, d0
	movea.l LINE_FRAME+writer.Frame.Output(a6), a0
	movea.l a5, a1
	move.l LINE_FRAME+writer.Frame.NextKind(a6), d2
	movea.l PACKAGE_BASE(a6), a2
	move.l package.Header.DeclarationPlanBytes(a2), d1
	adda.l package.Header.DeclarationPlan(a2), a2
	jsr declaration_parser.contextKeyword
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	beq.w packageBound
	; Keep package member/register facets outside the update position; names
	; without an applicable facet continue through ordinary source binding.
	cmpi.l #writer.BIND_ROLE_MEMBER_NAME, d5
	beq.w memberBound
	cmpi.l #writer.BIND_ROLE_WIDTH, d5
	beq.w memberBound
	btst #package.DICTIONARY_REGISTER_OR_NAMED_BIT, package.DictionaryEntry.Roles(a3)
	beq.w findSymbol
	bra.w ordinaryBoundName
contextualGrammar
	; PRVM owns contextual grammar binding; `in` remains a normal source
	; name everywhere else, including the existing placement grammar.
	movem.l d1/a0-a2, -(sp)
	move.l d1, d0
	movea.l LINE_FRAME+writer.Frame.Output(a6), a0
	movea.l a5, a1
	movea.l PACKAGE_BASE(a6), a2
	move.l package.Header.LoopPlanBytes(a2), d1
	adda.l package.Header.LoopPlan(a2), a2
	jsr loop_parser.contextKeyword
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	bne.w findSymbol
	bra.w packageBound
memberBound
	btst #package.DICTIONARY_MEMBER_BIT, package.DictionaryEntry.Roles(a3)
	beq.w findSymbol
packageBound
	cmpi.l #2, d5
	bne.w fixedPackageName
	; Dot heads belong to shared directives/templates, including names that
	; also occur in a CPU package. Declared templates take lexical precedence.
	movea.l a6, a4
	adda.l #TEMPLATE_STATE, a4
	tst.w templates.State.Count(a4)
	bne.w probeTemplateIdentity
	tst.l SCOPE_STATE+layout.State.DependencyResolve(a6)
	beq.w fixedPackageName
probeTemplateIdentity
	movem.l d1-d2/a3, -(sp)
	moveq #1, d0
	bsr.w templateIdentity
	tst.l d0
	bne.w noTemplateIdentity
	adda.w #12, sp
	bra.w good
noTemplateIdentity
	movem.l (sp)+, d1-d2/a3
fixedPackageName
	moveq #0, d2
	move.b 4(a3), d2
	bra.w good
advance
	move.l Node.Next(a4), d7
	bra.w findPackage
textName
	movea.l a2, a0
	move.l d6, d0
	movea.l a6, a1
	bsr.w bindTextName
	bra.w done

syntaxMember
	movem.l a0-a3, -(sp)
	lea LINE_FRAME(a6), a0
	movea.l writer.Frame.CurrentToken(a0), a1
	movea.l PACKAGE_BASE(a6), a2
	lea lookupPackage, a3
	jsr memberSyntax.field
	movem.l (sp)+, a0-a3
	tst.l d0
	beq.w good
	; A postfix operand member can precede '(' just like a call name.
	; Only an existing package member proof overrides ordinary call binding.
	cmpi.l #writer.BIND_ROLE_CALL_NAME, d5
	beq.w packageName
	bra.w findSymbol

findSymbol
	moveq #0, d4
	bsr.w sourceName
	bra.w done
; Shared lexical binding. D4 selects origin versus canonical identity; active
; iterators keep their temporary origin. D3 retains the current struct scope.
sourceName
	movea.l a2, a0
	move.l d6, d0
	lea SCOPE_STATE(a6), a1
	tst.l d5
	bne.w ordinarySourceName
	jsr scopes.probeIterator
	tst.l d0
	beq.w sourceDone
	move.l d6, d0
ordinarySourceName
	moveq #0, d3
	move.w layout.State.Current(a1), d3
	cmpi.l #writer.BIND_ROLE_MEMBER_NAME, d5
	bne.w lexicalSourceName
	clr.w layout.State.Current(a1)
	moveq #1, d4  ; member keys retain their global origin identity
	bra.w bindScopedName
lexicalSourceName
	tst.l d5
	beq.w valueEnvironment
	cmpi.l #writer.BIND_ROLE_MEMBER_NAME, d5
	beq.w valueEnvironment
	cmpi.l #writer.BIND_ROLE_CALL_NAME, d5
	bne.w bindScopedName
valueEnvironment
	movea.l a1, a4
	adda.l #scopes.STRUCT_STATE, a4
	tst.w structs.State.Active(a4)
	beq.w bindScopedName
	; Field extents use the surrounding lexical environment. Field names
	; themselves bind within the layout; its total size is assigned at close.
	move.w structs.State.Parent(a4), layout.State.Current(a1)
bindScopedName
	tst.l d4
	beq.w canonicalSource
	jsr scopes.bindOrigin
	bra.w sourceBound
canonicalSource
	jsr scopes.bind
sourceBound
	lea SCOPE_STATE(a6), a1
	move.w d3, layout.State.Current(a1)
	tst.l d0
	bne.w sourceDone
	tst.l d5
	bne.w sourceDone
	; bind and bindOrigin already classified the original spelling. Only
	; explicit qualification can give captureBinding a value prefix.
	tst.l d2
	beq.w sourceDone
	tst.w layout.State.PreviewBinding(a1)
	bne.w sourceDone
	move.l d2, -(sp)
	movea.l a2, a0
	move.l d6, d0
	jsr scopes.captureBinding
	move.l (sp)+, d2
sourceDone
	; Preview may skip publication; callers still consume binding status in CCR.
	tst.l d0
	rts
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.MEMORY_BIND_SAMPLE_END
	movem.l (sp)+, d3-d7/a2-a6
	.HOTSPOT_LEAVE #HOTSPOT_NAME_BIND
	rts
	.bend  ; bind
; Raw decoded encoding name A0/D0, session scratch A1. Normalize once and
; bind its global origin, independent of lexical aliases and current module.
; D0=status,D1=id,D2=zero qualifier. Preserve D3-D7/A2-A6.
bindTextName	.block
	movem.l d3-d7/a2-a6, -(sp)
	movea.l a1, a6
	movea.l a6, a1
	adda.l #TEXT_NAME_BUFFER, a1
	move.l #layout.NAME_BYTES-1, d1
	jsr textNames.normalize
	bne.w done
	move.l d1, d0
	movea.l a6, a0
	adda.l #TEXT_NAME_BUFFER, a0
	lea SCOPE_STATE(a6), a1
	jsr scopes.bindEncodingName
done
	clr.l d2
	movem.l (sp)+, d3-d7/a2-a6
	tst.l d0
	rts
	.bend  ; bindTextName
; A2/D6=lexeme,A6=session scratch. D0=0 admits the head only (outputs
; unused), D0=1 also probes shadowing and returns status and D1/D2=id/qualifier.
templateIdentity	.block
	movem.l d3-d7/a0-a6, -(sp)
	move.l d0, d3
	suba.w #12, sp
	movea.l a2, a0
	move.l d6, d0
	lea SCOPE_STATE(a6), a1
	move.l layout.State.FirstBound(a1), d7
	jsr scopes.bind
	; The binder may leave A1 in its name arena; restore the scope owner.
	lea SCOPE_STATE(a6), a1
	move.l d7, layout.State.FirstBound(a1)
	tst.l d0
	bne.w bad
	clr.b 5(sp)
	move.w d1, 6(sp)
	move.b d2, 8(sp)
	; Stored providers have no candidate until ordinary import policy resolves
	; this call spelling. Admit that one facet before probing the template index.
	tst.l SCOPE_STATE+layout.State.DependencyResolve(a6)
	beq.w knownTemplateIdentity
	tst.w SCOPE_STATE+layout.State.PreviewBinding(a6)
	bne.w knownTemplateIdentity
	; Named selections have already demanded their targets. For a direct
	; dot call, probe wildcard macros/segments without loading statements.
	cmpi.l #2, d5
	bne.w resolve
	tst.b d2
	bne.w resolve
	lea SCOPE_STATE(a6), a0
	movea.l a2, a1
	move.l d6, d0
	moveq #0, d1
	jsr imports.admitWildcardHead
	move.l d7, SCOPE_STATE+layout.State.FirstBound(a6)
	tst.l d0
	bne.w bad
	bra.w knownTemplateIdentity
resolve
	lea 5(sp), a0
	lea SCOPE_STATE(a6), a1
	jsr scopes.resolveTemplate
	move.l d7, SCOPE_STATE+layout.State.FirstBound(a6)
	; An ordinary exact miss still permits enclosing lexical candidates.
	; Only a failed stored demand prevents the established index lookup.
	tst.w SCOPE_STATE+layout.State.DependencyFailed(a6)
	bne.w bad
knownTemplateIdentity
	tst.l d3
	beq.w done
	move.b #8, (sp)
	move.b #1, 1(sp)
	clr.w 2(sp)
	move.b #7, 4(sp)
	movea.l sp, a0
	lea SCOPE_STATE(a6), a1
	movea.l a6, a2
	adda.l #TEMPLATE_STATE, a2
	jsr templates.knownRole
	cmpi.l #1, d0
	bne.w bad
	moveq #0, d1
	move.w 6(sp), d1
	moveq #0, d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #12, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; templateIdentity

; Case-insensitive ASCII hash shared by dictionary construction and binding.
; A0/D0=bytes/count; D0=8-bit bucket. Clobbers D1-D3/A0; other registers kept.
hash	.block
	moveq #0, d1
	tst.l d0
	beq.w done
loop
	moveq #0, d2
	move.b (a0)+, d2
	cmpi.b #'A', d2
	blo.w ready
	cmpi.b #'Z', d2
	bhi.w ready
	addi.b #32, d2
ready
	move.l d1, d3
	lsl.l #5, d1
	add.l d3, d1
	add.l d2, d1
	subq.l #1, d0
	bne.w loop
done
	move.l d1, d0
	andi.l #255, d0
	rts
	.bend  ; hash
; Compare D0 nonempty ASCII lexical bytes, A0/A1; D0=0 equal, 1 unequal.
; Clobbers D1/D2/A0/A1; preserves remaining registers; CCR reflects D0.
equal	.block
loop
	moveq #0, d1
	move.b (a0)+, d1
	cmpi.b #'A', d1
	blo.w leftReady
	cmpi.b #'Z', d1
	bhi.w leftReady
	addi.b #32, d1
leftReady
	moveq #0, d2
	move.b (a1)+, d2
	cmpi.b #'A', d2
	blo.w rightReady
	cmpi.b #'Z', d2
	bhi.w rightReady
	addi.b #32, d2
rightReady
	cmp.b d1, d2
	bne.w different
	subq.l #1, d0
	bne.w loop
	moveq #0, d0
	rts
different
	moveq #1, d0
	rts
	.bend  ; equal
	.include "frontend_occurrences.i"
	.include "../language/statement_frontend.i"
	.endsection
	.section data, kind=data
CallerPathSpelling	.byte "callerpath"
CheckedSpelling	.byte "checked"
AsciiSpelling	.byte "ascii"
PetsciiSpelling	.byte "petscii"
	.endsection
	.section bss, kind=bss
; Accessor scratch is consumed before any callback; no Entry view escapes.
LexicalEntry	.res byte, binding_records.ENTRY_BYTES
	.endsection
	.section data, kind=data
DirectiveOperandProgram
	.byte $80, 1, 9, $81, 1, 44, $83, 0
DIRECTIVE_OPERAND_BYTES = $-DirectiveOperandProgram
	.align 2
	.endsection
	.endmodule
