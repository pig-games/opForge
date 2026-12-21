; Selected directive operands over one borrowed frontend lexical view.
; @opforge-owner: opforge.assembler.prepare.output_metadata
	.module opforge.assembler.prepare.output_metadata
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as source
	.use opforge.assembler.output.providers as providers
	.use opforge.assembler.language.expression_text as projection
	.use opforge.assembler.language.numeric_literals as literals
	.use opforge.assembler.language.text_names as textNames
	.use opforge.assembler.prepare.expression as expression
	.use opforge.vm.tkvm.abi as tokens
	.use opforge.assembler.prepare.library_namespace as namespace
	.use opforge.vm.prvm.abi as abi
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.syntax_view as syntax
	.use opforge.assembler.language.named_arguments as named
	.use opforge.vm.tkvm.runtime as tokenizer
	.pub
; All pointers expire at return from the selected scope-line dispatch. The
; initial packed copy is disjoint from the record normalized by scope binding.
Lexical	.struct
Frontend	.long ?
Describe	.long ?
Tokens	.long ?
TokenCount	.long ?
Lexemes	.long ?
LexemeBytes	.long ?
PackedMap	.long ?
PackedBias	.long ?
Bytes	.long ?
Packed	.res source.MAX_LINE
Source	.long ?
SourceBytes	.long ?
SpellingStart	.long ?
ModuleScope	.word ?  ; negative for imported module source
ResolveLibrary	.long ?
VisitLibraryNamespace	.long ?
BindPrepareName	.long ?
RunPrepare	.long ?
	.endstruct
LEXICAL_BYTES = Lexical.RunPrepare+4
NamespaceContext	.struct
Binder	.long ?
Scope	.long ?
Record	.long ?
	.endstruct
; Complete semantic draft; no borrowed text or expression pointers survive.
; Sections are exact geometry slot references; final mapping is section-owned.
Draft	.struct
Format	.word ?
SectionCount	.word ?
Sections	.res source.SECTION_CAPACITY*2
Options	.res source.FLAT_OUTPUT_OPTION_BYTES
PathBytes	.word ?
FillBytes	.word ?
LoadBytes	.word ?
Mode	.word ?  ; map/export policy or Hunk debug mode
Path	.res source.MAX_LINE
Fill	.res source.MAX_LINE
Load	.res source.MAX_LINE
	.endstruct
DRAFT_BYTES = (Draft.Load+source.MAX_LINE+3)&$fffffffc

	.priv
KEY_FORMAT = 1
KEY_SECTIONS = 2
KEY_CONTIGUOUS = providers.KEY_CONTIGUOUS
KEY_IMAGE = providers.KEY_IMAGE
KEY_FILL = providers.KEY_FILL
KEY_LOAD = providers.KEY_LOAD
KEY_DIR = 7
KEY_INCLUDE = 8
KEY_DEBUG = 9
KEY_MEMBERS = providers.KEY_MEMBERS
KEY_EXPORTS = providers.KEY_EXPORTS
EXPORT_REQUIRED_OPTIONS = (1<<KEY_DIR)+(1<<KEY_FORMAT)
KeyEntry	.struct
Offset	.word ?
Bytes	.word ?
	.endstruct
KEY_ENTRY_BYTES = KeyEntry.Bytes+2
Work	.struct
Mode	.long ?
Input	.long ?
BindingContext	.long ?
Scope	.long ?
Binder	.long ?
Member	.long ?
Draft	.long ?
Cursor	.long ?
Remaining	.long ?
Index	.long ?
InSections	.long ?
KeyCount	.long ?
KeyUsed	.long ?
Seen	.long ?
LoadInvalid	.long ?
PrepareArgument	.long ?
Role	.long ?
Value	.long ?
ValueBytes	.long ?
Namespace	.res namespace.REQUEST_BYTES
NamespaceContext	.res NamespaceContext.Record+4
Argument	.res 32
Projection	.res projection.FRAME_BYTES
Keys	.res 64*KEY_ENTRY_BYTES
KeyText	.res 1024
Text	.res projection.TEXT_LIMIT
Rhs	.res source.MAX_LINE
Normalized	.res source.MAX_LINE
	.endstruct
WORK_BYTES = (Work.Normalized+source.MAX_LINE+3)&$fffffffc
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=borrowed Lexical,A1=scope,A2=literal-name binder,A3=member callback,
; A4=disjoint Draft,D1=section binding context. D0/status; others preserved.
; Binder receives A0/D0=exact name,A1=scope,A2=context; returns D1=slot.
; Selected scope/root
; authorization remains the caller's responsibility. No values are evaluated.
prepare	.block
	moveq #0, d0
	bra.w prepareMode
	.bend  ; prepare

; Same borrowed projection, path and option grammar; no section binding.
prepareMap	.block
	moveq #source.OUTPUT_FORMAT_MAP, d0
	bra.w prepareMode
	.bend  ; prepareMap

prepareExportSections	.block
	moveq #source.OUTPUT_FORMAT_EXPORT_SECTIONS, d0
	bra.w prepareMode
	.bend  ; prepareExportSections
	.priv
prepareMode	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #WORK_BYTES, sp
	movea.l sp, a6
	move.l d0, Work.Mode(a6)
	move.l a0, Work.Input(a6)
	move.l d1, Work.BindingContext(a6)
	move.l a1, Work.Scope(a6)
	move.l a2, Work.Binder(a6)
	move.l a3, Work.Member(a6)
	move.l a4, Work.Draft(a6)
	movea.l a4, a5
	movea.l a4, a1
	move.w #DRAFT_BYTES/4-1, d0
clearDraft
	clr.l (a1)+
	dbra d0, clearDraft
	move.l Work.Mode(a6), d0
	move.w d0, Draft.Format(a5)
	move.w #source.OUTPUT_CONTIGUOUS, Draft.Options+source.FlatOutputOptions.Flags(a5)
	clr.l Work.Index(a6)
	clr.l Work.InSections(a6)
	clr.l Work.KeyCount(a6)
	clr.l Work.KeyUsed(a6)
	clr.l Work.Seen(a6)
	clr.l Work.LoadInvalid(a6)
	clr.l Work.PrepareArgument(a6)
	movea.l Lexical.Describe(a0), a2
	move.l a2, d0
	beq.w bad
	jsr (a2)
	bne.w bad
	cmpi.l #2, d1
	blo.w bad
	cmpi.l #64, d1
	bhi.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, (a1)
	bne.w bad
	subq.l #1, d1
	move.l d1, Work.Remaining(a6)
	lea 32(a1), a1
	move.l a1, Work.Cursor(a6)
nextArgument
	tst.l Work.Mode(a6)
	bne.w project
	tst.l Work.Index(a6)
	beq.w project
	bsr.w prepareOption
	bmi.w bad
	bne.w advanced
project
	bsr.w projectArgument
	bne.w bad
	cmpi.w #source.OUTPUT_FORMAT_EXPORT_SECTIONS, Draft.Format(a5)
	beq.w exportOption
	tst.l Work.Index(a6)
	beq.w path
	cmpi.l #projection.OPTION, Work.Projection+projection.Frame.Kind(a6)
	beq.w option
	tst.l Work.Mode(a6)
	bne.w bad
	tst.l Work.InSections(a6)
	beq.w bad
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.Kind(a6)
	bne.w bad
	bsr.w sectionNames
	bne.w bad
	bra.w advanced
path
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.Kind(a6)
	bne.w bad
pathText
	move.l Work.ValueBytes(a6), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	move.w d0, Draft.PathBytes(a5)
	movea.l Work.Value(a6), a0
	lea Draft.Path(a5), a1
	bsr.w copyBytes
	bra.w advanced
option
	tst.l Work.Mode(a6)
	bne.w mapOption
	clr.l Work.InSections(a6)
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.KeyOffset(a6), a0
	move.l Work.Projection+projection.Frame.KeyBytes(a6), d0
	bsr.w rememberKey
	bne.w bad
	move.l Work.Projection+projection.Frame.KeyBytes(a6), d0
	lea KeyWords(pc), a1
	bsr.w keyRole
	move.l d1, Work.Role(a6)
	tst.l d1
	beq.w ignored
	move.l Work.Seen(a6), d0
	bset d1, d0
	move.l d0, Work.Seen(a6)
	cmpi.l #KEY_FILL, d1
	beq.w fill
	cmpi.l #KEY_LOAD, d1
	beq.w load
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w bad
	cmpi.l #KEY_FORMAT, d1
	beq.w format
	cmpi.l #KEY_SECTIONS, d1
	beq.w sections
	cmpi.l #KEY_CONTIGUOUS, d1
	beq.w contiguous
	cmpi.l #KEY_DEBUG, d1
	beq.w sourceInfo
	cmpi.l #KEY_MEMBERS, d1
	beq.w members
	cmpi.l #KEY_EXPORTS, d1
	beq.w exports
	bsr.w imageRange
	bne.w bad
	move.l d1, Draft.Options+source.FlatOutputOptions.Start(a5)
	move.l d2, Draft.Options+source.FlatOutputOptions.End(a5)
	ori.w #source.OUTPUT_IMAGE, Draft.Options+source.FlatOutputOptions.Flags(a5)
	bra.w advanced
sourceInfo
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	lea LineWord(pc), a1
	bsr.w wordEquals
	beq.w linesOnly
	move.l Work.ValueBytes(a6), d0
	lea FullWord(pc), a1
	bsr.w wordEquals
	bne.w bad
	move.w #source.HUNK_DEBUG_FULL, Draft.Mode(a5)
	bra.w advanced
linesOnly
	move.w #source.HUNK_DEBUG_LINE, Draft.Mode(a5)
	bra.w advanced
members
	lea SectionsWord(pc), a1
	bra.w policyWord
exports
	lea FirstWord(pc), a1
policyWord
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	bne.w bad
	bra.w advanced
format
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	lea providers.FormatWords, a1
	bsr.w keyRole
	tst.w d1
	beq.w bad
	move.w d1, Draft.Format(a5)
	bra.w advanced
sections
	move.l #1, Work.InSections(a6)
	bsr.w sectionNames
	bne.w bad
	bra.w advanced
contiguous
	bsr.w boolean
	bne.w bad
	andi.w #$ffff-source.OUTPUT_CONTIGUOUS, Draft.Options+source.FlatOutputOptions.Flags(a5)
	tst.l d1
	beq.w advanced
	ori.w #source.OUTPUT_CONTIGUOUS, Draft.Options+source.FlatOutputOptions.Flags(a5)
	bra.w advanced
fill
	ori.w #source.OUTPUT_FILL, Draft.Options+source.FlatOutputOptions.Flags(a5)
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w fillExpression
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	jsr literals.parse
	bne.w bad
	cmpi.l #255, d1
	bhi.w bad
	move.w d1, Draft.Options+source.FlatOutputOptions.Fill(a5)
	bra.w advanced
fillExpression
	lea Draft.Fill(a5), a3
	bsr.w compileValue
	bne.w bad
	move.w d1, Draft.FillBytes(a5)
	bra.w advanced
load
	ori.w #source.OUTPUT_LOAD, Draft.Options+source.FlatOutputOptions.Flags(a5)
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w loadExpression
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	jsr literals.parse
	move.l d0, Work.LoadInvalid(a6)
	move.l d1, Draft.Options+source.FlatOutputOptions.Load(a5)
	bra.w advanced
loadExpression
	lea Draft.Load(a5), a3
	bsr.w compileValue
	bne.w bad
	move.w d1, Draft.LoadBytes(a5)
	bra.w advanced
ignored
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w bad
	bra.w advanced
mapOption
	cmpi.l #1, Work.Index(a6)
	bne.w bad  ; exactly one symbols option
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.KeyOffset(a6), a0
	move.l Work.Projection+projection.Frame.KeyBytes(a6), d0
	lea SymbolsWord(pc), a1
	bsr.w wordEquals
	bne.w bad
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w bad
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	lea AllWord(pc), a1
	bsr.w wordEquals
	beq.w mapAll
	move.l Work.ValueBytes(a6), d0
	lea PublicWord(pc), a1
	bsr.w wordEquals
	beq.w mapPublic
	move.l Work.ValueBytes(a6), d0
	lea NoneWord(pc), a1
	bsr.w wordEquals
	bne.w bad
	bra.w advanced
mapAll
	move.w #source.MAP_SYMBOLS_ALL, Draft.Mode(a5)
	bra.w advanced
mapPublic
	move.w #source.MAP_SYMBOLS_PUBLIC, Draft.Mode(a5)
	bra.w advanced
exportOption
	cmpi.l #projection.OPTION, Work.Projection+projection.Frame.Kind(a6)
	bne.w bad
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w bad
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.KeyOffset(a6), a0
	move.l Work.Projection+projection.Frame.KeyBytes(a6), d0
	lea ExportKeyWords(pc), a1
	bsr.w keyRole
	tst.l d1
	beq.w bad
	move.l Work.Seen(a6), d0
	bset d1, d0
	bne.w bad
	move.l d0, Work.Seen(a6)
	cmpi.l #KEY_DIR, d1
	beq.w pathText
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	cmpi.l #KEY_FORMAT, d1
	bne.w exportInclude
	lea BinWord(pc), a1
	bsr.w wordEquals
	bne.w bad
	bra.w advanced
exportInclude
	lea BssWord(pc), a1
	bsr.w wordEquals
	beq.w exportBss
	move.l Work.ValueBytes(a6), d0
	lea NoBssWord(pc), a1
	bsr.w wordEquals
	bne.w bad
	bra.w advanced
exportBss
	move.w #source.EXPORT_SECTIONS_BSS, Draft.Mode(a5)
advanced
	addq.l #1, Work.Index(a6)
	addi.l #32, Work.Cursor(a6)
	subq.l #1, Work.Remaining(a6)
	bne.w nextArgument
	cmpi.l #source.OUTPUT_FORMAT_EXPORT_SECTIONS, Work.Mode(a6)
	bne.w ordinaryRequirements
	move.l Work.Seen(a6), d0
	andi.l #EXPORT_REQUIRED_OPTIONS, d0
	cmpi.l #EXPORT_REQUIRED_OPTIONS, d0
	bne.w bad
	bra.w good
ordinaryRequirements
	tst.l Work.Mode(a6)
	bne.w good
	tst.w Draft.Format(a5)
	beq.w bad
	tst.l Work.PrepareArgument(a6)
	bne.w hasSelection
	tst.w Draft.SectionCount(a5)
	bne.w hasSelection
	; An omitted executable or unit list selects concrete declarations at layout.
	cmpi.w #providers.HUNK, Draft.Format(a5)
	beq.w hasSelection
	cmpi.w #source.HUNK_OBJECT_FORMAT, Draft.Format(a5)
	bne.w bad
hasSelection
	move.w Draft.Format(a5), d0
	move.w Draft.Mode(a5), d1
	move.w Draft.Options+source.FlatOutputOptions.Flags(a5), d2
	move.l Work.Seen(a6), d3
	move.l Work.KeyCount(a6), d4
	move.l Work.LoadInvalid(a6), d5
	jsr providers.plan
	bne.w bad
	move.w d1, Draft.Mode(a5)
	move.w d2, Draft.Format(a5)
good
	tst.l Work.PrepareArgument(a6)
	beq.w ready
	bsr.w runPrepare
	bne.w bad
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.l #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareMode

	.include "output_exports.i"
	.include "output_prepare.i"

	.pub
; A0=Lexical,A1=destination record,A2=alias binder,A3=binding context,D0=capacity.
; Binder A0/D0=name,A1=context returns D1=numeric alias. Resolver A0=frontend,
; A1=decoded path,A2=256 byte destination. Namespace visitor receives
; A0=Lexical,A1=namespace.Request,A2=NamespaceContext, preserving all but D0.
; D0/CCR=0 success or 1 invalid.
linklib	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #WORK_BYTES, sp
	movea.l sp, a6
	move.l a0, Work.Input(a6)
	move.l a2, Work.Binder(a6)
	move.l a3, Work.Scope(a6)
	movea.l a1, a5
	move.l d0, d7
	movea.l Lexical.Describe(a0), a2
	jsr (a2)
	bne.w bad
	cmpi.l #2, d1
	blo.w bad
	cmpi.l #64, d1
	bhi.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, (a1)
	bne.w bad
	subq.l #1, d1
	move.l d1, Work.Remaining(a6)
	lea 32(a1), a1
	move.l a1, Work.Cursor(a6)
	bsr.w libraryPathArgument
	bne.w bad
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.Kind(a6)
	bne.w bad
	move.l Work.ValueBytes(a6), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	bsr.w libraryStem
	bne.w bad
	movea.l Work.Value(a6), a1
	move.l Work.ValueBytes(a6), d0
	clr.b 0(a1, d0.l)
	movea.l Work.Input(a6), a0
	movea.l Lexical.ResolveLibrary(a0), a3
	cmpa.l #0, a3
	beq.w bad
	movea.l Lexical.Frontend(a0), a0
	lea Work.Normalized(a6), a2
	moveq #source.ARCHIVE_CONTENT, d0
	cmpi.l #1, Work.Remaining(a6)
	beq.w archiveGuard
	moveq #source.ARCHIVE_PRESENCE, d0
archiveGuard
	moveq #0, d1
	tst.b Work.KeyText(a6)
	beq.w resolveArchive
	pea Work.KeyText(a6)
	move.l (sp)+, d1
resolveArchive
	jsr (a3)
	bne.w bad
	lea Work.Normalized(a6), a0
	moveq #0, d0
pathBytes
	addq.l #1, d0
	cmpi.l #255, d0
	bhi.w bad
	tst.b (a0)+
	bne.w pathBytes
	move.l d0, d1
	addi.l #source.LibraryRecord.Path, d1
	cmp.l d7, d1
	bhi.w bad
	move.b d0, source.LibraryRecord.PathBytes(a5)
	move.b #source.LAYOUT_LINKLIB, source.LibraryRecord.Opcode(a5)
	clr.b source.LibraryRecord.Count(a5)
	lea Work.Normalized(a6), a0
	lea source.LibraryRecord.Path(a5), a1
	bsr.w copyBytes
	movea.l a1, a4
	cmpi.l #1, Work.Remaining(a6)
	bne.w next
	movea.l Work.Input(a6), a0
	movea.l Lexical.VisitLibraryNamespace(a0), a3
	cmpa.l #0, a3
	beq.w bad
	lea Work.Namespace(a6), a1
	lea Work.Normalized(a6), a2
	move.l a2, namespace.Request.Path(a1)
	clr.l namespace.Request.Dos(a1)
	clr.l namespace.Request.Emit(a1)
	clr.l namespace.Request.Context(a1)
	lea Work.NamespaceContext(a6), a2
	move.l Work.Binder(a6), NamespaceContext.Binder(a2)
	move.l Work.Scope(a6), NamespaceContext.Scope(a2)
	move.l a5, NamespaceContext.Record(a2)
	jsr (a3)
	bne.w bad
	bra.w publish
next
	addi.l #32, Work.Cursor(a6)
	subq.l #1, Work.Remaining(a6)
	beq.w publish
	move.l a4, -(sp)
	bsr.w projectArgument
	movea.l (sp)+, a4
	bne.w bad
	cmpi.l #projection.OPTION, Work.Projection+projection.Frame.Kind(a6)
	bne.w bad
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.ValueKind(a6)
	bne.w bad
	move.l Work.ValueBytes(a6), d6
	beq.w bad
	move.l a4, d0
	sub.l a5, d0
	addi.l #source.LibraryBinding.Name, d0
	add.l d6, d0
	cmp.l d7, d0
	bhi.w bad
	move.l Work.Projection+projection.Frame.KeyBytes(a6), d0
	beq.w bad
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.KeyOffset(a6), a0
	movea.l Work.Scope(a6), a1
	movea.l Work.Binder(a6), a2
	moveq #0, d2
	jsr (a2)
	bne.w bad
	move.b d1, 1(a4)
	lsr.w #8, d1
	move.b d1, (a4)
	move.b d6, source.LibraryBinding.NameBytes(a4)
	lea source.LibraryBinding.Name(a4), a1
	movea.l Work.Value(a6), a0
	move.l d6, d0
	bsr.w copyBytes
	movea.l a1, a4
	addq.b #1, source.LibraryRecord.Count(a5)
	bra.w next
publish
	move.l a4, d0
	sub.l a5, d0
	subq.l #1, d0
	move.b d0, source.RecordHeader.Length(a5)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.l #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; linklib

	.priv
; Borrow and narrow a copy of the descriptor, never the caller's observation.
libraryPathArgument	.block
	clr.l Work.Namespace+namespace.Request.Alias(a6)
	clr.l Work.Namespace+namespace.Request.AliasBytes(a6)
	clr.b Work.KeyText(a6)
	movea.l Work.Cursor(a6), a0
	move.l 4(a0), d6
	move.l 8(a0), d5
	sub.l d6, d5
	cmpi.l #1, d5
	beq.w plain
	cmpi.l #3, d5
	beq.w suffix
	cmpi.l #5, d5
	bne.w bad
suffix
	movea.l Work.Input(a6), a3
	move.l d6, d0
	addq.l #1, d0
	mulu.w #source.TOKEN_BYTES, d0
	movea.l Lexical.Tokens(a3), a2
	adda.l d0, a2
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a2)
	bne.w bad
	bsr.w libraryLexeme
	bne.w bad
	lea FromWord(pc), a1
	bsr.w wordEquals
	bne.w alias
	cmpi.w #tokens.KIND_STRING, source.TOKEN_BYTES+source.Token.Kind(a2)
	bne.w bad
	move.l d6, d1
	addq.l #2, d1
	bsr.w projectLibraryToken
	bne.w bad
	cmpi.l #projection.TEXT, Work.Projection+projection.Frame.Kind(a6)
	bne.w bad
	move.l Work.ValueBytes(a6), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	movea.l Work.Value(a6), a0
	lea Work.KeyText(a6), a1
	bsr.w copyBytes
	clr.b (a1)
	subq.l #2, d5
	cmpi.l #1, d5
	beq.w plain
	adda.w #2*source.TOKEN_BYTES, a2
	bsr.w libraryLexeme
	bne.w bad
alias
	cmpi.l #3, d5
	bne.w bad
	cmpi.l #1, Work.Remaining(a6)
	bne.w bad
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a2)
	bne.w bad
	; wordEquals returns status in D0; reload the spelling length for "as".
	move.l source.Token.Length(a2), d0
	lea AsWord(pc), a1
	bsr.w wordEquals
	bne.w bad
	adda.w #source.TOKEN_BYTES, a2
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a2)
	bne.w bad
	bsr.w libraryLexeme
	bne.w bad
	bsr.w libraryName
	bne.w bad
	move.l a0, Work.Namespace+namespace.Request.Alias(a6)
	move.l source.Token.Length(a2), Work.Namespace+namespace.Request.AliasBytes(a6)
plain
	move.l d6, d1
	bra.w projectLibraryToken
bad
	moveq #1, d0
	rts
	.bend  ; libraryPathArgument

; D1=token index. Narrow a local descriptor for exactly one quoted argument.
projectLibraryToken	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l Work.Cursor(a6), a0
	lea Work.Argument(a6), a1
	moveq #8-1, d0
copy
	move.l (a0)+, (a1)+
	dbra d0, copy
	move.l d1, Work.Argument+4(a6)
	move.l d1, d0
	addq.l #1, d0
	move.l d0, Work.Argument+8(a6)
	move.l Work.Cursor(a6), -(sp)
	lea Work.Argument(a6), a0
	move.l a0, Work.Cursor(a6)
	bsr.w projectArgument
	move.l (sp)+, Work.Cursor(a6)
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; projectLibraryToken

; A2=lexical row,A3=Lexical; A0/D0=bounded spelling, D0/status on failure.
libraryLexeme	.block
	move.l source.Token.Offset(a2), d0
	move.l source.Token.Length(a2), d3
	add.l d0, d3
	bcs.w bad
	cmp.l Lexical.LexemeBytes(a3), d3
	bhi.w bad
	movea.l Lexical.Lexemes(a3), a0
	adda.l d0, a0
	move.l source.Token.Length(a2), d0
	cmp.l d0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; libraryLexeme

; A0/D0=ASCII identifier. Inputs preserved; D0/CCR=status.
libraryName	.block
	movem.l d1-d2/a0, -(sp)
	move.l d0, d2
	beq.w bad
	moveq #0, d1
next
	move.b (a0)+, d1
	cmpi.b #'_', d1
	beq.w accepted
	cmpi.b #'A', d1
	blo.w digit
	cmpi.b #'Z', d1
	bls.w accepted
	cmpi.b #'a', d1
	blo.w bad
	cmpi.b #'z', d1
	bls.w accepted
	bra.w bad
digit
	cmp.l d0, d2
	beq.w bad
	cmpi.b #'0', d1
	blo.w bad
	cmpi.b #'9', d1
	bhi.w bad
accepted
	subq.l #1, d2
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; libraryName

; Preserve the declared basename before resolving the archive resource path.
libraryStem	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l Work.Value(a6), a0
	movea.l a0, a1
	move.l Work.ValueBytes(a6), d1
	moveq #0, d2
scan
	move.b (a0)+, d0
	cmpi.b #'/', d0
	beq.w separator
	cmpi.b #':', d0
	beq.w separator
	cmpi.b #92, d0
	beq.w separator
	cmpi.b #'.', d0
	bne.w advance
	move.l a0, d2
	subq.l #1, d2
	bra.w advance
separator
	movea.l a0, a1
	moveq #0, d2
advance
	subq.l #1, d1
	bne.w scan
	tst.l d2
	beq.w end
	movea.l d2, a0
end
	move.l a0, d3
	sub.l a1, d3
	movea.l a1, a0
	move.l d3, d0
	lea Work.Rhs(a6), a1
	move.l a1, Work.Namespace+namespace.Request.Stem(a6)
	move.l d3, Work.Namespace+namespace.Request.StemBytes(a6)
	bsr.w copyBytes
	clr.b (a1)
	cmpi.l #1, Work.Remaining(a6)
	bne.w good
	tst.l Work.Namespace+namespace.Request.Alias(a6)
	bne.w good
	lea Work.Rhs(a6), a0
	move.l d3, d0
	bsr.w libraryName
	bne.w done
	move.l a0, Work.Namespace+namespace.Request.Alias(a6)
	move.l d3, Work.Namespace+namespace.Request.AliasBytes(a6)
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; libraryStem

projectArgument	.block
	movea.l Work.Cursor(a6), a4
	cmpi.w #abi.PRVM_RESULT_MACRO_ARGUMENT, (a4)
	bne.w bad
	lea Work.Projection(a6), a0
	movea.l Work.Input(a6), a1
	move.l Lexical.Tokens(a1), projection.Frame.Tokens(a0)
	move.l Lexical.TokenCount(a1), projection.Frame.Count(a0)
	move.l Lexical.Lexemes(a1), projection.Frame.Lexemes(a0)
	move.l Lexical.LexemeBytes(a1), projection.Frame.LexemeBytes(a0)
	move.l Lexical.Source(a1), projection.Frame.Source(a0)
	move.l Lexical.SourceBytes(a1), projection.Frame.SourceBytes(a0)
	move.l Lexical.SpellingStart(a1), projection.Frame.SpellingStart(a0)
	move.l 4(a4), projection.Frame.First(a0)
	move.l 8(a4), projection.Frame.Last(a0)
	lea Work.Text(a6), a1
	move.l a1, projection.Frame.Output(a0)
	move.l #projection.TEXT_LIMIT, projection.Frame.Capacity(a0)
	jsr projection.project
	bne.w bad
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.ValueOffset(a6), a0
	move.l a0, Work.Value(a6)
	move.l Work.Projection+projection.Frame.ValueBytes(a6), Work.ValueBytes(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectArgument

copyBytes	.block
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; copyBytes

; A0/D0=exact key. Case-insensitive uniqueness covers unknown keys too.
rememberKey	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l d0, d7
	movea.l a0, a3
	moveq #0, d6
	lea Work.Keys(a6), a2
next
	cmp.l Work.KeyCount(a6), d6
	bhs.w append
	cmp.w KeyEntry.Bytes(a2), d7
	bne.w advance
	lea Work.KeyText(a6), a1
	moveq #0, d1
	move.w KeyEntry.Offset(a2), d1
	adda.l d1, a1
	movea.l a3, a0
	move.l d7, d0
	bsr.w equalFold
	beq.w bad
advance
	adda.w #KEY_ENTRY_BYTES, a2
	addq.l #1, d6
	bra.w next
append
	cmpi.l #64, d6
	bhs.w bad
	move.l Work.KeyUsed(a6), d1
	add.l d7, d1
	cmpi.l #1024, d1
	bhi.w bad
	move.w d7, KeyEntry.Bytes(a2)
	move.l Work.KeyUsed(a6), d0
	move.w d0, KeyEntry.Offset(a2)
	lea Work.KeyText(a6), a1
	adda.l d0, a1
	movea.l a3, a0
	move.l d7, d0
	bsr.w copyBytes
	move.l d1, Work.KeyUsed(a6)
	addq.l #1, Work.KeyCount(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; rememberKey

; A0/D0=key text, A1=length-prefixed key table. D1=role or zero.
keyRole	.block
	movem.l d2-d4/a0-a2, -(sp)
	move.l d0, d4
	movea.l a0, a2
next
	moveq #0, d1
	move.b (a1)+, d1
	beq.w done
	moveq #0, d2
	move.b (a1)+, d2
	cmp.l d2, d4
	bne.w advance
	move.l d1, d3
	movea.l a2, a0
	move.l d4, d0
	bsr.w equalFold
	move.l d3, d1
	tst.l d0
	beq.w done
advance
	adda.l d2, a1
	bra.w next
done
	movem.l (sp)+, d2-d4/a0-a2
	rts
	.bend  ; keyRole

; Exact text length plus casefolded equality, preserving all inputs except D0.
wordEquals	.block
	movem.l d1/a1, -(sp)
	moveq #0, d1
count
	tst.b 0(a1, d1.l)
	beq.w counted
	addq.l #1, d1
	bra.w count
counted
	cmp.l d1, d0
	bne.w different
	bsr.w equalFold
	bra.w done
different
	moveq #1, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; wordEquals

equalFold	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l d0, d3
next
	tst.l d3
	beq.w same
	moveq #0, d1
	move.b (a0)+, d1
	moveq #0, d2
	move.b (a1)+, d2
	cmpi.b #'A', d1
	blo.w firstFolded
	cmpi.b #'Z', d1
	bhi.w firstFolded
	addi.b #32, d1
firstFolded
	cmpi.b #'A', d2
	blo.w secondFolded
	cmpi.b #'Z', d2
	bhi.w secondFolded
	addi.b #32, d2
secondFolded
	cmp.b d1, d2
	bne.w different
	subq.l #1, d3
	bra.w next
same
	moveq #0, d0
	bra.w done
different
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; equalFold

boolean	.block
	movea.l Work.Value(a6), a0
	move.l Work.ValueBytes(a6), d0
	lea TrueWord(pc), a1
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	beq.w yes
	lea YesWord(pc), a1
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	beq.w yes
	lea OneWord(pc), a1
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	beq.w yes
	lea FalseWord(pc), a1
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	beq.w no
	lea NoWord(pc), a1
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	beq.w no
	lea ZeroWord(pc), a1
	move.l Work.ValueBytes(a6), d0
	bsr.w wordEquals
	bne.w bad
no
	moveq #0, d1
	moveq #0, d0
	rts
yes
	moveq #1, d1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; boolean

; Decode one or more comma-separated section names through the existing binder.
sectionNames	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l Work.Value(a6), a3
	movea.l a3, a4
	adda.l Work.ValueBytes(a6), a4
next
	movea.l a3, a0
scan
	cmpa.l a4, a3
	beq.w part
	cmpi.b #',', (a3)+
	bne.w scan
	cmpa.l a4, a3
	beq.w bad
	lea -1(a3), a1
	bra.w normalize
part
	movea.l a3, a1
normalize
	bsr.w trimText
	bne.w bad
	move.l d1, d0
	lea Work.Normalized(a6), a0
	movea.l Work.Scope(a6), a1
	move.l a3, -(sp)
	movea.l Work.Binder(a6), a3
	movea.l Work.BindingContext(a6), a2
	jsr (a3)
	movea.l (sp)+, a3
	bne.w bad
	cmpi.l #source.SECTION_CAPACITY, d1
	bhs.w bad
	moveq #0, d2
	move.w Draft.SectionCount(a5), d2
	cmpi.w #source.SECTION_CAPACITY, d2
	bhs.w bad
	lea Draft.Sections(a5), a0
	moveq #0, d3
check
	cmp.l d2, d3
	bhs.w append
	cmp.w (a0)+, d1
	beq.w bad
	addq.l #1, d3
	bra.w check
append
	move.w d1, (a0)
	addq.w #1, Draft.SectionCount(a5)
	cmpa.l a4, a3
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; sectionNames

; Exact geometry text retains case; numeric/image normalization is separate.
trimText	.block
	move.l a1, d0
	sub.l a0, d0
	lea Work.Normalized(a6), a1
	move.l #source.MAX_LINE, d1
	jmp textNames.trim
	.bend  ; trimText

; A0/A1=input text. Existing shared UTF8/Unicode trim also folds ASCII names.
normalizeText	.block
	move.l a1, d0
	sub.l a0, d0
	lea Work.Normalized(a6), a1
	move.l #source.MAX_LINE, d1
	jmp textNames.normalize
	.bend  ; normalizeText

imageRange	.block
	movem.l d3-d7/a0-a4, -(sp)
	movea.l Work.Value(a6), a3
	movea.l a3, a4
	adda.l Work.ValueBytes(a6), a4
	movea.l a3, a0
split
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #2, d0
	blo.w bad
	cmpi.b #'.', (a0)+
	bne.w split
	cmpi.b #'.', (a0)
	bne.w split
	lea 1(a0), a2
	lea -1(a0), a1
	movea.l a3, a0
	bsr.w rangeLiteral
	bne.w bad
	move.l d1, d7
	movea.l a2, a0
	movea.l a4, a1
	bsr.w rangeLiteral
	bne.w bad
	cmp.l d7, d1
	blo.w bad
	move.l d1, d0
	sub.l d7, d0
	addq.l #1, d0
	bcs.w bad
	move.l d1, d2
	move.l d7, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a4
	tst.l d0
	rts
	.bend  ; imageRange
rangeLiteral	.block
	bsr.w normalizeText
	bne.w done
	lea Work.Normalized(a6), a0
	move.l d1, d0
	jsr literals.parse
done
	tst.l d0
	rts
	.bend  ; rangeLiteral

	.pub
; A0=borrowed Lexical,D0/D1=first/past lexical token ordinals. Output
; A0/A1=packed bounds,D0/CCR=status. No lexical pointer is retained.
operandView	.block
	movem.l d1-d3/a2-a3, -(sp)
	movea.l a0, a2
	cmp.l d1, d0
	bhs.w bad
	cmp.l Lexical.TokenCount(a2), d1
	bhi.w bad
	add.l d0, d0
	add.l d1, d1
	movea.l Lexical.PackedMap(a2), a3
	moveq #0, d2
	move.w 0(a3, d0.l), d2
	moveq #0, d3
	move.w 0(a3, d1.l), d3
	add.l Lexical.PackedBias(a2), d2
	add.l Lexical.PackedBias(a2), d3
	cmp.l Lexical.Bytes(a2), d3
	bhi.w bad
	cmp.l d3, d2
	bhs.w bad
	lea Lexical.Packed(a2), a0
	lea 0(a0, d3.l), a1
	adda.l d2, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a2-a3
	tst.l d0
	rts
	.bend  ; operandView
	.priv

; Compile only the actual bound RHS, after structural classification has ended.
compileValue	.block
	movem.l d2-d7/a0-a5, -(sp)
	movea.l Work.Input(a6), a0
	move.l Work.Projection+projection.Frame.ValueFirst(a6), d0
	move.l Work.Projection+projection.Frame.ValueLast(a6), d1
	bsr.w operandView
	bne.w bad
	move.l a1, d5
	sub.l a0, d5
	lea Work.Rhs(a6), a1
	move.l d5, d0
	bsr.w copyBytes
	lea Work.Rhs(a6), a0
	movea.l a0, a1
	adda.l d5, a1
	move.l a6, -(sp)
	movea.l Work.Member(a6), a2
	movea.l Work.Scope(a6), a6
	jsr expression.bindFields
	movea.l (sp)+, a6
	bne.w bad
	lea Work.Rhs(a6), a0
	movea.l a0, a1
	adda.l d5, a1
	movea.l a3, a4
	adda.w #source.MAX_LINE, a4
	movea.l a3, a5
	jsr expression.compileUnfolded
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	move.l a3, d1
	sub.l a5, d1
	cmpi.l #255, d1
	bhi.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; compileValue

AsWord	.byte "as", 0
FromWord	.byte "from", 0
KeyWords
	.byte KEY_FORMAT, 6, "format", KEY_SECTIONS, 8, "sections"
	.byte KEY_CONTIGUOUS, 10, "contiguous", KEY_IMAGE, 5, "image"
	.byte KEY_FILL, 4, "fill", KEY_LOAD, 8, "loadaddr", KEY_DEBUG, 5, "debug"
	.byte KEY_MEMBERS, 7, "members", KEY_EXPORTS, 7, "exports", 0
ExportKeyWords
	.byte KEY_DIR, 3, "dir", KEY_FORMAT, 6, "format", KEY_INCLUDE, 7, "include", 0
BssWord	.byte "bss", 0
NoBssWord	.byte "no_bss", 0
SymbolsWord	.byte "symbols", 0
AllWord	.byte "all", 0
PublicWord	.byte "public", 0
NoneWord	.byte "none", 0
BinWord	.byte "bin", 0
SectionsWord	.byte "sections", 0
FirstWord	.byte "first", 0
LineWord	.byte "line", 0
FullWord	.byte "full", 0
TrueWord	.byte "true", 0
YesWord	.byte "yes", 0
OneWord	.byte "1", 0
FalseWord	.byte "false", 0
NoWord	.byte "no", 0
ZeroWord	.byte "0", 0
	.align 2
	.endsection
	.endmodule
