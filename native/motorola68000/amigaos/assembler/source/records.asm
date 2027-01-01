; Experimental lowering of one TKVM token line into owned binary source.
; @opforge-owner: opforge.assembler.source.records

	.module opforge.assembler.source.records
	.cpu 68020
	.use opforge.vm.tkvm.runtime as runtime
	.use opforge.vm.tkvm.abi as tokenizerAbi
	.use opforge.assembler.layout.state as state
	.use opforge.assembler.values.values as values
	.use opforge.platform.memory as memory
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.packed_text as text
	.pub

STATUS_OK = 0
STATUS_INVALID = 1
STATUS_OVERFLOW = 2
STATUS_UNSUPPORTED = 3
STATUS_BIND_FAILED = 4
MAX_LINE = 256
MAX_SOURCE_LINE_BYTES = 4096
SECTION_CAPACITY = values.MAX_SECTION_ID
REGION_CAPACITY = 16
PLACEMENT_CAPACITY = 16
MAP_CAPACITY = 16
; Complete prepared streams can exceed an ordinary scratch allocation. Current
; embedded self-builds exceed 2 MiB; bounded growth clamps at this stream ceiling.
RECORD_LIMIT = 3*memory.LIMIT
FLAG_INDENT = 1
FLAG_BLOCK_OPEN_BIT = 1
FLAG_BLOCK_CLOSE_BIT = 2
FLAG_BLOCK_OPEN = 1<<FLAG_BLOCK_OPEN_BIT
FLAG_BLOCK_CLOSE = 1<<FLAG_BLOCK_CLOSE_BIT
FLAG_OMIT_BIT = 3
FLAG_OMIT = 1<<FLAG_OMIT_BIT
FLAG_LAYOUT_BIT = 4
FLAG_LAYOUT = 1<<FLAG_LAYOUT_BIT
FLAG_PLAN = 32
; Dependency preparation owns this role on canonical immutable declarations.
FLAG_MUTABLE_SNAPSHOT = 64
; After lexical lowering, a retained address may describe an existing value.
FLAG_DISPLAY_ADDRESS_BIT = 7
FLAG_DISPLAY_ADDRESS = abi.PRVM_PACKED_FLAG_DISPLAY_ADDRESS
FLAG_ALLOWED = FLAG_INDENT+FLAG_BLOCK_OPEN+FLAG_BLOCK_CLOSE+FLAG_OMIT+FLAG_LAYOUT+FLAG_PLAN+FLAG_MUTABLE_SNAPSHOT+FLAG_DISPLAY_ADDRESS
; Preparation-only placeholder and composed-name tags in packed acquisition.
TOKEN_AT = 40
COMPOSITE = 41
FRAGMENT_LITERAL = 0
FRAGMENT_FULL_LIST = 10
FRAGMENT_NAMED = 11
MACRO_PLAN = 42
; Acquisition-only typed tails share the writer's six-byte plan layout.
LINE_PLAN = 43
OPTIONAL_LINE_PLAN = 44
LINE_PLAN_BIT = 6
LINE_PLAN_FLAG = 1<<LINE_PLAN_BIT; role distinguished from snapshots by terminal typed framing
TOKEN_CONSTANT_DECLARATION = 34
TOKEN_MUTABLE_DECLARATION = 43
TOKEN_CONDITIONAL_DECLARATION = 44
TOKEN_IGNORED_DECLARATION = 45
TOKEN_UPDATE_FIRST = 46
TOKEN_UPDATE_LAST = TOKEN_UPDATE_FIRST+17
UPDATE_ACTION_MAX = 17
; Raw numeric transport; small values retain the original compact form.
TOKEN_WIDE_NUMBER = abi.PRVM_TOKEN_KIND_WIDE_NUMBER
NUMBER_BYTES = abi.PRVM_NUMBER_BYTES
WIDE_NUMBER_BYTES = abi.PRVM_WIDE_NUMBER_BYTES
; Shared packed record and typed plan-trailer layouts; no alignment padding.
RecordHeader	.struct
Length	.byte ?
Flags	.byte ?
Line	.word ?
.endstruct
RECORD_HEADER_BYTES = RecordHeader.Line+2
; Numeric section recipes retain stable source slots until all incoming maps
; are known. Finalization changes opcodes/destinations, never record extents.
LayoutRecord	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
.endstruct
ConcreteSection	.struct
Prefix	.res LayoutRecord.Opcode+1
Kind	.byte ?
Slot	.byte ?
Owner	.word ?  ; preparation-only installed module binding index plus one
Alignment	.long ?
.endstruct
LogicalSection	.struct
Prefix	.res ConcreteSection.Alignment
Destination	.byte ?
Alignment	.long ?
.endstruct
PlaceRecord	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Section	.byte ?
Region	.byte ?
Alignment	.long ?
.endstruct
PackRecord	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Region	.byte ?
Count	.byte ?
Sections	.res PLACEMENT_CAPACITY
.endstruct
PACK_PREFIX_BYTES = PackRecord.Sections
PACK_MAX_RECORD_BYTES = PackRecord.Sections+PLACEMENT_CAPACITY
CONCRETE_SECTION_BYTES = ConcreteSection.Alignment+4
LOGICAL_SECTION_BYTES = LogicalSection.Alignment+4
PLACE_RECORD_BYTES = PlaceRecord.Alignment+4
LAYOUT_PENDING_CONCRETE = 24
LAYOUT_PENDING_LOGICAL = 25
LAYOUT_UNMAPPED_DESTINATION = $ff
LAYOUT_LOGICAL_SECTION = 1
LAYOUT_CONCRETE_SECTION = 2
LAYOUT_SECTION_END = 3
LAYOUT_REGION = 4
LAYOUT_PLACE = 5
LAYOUT_PACK = 6
LAYOUT_HUNK_OUTPUT = 20
HUNK_DEBUG_LINE = $12
HUNK_DEBUG_FULL = $22
HUNK_LIBRARY_FORMAT = $32
HUNK_LIBRARY_SECTIONS = $42
HUNK_LIBRARY_FIRST_EXPORTS = $52
HUNK_OBJECT_FORMAT = $62
LAYOUT_FLAT_OUTPUT = 21
LAYOUT_OUTPUT_EXPRESSION = 27
LAYOUT_LABELED_OUTPUT = 28
LAYOUT_MAP_OUTPUT = 29
LAYOUT_EXPORT_SECTIONS = 30
LAYOUT_LINKLIB = 31
LAYOUT_CAPTURE_LOCAL = 32
CAPTURE_SET = 0
CAPTURE_COPY = 1
CAPTURE_REQUIRE_LIST = 2
CAPTURE_SET_TEXT = 3
CAPTURE_REQUIRE_TEXT = 4
CAPTURE_TEXT_CONTINUE = 5
CAPTURE_LENGTH_UNAVAILABLE = -1
CaptureLocal	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Action	.byte ?
Slot	.word ?
Value	.long ?  ; literal handle or source slot
Length	.long ?  ; list count or CAPTURE_LENGTH_UNAVAILABLE
	.endstruct
CAPTURE_LOCAL_BYTES = CaptureLocal.Length+4
; SET_TEXT.Value is the full byte count. Each TEXT_CONTINUE.Value is the
; offset of its bytes. Payloads are consecutive after the SET_TEXT header.
CAPTURE_TEXT_PREFIX_BYTES = CaptureLocal.Length
CAPTURE_TEXT_CHUNK_BYTES = MAX_LINE-CAPTURE_TEXT_PREFIX_BYTES
CAPTURE_TEXT_CELL = 2
; Owned, sorted module-level object declarations. Text has even padding.
UnitName	.struct
Id	.word ?
Length	.word ?
Mode	.word ?
Target	.word ?  ; unresolved target or one-based absolute definition slot
Text	.byte ?
	.endstruct
UNIT_EXPORT = 0
UNIT_IMPORT = 1
UNIT_ALLOW_ABSOLUTE = 2
UNIT_ABSOLUTE = 3
LINKLIB_FIRST_TARGET = 128
LINKLIB_TARGET_LIMIT = 255
; Input freshness authority for static archive acquisition.
SOURCE_CONTENT = 0
ARCHIVE_PRESENCE = 1
ARCHIVE_CONTENT = 2
LibraryRecord	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
PathBytes	.byte ?  ; includes terminating NUL, zero for binding continuation
Count	.byte ?
Path	.byte ?
	.endstruct
LibraryBinding	.struct
Id	.word ?
NameBytes	.byte ?
Name	.byte ?
	.endstruct
OUTPUT_FORMAT_MAP = 6
OUTPUT_FORMAT_EXPORT_SECTIONS = 7
MAP_SYMBOLS_NONE = 0
MAP_SYMBOLS_ALL = 1
MAP_SYMBOLS_PUBLIC = 2
MapOutput	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Symbols	.byte ?
PathBytes	.byte ?
Path	.byte ?
	.endstruct
MAP_OUTPUT_PREFIX_BYTES = MapOutput.Path
EXPORT_SECTIONS_NO_BSS = 0
EXPORT_SECTIONS_BSS = 1
; Export and map descriptors share a mode byte and the same bounded path tail.
ExportSectionsOutput	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Include	.byte ?
PathBytes	.byte ?
Path	.byte ?
	.endstruct
EXPORT_SECTIONS_OUTPUT_PREFIX_BYTES = ExportSectionsOutput.Path
; Output records share a variable u16 slot vector. Tails follow that vector.
; Zero slots for a Hunk executable or object select implicit CODE and all
; concrete sections in declaration order.
OutputPrefix	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Count	.byte ?
Slots	.word ?
	.endstruct
OUTPUT_PREFIX_BYTES = OutputPrefix.Slots
LabeledOutput	.struct
Header	.res RECORD_HEADER_BYTES
Opcode	.byte ?
Label	.res 4
Declaration	.byte ?
Inner	.byte ?
	.endstruct
LABELED_OUTPUT_PREFIX_BYTES = LabeledOutput.Inner
PlanToken	.struct
Kind	.byte ?
Handle	.long ?
Bytes	.byte ?
.endstruct
PLAN_TOKEN_BYTES = PlanToken.Bytes+1
FlatOutputOptions	.struct
Flags	.word ?
Fill	.word ?
Start	.long ?
End	.long ?
Load	.long ?
	.endstruct
FLAT_OUTPUT_OPTION_BYTES = FlatOutputOptions.Load+4
OUTPUT_CONTIGUOUS = 1
OUTPUT_IMAGE = 2
OUTPUT_FILL = 4
OUTPUT_LOAD = 8
FlatOutputTail	.struct
Format	.byte ?
Options	.res FLAT_OUTPUT_OPTION_BYTES
PathBytes	.byte ?
Path	.byte ?
	.endstruct
FLAT_OUTPUT_TAIL_BYTES = FlatOutputTail.Path
; Immutable prepared form27 carries complete existing expression capsules;
; observation emits canonical21, dropping capsule lengths/payloads. Expression
; results use low32 like Rust scalar-context casts; literal text remains u32.
ExpressionOutputTail	.struct
Format	.byte ?
Options	.res FLAT_OUTPUT_OPTION_BYTES
FillBytes	.byte ?
LoadBytes	.byte ?
PathBytes	.byte ?
Payload	.byte ?  ; path, fill capsule, load capsule, with no trailing bytes
	.endstruct
EXPRESSION_OUTPUT_TAIL_BYTES = ExpressionOutputTail.Payload
NumberToken	.struct
Kind	.byte ?
Value	.long ?
	.endstruct
WideNumberToken	.struct
Kind	.byte ?
High	.long ?
Low	.long ?
	.endstruct
; Prepared-only loop envelope: BE16 iterator identity, followed by EXVM value.
TOKEN_ITERATOR_BINDING = $84
; Preparation-owned nominal type declaration: BE32 retained schema offset.
TOKEN_STRUCT_DECLARATION = $85
; Prepared binary assets: a positive length precedes opaque inline bytes.
; Zero selects a terminal extent in the current acquisition's scratch file.
; Empty files publish no binary token. Extents never enter module images.
TOKEN_BINARY_BYTES = $87
BinaryBytesToken	.struct
Kind	.byte ?
Length	.byte ?
Payload	.byte ?
	.endstruct
BINARY_BYTES_HEADER_BYTES = BinaryBytesToken.Payload
BinaryExtent	.struct
Prefix	.res BINARY_BYTES_HEADER_BYTES
Offset	.long ?
Size	.long ?
	.endstruct
BINARY_EXTENT_BYTES = BinaryExtent.Size+4
; Instruction-only facts are opaque to expression/value and identity owners.
TOKEN_NAME_FACTS = $88
NameFacts	.struct
Valid	.byte ?
Duplicate	.byte ?
.endstruct
ABSOLUTE_FACT_SHIFT = 4
NAME_FACTS_BYTES = NameFacts.Duplicate+1
NameFactsToken	.struct
Kind	.byte ?
Facts	.res NAME_FACTS_BYTES
Bytes	.byte ?
.endstruct
NAME_FACTS_TOKEN_BYTES = NameFactsToken.Bytes+1
BINARY_BYTES_RECORD_BYTES = RECORD_HEADER_BYTES+abi.PRVM_PACKED_DOT_BYTES+BINARY_BYTES_HEADER_BYTES
; Accepted shared EXVM field metadata; consumed before canonical preparation.
QUALIFIED_NAME_QUALIFIER = 1; preparation-only explicit lexical qualification
; A fixed-width data head retains its checked-list policy after unwrapping.
CHECKED_DATA_QUALIFIER = $fc
; .fill uses one private qualifier after expression preparation. The raw
; directive must be unqualified. PackedData receives its original head.
FILL_LITERAL_QUALIFIER = $fd
FIELD_KEY_QUALIFIER = $fe
NameToken	.struct
Kind	.byte ?
Id	.word ?
Qualifier	.byte ?
.endstruct
NAME_TOKEN_BYTES = NameToken.Qualifier+1
TOKEN_NAME_MAX = abi.PRVM_TOKEN_KIND_REGISTER
	; Declaration records retain the common header, numeric name, and marker.
DeclarationRecord	.struct
Header	.res RECORD_HEADER_BYTES
Name	.res NAME_TOKEN_BYTES
Marker	.byte ?
Rhs	.byte ?
.endstruct
DECLARATION_HEADER_BYTES = DeclarationRecord.Rhs
TOKEN_LABEL_DECLARATION = 5
; Normalized assignment prefix, relative to its NameToken.
DECLARATION_MARKER = NameToken.Qualifier+1
DECLARATION_VALUE = DECLARATION_MARKER+1
IteratorToken	.struct
Kind	.byte ?
Id	.word ?
Value	.byte ?
.endstruct
BIND_ROLE_WIDTH = 3
BIND_ROLE_PACKAGE_NAME = 4
SYNTAX_MEMBER_QUALIFIER = $81; acquisition-only package syntax; stripped before execution
; A later exact declaration shadows a possible tuple suffix. Keep the
; prepared record's span fixed and expose the resolved scalar to selectors.
EXACT_TUPLE_QUALIFIER = $82
TupleSuffix	.struct
Close	.byte ?
Dot	.byte ?
Field	.res NAME_TOKEN_BYTES
.endstruct
TUPLE_SUFFIX_BYTES = TupleSuffix.Field+NAME_TOKEN_BYTES
BIND_ROLE_MEMBER_NAME = 5
BIND_ROLE_INLINE_HEAD = 6
BIND_ROLE_STATE_ARGUMENT = 7
BIND_ROLE_CALL_NAME = 8
BIND_ROLE_TEXT_NAME = 9

Frame	.struct
Tokens	.long ?
TokenBytes	.long ?
Count	.long ?
Lexemes	.long ?
LexemeBytes	.long ?
Output	.long ?
Capacity	.long ?
Binder	.long ?
Context	.long ?
SourceLine	.word ?
Used	.word ?
Source	.long ?
SourceBytes	.long ?
NameDirective	.word ?  ; package ID whose first operand uses the binder; 0 disables
WidthDirective	.word ?  ; package ID whose first comma-separated operand is a width; 0 disables
PackedMap	.long ?  ; optional Count+1 u16 packed offsets
DataWidthDirective	.word ?  ; configured .emit identity
FillWidthDirective	.word ?  ; configured .fill identity
HeadToken	.word ?  ; physical head selected by PRVM; Count means values with no head
MemberBinder	.long ?  ; optional contextual package-member binding callback
StatePlan	.long ?  ; optional package state plan for first-operand name binding
NextKind	.long ?  ; raw lookahead for contextual binder; $ffff at the line end
TextPlan	.long ?  ; compiled shared text grammar
TextPlanBytes	.long ?
CurrentToken	.long ?  ; transient lexical cursor for contextual binder callbacks
AttachedHead	.long ?  ; present byte, qualifier byte and name word; zero disables
	.endstruct
FRAME_BYTES = Frame.AttachedHead+4

Token	.struct
Kind	.word ?
Reserved	.word ?
Start	.long ?
End	.long ?
Offset	.long ?
Length	.long ?
	.endstruct
TOKEN_BYTES = Token.Length+4

.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=Frame, whose input/output storage must not overlap. Tokens are native
; 20-byte TKVM records; Count records must fit TokenBytes. SourceLine is u16.
; Binder: A0=lexeme, D0=length, A1=Context; returns D0=0, D1=u16 canonical
; identifier ID, D2=u8 qualifier. It preserves D3-D7/A2-A6; CCR unspecified.
; Binder owns namespace/alias resolution; this writer contains no CPU semantics.
; NameDirective is a package-owned directive ID, or zero to disable numeric-name
; operands. Its first operand uses the same binder as identifier spellings.
; Result: [u8(total length-1), u8(flags), u16 source line], followed by
; Binder input D2 is 1 for the first name when a head is selected, 2 for a dotted
; statement head, BIND_ROLE_INLINE_HEAD for a head after a leading label,
; BIND_ROLE_WIDTH for the first comma-separated WidthDirective operand,
; BIND_ROLE_PACKAGE_NAME for the first NameDirective operand (including quoted names),
; BIND_ROLE_MEMBER_NAME after a dot outside the statement head,
; BIND_ROLE_CALL_NAME for that member when followed by an open parenthesis,
; otherwise 0. Count as HeadToken binds the first name as a value and excludes
; statement operand roles. Width names retain package identity.
; The callback returns the existing D2 qualifier.
; Optional MemberBinder receives A0=Frame,A1=current token. It returns D0=0
; with D1=base ID,D2=field ID,D3=base qualifier, 1 for an ordinary name or 2
; for invalid binding. It preserves D4-D7/A2-A6. Zero disables this callback.
; TKVM kind bytes: kinds 0/1 have u16 ID,u8 qualifier; kind2 has BE u32 value;
; TOKEN_WIDE_NUMBER has BE u64 bits, emitted only for a nonzero high word.
; kind 3 has [u8 decoded byte count, decoded bytes]. Kinds 4..40 have no
; payload. Kind 41 is a bounded composite recipe:
; [41, payload byte count, logical kind (0/1), fragment count, fragments].
; A literal fragment is [0, byte count, identifier bytes]; 1..9 denote
; positional arguments. Tags 10 (full argument list) and 11 (named argument,
; followed by one-based formal index) are reserved for the template expander.
; The record has no pointers: all fragment data is within its own byte count.
; All multibyte output fields are big-endian, with no alignment padding.
; Unknown kinds are unsupported.
; Bit zero is indentation; scope lowering adds numeric block-open/close bits.
; Returns D0=status, D1=length; Frame.Used equals D1. Preserves other registers.
; CCR reflects D0. On failure Used/D1 are zero, and any written prefix is zero
; (an invalid record length). Payload bytes and binder side effects may remain.
; Write an already-selected operand list. Count is the no-head sentinel;
; members keep their numeric roles, and the first bare name is a value.
; Same ABI/status/preservation as writeLine; updates Frame.HeadToken.
writeValues	.block
	move.l Frame.Count(a0), d0
	move.w d0, Frame.HeadToken(a0)
	clr.l Frame.AttachedHead(a0)
	bra.w writeLine
	.bend  ; writeValues

writeLine	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.w Frame.Used(a5)
	movea.l Frame.Output(a5), a3
	move.l Frame.Capacity(a5), d0
	beq.w overflow
	clr.b (a3)
	cmpi.l #4, d0
	blo.w overflow
	cmpi.l #MAX_LINE, d0
	bls.w capacityReady
	move.l #MAX_LINE, d0
capacityReady
	add.l a3, d0
	bcs.w invalid
	movea.l d0, a4
	move.l Frame.Count(a5), d7
	moveq #0, d0
	move.w Frame.HeadToken(a5), d0
	cmp.l d7, d0
	bhi.w invalid
	cmpi.l #MAX_LINE-4, d7
	bhi.w overflow
	move.l d7, d0
	mulu.w #20, d0
	cmp.l Frame.TokenBytes(a5), d0
	bhi.w invalid
	movea.l Frame.Tokens(a5), a2
	add.l a2, d0
	bcs.w invalid
	move.l Frame.Lexemes(a5), d0
	add.l Frame.LexemeBytes(a5), d0
	bcs.w invalid
	addq.l #1, a3
	moveq #0, d0
	tst.l d7
	beq.w flagsReady
	cmpi.l #1, Token.Start(a2)
	bls.w flagsReady
	; The selected statement head follows an explicit label or a named
	; declaration. Keep the physical columns on the lexical tokens.
	tst.w Frame.HeadToken(a5)
	beq.w indented
	cmp.w Frame.HeadToken(a5), d7
	bne.w flagsReady
	cmpi.l #2, d7
	bne.w indented
	cmpi.w #abi.PRVM_TOKEN_KIND_COLON, TOKEN_BYTES+Token.Kind(a2)
	bne.w indented
	move.l Token.End(a2), d1
	cmp.l TOKEN_BYTES+Token.Start(a2), d1
	beq.w flagsReady
indented
	moveq #1, d0
flagsReady
	move.b d0, (a3)+
	move.w Frame.SourceLine(a5), (a3)+
loop
	bsr.w mapCursor
	tst.l d7
	beq.w complete
	move.l Token.Offset(a2), d0
	cmp.l Frame.LexemeBytes(a5), d0
	bhi.w invalid
	move.l Frame.LexemeBytes(a5), d1
	sub.l d0, d1
	move.l Token.Length(a2), d6
	cmp.l d1, d6
	bhi.w invalid
	movea.l Frame.Lexemes(a5), a0
	adda.l d0, a0
	moveq #0, d3
	move.w Token.Kind(a2), d3
	move.w Token.Reserved(a2), d0
	andi.w #runtime.TOKEN_RECIPE_INVALID, d0
	bne.w unsupported
	move.w Token.Reserved(a2), d0
	andi.w #runtime.TOKEN_RECIPE_VALID, d0
	bne.w composedName
	cmpi.w #40, d3
	bhi.w unsupported
	cmpi.w #3, d3
	beq.w compositeString
	bra.w regularToken
composedName
	move.l Frame.LexemeBytes(a5), d0
	sub.l Token.Offset(a2), d0
	sub.l d6, d0
	cmpi.l #2, d0
	blo.w invalid
	adda.l d6, a0
	moveq #0, d4
	move.b (a0)+, d4
	beq.w invalid
	cmp.l d7, d4
	bhi.w invalid
	moveq #0, d1
	move.b (a0)+, d1
	cmpi.l #2, d1
	blo.w invalid
	subq.l #2, d0
	cmp.l d0, d1
	bhi.w invalid
	move.l a4, d0
	sub.l a3, d0
	move.l d1, d2
	addq.l #2, d2
	cmp.l d0, d2
	bhi.w overflow
	move.b #COMPOSITE, (a3)+
	move.b d1, (a3)+
copyComposedName
	move.b (a0)+, (a3)+
	subq.l #1, d1
	bne.w copyComposedName
	subq.l #1, d4
	move.l d4, d0
	move.l Frame.PackedMap(a5), d1
	beq.w recipeMapped
	movem.l d4/a0, -(sp)
	movea.l d1, a0
	move.l a2, d1
	sub.l Frame.Tokens(a5), d1
	divu.w #20, d1
	andi.l #$ffff, d1
	add.l d1, d1
	adda.l d1, a0
	move.w (a0), d1
recipeMap
	tst.l d4
	beq.w recipeMapDone
	addq.l #2, a0
	move.w d1, (a0)
	subq.l #1, d4
	bra.w recipeMap
recipeMapDone
	movem.l (sp)+, d4/a0
recipeMapped
	sub.l d4, d7
	mulu.w #20, d4
	adda.l d4, a2
	bra.w next
compositeString
	moveq #0, d2
	bsr.w packageNameOperand
	tst.l d0
	beq.w dataString
	moveq #0, d3
	bra.w tokenKindReady
dataString
	bsr.w literalString
	tst.l d0
	beq.w next
	bra.w overflow
regularToken
	cmpi.w #2, d3
	bne.w tokenKindReady
	moveq #0, d2
	bsr.w packageNameOperand
	tst.l d0
	beq.w tokenKindReady
	moveq #0, d3  ; numeric-looking spellings can be package-owned names
tokenKindReady
	moveq #1, d4
	cmpi.w #2, d3
	bhi.w sizeReady
	moveq #4, d4
	cmpi.w #2, d3
	blo.w sizeReady
	moveq #5, d4
sizeReady
	move.l a4, d0
	sub.l a3, d0
	cmp.l d4, d0
	blo.w overflow
	cmpi.w #2, d3
	bhi.w punctuation
	tst.l d6
	beq.w invalid
	move.l d6, d0
	cmpi.w #2, d3
	beq.w numeric
	move.l Frame.AttachedHead(a5), d1
	beq.w ordinaryBinding
	move.l Frame.Count(a5), d2
	sub.l d7, d2
	cmp.w Frame.HeadToken(a5), d2
	bne.w ordinaryBinding
	cmpi.l #2, d7
	blo.w invalid
	; Both lexical rows map to the start of this one packed head.
	adda.w #TOKEN_BYTES, a2
	subq.l #1, d7
	bsr.w mapCursor
	move.b d3, (a3)+
	move.w d1, (a3)+
	swap d1
	move.b d1, (a3)+
	bra.w next
ordinaryBinding
	move.l Frame.Binder(a5), d1
	beq.w bindFailed
	movea.l d1, a6
	movea.l Frame.Context(a5), a1
	; The package PRVM selected a physical head token before binding.
	; D7 is remaining source records, including a composed recipe's head.
	move.l Frame.Count(a5), d2
	sub.l d7, d2
	beq.w firstName
	cmp.w Frame.HeadToken(a5), d2
	beq.w inlineHead
	cmpi.w #7, Token.Kind-20(a2)
	bne.w ordinaryRole
	subq.l #1, d2
	cmp.w Frame.HeadToken(a5), d2
	beq.w directiveName
	bra.w memberName
firstName
	cmp.w Frame.HeadToken(a5), d7
	beq.w ordinaryRole
	moveq #1, d2
	bra.w bindName
inlineHead
	moveq #BIND_ROLE_INLINE_HEAD, d2
	bra.w bindName
directiveName
	moveq #2, d2
	bra.w bindName
memberName
	moveq #BIND_ROLE_MEMBER_NAME, d2
	cmpi.l #1, d7
	bls.w bindName
	cmpi.w #tokenizerAbi.KIND_OPEN_PAREN, Token.Kind+20(a2)
	bne.w bindName
	moveq #BIND_ROLE_CALL_NAME, d2
	bra.w bindName
ordinaryRole
	moveq #0, d2
bindName
	tst.l d2
	bne.w callBinder
	moveq #0, d2
	bsr.w packageNameOperand
	moveq #0, d2
	tst.l d0
	beq.w widthOperand
	cmpi.l #3, d0
	beq.w textIdentity
	moveq #BIND_ROLE_PACKAGE_NAME, d2
	cmpi.l #2, d0
	bne.w restoreLength
	moveq #BIND_ROLE_STATE_ARGUMENT, d2
	bra.w restoreLength
widthOperand
	; Only an explicit width followed by a comma has package identity.
	; A single count expression must retain the normal lexical environment.
	cmpi.l #2, d7
	blo.w restoreLength
	cmpi.w #tokenizerAbi.KIND_COMMA, Token.Kind+20(a2)
	bne.w restoreLength
	moveq #0, d2
	move.w Frame.WidthDirective(a5), d2
	bsr.w nameOperand
	moveq #0, d2
	tst.l d0
	bne.w widthIdentity
	move.w Frame.DataWidthDirective(a5), d2
	bsr.w nameOperand
	moveq #0, d2
	tst.l d0
	bne.w widthIdentity
	move.w Frame.FillWidthDirective(a5), d2
	bsr.w nameOperand
	moveq #0, d2
	tst.l d0
	beq.w restoreLength
widthIdentity
	moveq #BIND_ROLE_WIDTH, d2
	bra.w restoreLength
textIdentity
	moveq #BIND_ROLE_TEXT_NAME, d2
restoreLength
	move.l d6, d0
callBinder
	move.l a2, Frame.CurrentToken(a5)
	; A single captured identifier may represent a package-declared member.
	; Keep one lexical map entry while emitting its numeric wrapper. Shared
	; directives and statement names are excluded by the contextual callback.
	tst.l d2
	bne.w ordinaryName
	move.l Frame.MemberBinder(a5), d0
	beq.w ordinaryName
	move.l d3, -(sp)  ; retain contextual lowering, not the raw TKVM kind
	movem.l a0-a1, -(sp)
	movea.l d0, a6
	movea.l a5, a0
	movea.l a2, a1
	jsr (a6)
	movem.l (sp)+, a0-a1
	cmpi.l #1, d0
	beq.w ordinaryMember
	addq.l #4, sp
	tst.l d0
	bne.w bindFailed
	cmpi.l #$ffff, d1
	bhi.w bindFailed
	cmpi.l #$ffff, d2
	bhi.w bindFailed
	cmpi.l #$ff, d3
	bhi.w bindFailed
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #11, d0
	blo.w overflow
	move.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a3)+
	clr.b (a3)+
	move.w d1, (a3)+
	move.b d3, (a3)+
	move.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, (a3)+
	move.b #abi.PRVM_TOKEN_KIND_DOT, (a3)+
	clr.b (a3)+
	move.w d2, (a3)+
	clr.b (a3)+
	bra.w next
ordinaryMember
	move.l (sp)+, d3
ordinaryName
	move.l #$ffff, Frame.NextKind(a5)
	cmpi.l #2, d7
	blo.w lookaheadReady
	moveq #0, d0
	move.w Token.Kind+Token.Length+4(a2), d0
	move.l d0, Frame.NextKind(a5)
lookaheadReady
	movea.l Frame.Binder(a5), a6
	move.l d6, d0
	jsr (a6)
	tst.l d0
	bne.w bindFailed
	cmpi.l #$ffff, d1
	bhi.w bindFailed
	cmpi.l #$ff, d2
	bhi.w bindFailed
	move.b d3, (a3)+
	move.w d1, (a3)+
	move.b d2, (a3)+
	bra.w next
numeric
	cmpi.w #runtime.NUMBER_VALID, Token.Reserved(a2)
	bne.w invalid
	move.l Frame.LexemeBytes(a5), d0
	sub.l Token.Offset(a2), d0
	sub.l d6, d0
	cmpi.l #8, d0
	blo.w invalid
	adda.l d6, a0
	move.l (a0)+, d1
	bne.w wideNumber
	move.l (a0), d1
	move.b d3, (a3)+
	move.l d1, (a3)+
	bra.w next
wideNumber
	; Preserve normalized u64 transport; shared EXVM owns scalar range checks.
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #WIDE_NUMBER_BYTES, d0
	blo.w overflow
	move.b #TOKEN_WIDE_NUMBER, (a3)+
	move.l d1, (a3)+
	move.l (a0), (a3)+
	bra.w next
punctuation
	move.b d3, (a3)+
next
	adda.w #20, a2
	subq.l #1, d7
	bra.w loop
complete
	bsr.w mapCursor
	move.l a3, d1
	movea.l Frame.Output(a5), a0
	sub.l a0, d1
	move.w d1, Frame.Used(a5)
	move.l d1, d0
	subq.w #1, d0
	move.b d0, (a0)
	moveq #STATUS_OK, d0
	bra.w done
invalid
	moveq #STATUS_INVALID, d0
	bra.w failed
overflow
	moveq #STATUS_OVERFLOW, d0
	bra.w failed
unsupported
	moveq #STATUS_UNSUPPORTED, d0
	bra.w failed
bindFailed
	moveq #STATUS_BIND_FAILED, d0
failed
	moveq #0, d1
done
	tst.l d0
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; writeLine

; Recognize the first operand of either .cpu or a package state directive.
; A3=output cursor,A5=Frame. D0=0 absent,1 CPU,2 state; other registers preserved.
packageNameOperand	.block
	movem.l d1-d3/a1, -(sp)
	move.l Frame.Count(a5), d1
	cmp.w Frame.HeadToken(a5), d1
	beq.w absent
	move.l Frame.TextPlan(a5), d0
	beq.w ordinaryNameOperand
	movem.l a0, -(sp)
	movea.l d0, a1
	move.l Frame.TextPlanBytes(a5), d1
	movea.l Frame.Output(a5), a0
	move.l a3, d0
	sub.l a0, d0
	jsr text.nameRole
	movem.l (sp)+, a0
	tst.l d0
	bne.w absent
	tst.l d1
	beq.w ordinaryNameOperand
	moveq #3, d0
	bra.w done
ordinaryNameOperand
	moveq #0, d2
	move.w Frame.NameDirective(a5), d2
	bsr.w nameOperand
	tst.l d0
	bne.w done
	move.l Frame.StatePlan(a5), d0
	beq.w done
	movea.l d0, a1
	moveq #0, d3
	move.w state.Header.Directives(a1), d3
	adda.l state.Header.DirectiveRows(a1), a1
next
	tst.w d3
	beq.w absent
	cmpi.w #state.NAMED, state.Directive.Shape(a1)
	bne.w advance
	move.w state.Directive.Head(a1), d2
	bsr.w nameOperand
	tst.l d0
	beq.w advance
	moveq #2, d0
	bra.w done
advance
	adda.w #state.DIRECTIVE_BYTES, a1
	subq.w #1, d3
	bra.w next
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a1
	tst.l d0
	rts
	.bend  ; packageNameOperand

; A3=current output,A5=Frame,D2=configured directive ID (zero disables).
; D0=1 for its first operand, otherwise zero. Preserve other registers and A0.
; Recognize the emitted statement prefix, including an optional leading label.
nameOperand	.block
	movem.l d1-d2/a1, -(sp)
	move.l Frame.Count(a5), d1
	cmp.w Frame.HeadToken(a5), d1
	beq.w no
	tst.w d2
	beq.w no
	movea.l Frame.Output(a5), a1
	move.l a3, d0
	sub.l a1, d0
	cmpi.l #RECORD_HEADER_BYTES+abi.PackedDot.Name+NAME_TOKEN_BYTES, d0
	beq.w directive
	cmpi.l #RECORD_HEADER_BYTES+NAME_TOKEN_BYTES+abi.PackedDot.Name+NAME_TOKEN_BYTES, d0
	beq.w columnLabel
	cmpi.l #RECORD_HEADER_BYTES+NAME_TOKEN_BYTES+1+abi.PackedDot.Name+NAME_TOKEN_BYTES, d0
	bne.w no
	cmpi.b #TOKEN_NAME_MAX, RECORD_HEADER_BYTES+NameToken.Kind(a1)
	bhi.w no
	cmpi.b #abi.PRVM_TOKEN_KIND_COLON, RECORD_HEADER_BYTES+NAME_TOKEN_BYTES(a1)
	bne.w no
	addq.l #NAME_TOKEN_BYTES+1, a1
	bra.w directive
columnLabel
	; Column-one labels acquire their colon in shared scope normalization,
	; after the writer has already bound this directive's numeric operand.
	tst.b RecordHeader.Flags(a1)
	bne.w no
	cmpi.b #TOKEN_NAME_MAX, RECORD_HEADER_BYTES+NameToken.Kind(a1)
	bhi.w no
	addq.l #NAME_TOKEN_BYTES, a1
directive
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, RECORD_HEADER_BYTES(a1)
	bne.w no
	cmpi.b #TOKEN_NAME_MAX, RECORD_HEADER_BYTES+abi.PackedDot.Name+NameToken.Kind(a1)
	bhi.w no
	tst.b RECORD_HEADER_BYTES+abi.PackedDot.Name+NameToken.Qualifier(a1)
	bne.w no
	moveq #0, d1
	move.b RECORD_HEADER_BYTES+abi.PackedDot.Name+NameToken.Id(a1), d1
	lsl.w #8, d1
	move.b RECORD_HEADER_BYTES+abi.PackedDot.Name+NameToken.Id+1(a1), d1
	cmp.w d2, d1
	bne.w no
	moveq #1, d0
	bra.w done
no
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	rts
	.bend  ; nameOperand

	.priv

	; Record the packed cursor for the current lexical index. Recipe members
; share their recipe start; the following lexical boundary records its end.
mapCursor	.block
	movem.l d0-d2/a0, -(sp)
	move.l Frame.PackedMap(a5), d0
	beq.w done
	movea.l d0, a0
	move.l a2, d1
	sub.l Frame.Tokens(a5), d1
	divu.w #20, d1
	andi.l #$ffff, d1
	add.l d1, d1
	move.l a3, d2
	sub.l Frame.Output(a5), d2
	move.w d2, 0(a0, d1.l)
done
	movem.l (sp)+, d0-d2/a0
	rts
	.bend  ; mapCursor

	.pub
; A0=completed writer Frame,D1=nonzero arena handle. Append the six-byte
; typed trailer. D0/CCR=status,D1=record bytes on success. Preserves others.
appendPlan	.block
	movem.l d2/a1, -(sp)
	tst.l d1
	beq.w bad
	moveq #0, d2
	move.w Frame.Used(a0), d2
	addq.l #PLAN_TOKEN_BYTES, d2
	cmpi.l #MAX_LINE, d2
	bhi.w bad
	cmp.l Frame.Capacity(a0), d2
	bhi.w bad
	movea.l Frame.Output(a0), a1
	adda.w Frame.Used(a0), a1
	move.b #MACRO_PLAN, PlanToken.Kind(a1)
	move.l d1, PlanToken.Handle(a1)
	move.b #PLAN_TOKEN_BYTES, PlanToken.Bytes(a1)
	move.w d2, Frame.Used(a0)
	movea.l Frame.Output(a0), a1
	ori.b #FLAG_PLAN, RecordHeader.Flags(a1)
	move.l d2, d1
	subq.w #1, d2
	move.b d2, RecordHeader.Length(a1)
	moveq #0, d0
	bra.w done
bad
	moveq #STATUS_OVERFLOW, d0
	moveq #0, d1
done
	movem.l (sp)+, d2/a1
	tst.l d0
	rts
	.bend  ; appendPlan

	.pub
; TKVM already decodes string escapes into its lexeme buffer. Encode those
; bytes as [3, u8 length, bytes] without revisiting source text. A0/D6 are
; the decoded lexeme; A3/A4 are the bounded output cursor/end. D0=0 success,
; 3 overflow. A3 advances; other registers are preserved.
literalString	.block
	movem.l d1/a0, -(sp)
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #2, d0
	blo.w overflow
	move.l d6, d1
	addq.l #2, d1
	cmp.l d1, d0
	blo.w overflow
	cmpi.l #250, d6
	bhi.w overflow
	move.b #abi.PRVM_TOKEN_KIND_STRING, (a3)+
	move.b d6, (a3)+
	move.l d6, d1
copy
	tst.l d1
	beq.w complete
	move.b (a0)+, (a3)+
	subq.l #1, d1
	bra.w copy
complete
	moveq #0, d0
	bra.w done
overflow
	moveq #3, d0
done
	movem.l (sp)+, d1/a0
	rts
	.bend  ; literalString

	.endsection
	.endmodule
