; Shared wire and session fields for the bounded packed-source contract.
; @opforge-owner: opforge.packages.format

	.module opforge.packages.format
	.cpu 68020
	.pub

MAGIC = $42533535; BS55
TARGET_PRESERVE_WRAPPERS = 1
TARGET_NESTED_PATHS = 2
TARGET_ADDITIVE_PATHS = 4
TARGET_ABSOLUTE_FACTS = 16
TARGET_WHOLE_REGISTER_LIST = 8
TARGET_DEFAULT_SCALAR = 32
DICTIONARY_REGISTER_OR_NAMED = 1
DICTIONARY_MEMBER = 2
DICTIONARY_STATE_ARGUMENT = 4
DICTIONARY_BUILTIN = 8
DICTIONARY_ASSIGNMENT_WORD = 16
DICTIONARY_CPU_ARGUMENT = 32
DICTIONARY_LEXICAL_NAMED = 64
DICTIONARY_OPERAND_CALL = 128; exclusive, never a builtin or ordinary name
DICTIONARY_ROLE_ALLOWED = DICTIONARY_REGISTER_OR_NAMED+DICTIONARY_MEMBER+DICTIONARY_STATE_ARGUMENT+DICTIONARY_BUILTIN+DICTIONARY_ASSIGNMENT_WORD+DICTIONARY_CPU_ARGUMENT+DICTIONARY_LEXICAL_NAMED
DICTIONARY_REGISTER_OR_NAMED_BIT = 0
DICTIONARY_MEMBER_BIT = 1
DICTIONARY_STATE_ARGUMENT_BIT = 2
DICTIONARY_BUILTIN_BIT = 3
DICTIONARY_ASSIGNMENT_WORD_BIT = 4
DICTIONARY_CPU_ARGUMENT_BIT = 5
DICTIONARY_LEXICAL_NAMED_BIT = 6

; Numeric operand shapes shared by preparation and row selection.
SHAPE_EMPTY = 0
SHAPE_SINGLE = 1
SHAPE_PREFIXED = 2
SHAPE_PREFIXED_PAIR = 3
SHAPE_PAIR = 4
SHAPE_REGISTER_PAIR = 5
SHAPE_VALUE_REGISTER = 6
SHAPE_PREFIXED_VALUE = 8
SHAPE_REGISTER = 9
SHAPE_VALUE_PAIR = 10
SHAPE_VALUE_TRIPLE = 11
SHAPE_REGISTER_PREFIX_TRIPLE = 12
SHAPE_VALUE_PREFIX_TRIPLE = 13
SHAPE_REGISTER_PREFIX_PAIR = 14
SHAPE_REGISTER_VALUE_TRIPLE = 15
SHAPE_REGISTER_TRIPLE = 16
SHAPE_PREFIXED_REGISTER_QUAD = 17
SHAPE_VALUE_QUAD = 18
OPERAND_LIMIT = 4
DictionaryEntry	.struct
Length	.word ?
Name	.word ?
Qualifier	.byte ?
Roles	.byte ?
.endstruct
DICTIONARY_ENTRY_BYTES = DictionaryEntry.Roles+1

; External CPU files index immutable dictionary entries in capsule or family storage.
DICTIONARY_SHARED = $80000000
DICTIONARY_OFFSET_MASK = $7fffffff
DICTIONARY_COMMON_BIT = 15
DICTIONARY_REFERENCE_MASK = $7fff
DICTIONARY_REFERENCE_LIMIT = $8000
CAPSULE_COMMON_POINTER = -4
CAPSULE_SHARED_PREFIX = 8
; CPU capsule allocation is independently bounded, not a general block limit.
CAPSULE_LIMIT = 2*1024*1024
SharedDictionary	.struct
CommonBytes	.long ?
DigestFirst	.long ?
DigestSecond	.long ?
LocalBytes	.long ?
	.endstruct
SHARED_DICTIONARY_BYTES = SharedDictionary.LocalBytes+4

; Prepared tokenizer control header; case values belong to tkvm.abi.
Tokenizer	.struct
Start	.word ?
States	.word ?
CaseRule	.word ?
StepBudget	.long ?
.endstruct
TOKENIZER_BYTES = Tokenizer.StepBudget+4

Header	.struct
Magic	.long ?
Bytes	.long ?
Dictionary	.long ?
DictionaryCount	.long ?
Rows	.long ?
RowCount	.long ?
RegisterRows	.long ?
RegisterCount	.long ?
Programs	.long ?
ProgramCount	.long ?
Tokenizer	.long ?
TokenizerBytes	.long ?
CpuDirective	.word ?
OrgDirective	.word ?
ByteDirective	.word ?
WordDirective	.word ?
LongDirective	.word ?
EndDirective	.word ?
CpuName	.word ?
NameCount	.word ?
LittleEndian	.word ?
ForDirective	.word ?
MaxAddress	.long ?
RuntimeBytes	.long ?
AlignDirective	.word ?
ResDirective	.word ?
MacroCall	.long ?
MacroCallBytes	.long ?
MacroHeader	.long ?
MacroHeaderBytes	.long ?
MacroReserved	.word ?
EndforDirective	.word ?
MacroFragments	.long ?
MacroFragmentsBytes	.long ?
TargetOffset	.long ?
TargetBytes	.word ?
TargetFlags	.word ?
FilePlan	.long ?
FilePlanBytes	.long ?
EmitDirective	.word ?
WordBytes	.word ?
DataPlan	.long ?
DataPlanBytes	.long ?
MetadataPlan	.long ?
MetadataPlanBytes	.long ?
MemberBindings	.long ?
MemberBindingCount	.long ?
HeadPolicy	.long ?
HeadPolicyBytes	.long ?
DiagnosticPool	.long ?  ; optional pool, starting with a one-based unknown-head template offset
DeclarationPlan	.long ?
DeclarationPlanBytes	.long ?
DeclarationPlanReserved	.word ?
BuiltinSplitName	.word ?
StatePlan	.long ?
StatePlanBytes	.long ?
ExpressionPlan	.long ?
ExpressionPlanBytes	.long ?
BuiltinLenName	.word ?
FillDirective	.word ?
LoopPlan	.long ?
LoopPlanBytes	.long ?
BranchPlan	.long ?
BranchPlanBytes	.long ?
TextPlan	.long ?
TextPlanBytes	.long ?
DsDirective	.word ?  ; shared byte reservation, one scalar count
StatementCompile	.long ?
StatementCompileBytes	.long ?
StatementMatch	.long ?
StatementMatchBytes	.long ?
StatementHead	.long ?
StatementHeadBytes	.long ?
OperandSourcePlan	.long ?
OperandSourceBytes	.long ?
NameDomain	.long ?
NameDomainLow	.long ?
DictionaryCapacity	.long ?
ErrorDirective	.word ?  ; shared source diagnostic with one decoded literal string
WarningDirective	.word ?  ; nonfatal final-pass source diagnostic with one literal string
; Candidate dictionaries and consecutive windows of big-endian word IDs.
; All offsets are absolute from the capsule base. Counts are records.
Details	.long ?
DetailCount	.long ?
Stages	.long ?
StageCount	.long ?
Projections	.long ?
ProjectionCount	.long ?
StageLinks	.long ?
ProjectionLinks	.long ?
Exclusions	.long ?
ExclusionEnd	.long ?
	.endstruct
HEADER_BYTES = Header.ExclusionEnd+4

; Adjacent preparation-program fields share this bounded offset/extent pair.
PreparationProgram	.struct
Offset	.long ?
Bytes	.long ?
	.endstruct

; Contextual member forms are derived from canonical selector projections,
; including unsupported candidates. Field meanings remain package-owned.
MemberBinding	.struct
Name	.word ?
Qualifier	.byte ?
Operand	.byte ?
Field	.word ?
Reserved	.word ?
.endstruct
MEMBER_BINDING_BYTES = MemberBinding.Reserved+2

Context	.struct
Values	.long ?
Defined	.long ?
Count	.long ?
Pc	.long ?
High	.long ?
Owner	.long ?
Kind	.long ?
SectionIds	.long ?
CurrentSection	.word ?
ExpressionPolicy	.word ?  ; shared evaluator observation policy; zero is ordinary behavior
Provenance	.long ?
Package	.long ?
Pass	.word ?
Relocatable	.word ?  ; nonzero for section-relative Hunk output
Parameters	.long ?
ParameterCount	.long ?
ParameterBytes	.long ?  ; bounded table followed by immutable compound payload
RetainedValues	.long ?  ; assembly owner prefix retained across layout replay
SectionBases	.long ?  ; optional canonical Hunk origins; zero means unplaced
TextState	.long ?  ; session-owned shared text encoding state
	.endstruct
CONTEXT_BYTES = Context.TextState+4
POSITION_OBSERVATION_POLICY_BIT = 0
POSITION_OBSERVATION_POLICY = 1<<POSITION_OBSERVATION_POLICY_BIT
STABLE_SELECTION_POLICY_BIT = 1; acquisition requires finalized instruction geometry
SOURCE_AVAILABILITY_POLICY_BIT = 2; initial source-order facts for effects
SOURCE_PROVISIONAL_POLICY_BIT = 3; initial source-order scalar placeholder values

Parameter	.struct
Id	.word ?
Kind	.word ?  ; scalar, flat list or canonical range
Low	.long ?
High	.long ?
	.endstruct
PARAMETER_BYTES = Parameter.High+4
PARAMETER_LIMIT = 512

; The first long remains the direct search key. Identity is the original
; row ordinal, even when two rows share every immutable descriptor.
Row	.struct
Name	.word ?
Qualifier	.byte ?
Shape	.byte ?
Owner	.byte ?
Recipe	.byte ?
Detail	.word ?  ; zero-based Detail ID
Inputs	.long ?  ; StageLinks for a sequence, otherwise ProjectionLinks
RoleInputs	.long ?  ; ProjectionLinks used during operand binding
	.endstruct
ROW_BYTES = Row.RoleInputs+4

Detail	.struct
Priority	.word ?
Program	.word ?
InputCount	.word ?
WidthRank	.byte ?
Unstable	.byte ?
MemberExcluded	.byte ?
RequiredForms	.byte ?
Mode	.word ?
TupleClasses	.word ?
Exclusions	.long ?
TableProgram	.word ?
StateGuard	.word ?
RequiredForm2	.byte ?
TupleClass2	.byte ?
Diagnostic	.word ?
RoleCount	.word ?
RoleReserved	.word ?
	.endstruct
DETAIL_BYTES = Detail.RoleReserved+2
LINK_BYTES = 2
RECIPE_SEQUENCE = 9
REGISTER_BYTES = 6; name, class and value words

; Each value diagnostic stores lengths for two literal/decimal/literal templates.
DIAGNOSTIC_LENGTHS = 4
DIAGNOSTIC_LITERAL_BIT = 15
RECIPE_DIAGNOSTIC = 10
DIAGNOSTIC_SHAPE = 254
DIAGNOSTIC_ARITY_INVERT_BIT = 0; high byte of Detail.Program
DIAGNOSTIC_SPELLING_BIT = 7; high byte of Detail.TableProgram
DIAGNOSTIC_ROOT = 0
DIAGNOSTIC_PAREN = 1
DIAGNOSTIC_TUPLE_FIRST = 2
DIAGNOSTIC_TUPLE_SECOND = 3
DiagnosticResult	.struct
Text	.long ?
Prefix	.word ?
Suffix	.word ?
High	.long ?
Low	.long ?
	.endstruct
DIAGNOSTIC_RESULT_BYTES = DiagnosticResult.Low+4

; Numeric projection roles emitted by the canonical package builder.
PROJECTION_EXPRESSION = 0
PROJECTION_REGISTER = 1
PROJECTION_MEMBER = 2
PROJECTION_CONSTANT = 3
PROJECTION_NAMED = 4
PROJECTION_WRAPPED_REGISTER = 8
PROJECTION_POST_REGISTER = 9
PROJECTION_PRE_REGISTER = 10
PROJECTION_TUPLE_REGISTER = 11
PROJECTION_TUPLE_VALUE = 12
PROJECTION_QUALIFIED_TUPLE_REGISTER = 13
PROJECTION_TUPLE_ARITY = 14
PROJECTION_TARGET = 15
PROJECTION_TARGET_MEMBER = 16
PROJECTION_ATOMIC_TARGET = 17
PROJECTION_MASK = 18
PROJECTION_MEMBER_SHAPE = 19
PROJECTION_WRAPPED_SCALAR = 20
PROJECTION_TUPLE_NAMED = 21
PROJECTION_SCALAR = 22
PROJECTION_TUPLE_IDENTITY = 23
PROJECTION_CALL_REGISTER = 24
PROJECTION_HASH_SCALAR = 25
PROJECTION_PATH = 26
PATH_STEP_BYTES = 4
PATH_UNWRAP_PAREN = 1
PATH_TUPLE_CHILD = 3
PATH_REGISTER_VALUE = 4
PATH_NAMED_REGISTER = 10
PATH_ADDITIVE_LEFT = 11
PATH_ADDITIVE_RIGHT = 12
PATH_SIGNED_WORD = 13
PATH_TUPLE_ARITY = 14
PATH_PLACEHOLDER = 15
PROJECTION_CALL_WRAPPED_REGISTER = 27
PROJECTION_NAME_UNIQUENESS = 28
PROJECTION_REGISTER_INDEX = 29
PROJECTION_WHOLE_REGISTER_LIST = 30
PROJECTION_DEFAULT_SCALAR = 31
PROJECTION_BARE_REGISTER_UPDATE = 32
PROJECTION_CALL_INDEX = 33
CALL_INDEX_DISTINCT_CHOICE = $fe
CALL_INDEX_DISTINCT = $ff
PROJECTION_BOUNDED_REGISTER = 34
PROJECTION_CALL_REGISTER_CHOICE = 35
PROJECTION_CALL_VALUE = 36
PROJECTION_TUPLE_MEMBER = 37
SCALAR_EXACT_SIGNED_BIT = 1

Projection	.struct
Kind	.byte ?
Operand	.byte ?
Class	.word ?
Literal	.long ?
ValueProgram	.word ?
Reserved	.word ?
.endstruct

PROJECTION_BYTES = Projection.Reserved+2

CallIndexProjection	.struct
Kind	.byte ?
Operand	.byte ?
Class	.word ?
Alignment	.byte ?  ; zero selects a single argument, CALL_INDEX_DISTINCT selects distinct indices; choice uses Mask as alternate class
Shift	.byte ?
Mask	.word ?
ValueProgram	.word ?
Selector	.word ?  ; argument index or exact callee ID for a constrained pair
	.endstruct

BoundedRegisterProjection	.struct
Kind	.byte ?
Operand	.byte ?
Class	.word ?
Minimum	.word ?
Maximum	.word ?
ValueProgram	.word ?
Reserved	.word ?
	.endstruct

; Projection kind 29 carries the optional second exact register requirement
; and an unsigned right shift and mask. FF/FFFF denotes a unary projection.
; FF plus a non-FFFF OtherClass is an alternative class for the same operand.
RegisterIndexProjection	.struct
Kind	.byte ?
Operand	.byte ?
Class	.word ?
OtherClass	.word ?
Mask	.word ?
ValueProgram	.word ?
Shift	.byte ?
OtherOperand	.byte ?
	.endstruct

; Scalar projection kind 0 optionally transports one proven numeric address base.
; The flag is valid only for the canonical branch target input; other bits reject.
SCALAR_ADDRESS_IDENTITY = 1
ScalarProjection	.struct
Kind	.byte ?
Operand	.byte ?
Class	.word ?
Literal	.long ?
ValueProgram	.word ?
Flags	.word ?
.endstruct

; Projection kind 18 uses the same 12-byte wire slot with a mask map.
; SecondClass=$ffff means absent and requires SecondShift=0.
; Kind 24 uses Class and Reserved=argument ordinal (0/1), with Literal=0.
MaskProjection	.struct
Kind	.byte ?
Operand	.byte ?
FirstClass	.word ?
SecondClass	.word ?
FirstShift	.byte ?
SecondShift	.byte ?
ValueProgram	.word ?
Flags	.word ?
.endstruct

SequenceStage	.struct
Kind	.byte ?
Reserved	.byte ?
Program	.word ?
InputCount	.word ?
Reserved2	.word ?
Inputs	.long ?  ; ProjectionLinks
.endstruct
STAGE_BYTES = SequenceStage.Inputs+4

; Program families are package kinds, never VM revision selectors.
PROGRAM_FIXED = 1
PROGRAM_ENCODING = 2
PROGRAM_STRUCTURED_ENCODING = 3
PROGRAM_FIXUP = 4
PROGRAM_BRANCH = 5
PROGRAM_TABLE = 6
PROGRAM_VALUE = 7
PROGRAM_CONTEXT_NONE = 0
PROGRAM_CONTEXT_PC = 1
PROGRAM_CONTEXT_STATE = 2; subsequent identities select zero-based state slots
PROGRAM_CONTEXT_SYMBOL = $ffff; operand observation: none, unsettled, stable
Program	.struct
Kind	.word ?
Context	.word ?  ; value programs may consume one context scalar
Offset	.long ?
Bytes	.long ?
.endstruct
PROGRAM_BYTES = Program.Bytes+4

	.endmodule
