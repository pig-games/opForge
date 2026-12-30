; Current EXVM control over bound numeric tokens. No source text parser.
; @opforge-owner: opforge.vm.exvm.runtime
	.module opforge.vm.exvm.runtime
	.cpu 68020
	.use opforge.vm.tkvm.abi as tokens
	.use opforge.assembler.source.records as source
	.use opforge.vm.exprvm.runtime as expr
	.include "../../debug/telemetry_macros.i"
	.pub
STATUS_OK = 0
STATUS_SYNTAX = 1
STATUS_PROGRAM = 2
STATUS_WORKSPACE = 3
STATUS_DEPTH = 4
STATUS_STEPS = 5
STATUS_UNSUPPORTED = 6
STATUS_OUTPUT = 7
MODE_SCALAR = 0
MODE_TYPED = 1
MODE_FIELDS = 2
MODE_SYNTAX = 3
; BE postfix constructor events. Offsets address the input packed token view.
SyntaxEvent	.struct
Kind	.byte ?
Detail	.byte ?
Arity	.word ?
Start	.word ?
End	.word ?
NameStart	.word ?
NameEnd	.word ?
.endstruct
SYNTAX_EVENT_BYTES = SyntaxEvent.NameEnd+2
SYNTAX_IDENTIFIER = 1
SYNTAX_REGISTER = 2
SYNTAX_NUMBER = 3
SYNTAX_STRING = 4
SYNTAX_PLACEHOLDER = 5
SYNTAX_CURRENT = 6
SYNTAX_UNARY = 7
SYNTAX_BINARY = 8
SYNTAX_TERNARY = 9
SYNTAX_RANGE = 10
SYNTAX_LIST = 11
SYNTAX_CALL = 12
SYNTAX_STRUCT = 13
SYNTAX_FIELD = 14
SYNTAX_INDEX = 15
SYNTAX_MEMBER = 16
BUILD_LIMIT = 128
FIELD_LIMIT = 128
; Canonical package::ExvmOpcode wire values.
OP_END = $00
OP_JUMP = $01
OP_JUMP_IF_TRUE = $02
OP_CALL = $03
OP_RETURN = $04
OP_PEEK_KIND = $10
OP_PEEK_OPERATOR = $11
OP_ADVANCE = $20
OP_CONSUME_OPERATOR = $21
OP_CONSUME_KIND = $22
OP_LOAD_TOKEN_TEXT = $32
OP_BUILD_UNARY = $40
OP_BUILD_BINARY = $41
OP_BUILD_TERNARY = $42
OP_BUILD_RANGE = $43
OP_BUILD_IDENTIFIER = $60
OP_BUILD_NUMBER = $61
OP_BUILD_CURRENT_ADDRESS = $62
OP_PARSE_GROUPING = $63
OP_PARSE_LIST = $64
OP_PARSE_STRUCT_LITERAL_IF_PRESENT = $65
OP_PARSE_POSTFIX_CHAIN = $66
OP_BUILD_STRING = $67
OP_BUILD_PLACEHOLDER = $68
OP_BUILD_REGISTER = $69
OP_PARSE_CALL = $6a
OP_EMIT_DIAG = $70
OP_FAIL = $72
MAX_DEPTH = 16
CALL_LIMIT = MAX_DEPTH*32
OUTPUT_LIMIT = 64
; Each canonical subroutine permits the root plus sixteen recursive calls.
; Calls pack target in high16 and return PC in low16.
NONE = $ffffffff
Request	.struct
Tokens	.long ?
TokenBytes	.long ?
Program	.long ?
ProgramBytes	.long ?
Output	.long ?
OutputBytes	.long ?
StepBudget	.long ?
Status	.long ?
Consumed	.long ?
Used	.long ?
Scratch	.long ?
ScratchBytes	.long ?
Mode	.long ?
LenName	.long ?
SplitName	.long ?
FieldCount	.long ?
Anchor	.long ?
	.endstruct
REQUEST_BYTES = Request.Anchor+4
; Classification events identify accepted bare keys, never expression children.
Field	.struct
Span	.word ?
Id	.word ?
Owner	.word ?
	.endstruct
FIELD_BYTES = Field.Owner+2
	.priv
Fragment	.struct
Start	.long ?
Name	.long ?  ; NONE unless this is an unconsumed bare identifier
TokenStart	.long ?
Anchor	.word ?
TokenEnd	.word ?
	.endstruct
FRAGMENT_BYTES = Fragment.TokenEnd+2
Sequence	.struct
Start	.long ?
Count	.long ?
Name	.long ?
Close	.long ?
Owner	.long ?
TokenStart	.long ?
FirstField	.long ?
	.endstruct
SEQUENCE_BYTES = Sequence.FirstField+4
State	.struct
Cursor	.long ?
Used	.long ?
TokenCursor	.long ?
TokenKind	.word ?
TokenBytes	.word ?
Calls	.word ?
Outputs	.word ?
Depth	.word ?
Predicate	.word ?
Spans	.word ?
Values	.word ?
Fields	.word ?
Builds	.word ?
EmitStatus	.long ?
TypedRequired	.long ?
Event	.res SYNTAX_EVENT_BYTES
ChildStart	.long ?
ChildEnd	.long ?
OperatorEnd	.long ?
OperatorStart	.long ?
MetadataStart	.long ?
OperatorKind	.word ?
OperatorDetail	.word ?
ChildAnchor	.word ?
Anchor	.word ?
	.endstruct
CALLS = State.Anchor+2
OUTPUTS = CALLS+CALL_LIMIT*4
	.pub
FIELDS = OUTPUTS+OUTPUT_LIMIT*FRAGMENT_BYTES
SPAN_OFFSETS = FIELDS+FIELD_LIMIT*FIELD_BYTES
SCRATCH_BYTES = SPAN_OFFSETS+OUTPUT_LIMIT*4
	.section code, kind=code
	.pub
; Compile package-controlled grammar directly into bounded ExprVM postfix.
; A0=Request; disjoint bounded tokens/program/output/scratch. Program/token
; lengths <=65535; scratch even. Mode selects scalar operand IDs, canonical
; typed IDs, or grammar-only field classification without an output region.
; D0/CCR=status; all other registers preserved. Used/FieldCount publish only
; on success, Consumed always identifies the exact bounded token cursor.
; Syntax mode publishes Anchor as a packed token offset on success, -1 otherwise.
; Syntax mode with zero Output and OutputBytes observes without writing events.
; Failed output/event bytes are uncommitted. No pointers escape this call.
; Fragment metadata stores only postfix starts and deferred identifier heads;
; it contains no child links or semantic tree. CALLS retains EXVM recursion.
compile	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_EXVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_EXPRESSION_FRONTEND
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Request.Consumed(a5)
	clr.l Request.Used(a5)
	clr.l Request.FieldCount(a5)
	move.l #NONE, Request.Anchor(a5)
	movea.l Request.Scratch(a5), a6
	move.l a6, d0
	beq.w invalidScratch
	btst #0, d0
	bne.w invalidScratch
	move.l Request.ScratchBytes(a5), d1
	cmpi.l #SCRATCH_BYTES, d1
	blo.w invalidScratch
	add.l d1, d0
	bcs.w invalidScratch
	movea.l a6, a1
	moveq #CALLS/4-1, d0
clear
	clr.l (a1)+
	dbra d0, clear
	move.l #NONE, State.TokenCursor(a6)
	clr.l Request.Status(a5)
	move.l Request.TokenBytes(a5), d0
	cmpi.l #65535, d0
	bhi.w programBad
	move.l Request.ProgramBytes(a5), d0
	beq.w programBad
	cmpi.l #65535, d0
	bhi.w programBad
	move.l Request.Tokens(a5), d0
	add.l Request.TokenBytes(a5), d0
	bcs.w programBad
	move.l Request.Program(a5), d0
	add.l Request.ProgramBytes(a5), d0
	bcs.w programBad
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bhi.w programBad
	cmpi.l #MODE_FIELDS, Request.Mode(a5)
	beq.w outputReady
	move.l Request.Output(a5), d0
	add.l Request.OutputBytes(a5), d0
	bcs.w programBad
outputReady
	; The program bounds stay fixed throughout nested execution.
	; A2 walks the bounded [A3,A4) program. The public entry saves all three.
	movea.l Request.Program(a5), a3
	movea.l a3, a4
	adda.l Request.ProgramBytes(a5), a4
	move.l Request.StepBudget(a5), d7
	bsr.w execute
	bne.w finish
	cmpi.w #1, State.Values(a6)
	bne.w syntaxBad
	moveq #expr.EXPRVM_OPCODE_END, d1
	bsr.w emitByte
	tst.l State.TypedRequired(a6)
	bne.w typedRequired
	move.l State.EmitStatus(a6), d0
	bne.w finish
	cmpi.l #MODE_FIELDS, Request.Mode(a5)
	beq.w fieldsOnly
	move.l State.Used(a6), Request.Used(a5)
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w fieldsOnly
	moveq #0, d1
	move.w State.ChildAnchor(a6), d1
	move.l d1, Request.Anchor(a5)
fieldsOnly
	moveq #0, d1
	move.w State.Fields(a6), d1
	move.l d1, Request.FieldCount(a5)
	moveq #STATUS_OK, d0
	bra.w finish
typedRequired
	moveq #STATUS_UNSUPPORTED, d0
	bra.w finish
programBad
	moveq #STATUS_PROGRAM, d0
	bra.w finish
syntaxBad
	moveq #STATUS_SYNTAX, d0
finish
	move.l d0, Request.Status(a5)
	move.l State.Cursor(a6), Request.Consumed(a5)
	bra.w restore
invalidScratch
	moveq #STATUS_WORKSPACE, d0
	move.l d0, Request.Status(a5)
restore
	movem.l (sp)+, d1-d7/a0-a6
	.TELEMETRY_VM_LEAVE
	tst.l d0
	rts
	.bend  ; compile
	.priv
; A2=cursor,A4=end. Read an opcode or argument into D1 and advance A2.
READ_BYTE	.macro invalid
	cmpa.l a4, a2
	bhs.w .invalid
	moveq #0, d1
	move.b (a2)+, d1
	.endmacro

; Count each fetch independently, including the opcode after a predicate.
; The step limit takes precedence over exhaustion of the program buffer.
READ_OPCODE	.macro exhausted, invalid
	subq.l #1, d7
	bcs.w .exhausted
	.READ_BYTE .invalid
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_EXVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_EXPRESSION_FRONTEND
	.endmacro

; Start at PC0 with separate output/call barriers. Preserve the outer cursor
; across nested execution. The VM call stack holds offsets, never addresses.
; A3=program,A4=end,A5=request,A6=scratch. Nested executions share D7,
; the unsigned remaining step budget. D0/CCR=status, A2-A6 preserved.
execute	.block
	move.l a2, -(sp)
	move.w State.Calls(a6), -(sp)
	move.w State.Outputs(a6), -(sp)
	movea.l a3, a2
next
	.READ_OPCODE stepsBad, programBad
decodeOpcode
	cmpi.w #OP_FAIL, d1
	bhi.w programBad
	add.w d1, d1
	lea Dispatch, a0
	move.w 0(a0, d1.w), d0
	jmp 0(a0, d0.w)
end
	move.w State.Calls(a6), d0
	cmp.w 2(sp), d0
	bne.w programBad
	move.w State.Outputs(a6), d0
	sub.w (sp), d0
	cmpi.w #1, d0
	bne.w syntaxBad
	; Bare builtin names are invalid values, but a struct action can still
	; consume its identifier as a nominal head before this boundary.
	bsr.w top
	bsr.w valueName
	bra.w done
jump
	bsr.w target
	bne.w done
	lea 0(a3, d2.l), a2
	bra.w next
peekKind
	.READ_BYTE programBad
	bsr.w kindMatch
	bra.w peeked
peekOperator
	.READ_BYTE programBad
	bsr.w operatorMatch
peeked
	bne.w done
	; Fall through for a conditional jump after a peek. All other
	; successors enter the normal decoder with the fetched byte.
	.READ_OPCODE stepsBad, programBad
	cmpi.w #OP_JUMP_IF_TRUE, d1
	bne.w decodeOpcode
conditional
	bsr.w target
	bne.w done
	tst.w State.Predicate(a6)
	beq.w next
	lea 0(a3, d2.l), a2
	bra.w next
call
	bsr.w target
	bne.w done
	moveq #0, d3
	move.w State.Calls(a6), d3
	cmpi.w #CALL_LIMIT, d3
	bhs.w depthBad
	move.l d3, d4
	lsl.l #2, d4
	; The root plus MAX_DEPTH recursive calls may be active at once.
	; Below that count no target can already have too many matches.
	cmpi.w #MAX_DEPTH+1, d3
	blo.w recursionReady
	moveq #0, d5
	moveq #0, d0
countRecursion
	cmp.l d4, d0
	bhs.w recursionReady
	cmp.w CALLS(a6, d0.l), d2
	bne.w recursionNext
	addq.w #1, d5
	cmpi.w #MAX_DEPTH+1, d5
	bhs.w depthBad
recursionNext
	addq.l #4, d0
	bra.w countRecursion
recursionReady
	move.w d2, CALLS(a6, d4.l)
	move.l a2, d1
	sub.l a3, d1
	move.w d1, CALLS+2(a6, d4.l)
	addq.w #1, State.Calls(a6)
	lea 0(a3, d2.l), a2
	bra.w next
returning
	moveq #0, d3
	move.w State.Calls(a6), d3
	cmp.w 2(sp), d3
	bls.w programBad
	subq.w #1, d3
	move.w d3, State.Calls(a6)
	lsl.l #2, d3
	moveq #0, d1
	move.w CALLS+2(a6, d3.l), d1
	lea 0(a3, d1.l), a2
	bra.w next
consumeKind
	.READ_BYTE programBad
	bsr.w kindMatch
	bne.w done
	tst.w State.Predicate(a6)
	beq.w syntaxBad
	cmpi.w #tokens.KIND_QUESTION, d1
	beq.w buildSpan
	bra.w advance
consumeOperator
	.READ_BYTE programBad
	bsr.w operatorMatch
	bne.w done
	tst.w State.Predicate(a6)
	beq.w syntaxBad
buildSpan
	cmpi.w #OUTPUT_LIMIT, State.Spans(a6)
	bhs.w depthBad
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w countedSpan
	moveq #0, d0
	move.w State.Spans(a6), d0
	lsl.l #2, d0
	lea SPAN_OFFSETS(a6), a0
	move.l State.Cursor(a6), 0(a0, d0.l)
countedSpan
	addq.w #1, State.Spans(a6)

advance
	bsr.w token
	bne.w done
	tst.l d2
	beq.w syntaxBad
	add.l d2, State.Cursor(a6)
	bra.w next
loadPayload
	bsr.w token
	bne.w done
	tst.l d2
	beq.w syntaxBad
	bra.w next
identifier
	move.b #SYNTAX_IDENTIFIER, State.Event+SyntaxEvent.Kind(a6)
	bra.w namedLeaf
register
	move.b #SYNTAX_REGISTER, State.Event+SyntaxEvent.Kind(a6)
namedLeaf
	bsr.w token
	bne.w done
	cmpi.w #1, d1
	bhi.w syntaxBad
	tst.b 3(a0)
	bne.w syntaxBad
	moveq #0, d4
	move.w 1(a0), d4
	bsr.w leaf
	bne.w done
	moveq #expr.EXPRVM_OPCODE_PUSH_SYMBOL, d1
	bsr.w emitByte
	bne.w done
	move.l d4, d1
	bsr.w emitWord
	bra.w leafReady
number
	move.b #SYNTAX_NUMBER, State.Event+SyntaxEvent.Kind(a6)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_NUMBER, d1
	bne.w syntaxBad
	moveq #0, d5
	cmpi.w #source.WIDE_NUMBER_BYTES, d2
	beq.w wideNumber
	move.l source.NumberToken.Value(a0), d4
	bra.w literalReady
wideNumber
	move.l source.WideNumberToken.High(a0), d5
	bmi.w syntaxBad
	move.l source.WideNumberToken.Low(a0), d4
literalReady
	bsr.w leaf
	bne.w done
	moveq #9, d0
	bsr.w room
	bne.w done
	bsr.w writing
	bne.w ordinaryLeaf
	move.b #expr.EXPRVM_OPCODE_PUSH_LITERAL, (a1)+
	move.l d4, d1
	bsr.w literalLong
	move.l d5, d1
	bsr.w literalLong
	bra.w ordinaryLeaf
string
	move.b #SYNTAX_STRING, State.Event+SyntaxEvent.Kind(a6)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_STRING, d1
	bne.w syntaxBad
	bsr.w requireTyped
	moveq #0, d4
	move.b 1(a0), d4
	bsr.w leaf
	bne.w done
	move.l d4, d0
	addq.l #3, d0
	bsr.w room
	bne.w done
	bsr.w writing
	bne.w ordinaryLeaf
	move.b #expr.EXPRVM_OPCODE_PUSH_STRING_LITERAL, (a1)+
	move.b d4, (a1)+
	clr.b (a1)+
	addq.l #2, a0
copyString
	tst.l d4
	beq.w ordinaryLeaf
	move.b (a0)+, (a1)+
	subq.l #1, d4
	bra.w copyString
placeholder
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w unsupported
	move.b #SYNTAX_PLACEHOLDER, State.Event+SyntaxEvent.Kind(a6)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_QUESTION, d1
	bne.w syntaxBad
	bsr.w leaf
	bne.w done
	moveq #0, d0
	bra.w ordinaryLeaf
current
	move.b #SYNTAX_CURRENT, State.Event+SyntaxEvent.Kind(a6)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_DOLLAR, d1
	bne.w syntaxBad
	bsr.w leaf
	bne.w done
	moveq #expr.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, d1
	bsr.w emitByte
ordinaryLeaf
	move.l #NONE, d4
leafReady
	bsr.w syntaxEmit
	tst.l d0
	bne.w done
	bsr.w push
	bne.w done
	bra.w next
unary
	move.w #SYNTAX_UNARY, State.OperatorKind(a6)
	moveq #1, d5
	bra.w operation
binary
	move.w #SYNTAX_BINARY, State.OperatorKind(a6)
	moveq #2, d5
	bra.w operation
ternary
	move.w #SYNTAX_TERNARY, State.OperatorKind(a6)
	clr.w State.OperatorDetail(a6)
	bsr.w requireTyped
	moveq #3, d5
	moveq #expr.SELECT, d3
	moveq #0, d4
	bra.w operatorReady
operation
	.READ_BYTE programBad
	move.w d1, State.OperatorDetail(a6)
	cmpi.w #1, d1
	blo.w programBad
	cmpi.w #24, d1
	bhi.w programBad
	lea UnaryMap, a0
	moveq #expr.EXPRVM_OPCODE_APPLY_UNARY, d3
	cmpi.w #1, d5
	beq.w mapOperator
	lea BinaryMap, a0
	tst.l Request.Mode(a5)
	beq.w binaryMapReady
	lea CanonicalBinaryMap, a0
binaryMapReady
	moveq #expr.EXPRVM_OPCODE_APPLY_BINARY, d3
mapOperator
	moveq #0, d4
	move.b 0(a0, d1.w), d4
	cmpi.b #$ff, d4
	beq.w programBad
operatorReady
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w spanReady
	moveq #0, d0
	move.w State.Spans(a6), d0
	beq.w programBad
	subq.l #1, d0
	lsl.l #2, d0
	lea SPAN_OFFSETS(a6), a0
	move.l 0(a0, d0.l), State.OperatorStart(a6)
spanReady
	tst.w State.Spans(a6)
	beq.w programBad
	moveq #0, d2
	move.w State.Outputs(a6), d2
	sub.w (sp), d2
	cmp.w d5, d2
	blo.w syntaxBad
	bsr.w construction
	bne.w done
	move.l d4, -(sp)
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w childrenReady
	bsr.w top
	move.l State.ChildEnd(a6), State.OperatorEnd(a6)
childrenReady
	move.w d5, -(sp)
children
	bsr.w pop
	bsr.w valueName
	bne.w childrenDone
	move.l d1, d6
	subq.w #1, (sp)
	bne.w children
childrenDone
	addq.l #2, sp
	move.l (sp)+, d4
	tst.l d0
	bne.w done
	move.w d5, d0
	subq.w #1, d0
	sub.w d0, State.Values(a6)
	subq.w #1, State.Spans(a6)
	move.l d3, d1
	bsr.w emitByte
	bne.w done
	cmpi.w #expr.SELECT, d3
	beq.w combined
	move.l d4, d1
	bsr.w emitByte
combined
	bsr.w syntaxOperation
	move.l #NONE, d4
	tst.l d0
	bne.w done
	bsr.w push
	bne.w done
	bra.w next
range
	move.w #SYNTAX_RANGE, State.OperatorKind(a6)
	.READ_BYTE programBad
	move.w d1, State.OperatorDetail(a6)
	cmpi.w #3, d1
	bhi.w programBad
	bsr.w requireTyped
	; Package flags are inclusive/step; canonical payload is step/inclusive.
	move.l d1, d4
	andi.w #1, d4
	add.w d4, d4
	lsr.w #1, d1
	or.w d1, d4
	moveq #2, d5
	btst #0, d4
	beq.w rangeReady
	addq.w #1, d5
rangeReady
	moveq #expr.EXPRVM_OPCODE_BUILD_RANGE, d3
	bra.w operatorReady

grouping
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_OPEN_PAREN, d1
	bne.w syntaxBad
	cmpi.w #MAX_DEPTH, State.Depth(a6)
	bhs.w depthBad
	addq.w #1, State.Depth(a6)
	add.l d2, State.Cursor(a6)
	bsr.w execute
	subq.w #1, State.Depth(a6)
	tst.l d0
	bne.w done
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_CLOSE_PAREN, d1
	bne.w syntaxBad
	add.l d2, State.Cursor(a6)
	bra.w next
structCheck
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_OPEN_BRACE, d1
	bne.w next
	move.w State.Outputs(a6), d0
	cmp.w (sp), d0
	bls.w syntaxBad
	bsr.w top
	cmpi.l #NONE, d4
	beq.w next
	bsr.w requireTyped
	bsr.w parseStruct
	bne.w done
	bra.w next

postfixCheck
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_DOT, d1
	beq.w memberCheck
	cmpi.w #tokens.KIND_OPEN_BRACKET, d1
	bne.w next
	move.w State.Outputs(a6), d0
	cmp.w (sp), d0
	bls.w syntaxBad
	bsr.w parseIndex
	bne.w done
	bra.w postfixCheck
memberCheck
	; A package-selected syntax field is an enclosing operand delimiter.
	; The shared expression parser leaves it untouched for preparation.
	move.l Request.TokenBytes(a5), d0
	sub.l State.Cursor(a6), d0
	cmpi.l #1+source.NAME_TOKEN_BYTES, d0
	blo.w valueMember
	cmpi.b #source.TOKEN_NAME_MAX, 1+source.NameToken.Kind(a0)
	bhi.w valueMember
	cmpi.b #source.SYNTAX_MEMBER_QUALIFIER, 1+source.NameToken.Qualifier(a0)
	beq.w next
valueMember
	move.w State.Outputs(a6), d0
	cmp.w (sp), d0
	bls.w syntaxBad
	bsr.w parseMember
	bne.w done
	bra.w postfixCheck
list
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_OPEN_BRACE, d1
	bne.w syntaxBad
	move.l State.Cursor(a6), d5
	add.l d2, State.Cursor(a6)
	bsr.w requireTyped
	move.l #NONE, d4
	moveq #tokens.KIND_CLOSE_BRACE, d6
	bsr.w parseSequence
	bne.w done
	bra.w next
functionCall
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_DOT, d1
	bne.w syntaxBad
	move.l State.Cursor(a6), -(sp)
	add.l d2, State.Cursor(a6)
	bsr.w token
	bne.w callEnvelopeDone
	cmpi.w #1, d1
	bhi.w callEnvelopeBad
	tst.b 3(a0)
	bne.w callEnvelopeBad
	moveq #0, d4
	move.w 1(a0), d4
	add.l d2, State.Cursor(a6)
	bsr.w token
	bne.w callEnvelopeDone
	cmpi.w #tokens.KIND_OPEN_PAREN, d1
	bne.w callEnvelopeBad
	add.l d2, State.Cursor(a6)
	move.l (sp), d5
	bsr.w requireTyped
	moveq #tokens.KIND_CLOSE_PAREN, d6
	bsr.w parseSequence
	bra.w callEnvelopeDone
callEnvelopeBad
	moveq #STATUS_SYNTAX, d0
callEnvelopeDone
	addq.l #4, sp
	tst.l d0
	bne.w done
	bra.w next
unsupported
	moveq #STATUS_UNSUPPORTED, d0
	bra.w done
stepsBad
	moveq #STATUS_STEPS, d0
	bra.w done
depthBad
	moveq #STATUS_DEPTH, d0
	bra.w done
programBad
	moveq #STATUS_PROGRAM, d0
	bra.w done
syntaxBad
	moveq #STATUS_SYNTAX, d0
done
	addq.l #4, sp
	movea.l (sp)+, a2
	tst.l d0
	rts
; Relative handler offsets for the current canonical opcodes. Holes fail;
; the table contains no executable pointers or version selection.
	.align 2
Dispatch
	.word end-Dispatch, jump-Dispatch, conditional-Dispatch, call-Dispatch, returning-Dispatch
	.for OP_PEEK_KIND-OP_RETURN-1
	.word programBad-Dispatch
	.endfor
	.word peekKind-Dispatch, peekOperator-Dispatch
	.for OP_ADVANCE-OP_PEEK_OPERATOR-1
	.word programBad-Dispatch
	.endfor
	.word advance-Dispatch, consumeOperator-Dispatch, consumeKind-Dispatch
	.for OP_LOAD_TOKEN_TEXT-OP_CONSUME_KIND-1
	.word programBad-Dispatch
	.endfor
	.word loadPayload-Dispatch
	.for OP_BUILD_UNARY-OP_LOAD_TOKEN_TEXT-1
	.word programBad-Dispatch
	.endfor
	.word unary-Dispatch, binary-Dispatch, ternary-Dispatch, range-Dispatch
	.for OP_BUILD_IDENTIFIER-OP_BUILD_RANGE-1
	.word programBad-Dispatch
	.endfor
	.word identifier-Dispatch, number-Dispatch, current-Dispatch, grouping-Dispatch
	.word list-Dispatch, structCheck-Dispatch, postfixCheck-Dispatch
	.word string-Dispatch, placeholder-Dispatch, register-Dispatch, functionCall-Dispatch
	.for OP_EMIT_DIAG-OP_PARSE_CALL-1
	.word programBad-Dispatch
	.endfor
	.word syntaxBad-Dispatch, programBad-Dispatch, syntaxBad-Dispatch
	.bend  ; execute
; Parse one list or call envelope. D4=NONE for list, otherwise call ID;
; D5=token start,D6=close kind. Children remain in postfix order; only their
; bounded fragment metadata is popped. D0/CCR=status; preserves A3-A6.
parseSequence	.block
	cmpi.w #MAX_DEPTH, State.Depth(a6)
	bhs.w depthBad
	addq.w #1, State.Depth(a6)
	suba.l #SEQUENCE_BYTES, sp
	move.l State.Used(a6), Sequence.Start(sp)
	move.l d5, Sequence.TokenStart(sp)
	clr.l Sequence.Count(sp)
	move.l d4, Sequence.Name(sp)
	move.l d6, Sequence.Close(sp)
	bsr.w token
	bne.w done
	cmp.w Sequence.Close+2(sp), d1
	beq.w closed
item
	bsr.w execute
	bne.w done
	bsr.w pop
	addq.l #1, Sequence.Count(sp)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_COMMA, d1
	bne.w requireClose
	add.l d2, State.Cursor(a6)
	bra.w item
requireClose
	cmp.w Sequence.Close+2(sp), d1
	bne.w syntaxBad
closed
	add.l d2, State.Cursor(a6)
	bsr.w construction
	bne.w done
	move.l Sequence.Count(sp), d0
	sub.w d0, State.Values(a6)
	bsr.w valuePush
	bne.w done
	moveq #expr.EXPRVM_OPCODE_BUILD_LIST, d1
	cmpi.l #NONE, Sequence.Name(sp)
	beq.w emit
	moveq #1, d4  ; ExprBuiltin::Len
	cmpi.l #MODE_TYPED, Request.Mode(a5)
	bne.w callReady
	move.l Sequence.Name(sp), d0
	cmp.l Request.LenName(a5), d0
	beq.w arity
	cmp.l Request.SplitName(a5), d0
	bne.w invalidCall
	moveq #2, d4  ; ExprBuiltin::Split
arity
	cmp.l Sequence.Count(sp), d4
	beq.w callReady
invalidCall
	bsr.w semanticError
callReady
	moveq #expr.EXPRVM_OPCODE_CALL_BUILTIN, d1
	bsr.w emitByte
	bne.w done
	move.l d4, d1
emit
	bsr.w emitByte
	bne.w done
	move.l Sequence.Count(sp), d1
	bsr.w emitWord
	bne.w done
	move.l Sequence.Start(sp), d6
	bsr.w syntaxSequence
	move.l #NONE, d4
	bsr.w push
	bra.w done
syntaxBad
	moveq #STATUS_SYNTAX, d0
done
	adda.l #SEQUENCE_BYTES, sp
	subq.w #1, State.Depth(a6)
	tst.l d0
	rts
depthBad
	moveq #STATUS_DEPTH, d0
	rts
	.bend  ; parseSequence

; Reuse the deferred identifier fragment as a nominal head, removing its
; PushSymbol bytes. Field events retain bare key identities and a unique
; opening-token owner; nested and sibling envelopes cannot mix member IDs.
; D2=open width; D0/CCR=status; A3-A6 preserved.
parseStruct	.block
	cmpi.w #MAX_DEPTH, State.Depth(a6)
	bhs.w depthBad
	addq.w #1, State.Depth(a6)
	suba.l #SEQUENCE_BYTES, sp
	clr.l Sequence.Count(sp)
	move.l State.Cursor(a6), Sequence.Owner(sp)
	moveq #0, d0
	move.w State.Fields(a6), d0
	move.l d0, Sequence.FirstField(sp)
	bsr.w pop
	move.l d4, Sequence.Name(sp)
	move.l State.ChildStart(a6), Sequence.TokenStart(sp)
	move.l d1, Sequence.Start(sp)
	move.l d1, State.Used(a6)
	subq.w #1, State.Values(a6)
	add.l d2, State.Cursor(a6)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_CLOSE_BRACE, d1
	beq.w closed
field
	cmpi.w #1, d1
	bhi.w syntaxBad
	tst.b 3(a0)
	beq.w fieldName
	cmpi.b #source.FIELD_KEY_QUALIFIER, 3(a0)
	bne.w syntaxBad
fieldName
	move.l State.Cursor(a6), d0
	move.w d0, Sequence.Close(sp)
	move.w 1(a0), Sequence.Close+2(sp)
	add.l d2, State.Cursor(a6)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_COLON, d1
	bne.w syntaxBad
	add.l d2, State.Cursor(a6)
	bsr.w execute
	bne.w done
	bsr.w pop
	bsr.w syntaxField
	bsr.w construction  ; field wrapper counts toward the construction bound
	bne.w done
	moveq #0, d0
	move.w State.Fields(a6), d0
	cmpi.w #FIELD_LIMIT, d0
	bhs.w storageBad
	mulu.w #FIELD_BYTES, d0
	lea FIELDS(a6), a1
	adda.l d0, a1
	move.l Sequence.Close(sp), (a1)
	move.w Sequence.Owner+2(sp), Field.Owner(a1)
	addq.w #1, State.Fields(a6)
	addq.l #1, Sequence.Count(sp)
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_COMMA, d1
	bne.w requireClose
	add.l d2, State.Cursor(a6)
	bsr.w token
	bne.w done
	bra.w field
requireClose
	cmpi.w #tokens.KIND_CLOSE_BRACE, d1
	bne.w syntaxBad
closed
	add.l d2, State.Cursor(a6)
	move.l Sequence.Count(sp), d0
	sub.w d0, State.Values(a6)
	bsr.w valuePush
	bne.w done
	moveq #expr.EXPRVM_OPCODE_BUILD_STRUCT, d1
	bsr.w emitByte
	bne.w done
	move.l Sequence.Name(sp), d1
	bsr.w emitWord
	bne.w done
	move.l Sequence.Count(sp), d1
	bsr.w emitWord
	bne.w done
	move.l Sequence.FirstField(sp), d5
memberId
	cmp.w State.Fields(a6), d5
	bhs.w complete
	move.l d5, d0
	mulu.w #FIELD_BYTES, d0
	lea FIELDS(a6), a0
	adda.l d0, a0
	move.w Sequence.Owner+2(sp), d0
	cmp.w Field.Owner(a0), d0
	bne.w nextMember
	moveq #0, d1
	move.w Field.Id(a0), d1
	bsr.w emitWord
	bne.w done
nextMember
	addq.l #1, d5
	bra.w memberId
complete
	move.l Sequence.Start(sp), d6
	bsr.w syntaxStruct
	move.l #NONE, d4
	bsr.w push
	bra.w done
syntaxBad
	moveq #STATUS_SYNTAX, d0
	bra.w done
storageBad
	moveq #STATUS_WORKSPACE, d0
done
	adda.l #SEQUENCE_BYTES, sp
	subq.w #1, State.Depth(a6)
	tst.l d0
	rts
depthBad
	moveq #STATUS_DEPTH, d0
	rts
	.bend  ; parseStruct

; Parse one index after the existing base fragment. D0/CCR=status;
; preserves A3-A6. Grammar execution retains its own expression barrier.
parseIndex	.block
	bsr.w requireTyped
	cmpi.w #MAX_DEPTH, State.Depth(a6)
	bhs.w depthBad
	addq.w #1, State.Depth(a6)
	add.l d2, State.Cursor(a6)
	bsr.w execute
	subq.w #1, State.Depth(a6)
	tst.l d0
	bne.w done
	bsr.w token
	bne.w done
	cmpi.w #tokens.KIND_CLOSE_BRACKET, d1
	bne.w syntaxBad
	add.l d2, State.Cursor(a6)
	bsr.w construction
	bne.w done
	bsr.w pop
	bsr.w pop
	bsr.w valueName
	bne.w done
	move.l d1, d6
	subq.w #1, State.Values(a6)
	bsr.w syntaxIndex
	moveq #expr.EXPRVM_OPCODE_INDEX_VALUE, d1
	bsr.w emitByte
	bne.w done
	move.l #NONE, d4
	bsr.w push
	bra.w done
syntaxBad
	moveq #STATUS_SYNTAX, d0
	bra.w done
depthBad
	moveq #STATUS_DEPTH, d0
done
	tst.l d0
	rts
	.bend  ; parseIndex

; Parse a numeric bare member after a postfix dot. D0/CCR=status;
; preserves A3-A6. Member IDs share the bound identifier namespace.
parseMember	.block
	bsr.w requireTyped
	add.l d2, State.Cursor(a6)
	bsr.w token
	bne.w done
	cmpi.w #1, d1
	bhi.w syntaxBad
	tst.l d2
	beq.w syntaxBad
	tst.b 3(a0)
	bne.w syntaxBad
	moveq #0, d5
	move.w 1(a0), d5
	move.l State.Cursor(a6), State.MetadataStart(a6)
	add.l d2, State.Cursor(a6)
	bsr.w construction
	bne.w done
	bsr.w pop
	bsr.w valueName
	bne.w done
	move.l d1, d6
	bsr.w syntaxMember
	moveq #expr.EXPRVM_OPCODE_GET_MEMBER, d1
	bsr.w emitByte
	bne.w done
	move.l d5, d1
	bsr.w emitWord
	bne.w done
	move.l #NONE, d4
	bsr.w push
	bra.w done
syntaxBad
	moveq #STATUS_SYNTAX, d0
done
	tst.l d0
	rts
	.bend  ; parseMember

; A2=cursor,A4=end. The opcode consumed one byte, so end-1 exists.
; An incomplete LE16 consumes nothing. An invalid target still consumes
; both bytes. D2=validated offset, D0/CCR=status. Clobbers A0.
target	.block
	lea -1(a4), a0
	cmpa.l a0, a2
	bhs.w bad
	moveq #0, d2
	move.w (a2)+, d2
	ror.w #8, d2
	cmp.l Request.ProgramBytes(a5), d2
	bhs.w bad
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_PROGRAM, d0
	rts
	.bend  ; target

; Validate current numeric token without advancing. A0=token,D1=kind (-1 end),
; D2=bytes (0 end),D0/CCR=status. Preserve D3-D7/A1-A6.
token	.block
	move.l State.Cursor(a6), d0
	movea.l Request.Tokens(a5), a0
	adda.l d0, a0
	; The packed input is immutable during compilation. Reuse the validated
	; kind/width while grammar predicates revisit the same numeric cursor.
	cmp.l State.TokenCursor(a6), d0
	bne.w decode
	move.w State.TokenKind(a6), d1
	ext.l d1
	moveq #0, d2
	move.w State.TokenBytes(a6), d2
	moveq #STATUS_OK, d0
	rts
decode
	move.l Request.TokenBytes(a5), d2
	sub.l d0, d2
	bcs.w bad
	beq.w end
	moveq #0, d1
	move.b (a0), d1
	cmpi.w #source.TOKEN_WIDE_NUMBER, d1
	beq.w wideNumber
	cmpi.w #40, d1
	bhi.w bad
	cmpi.w #1, d1
	bls.w name
	cmpi.w #tokens.KIND_NUMBER, d1
	beq.w number
	cmpi.w #tokens.KIND_STRING, d1
	beq.w string
	moveq #1, d0
	bra.w bounded
name
	moveq #4, d0
	bra.w bounded
number
	moveq #source.NUMBER_BYTES, d0
	bra.w bounded
wideNumber
	moveq #tokens.KIND_NUMBER, d1
	moveq #source.WIDE_NUMBER_BYTES, d0
	bra.w bounded
string
	cmpi.l #2, d2
	blo.w bad
	moveq #0, d0
	move.b 1(a0), d0
	addq.l #2, d0
bounded
	cmp.l d2, d0
	bhi.w bad
	move.l d0, d2
	bra.w cached
end
	moveq #-1, d1
cached
	move.l State.Cursor(a6), State.TokenCursor(a6)
	move.w d1, State.TokenKind(a6)
	move.w d2, State.TokenBytes(a6)
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_SYNTAX, d0
	rts
	.bend  ; token

; D1=validated selector. A cached predicate needs only the token kind.
; Save the selector on the stack only while token validates a new cursor.
; D0/CCR=status, D1=kind and D2.w=selector on success. Clobbers A0.
matchToken	.block
	move.l State.Cursor(a6), d0
	cmp.l State.TokenCursor(a6), d0
	bne.w miss
	move.w d1, d2
	move.w State.TokenKind(a6), d1
	ext.l d1
	moveq #STATUS_OK, d0
	rts
miss
	move.w d1, -(sp)
	bsr.w token
	move.w (sp)+, d2
	tst.l d0
	rts
	.bend  ; matchToken

; D1=canonical EXVM token kind. Only the name category depends on mode.
; D0/CCR=status, State.Predicate=match. Preserve D3-D7/A1-A6.
kindMatch	.block
	cmpi.w #1, d1
	blo.w bad
	cmpi.w #11, d1
	bhi.w bad
	bsr.w matchToken
	bne.w done
	clr.w State.Predicate(a6)
	cmpi.w #2, d2
	bne.w table
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w boundName
	tst.w d1
	beq.w matched
	bra.w good
boundName
	cmpi.w #1, d1
	bls.w matched
	bra.w good
table
	lea KindMap, a0
	moveq #0, d0
	move.b 0(a0, d2.w), d0
	cmp.w d0, d1
	bne.w good
matched
	move.w #1, State.Predicate(a6)
good
	moveq #STATUS_OK, d0
done
	rts
bad
	moveq #STATUS_PROGRAM, d0
	rts
	.bend  ; kindMatch

; D1=canonical EXVM operator. D0/CCR=status, Predicate=match.
operatorMatch	.block
	cmpi.w #1, d1
	blo.w bad
	cmpi.w #24, d1
	bhi.w bad
	bsr.w matchToken
	bne.w done
	clr.w State.Predicate(a6)
	lea OperatorMap, a0
	moveq #0, d0
	move.b 0(a0, d2.w), d0
	cmp.w d0, d1
	bne.w good
	move.w #1, State.Predicate(a6)
good
	moveq #STATUS_OK, d0
done
	rts
bad
	moveq #STATUS_PROGRAM, d0
	rts
	.bend  ; operatorMatch

; Bound total grammar construction independently of payload capacity.
; D0/CCR=status; all other registers preserved.
construction	.block
	cmpi.w #BUILD_LIMIT, State.Builds(a6)
	bhs.w bad
	addq.w #1, State.Builds(a6)
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_WORKSPACE, d0
	rts
	.bend  ; construction

	.include "syntax_events.i"

; Begin a leaf: D6=postfix start; D0/CCR=status, others preserved.
leaf	.block
	bsr.w construction
	bne.w done
	move.l State.Used(a6), d6
	bsr.w syntaxLeaf
	bsr.w valuePush
done
	rts
	.bend  ; leaf
valuePush	.block
	cmpi.l #MODE_FIELDS, Request.Mode(a5)
	beq.w good
	cmpi.w #BUILD_LIMIT, State.Values(a6)
	bhs.w bad
	tst.l Request.Mode(a5)
	bne.w good
	cmpi.w #expr.EXPRVM_STACK_CAPACITY, State.Values(a6)
	blo.w good
bad
	tst.l State.EmitStatus(a6)
	bne.w good
	move.l #STATUS_DEPTH, State.EmitStatus(a6)
good
	addq.w #1, State.Values(a6)
	moveq #STATUS_OK, d0
	rts
	.bend  ; valuePush

; D6=postfix start,D4=bare ID or NONE. D0/CCR=status; D1/A0 scratch.
push	.block
	moveq #0, d1
	move.w State.Outputs(a6), d1
	cmpi.w #OUTPUT_LIMIT, d1
	bhs.w bad
	lsl.l #4, d1
	lea OUTPUTS(a6), a0
	adda.l d1, a0
	move.l d6, Fragment.Start(a0)
	move.l d4, Fragment.Name(a0)
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w fragmentReady
	moveq #0, d1
	move.w State.Event+SyntaxEvent.Start(a6), d1
	move.l d1, Fragment.TokenStart(a0)
	move.w State.Event+SyntaxEvent.End(a6), Fragment.TokenEnd(a0)
	move.w State.Anchor(a6), Fragment.Anchor(a0)
fragmentReady
	addq.w #1, State.Outputs(a6)
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_DEPTH, d0
	rts
	.bend  ; push

; Caller checks the expression barrier. D1=start,D4=name; D0/A0 scratch.
pop	.block
	subq.w #1, State.Outputs(a6)
	bra.w topAtCount
	.bend  ; pop
; Existing top fragment, without popping. D1=start,D4=name; D0/A0 scratch.
top	.block
	moveq #0, d0
	move.w State.Outputs(a6), d0
	subq.l #1, d0
	bra.w readFragment
	.bend  ; top
topAtCount	.block
	moveq #0, d0
	move.w State.Outputs(a6), d0
	bra.w readFragment
	.bend  ; topAtCount
readFragment	.block
	lsl.l #4, d0
	lea OUTPUTS(a6), a0
	adda.l d0, a0
	move.l Fragment.Start(a0), d1
	move.l Fragment.Name(a0), d4
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w done
	move.l Fragment.TokenStart(a0), State.ChildStart(a6)
	moveq #0, d0
	move.w Fragment.TokenEnd(a0), d0
	move.l d0, State.ChildEnd(a6)
	move.w Fragment.Anchor(a0), State.ChildAnchor(a6)
done
	rts
	.bend  ; readFragment
; D4=deferred bare name. D0/CCR=status; all other registers preserved.
valueName	.block
	cmpi.l #MODE_TYPED, Request.Mode(a5)
	bne.w good
	cmpi.l #NONE, d4
	beq.w good
	cmp.l Request.LenName(a5), d4
	beq.w bad
	cmp.l Request.SplitName(a5), d4
	beq.w bad
good
	moveq #STATUS_OK, d0
	rts
bad
	bra.w semanticError
	.bend  ; valueName
; Retain parse-before-emission error precedence at nested grammar boundaries.
; D0/CCR=0; other registers preserved. Failed semantic recipes remain private.
semanticError	.block
	tst.l State.EmitStatus(a6)
	bne.w done
	move.l #STATUS_SYNTAX, State.EmitStatus(a6)
done
	moveq #STATUS_OK, d0
	rts
	.bend  ; semanticError

; D0=byte count; A1=reserved cursor,D0/CCR=0.
; Defer recipe-capacity errors until grammar completes: syntax, steps and
; depth retain their original cursor/priority. No subsequent bytes are written
; after an emitter failure; public Used/FieldCount remain zero on failure.
room	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	beq.w done
	bsr.w writing
	bne.w countOnly
	add.l State.Used(a6), d0
	bcs.w bad
	cmp.l Request.OutputBytes(a5), d0
	bhi.w bad
	movea.l Request.Output(a5), a1
	adda.l State.Used(a6), a1
	bra.w counted
bad
	move.l #STATUS_OUTPUT, State.EmitStatus(a6)
counted
	move.l d0, State.Used(a6)
done
	moveq #STATUS_OK, d0
	rts
countOnly
	add.l d0, State.Used(a6)
	bra.w done
	.bend  ; room
; CCR=Z only while payload writes are enabled; preserves all registers.
writing	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	beq.w no
	cmpi.l #MODE_FIELDS, Request.Mode(a5)
	beq.w no
	tst.l State.EmitStatus(a6)
	rts
no
	tst.l Request.Mode(a5)
	rts
	.bend  ; writing
; Scalars request typed retry when package actions encounter compound syntax.
; D0/CCR=0; other registers preserved. Grammar execution never changes mode.
requireTyped	.block
	tst.l Request.Mode(a5)
	bne.w done
	move.l #1, State.TypedRequired(a6)
done
	moveq #STATUS_OK, d0
	rts
	.bend  ; requireTyped
; D1=byte/LE word. D0/CCR=status; A1 scratch; others preserved.
emitByte	.block
	moveq #1, d0
	bsr.w room
	bne.w done
	bsr.w writing
	bne.w good
	move.b d1, (a1)
good
	moveq #STATUS_OK, d0
done
	rts
	.bend  ; emitByte
emitWord	.block
	moveq #2, d0
	bsr.w room
	bne.w done
	bsr.w writing
	bne.w good
	move.b d1, (a1)+
	ror.w #8, d1
	move.b d1, (a1)
	ror.w #8, d1
good
	moveq #STATUS_OK, d0
done
	rts
	.bend  ; emitWord
; D1=literal long,A1=reserved cursor. Clobbers D1/A1; CCR unspecified.
literalLong	.block
	ror.w #8, d1
	swap d1
	ror.w #8, d1
	move.l d1, (a1)+
	rts
	.bend  ; literalLong
	.endsection
	.section data, kind=data
; Indexed by canonical package::ExvmTokenKind/ExvmOperatorKind.
; These are representation adapters only; EXVM bytecode owns precedence.
KindMap
	.byte 255, tokens.KIND_NUMBER, tokens.KIND_IDENTIFIER, tokens.KIND_DOLLAR
	.byte tokens.KIND_OPEN_PAREN, tokens.KIND_CLOSE_PAREN
	.byte tokens.KIND_QUESTION, tokens.KIND_COLON, tokens.KIND_OPEN_BRACE
	.byte tokens.KIND_STRING, tokens.KIND_REGISTER, tokens.KIND_DOT
OperatorMap
	.byte 255
	.byte tokens.KIND_OP_PLUS, tokens.KIND_OP_MINUS, tokens.KIND_OP_MULTIPLY
	.byte tokens.KIND_OP_DIVIDE, tokens.KIND_OP_MOD, tokens.KIND_OP_POWER
	.byte tokens.KIND_OP_BIT_NOT, tokens.KIND_OP_LOGIC_NOT, tokens.KIND_OP_LT
	.byte tokens.KIND_OP_GT, tokens.KIND_OP_SHL, tokens.KIND_OP_SHR
	.byte tokens.KIND_OP_EQ, tokens.KIND_OP_NE, tokens.KIND_OP_GE
	.byte tokens.KIND_OP_LE, tokens.KIND_OP_BIT_AND, tokens.KIND_OP_BIT_OR
	.byte tokens.KIND_OP_BIT_XOR, tokens.KIND_OP_LOGIC_AND, tokens.KIND_OP_LOGIC_OR
	.byte tokens.KIND_OP_LOGIC_XOR, tokens.KIND_OP_RANGE, tokens.KIND_OP_RANGE_INCLUSIVE
UnaryMap
	.byte $ff, expr.EXPRVM_UNARY_PLUS, expr.EXPRVM_UNARY_MINUS
	.byte $ff, $ff, $ff, $ff
	.byte expr.EXPRVM_UNARY_BIT_NOT, expr.EXPRVM_UNARY_LOGIC_NOT
	.byte expr.EXPRVM_UNARY_LOW, expr.EXPRVM_UNARY_HIGH
	.byte $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff, $ff
BinaryMap
	.byte $ff, expr.EXPRVM_BINARY_ADD, expr.EXPRVM_BINARY_SUBTRACT
	.byte expr.EXPRVM_BINARY_MULTIPLY, expr.EXPRVM_BINARY_DIVIDE
	.byte expr.EXPRVM_BINARY_MOD, expr.EXPRVM_BINARY_POWER, $ff, $ff
	.byte expr.EXPRVM_BINARY_LT, expr.EXPRVM_BINARY_GT
	.byte expr.EXPRVM_BINARY_SHIFT_LEFT, expr.EXPRVM_BINARY_SHIFT_RIGHT
	.byte expr.EXPRVM_BINARY_EQ, expr.EXPRVM_BINARY_NE
	.byte expr.EXPRVM_BINARY_GE, expr.EXPRVM_BINARY_LE
	.byte expr.EXPRVM_BINARY_BIT_AND, expr.EXPRVM_BINARY_BIT_OR
	.byte expr.EXPRVM_BINARY_BIT_XOR, expr.EXPRVM_BINARY_LOGIC_AND
	.byte expr.EXPRVM_BINARY_LOGIC_OR, expr.EXPRVM_BINARY_LOGIC_XOR
	.byte $ff, $ff
CanonicalBinaryMap
	.byte $ff, expr.CAN_BINARY_ADD, expr.CAN_BINARY_SUBTRACT
	.byte expr.CAN_BINARY_MULTIPLY, expr.CAN_BINARY_DIVIDE
	.byte expr.CAN_BINARY_MOD, expr.CAN_BINARY_POWER, $ff, $ff
	.byte expr.CAN_BINARY_LT, expr.CAN_BINARY_GT
	.byte expr.CAN_BINARY_SHIFT_LEFT, expr.CAN_BINARY_SHIFT_RIGHT
	.byte expr.CAN_BINARY_EQ, expr.CAN_BINARY_NE
	.byte expr.CAN_BINARY_GE, expr.CAN_BINARY_LE
	.byte expr.CAN_BINARY_BIT_AND, expr.CAN_BINARY_BIT_OR
	.byte expr.CAN_BINARY_BIT_XOR, expr.CAN_BINARY_LOGIC_AND
	.byte expr.CAN_BINARY_LOGIC_OR, expr.CAN_BINARY_LOGIC_XOR
	.byte $ff, $ff
	.align 2
	.endsection
	.endmodule
