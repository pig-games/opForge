; Token-only package-selected macro descriptor grammar. Source is opaque copying
; storage: only TKVM kinds, declared lexemes and numeric spans drive parsing.
; @opforge-owner: opforge.vm.prvm.macro_descriptors
	.module opforge.vm.prvm.macro_descriptors
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.request as request
	.include "../../debug/telemetry_macros.i"
	.pub
MAX_RECORDS = 64
	.priv
Result	.struct
Kind	.word ?
Flags	.word ?
TokenStart	.long ?
TokenEnd	.long ?
SourceStart	.long ?
SourceEnd	.long ?
Aux0	.long ?
Aux1	.long ?
Aux2	.long ?
	.endstruct
RECORD_BYTES = Result.Aux2+4
OP_ENVELOPE = $80
OP_SPLIT = $81
OP_FORMALS = $82
OP_PUBLISH = $83
	.pub
State	.struct
SourceLen	.long ?
CodeEnd	.long ?
CopyStart	.long ?
Tokens	.long ?
TokenCount	.long ?
Budget	.long ?
Capacity	.long ?
Count	.long ?
ListStart	.long ?
ListEnd	.long ?
ListFirst	.long ?
ListLast	.long ?
Header	.long ?
Envelope	.long ?
Split	.long ?
Formal	.long ?
Published	.long ?
Policy	.long ?
Mode	.long ?
SplitPolicy	.long ?
Separator	.long ?
FormalPolicy	.long ?
Role	.long ?
Pos	.long ?
Start	.long ?
End	.long ?
Scan	.long ?
Paren	.long ?
Bracket	.long ?
Brace	.long ?
Label	.long ?
Name	.long ?
FormalIndex	.long ?
FormalCount	.long ?
DefaultStart	.long ?
DefaultEnd	.long ?
HasDefault	.long ?
Record	.res RECORD_BYTES
Stage	.res MAX_RECORDS * RECORD_BYTES
	.endstruct
STATE_BYTES = State.Stage + MAX_RECORDS * RECORD_BYTES
STATE_POLICY_BYTE = State.Policy + 3
STAGE_CHILD_COUNT = State.Stage + Result.Aux1
RECORD_FLAGS = State.Record + Result.Flags
RECORD_TOKEN_START = State.Record + Result.TokenStart
RECORD_TOKEN_END = State.Record + Result.TokenEnd
RECORD_SOURCE_START = State.Record + Result.SourceStart
RECORD_SOURCE_END = State.Record + Result.SourceEnd
RECORD_AUX0 = State.Record + Result.Aux0
RECORD_AUX1 = State.Record + Result.Aux1
RECORD_AUX2 = State.Record + Result.Aux2
	.section code, kind=code
	.pub
; A0=request,D0=available bytes. D0=status,D1=count,D2=error,D3=bytes.
; Preserves D4-D7/A3-A6; clobbers A0-A2/CCR. CCR reflects D0.
; All output stays on the stack until program, grammar and copy spans validate.
run	.block
	movem.l d4-d7/a3-a6, -(sp)
	move.l a0, d1
	beq invalidFrame
	cmpi.l #abi.PRVM_MACRO_REQUEST_FRAME_SIZE, d0
	blo invalidFrame
	movea.l a0, a4
	moveq #abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, d1
	jsr request.start
	bne invalidFrame
	cmpi.w #abi.PRVM_MACRO_REQUEST_FRAME_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a4)
	blo invalidFrame
	tst.l abi.PRVM_FRAME_FLAGS(a4)
	bne invalidFrame
	cmpi.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	bne invalidFrame
	suba.l #STATE_BYTES, sp
	movea.l sp, a3
	movea.l a3, a0
	move.w #State.Record / 4 - 1, d0
clearState
	clr.l (a0)+
	dbra d0, clearState
	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d0
	move.l d0, State.SourceLen(a3)
	move.l abi.PRVM_MACRO_FRAME_SPELLING_START(a4), d1
	move.l d1, State.CopyStart(a3)
	moveq #0, d0
	move.w abi.PRVM_MACRO_FRAME_SELECTED_ROLE(a4), d0
	move.l d0, State.Role(a3)
	move.l abi.PRVM_FRAME_TOKEN_PTR(a4), State.Tokens(a3)
	move.l abi.PRVM_FRAME_TOKEN_COUNT(a4), d0
	cmpi.l #$0CCCCCCC, d0
	bhi argumentFailure
	move.l d0, State.TokenCount(a3)
	beq tokensReady
	move.l State.Tokens(a3), d1
	beq argumentFailure
	move.l d0, d2
	lsl.l #4, d0
	lsl.l #2, d2
	add.l d2, d0
	add.l d1, d0
	bcs argumentFailure
tokensReady
	move.l abi.PRVM_FRAME_LEXEME_PTR(a4), d0
	add.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bcs argumentFailure
	move.l abi.PRVM_FRAME_RESULT_PTR(a4), d0
	beq argumentFailure
	move.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d0
	bmi argumentFailure
	lsr.l #5, d0
	cmpi.l #MAX_RECORDS, d0
	bls capacityReady
	moveq #MAX_RECORDS, d0
capacityReady
	move.l d0, State.Capacity(a3)
	move.l abi.PRVM_FRAME_STEP_BUDGET(a4), State.Budget(a3)
	bmi argumentFailure
	move.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d0
	beq argumentFailure
	movea.l d0, a5
	move.l abi.PRVM_FRAME_PROGRAM_LEN(a4), d1
	ble programFailureZero
	add.l d1, d0
	bcs argumentFailure
	movea.l d0, a6
; Validate the whole program before inspecting any token or executing grammar.
loop
	cmpa.l a6, a5
	bcc programFailureAtPc
	moveq #1, d0
	bsr tick
	bne failure
	moveq #0, d7
	move.b (a5)+, d7
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	moveq #0, d0
	cmpi.b #OP_ENVELOPE, d7
	beq twoOperands
	cmpi.b #OP_SPLIT, d7
	beq twoOperands
	cmpi.b #OP_FORMALS, d7
	bne operandsReady
	moveq #1, d0
	bra operandsReady
twoOperands
	moveq #2, d0
operandsReady
	bsr requireBytes
	bne failure
	tst.l State.Published(a3)
	beq dispatch
	tst.b d7
	bne programFailureAtPc
dispatch
	tst.b d7
	beq endProgram
	cmpi.b #OP_ENVELOPE, d7
	beq envelopeOpcode
	cmpi.b #OP_SPLIT, d7
	beq splitOpcode
	cmpi.b #OP_FORMALS, d7
	beq formalOpcode
	cmpi.b #OP_PUBLISH, d7
	beq publishOpcode
invalidOpcode
	subq.l #1, a5
	bra programFailureAtPc
envelopeOpcode
	tst.l State.Envelope(a3)
	bne invalidOpcode
	tst.l State.Split(a3)
	bne invalidOpcode
	move.b (a5)+, State.Mode+3(a3)
	move.b (a5)+, STATE_POLICY_BYTE(a3)
	move.l #1, State.Envelope(a3)
	bra loop
splitOpcode
	tst.l State.Envelope(a3)
	beq invalidOpcode
	tst.l State.Split(a3)
	bne invalidOpcode
	move.b (a5)+, State.SplitPolicy+3(a3)
	move.b (a5)+, State.Separator+3(a3)
	move.l #1, State.Split(a3)
	bra loop
formalOpcode
	tst.l State.Split(a3)
	beq invalidOpcode
	tst.l State.Formal(a3)
	bne invalidOpcode
	move.b (a5)+, State.FormalPolicy+3(a3)
	move.l #1, State.Formal(a3)
	bra loop
publishOpcode
	tst.l State.Split(a3)
	beq invalidOpcode
	cmpi.l #2, State.Mode(a3)
	bne callPolicy
	tst.l State.Formal(a3)
	beq programFailureAtPc
	bra publishReady
callPolicy
	tst.l State.Formal(a3)
	bne programFailureAtPc
publishReady
	move.l #1, State.Published(a3)
	bra loop
endProgram
	tst.l State.Published(a3)
	beq invalidOpcode
	cmpa.l a6, a5
	bne invalidOpcode
	move.l State.SourceLen(a3), d0
	add.l State.CopyStart(a3), d0
	bcs tokenFailureAtStart
	move.l d0, State.CodeEnd(a3)
	bsr policy
	bne failure
	bsr validateTokens
	bne failure
	bsr envelope
	bne failure
	bsr split
	bne failure
	tst.l State.Header(a3)
	beq copyCheck
	bsr formals
	bne failure
copyCheck
	lea State.Stage(a3), a0
	move.l State.Count(a3), d4
checkLoop
	tst.l d4
	beq publish
	move.l Result.SourceStart(a0), d2
	cmp.l State.CopyStart(a3), d2
	bcs tokenFailure
	move.l Result.SourceEnd(a0), d0
	cmp.l State.CodeEnd(a3), d0
	bhi tokenFailure
	adda.l #RECORD_BYTES, a0
	subq.l #1, d4
	bra checkLoop
publish
	move.l State.Count(a3), d1
	move.l d1, d3
	lsl.l #5, d3
	move.l abi.PRVM_FRAME_RESULT_PTR(a4), d0
	add.l d3, d0
	bcs argumentFailure
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a0
	lea State.Stage(a3), a1
	move.l d3, d0
	beq published
publishLoop
	move.l (a1)+, (a0)+
	subq.l #4, d0
	bne publishLoop
published
	clr.l d0
	clr.l d2
	bra return
tokenFailureAtStart
	move.l State.CopyStart(a3), d2
tokenFailure
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	bra failure
argumentFailure
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	clr.l d2
	bra failure
programFailureZero
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	clr.l d2
	bra failure
programFailureAtPc
	move.l a5, d2
	sub.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d2
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
failure
	clr.l d1
	clr.l d3
return
	adda.l #STATE_BYTES, sp
	movem.l (sp)+, d4-d7/a3-a6
	tst.l d0
	rts
invalidFrame
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	clr.l d1
	clr.l d2
	clr.l d3
	movem.l (sp)+, d4-d7/a3-a6
	tst.l d0
	rts
	.bend  ; run
	.priv
; Consume abstract VM work; failure carries offset zero.
; Inputs D0 cost; outputs D0 status / D2 error offset; clobbers CCR.
tick	.block
	cmp.l State.Budget(a3), d0
	bhi exceeded
	sub.l d0, State.Budget(a3)
	clr.l d0
	rts
exceeded
	moveq #abi.PRVM_STATUS_BUDGET_EXCEEDED, d0
	clr.l d2
	tst.l d0
	rts
	.bend  ; tick

requireBytes	.block
	move.l a6, d1
	sub.l a5, d1
	cmp.l d0, d1
	bcs invalid
	clr.l d0
	rts
invalid
	move.l a5, d2
	sub.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d2
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	rts
	.bend  ; requireBytes

tokenPtr	.block
	move.l d0, d6
	lsl.l #4, d0
	lsl.l #2, d6
	add.l d6, d0
	movea.l State.Tokens(a3), a0
	adda.l d0, a0
	rts
	.bend  ; tokenPtr

pushRecord	.block
	move.l State.Count(a3), d0
	cmp.l State.Capacity(a3), d0
	bcc overflow
	lsl.l #5, d0
	lea State.Stage(a3), a0
	adda.l d0, a0
	lea State.Record(a3), a1
	moveq #7, d0
copy
	move.l (a1)+, (a0)+
	dbra d0, copy
	addq.l #1, State.Count(a3)
	clr.l d0
	rts
overflow
	move.l RECORD_SOURCE_START(a3), d2
	moveq #abi.PRVM_STATUS_OUTPUT_OVERFLOW, d0
	rts
	.bend  ; pushRecord

policy	.block
	move.l State.Role(a3), d0
	cmpi.l #1, d0
	blo invalid
	cmpi.l #3, d0
	bhi invalid
	subq.l #1, d0
	sne d0
	andi.l #1, d0
	move.l d0, State.Header(a3)
	addq.l #1, d0
	cmp.l State.Mode(a3), d0
	bne invalid
	move.l State.Policy(a3), d0
	andi.l #$FFFFFFF0, d0
	bne invalid
	cmpi.l #1, State.SplitPolicy(a3)
	bne invalid
	cmpi.l #44, State.Separator(a3)
	bne invalid
	tst.l State.Header(a3)
	beq ready
	btst #2, STATE_POLICY_BYTE(a3)
	bne invalid
	cmpi.l #1, State.FormalPolicy(a3)
	bne invalid
ready
	clr.l d0
	rts
invalid
	clr.l d2
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d0
	rts
	.bend  ; policy

; Every row costs one abstract step. Spans are numeric, ordered, one-based.
; TKVM has no terminal End record: its lexical stream contains only real rows.
validateTokens	.block
	clr.l d4
	clr.l d5
loop
	cmp.l State.TokenCount(a3), d5
	bcc ready
	moveq #1, d0
	bsr tick
	bne return
	move.l d5, d0
	bsr tokenPtr
	move.l abi.TokenRecord.SourceStart(a0), d1
	beq invalidZero
	subq.l #1, d1
	move.l d1, d2
	cmp.l d4, d1
	bcs invalid
	move.l abi.TokenRecord.SourceEnd(a0), d3
	beq invalid
	subq.l #1, d3
	cmp.l d1, d3
	bls invalid
	cmp.l State.CodeEnd(a3), d3
	bhi invalid
	move.l d3, d4
; Declared lexical bytes exclude the numeric/composed metadata suffix.
	move.l abi.TokenRecord.LexemeOffset(a0), d0
	add.l abi.TokenRecord.LexemeBytes(a0), d0
	bcs invalid
	cmp.l abi.PRVM_FRAME_LEXEME_LEN(a4), d0
	bhi invalid
	addq.l #1, d5
	bra loop
ready
	clr.l d0
return
	rts
invalidZero
	clr.l d2
invalid
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	rts
	.bend  ; validateTokens

; D0=index -> D1=start (or code end), D2=end, D7=kind (-1 at end).
; Clobbers D0/D6/A0; preserves grammar loop state D3-D5.
token	.block
	cmp.l State.TokenCount(a3), d0
	bcc absent
	bsr tokenPtr
	moveq #0, d7
	move.w abi.TokenRecord.Kind(a0), d7
	move.l abi.TokenRecord.SourceStart(a0), d1
	subq.l #1, d1
	move.l abi.TokenRecord.SourceEnd(a0), d2
	subq.l #1, d2
	rts
absent
	move.l State.CodeEnd(a3), d1
	move.l d1, d2
	moveq #-1, d7
	rts
	.bend  ; token

; D0=index; charge one name check and validate declared lexical payload only.
; Returns status/offset; preserves D3-D5, clobbers D1/D6-D7/A0-A1.
name	.block
	move.l d0, -(sp)
	moveq #1, d0
	bsr tick
	bne return
	move.l (sp), d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_REGISTER, d7
	bhi invalid
	move.l abi.TokenRecord.LexemeBytes(a0), d6
	beq invalid
	move.l abi.PRVM_FRAME_LEXEME_PTR(a4), d0
	beq invalid
	movea.l d0, a1
	adda.l abi.TokenRecord.LexemeOffset(a0), a1
	moveq #0, d0
	move.b (a1)+, d0
	cmpi.b #'_', d0
	beq next
	bsr letter
	tst.l d0
	beq invalid
next
	subq.l #1, d6
	beq ready
	moveq #0, d0
	move.b (a1)+, d0
	cmpi.b #'_', d0
	beq next
	cmpi.b #'.', d0
	beq next
	cmpi.b #'$', d0
	beq next
	cmpi.b #'0', d0
	blo alphabetic
	cmpi.b #'9', d0
	bls next
alphabetic
	bsr letter
	tst.l d0
	bne next
invalid
	move.l d1, d2
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	bra return
ready
	clr.l d0
return
	addq.l #4, sp
	tst.l d0
	rts
	.bend  ; name

letter	.block
	andi.b #$DF, d0
	cmpi.b #'A', d0
	blo no
	cmpi.b #'Z', d0
	bhi no
	moveq #1, d0
	rts
no
	clr.l d0
	rts
	.bend  ; letter

; D0=kind,D4/D5=token bounds,D1/D2=spelling span.
; Outputs complete temporary record. Clobbers D0/A1; CCR reflects D0.
record	.block
	lea State.Record(a3), a1
	move.w d0, Result.Kind(a1)
	clr.w Result.Flags(a1)
	move.l d4, Result.TokenStart(a1)
	move.l d5, Result.TokenEnd(a1)
	move.l d1, Result.SourceStart(a1)
	move.l d2, Result.SourceEnd(a1)
	move.l #-1, Result.Aux0(a1)
	move.l #-1, Result.Aux1(a1)
	move.l #-1, Result.Aux2(a1)
	moveq #1, d0
	bsr tick
	bne return
	cmp.l d1, d2
	blo invalid
	cmp.l State.CodeEnd(a3), d2
	bhi invalid
	clr.l d0
return
	rts
invalid
	move.l d1, d2
	moveq #abi.PRVM_STATUS_INVALID_TOKEN, d0
	rts
	.bend  ; record

; Parse the envelope exclusively from lexical rows and trusted selected role.
envelope	.block
	move.l #-1, State.Label(a3)
	clr.l State.Pos(a3)
	btst #0, STATE_POLICY_BYTE(a3)
	beq dot
	clr.l d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_REGISTER, d7
	bhi dot
	clr.l d0
	bsr name
	bne return
	clr.l State.Label(a3)
	move.l #1, State.Pos(a3)
; A colon belongs to the label only when lexically adjacent.
	clr.l d0
	bsr token
	move.l d2, d3
	moveq #1, d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_COLON, d7
	bne dot
	cmp.l d3, d1
	bne dot
	addq.l #1, State.Pos(a3)
dot
	move.l State.Pos(a3), d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_DOT, d7
	bne syntax
	move.l d2, d3
	addq.l #1, State.Pos(a3)
	move.l State.Pos(a3), d0
	bsr token
	tst.l State.Header(a3)
	bne head
	cmp.l d3, d1
	bne syntax
head
	move.l State.Pos(a3), d0
	bsr name
	bne return
	move.l State.Pos(a3), State.Name(a3)
	addq.l #1, State.Pos(a3)
	tst.l State.Header(a3)
	beq list
	tst.l State.Label(a3)
	bmi directiveName
	move.l State.Label(a3), State.Name(a3)
	bra list
directiveName
	move.l State.Pos(a3), d0
	bsr name
	bne return
	move.l State.Pos(a3), State.Name(a3)
	addq.l #1, State.Pos(a3)
list
	move.l State.Pos(a3), State.ListFirst(a3)
	move.l State.TokenCount(a3), State.ListLast(a3)
	move.l State.CodeEnd(a3), State.ListEnd(a3)
	move.l State.Pos(a3), d0
	bsr token
	move.l d1, State.ListStart(a3)
	btst #1, STATE_POLICY_BYTE(a3)
	beq bare
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d7
	bne bare
	tst.l State.Header(a3)
	beq parentheses
	tst.l State.Label(a3)
	bpl bare
parentheses
	move.l d2, State.ListStart(a3)
	addq.l #1, State.ListFirst(a3)
	move.l State.ListFirst(a3), State.Scan(a3)
	moveq #1, d3
parenLoop
	move.l State.Scan(a3), d0
	cmp.l State.TokenCount(a3), d0
	bcc unterminated
	moveq #1, d0
	bsr tick
	bne return
	move.l State.Scan(a3), d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d7
	bne closing
	addq.l #1, d3
	bra parenNext
closing
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d7
	bne parenNext
	subq.l #1, d3
	beq closed
parenNext
	addq.l #1, State.Scan(a3)
	bra parenLoop
closed
	move.l State.Scan(a3), State.ListLast(a3)
	move.l d1, State.ListEnd(a3)
	move.l State.Scan(a3), d0
	addq.l #1, d0
	cmp.l State.TokenCount(a3), d0
	beq trimHeader
	move.l d2, d1
	bra syntax
unterminated
	move.l State.Pos(a3), d0
	bsr token
	bra syntax
bare
	tst.l State.Header(a3)
	bne trimHeader
	btst #2, STATE_POLICY_BYTE(a3)
	beq trimHeader
	cmpi.l #abi.PRVM_TOKEN_KIND_COMMA, d7
	bne trimHeader
	addq.l #1, State.ListFirst(a3)
	move.l State.ListFirst(a3), d0
	cmp.l State.ListLast(a3), d0
	beq syntax
	bsr token
	move.l d1, State.ListStart(a3)
trimHeader
	tst.l State.Header(a3)
	beq line
	move.l State.ListFirst(a3), d0
	cmp.l State.ListLast(a3), d0
	beq emptyHeader
	bsr token
	move.l d1, State.ListStart(a3)
	move.l State.ListLast(a3), d0
	subq.l #1, d0
	bsr token
	move.l d2, State.ListEnd(a3)
	bra line
emptyHeader
	move.l State.ListEnd(a3), State.ListStart(a3)
line
	move.l State.Name(a3), d0
	move.l d0, d4
	move.l d0, d5
	addq.l #1, d5
	bsr token
	moveq #abi.PRVM_RESULT_MACRO_LINE, d0
	bsr record
	bne return
	move.l State.Role(a3), d0
	move.w d0, RECORD_FLAGS(a3)
	move.l State.ListStart(a3), RECORD_SOURCE_START(a3)
	move.l State.ListEnd(a3), RECORD_SOURCE_END(a3)
	move.l #1, RECORD_AUX0(a3)
	clr.l RECORD_AUX1(a3)
	move.l State.Label(a3), RECORD_AUX2(a3)
	bsr pushRecord
return
	rts
syntax
	move.l d1, d2
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; envelope

; Three independent depths saturate on closing delimiters; strings are opaque.
split	.block
	move.l State.ListFirst(a3), d0
	cmp.l State.ListLast(a3), d0
	beq done
	move.l d0, State.Start(a3)
	move.l d0, State.Scan(a3)
loop
	moveq #1, d0
	bsr tick
	bne return
	move.l State.Scan(a3), d0
	cmp.l State.ListLast(a3), d0
	beq part
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_COMMA, d7
	bne delimiter
	tst.l State.Paren(a3)
	bne next
	tst.l State.Bracket(a3)
	bne next
	tst.l State.Brace(a3)
	bne next
part
	move.l State.Start(a3), d4
	move.l State.Scan(a3), d5
	cmp.l d5, d4
	beq empty
	move.l d4, d0
	bsr token
	move.l d1, d3
	move.l d5, d0
	subq.l #1, d0
	bsr token
	move.l d3, d1
	moveq #abi.PRVM_RESULT_MACRO_ARGUMENT, d0
	bsr record
	bne return
	bsr pushRecord
	bne return
	move.l State.Scan(a3), d0
	cmp.l State.ListLast(a3), d0
	beq done
	addq.l #1, d0
	move.l d0, State.Start(a3)
	move.l d0, State.Scan(a3)
	bra loop
delimiter
	lea State.Paren(a3), a1
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d7
	beq opening
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d7
	beq closing
	lea State.Bracket(a3), a1
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, d7
	beq opening
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_BRACKET, d7
	beq closing
	lea State.Brace(a3), a1
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_BRACE, d7
	beq opening
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, d7
	bne next
closing
	tst.l (a1)
	beq next
	subq.l #1, (a1)
	bra next
opening
	cmpi.l #-1, (a1)
	beq next
	addq.l #1, (a1)
next
	addq.l #1, State.Scan(a3)
	bra loop
done
	move.l State.Count(a3), d0
	subq.l #1, d0
	move.l d0, STAGE_CHILD_COUNT(a3)
	clr.l d0
return
	rts
empty
	move.l State.Scan(a3), d0
	bsr token
	move.l d1, d2
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; split

formalRow	.block
	move.l State.FormalIndex(a3), d0
	lsl.l #5, d0
	lea State.Stage(a3), a0
	adda.l d0, a0
	rts
	.bend  ; formalRow

; Optional type before a formal is a name or adjacent name<name> tokens.
formals	.block
	move.l STAGE_CHILD_COUNT(a3), State.FormalCount(a3)
	move.l #1, State.FormalIndex(a3)
loop
	move.l State.FormalIndex(a3), d0
	cmp.l State.FormalCount(a3), d0
	bhi done
	bsr formalRow
	move.l Result.TokenStart(a0), State.Start(a3)
	move.l Result.TokenEnd(a0), State.End(a3)
	move.l Result.SourceEnd(a0), State.DefaultEnd(a3)
	move.l State.Start(a3), State.Scan(a3)
	clr.l State.HasDefault(a3)
findEq
	move.l State.Scan(a3), d0
	cmp.l State.End(a3), d0
	bcc names
	moveq #1, d0
	bsr tick
	bne return
	move.l State.Scan(a3), d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_OP_EQ, d7
	bne nextEq
; Native kind 6 is Dollar, not Eq. Eq/== share kind34: width distinguishes.
	move.l d2, d0
	sub.l d1, d0
	cmpi.l #1, d0
	bne syntax
	move.l #1, State.HasDefault(a3)
	move.l State.End(a3), State.DefaultStart(a3)
	move.l State.Scan(a3), State.End(a3)
	bra names
nextEq
	addq.l #1, State.Scan(a3)
	bra findEq
names
	move.l State.End(a3), d3
	sub.l State.Start(a3), d3
	beq formatFailure
	cmpi.l #5, d3
	beq parameterized
	cmpi.l #2, d3
	bhi formatFailure
	move.l State.Start(a3), d0
	bsr name
	bne return
	cmpi.l #2, d3
	bne formal
	move.l State.Start(a3), d0
	bsr token
	bra separator
parameterized
	move.l State.Start(a3), d0
	bsr name
	bne return
	move.l State.Start(a3), d0
	bsr token
	move.l d2, d4
	move.l State.Start(a3), d0
	addq.l #1, d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_OP_LT, d7
	bne formatFailure
	cmp.l d4, d1
	bne formatFailure
	move.l d2, d4
	move.l State.Start(a3), d0
	addq.l #2, d0
	bsr name
	bne return
	move.l State.Start(a3), d0
	addq.l #2, d0
	bsr token
	cmp.l d4, d1
	bne formatFailure
	move.l d2, d4
	move.l State.Start(a3), d0
	addq.l #3, d0
	bsr token
	cmpi.l #abi.PRVM_TOKEN_KIND_OP_GT, d7
	bne formatFailure
	cmp.l d4, d1
	bne formatFailure
separator
	move.l d2, d4
	move.l State.End(a3), d0
	subq.l #1, d0
	bsr token
	cmp.l d4, d1
	beq formatFailure
	move.l State.End(a3), d0
	subq.l #1, d0
	bsr name
	bne return
formal
	move.l State.End(a3), d5
	move.l d5, d4
	subq.l #1, d4
	move.l d4, d0
	bsr token
	moveq #abi.PRVM_RESULT_MACRO_FORMAL, d0
	bsr record
	bne return
	cmpi.l #1, d3
	beq noType
	move.l State.Start(a3), RECORD_AUX0(a3)
noType
	tst.l State.HasDefault(a3)
	beq store
	move.l State.Count(a3), RECORD_AUX1(a3)
store
	bsr formalRow
	lea State.Record(a3), a1
	moveq #7, d0
copy
	move.l (a1)+, (a0)+
	dbra d0, copy
	tst.l State.HasDefault(a3)
	beq next
	move.l State.End(a3), d4
	addq.l #1, d4
	move.l State.DefaultStart(a3), d5
	move.l State.DefaultEnd(a3), d2
	move.l d2, d1
	cmp.l d5, d4
	beq defaultRecord
	move.l d4, d0
	bsr token
	move.l State.DefaultEnd(a3), d2
defaultRecord
	moveq #abi.PRVM_RESULT_MACRO_DEFAULT, d0
	bsr record
	bne return
	bsr pushRecord
	bne return
next
	addq.l #1, State.FormalIndex(a3)
	bra loop
done
	clr.l d0
return
	rts
formatFailure
	move.l State.Start(a3), d0
	bsr token
syntax
	move.l d1, d2
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; formals
	.endsection
	.endmodule
