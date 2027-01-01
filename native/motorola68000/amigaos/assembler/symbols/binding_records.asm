; Rewrite provisional numeric identities after declaration-aware scope binding.
; @opforge-owner: opforge.assembler.symbols.binding_records
	.module opforge.assembler.symbols.binding_records
	.cpu 68020
	.include "../../debug/binding_telemetry.i"
	.use opforge.assembler.prepare.expression as expr
	.use opforge.vm.exprvm.runtime as runtime
	.use opforge.vm.prvm.abi as abi
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.symbols.materialized_scope as materialized
	.pub
Entry	.struct
Name	.long ?
Length	.word ?
Owner	.word ?
Leaf	.word ?
Flags	.word ?
Target	.word ?
Next	.word ?
ScopeKind	.word ?  ; kind/visibility, binding proxy kind, import or template origin
ProxyOriginScope	.word ?  ; proxy origin lexical scope; zero for ordinary entries
MemberBase	.word ?  ; struct identity+1, or a deferred tuple proxy's base ID+1
TemplateModule	.word ?  ; declaration ownership independent of the numeric value
TemplateFlags	.word ?  ; preparation-only declaration and visibility facet
StatementModule	.word ?  ; independent module-flat statement keyword ownership
RegisterName	.word ?  ; original spelling's package register ID+1; zero absent
RegisterQualifier	.byte ?
RegisterReserved	.byte ?  ; zero; candidate metadata never follows Target
MemberId	.word ?  ; immutable global bare field key; $ffff until declared
OriginalId	.word ?  ; original complete name ID for BINDING_PROXY
.endstruct
ENTRY_BYTES = Entry.OriginalId+2
HYGIENE_SCOPE = $80; private invocation marker in the low byte of ScopeKind
SCOPE_KIND_MASK = $7f
REMAP_SAVED_BASE = 7*4+REMAP_LOCAL_BYTES; D1-D7 precede saved A0 in remap's MOVEM frame
ENCODING_NAME_HIGH_BIT = 7
ENCODING_NAME = 1<<(ENCODING_NAME_HIGH_BIT+8); independent non-value identity namespace
DECLARED_BIT = 0
REFERENCED_BIT = 1
EXPLICIT_BIT = 2
REFERENCED = 1<<REFERENCED_BIT
OPTIONAL_REFERENCED = 512
EXACT_LEAF_BIT = 4; guard compares the authored declaration spelling
IMPORT_PROXY_BIT = 3
IMPORT_PROXY = 1<<IMPORT_PROXY_BIT; preparation-only imported/qualified occurrence
CONDITIONAL_VALUE_BIT = 11
CONDITIONAL_VALUE = 1<<CONDITIONAL_VALUE_BIT; preparation retains candidate immutable definitions
MUTABLE_BIT = 8
MUTABLE = 1<<MUTABLE_BIT
ITERATOR_HIGH_BIT = 2
ITERATOR = 1<<(ITERATOR_HIGH_BIT+8)
LABEL_VALUE_BIT = 7
LABEL_VALUE = 1<<LABEL_VALUE_BIT; preparation-time address declaration availability
BINDING_PROXY = 1<<13; per-occurrence numeric dotted-value origin
PROXY_TUPLE_MEMBER = 1; ScopeKind of a binding proxy with a possible package suffix
UPDATE_LOCAL_HIGH_BIT = 6
UPDATE_LOCAL = 1<<(UPDATE_LOCAL_HIGH_BIT+8); update targets inside blocks cannot bind at module scope
COMPOUND_LABEL = 1<<12; collection identity, distinct from an address label
STRUCT_TYPE_BIT = 5
STRUCT_TYPE = 1<<STRUCT_TYPE_BIT
TEMPLATE_PROXY_BIT = 6
TEMPLATE_PROXY = 1<<TEMPLATE_PROXY_BIT
TEMPLATE_DECLARED_BIT = 0
TEMPLATE_PUBLIC_BIT = 1
TEMPLATE_DECLARED = 1<<TEMPLATE_DECLARED_BIT
TEMPLATE_PUBLIC = 1<<TEMPLATE_PUBLIC_BIT
STATEMENT_DECLARED = 4
STATEMENT_PUBLIC = 8
STATEMENT_DECLARED_BIT = 2
STATEMENT_PUBLIC_BIT = 3
NAMESPACE_VALUE = 0
NAMESPACE_TEMPLATE = 1
; Includes room for the terminator in preparation-only composition/copy buffers.
NAME_BYTES = 256
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=packed records,D0=bytes,A1=checked reader context (normally lexical.State),
; A2=checked readEntry callback; D1=source ID base,D2=entry count. D0/CCR=status; other registers preserved.
; Compact and canonical typed payloads are skipped by their encoded widths.
; Preserve symbol endianness and record lengths, including when a dotted
; name shadows the prepared tuple suffix immediately following its leaf.
RemapLocal	.struct
Reader	.long ?
.endstruct
REMAP_LOCAL_BYTES = RemapLocal.Reader+4
RETURN_BYTES = 4
remap	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #REMAP_LOCAL_BYTES, sp
	move.l a2, RemapLocal.Reader(sp)
	movea.l a1, a6
	move.l d1, d6
	move.l d2, d7
	movea.l a0, a5
	adda.l d0, a5
line
	cmpa.l a5, a0
	beq.w ok
	bhi.w bad
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	cmpi.w #4, d0
	blo.w bad
	movea.l a0, a4
	adda.w d0, a4
	cmpa.l a5, a4
	bhi.w bad
	btst #4, 1(a0)
	beq.w tokens
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a0)
	beq.w outputLabel
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a0)
	beq.w outputExpressions
	movea.l a4, a0
	bra.w line
outputLabel
	movea.l a4, a1
	jsr payloads.outputLabel
	bne.w bad
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	bsr.w identity
	bne.w bad
	move.w d1, source.NameToken.Id(a0)
	movea.l a2, a0
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a0)
	beq.w outputExpressions
	movea.l a4, a0
	bra.w line
outputExpressions
	movea.l a4, a1
	jsr payloads.outputExpressions
	bne.w bad
	moveq #0, d4
	bra.w token
tokens
	movea.l a0, a2
	moveq #0, d4
	move.b source.RecordHeader.Flags(a2), d4
	andi.w #source.FLAG_PLAN, d4  ; a call-plan flag requires its terminal trailer
	cmpa.l a4, a0
	beq.w bad
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #source.RECORD_HEADER_BYTES, d0
	beq.w emptyRecord
	cmpi.b #materialized.TOKEN, materialized.Record.Kind(a0)
	beq.w materializedRecord
	addq.l #4, a0
token
	cmpa.l a4, a0
	beq.w recordDone
	bhi.w bad
	moveq #0, d0
	move.b (a0)+, d0
	cmpi.b #1, d0
	bls.w name
	cmpi.b #expr.COMPILED_TAG, d0
	beq.w compactExpression
	cmpi.b #expr.VALUE_TAG, d0
	beq.w typedExpression
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, d0
	beq.w schema
	cmpi.b #source.TOKEN_ITERATOR_BINDING, d0
	beq.w iterator
	cmpi.b #source.MACRO_PLAN, d0
	beq.w callPlan
	cmpi.b #source.LINE_PLAN, d0
	beq.w linePlan
	cmpi.b #source.OPTIONAL_LINE_PLAN, d0
	beq.w linePlan
	cmpi.b #2, d0
	beq.w literal
	cmpi.b #source.TOKEN_WIDE_NUMBER, d0
	beq.w wideLiteral
	cmpi.b #source.TOKEN_NAME_FACTS, d0
	beq.w nameFacts
	cmpi.b #source.TOKEN_BINARY_BYTES, d0
	beq.w binary
	cmpi.b #3, d0
	beq.w string
	cmpi.b #41, d0
	beq.w bad  ; composite recipes must be expanded before remapping
	bra.w token
callPlan
linePlan
	movea.l a4, a1
	moveq #0, d1
	move.b source.RecordHeader.Flags(a2), d1
	jsr payloads.plan
	bne.w bad
	tst.l d1
	beq.w token
	moveq #0, d4
recordDone
	tst.w d4
	bne.w bad
	bra.w line
binary
	subq.l #1, a0
	movea.l a4, a1
	jsr payloads.binary
	bne.w bad
	adda.l d2, a0
	bra.w token

nameFacts
	subq.l #1, a0
	movea.l a4, a1
	movem.l d1-d2, -(sp)
	jsr payloads.nameFacts
	movem.l (sp)+, d1-d2
	bne.w bad
	bra.w token

string
	cmpa.l a4, a0
	bhs.w bad
	moveq #0, d0
	move.b (a0)+, d0
	move.l a4, d1
	sub.l a0, d1
	cmp.l d0, d1
	blo.w bad
	adda.l d0, a0
	bra.w token
literal
	moveq #source.NUMBER_BYTES-1, d0
	bra.w literalPayload
wideLiteral
	moveq #source.WIDE_NUMBER_BYTES-1, d0
	bra.w literalPayload
schema
	moveq #4, d0  ; opaque BE32 value-seed offset
literalPayload
	move.l a4, d1
	sub.l a0, d1
	cmp.l d0, d1
	blo.w bad
	adda.l d0, a0
	bra.w token
materializedRecord
	movea.l a4, a1
	jsr materialized.validate
	bne.w bad
	moveq #0, d0
	move.w materialized.Record.Label(a0), d0
	cmpi.l #materialized.ANONYMOUS, d0
	beq.w markerDone
	bsr.w identity
	bne.w bad
	move.w d1, materialized.Record.Label(a0)
markerDone
emptyRecord
	tst.w d4
	bne.w bad
	movea.l a4, a0
	bra.w line

name
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #3, d0
	blo.w bad
	cmpi.b #source.FIELD_KEY_QUALIFIER, 2(a0)
	beq.w bareField
	moveq #0, d0
	move.w (a0), d0
	bsr.w identity
	bne.w bad
	move.w d1, (a0)
bareField
	addq.l #3, a0
	bra.w token
iterator
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d0
	move.w (a0), d0
	bsr.w identity
	bne.w bad
	move.w d1, (a0)
	addq.l #2, a0
	bra.w token
compactExpression
	moveq #0, d5
	bra.w expression
typedExpression
	moveq #1, d5
expression
	cmpa.l a4, a0
	bhs.w bad
	moveq #0, d0
	move.b (a0)+, d0
	beq.w bad
	movea.l a0, a3
	adda.w d0, a3
	cmpa.l a4, a3
	bhi.w bad
opcode
	cmpa.l a3, a0
	bhs.w bad
	moveq #0, d0
	move.b (a0)+, d0
	beq.w endExpression
	cmpi.b #runtime.SELECT, d0
	beq.w opcode
	tst.l d5
	bne.w typedOpcode
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, d0
	beq.w symbol
	cmpi.b #runtime.COMPACT_I8, d0
	beq.w one
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_UNARY, d0
	beq.w one
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_BINARY, d0
	beq.w one
	cmpi.b #runtime.COMPACT_I16, d0
	beq.w two
	cmpi.b #runtime.COMPACT_I32, d0
	beq.w four
	cmpi.b #runtime.COMPACT_U32, d0
	beq.w four
	cmpi.b #runtime.COMPACT_I64, d0
	beq.w eight
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, d0
	beq.w opcode
	cmpi.b #runtime.COMPACT_NEGATE, d0
	beq.w opcode
	cmpi.b #runtime.COMPACT_ADD, d0
	beq.w opcode
	cmpi.b #runtime.COMPACT_SUBTRACT, d0
	beq.w opcode
	cmpi.b #runtime.COMPACT_MULTIPLY, d0
	beq.w opcode
	bra.w bad
typedOpcode
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_STRING_LITERAL, d0
	beq.w typedString
	cmpi.b #$10, d0
	beq.w eight
	cmpi.b #$11, d0
	beq.w opcode
	cmpi.b #$12, d0
	beq.w symbol
	cmpi.b #$20, d0
	beq.w one
	cmpi.b #$21, d0
	beq.w one
	cmpi.b #$51, d0
	beq.w two
	cmpi.b #$52, d0
	beq.w one
	cmpi.b #runtime.EXPRVM_OPCODE_BUILD_STRUCT, d0
	beq.w struct
	cmpi.b #runtime.EXPRVM_OPCODE_GET_MEMBER, d0
	beq.w two  ; immutable global bare member identity
	cmpi.b #$61, d0
	beq.w opcode
	cmpi.b #$62, d0
	beq.w three
	cmpi.b #$70, d0
	beq.w opcode
	bra.w bad
typedString
	movea.l a3, a1
	jsr payloads.string
	bne.w bad
	bra.w opcode
struct
	move.l a3, d0
	sub.l a0, d0
	cmpi.l #4, d0
	blo.w bad
	moveq #0, d0
	move.b 1(a0), d0
	lsl.w #8, d0
	move.b (a0), d0
	bsr.w identity
	bne.w bad
	move.b d1, (a0)+
	lsr.w #8, d1
	move.b d1, (a0)+
	moveq #0, d2
	move.b 1(a0), d2
	lsl.w #8, d2
	move.b (a0), d2
	add.l d2, d2
	addq.l #2, d2  ; count plus immutable bare member IDs
	move.l a3, d0
	sub.l a0, d0
	cmp.l d2, d0
	blo.w bad
	adda.l d2, a0
	bra.w opcode
three
	addq.l #3, a0
	bra.w opcode

one
	addq.l #1, a0
	bra.w opcode
two
	addq.l #2, a0
	bra.w opcode
four
	addq.l #4, a0
	bra.w opcode
eight
	addq.l #8, a0
	bra.w opcode
symbol
	move.l a3, d0
	sub.l a0, d0
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d0
	move.b 1(a0), d0
	lsl.w #8, d0
	move.b (a0), d0
	bsr.w identity
	bne.w bad
	tst.w d2
	beq.w resolved
	; A complete dotted declaration won. The selected ID now represents
	; the whole spelling. Mark only its own bounded suffix as shadowed.
	move.l a3, d0
	sub.l a0, d0
	cmpi.l #expr.SymbolLeaf.End-expr.SymbolLeaf.Low+1, d0
	bne.w bad
	cmpi.b #runtime.EXPRVM_OPCODE_END, -1(a3)
	bne.w bad
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #source.TUPLE_SUFFIX_BYTES, d0
	blo.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, source.TupleSuffix.Close(a3)
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, source.TupleSuffix.Dot(a3)
	bne.w bad
	cmpi.b #source.TOKEN_NAME_MAX, source.TupleSuffix.Field+source.NameToken.Kind(a3)
	bhi.w bad
	tst.b source.TupleSuffix.Field+source.NameToken.Qualifier(a3)
	bne.w bad
	move.b #source.EXACT_TUPLE_QUALIFIER, source.TupleSuffix.Field+source.NameToken.Qualifier(a3)
resolved
	move.b d1, (a0)+
	lsr.w #8, d1
	move.b d1, (a0)+
	bra.w opcode
endExpression
	cmpa.l a3, a0
	bne.w bad
	bra.w token
ok
	moveq #0, d0
	bra.w done
bad
	.BINDING_REMAP_FAILURE a0, a5, REMAP_SAVED_BASE
	moveq #1, d0
done
	adda.w #REMAP_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; remap
	.priv

IdentityLocal	.struct
Entry	.res ENTRY_BYTES
.endstruct
IDENTITY_LOCAL_BYTES = IdentityLocal.Entry+ENTRY_BYTES

; D0=ID; D1=final ID,D2.W=nonzero for an exact tuple field, D0/CCR=status.
; A1 scratch. Package IDs remain unchanged.
identity	.block
	moveq #0, d2
	move.l d0, d1
	sub.l d6, d0
	bcs.w ok
	cmp.l d7, d0
	bhs.w bad
	move.l a2, -(sp)
	movea.l RemapLocal.Reader+RETURN_BYTES+4(sp), a2
	movem.l a0-a1, -(sp)
	suba.w #IDENTITY_LOCAL_BYTES, sp
	movea.l a6, a0
	lea IdentityLocal.Entry(sp), a1
	jsr (a2)
	bne.w readFailed
	moveq #0, d1
	move.w Entry.Target(a1), d1
	moveq #0, d2
	cmpi.w #PROXY_TUPLE_MEMBER, Entry.ScopeKind(a1)
	bne.w readFailed
	move.w Entry.Flags(a1), d2
	andi.w #BINDING_PROXY, d2
readFailed
	adda.w #IDENTITY_LOCAL_BYTES, sp
	movem.l (sp)+, a0-a1
	movea.l (sp)+, a2
	tst.l d0
	bne.w bad
ok
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; identity
	.endsection
	.endmodule
