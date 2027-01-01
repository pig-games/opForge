; Bounded nested operand transport; syntax remains package owned.
; @opforge-owner: opforge.assembler.prepare.nested_operands
	.module opforge.assembler.prepare.nested_operands
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.assembler.prepare.products as products
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.vm.prvm.abi as abi
	.pub
STATUS_OK = 0
STATUS_MALFORMED = 1
STATUS_OUTPUT = 2
MAX_DEPTH = 8
	.priv
NOT_TUPLE_PRODUCT = 3
	.pub
RAW_NAME_MAX = 1
RAW_NUMBER = 2
RAW_STRING = 3
RAW_COMMA = 4
RAW_MEMBER = 7
RAW_PLACEHOLDER = abi.PRVM_TOKEN_KIND_OPERATOR; lexical question mark
RAW_BRACKET_OPEN = 10
RAW_BRACKET_CLOSE = 11
RAW_BRACE_OPEN = 12
RAW_BRACE_CLOSE = 13
RAW_PAREN_OPEN = 14
RAW_PAREN_CLOSE = 15
SPAN_OUTER_COMMA_BIT = 2
SPAN_GROUP_ONLY_BIT = 3
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0/A1=remaining raw line,A2=raw package header.
; A6=first complete operand end (before comma).
; D0=0 ordinary,1 complex,2 malformed; other registers preserved. CCR=D0.
; Brackets, outer parenthesized comma children, and scalar member/displacement
; syntax select recursive preparation; the package owns their meaning.
needs	.block
	movem.l d1-d7/a0-a5, -(sp)
	cmpa.l a1, a0
	bhs.w bad
	movea.l a2, a5
	moveq #0, d7
	bsr.w span
	bne.w bad
	cmpa.l a1, a6
	beq.w ready
	cmpi.b #RAW_COMMA, (a6)
	bne.w bad
ready
	btst #1, d7
	bne.w complex
	btst #SPAN_OUTER_COMMA_BIT, d7
	bne.w complex
	tst.l d7
	beq.w classified
	moveq #0, d7
	movea.l a0, a2
classify
	cmpa.l a6, a2
	bhs.w classified
	cmpi.b #RAW_MEMBER, (a2)
	bne.w advance
	cmpa.l a0, a2
	beq.w advance
	move.l a6, d0
	sub.l a2, d0
	cmpi.l #5, d0
	blo.w bad
	cmpi.b #RAW_NAME_MAX, 1(a2)
	bhi.w advance
	moveq #0, d0
	move.w 2(a2), d0
	move.l a2, -(sp)
	movea.l a5, a2
	bsr.w typedField
	movea.l (sp)+, a2
	cmpi.l #2, d0
	beq.w bad
	tst.l d0
	bne.w advance
	moveq #1, d7
advance
	bsr.w tokenBytes
	bne.w bad
	adda.l d1, a2
	bra.w classify
complex
	moveq #1, d7
classified
	move.l d7, d0
	bra.w done
bad
	moveq #2, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; needs

; A0/A1=exact raw operand,A2=raw package header; A3/A4=destination.
; D0/CCR=status,
; A0/A3 advance. Preserves D1-D7/A1-A2/A4-A6. Partial output is scratch.
; Retains parentheses/brackets and tuple commas. Source symbols are scalars.
prepare	.block
	movem.l d1-d7/a1-a2/a4-a6, -(sp)
	move.l a2, d7
	moveq #0, d5
	bsr.w node
	movem.l (sp)+, d1-d7/a1-a2/a4-a6
	tst.l d0
	rts
	.bend  ; prepare

; A0/A1=exact prepared wrapper,D1=opening token (14 or 10).
; D0/CCR=status; success A0/A1=interior. Other registers preserved.
unwrap	.block
	movem.l d1-d7/a2-a6, -(sp)
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #3, d0
	blo.w bad
	cmp.b (a0), d1
	bne.w bad
	cmpi.b #RAW_PAREN_OPEN, d1
	beq.w paren
	cmpi.b #RAW_BRACKET_OPEN, d1
	bne.w bad
	moveq #RAW_BRACKET_CLOSE, d2
	bra.w closing
paren
	moveq #RAW_PAREN_CLOSE, d2
closing
	cmp.b -1(a1), d2
	bne.w bad
	moveq #0, d7
	bsr.w span
	bne.w bad
	cmpa.l a1, a6
	bne.w bad
	addq.l #1, a0
	subq.l #1, a1
	movem.l a0-a1, -(sp)
	moveq #0, d1
	moveq #1, d0
	bsr.w sequence
	movem.l (sp)+, a0-a1
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d1-d7/a2-a6
	tst.l d0
	rts
	.bend  ; unwrap

; A0/A1=exact prepared child. Expose a capsule beneath complete single-child
; parenthesis wrappers. D0/CCR=status; success A0/A1=capsule bounds, failure
; retains the input bounds. Other registers saved. Existing framing validates
; every wrapper; tuple containers and wrapped names never become capsules.
capsuleView	.block
	movem.l d1-d2/a2-a3, -(sp)
	movea.l a0, a2
	movea.l a1, a3
	moveq #0, d2
next
	jsr expression.capsuleSpan
	tst.l d0
	beq.w complete
	cmpi.l #expression.STATUS_NOT_CAPSULE, d0
	bne.w bad
	cmpi.b #RAW_PAREN_OPEN, (a0)
	bne.w bad
	addq.l #1, d2
	cmpi.l #MAX_DEPTH, d2
	bhi.w bad
	moveq #RAW_PAREN_OPEN, d1
	bsr.w unwrap
	bne.w bad
	bra.w next
complete
	move.l a1, d0
	sub.l a0, d0
	cmp.l d1, d0
	bne.w bad
	moveq #STATUS_OK, d0
	bra.w done
bad
	movea.l a2, a0
	movea.l a3, a1
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d1-d2/a2-a3
	tst.l d0
	rts
	.bend  ; capsuleView

; A0/A1=prepared comma sequence interior,D1=zero-based child ordinal.
; D0/CCR=status; success A0/A1=exact selected child. Other regs preserved.
; Requires at least two children (Tuple/List); every child is framed and
; nonempty, including children after the selection.
select	.block
	moveq #2, d0
	bra.w sequence
	.bend  ; select

; A0/A1=bounded comma sequence,D0=exact child count; preserves both bounds.
requireArity	.block
	movem.l d1/a0-a1, -(sp)
	moveq #-1, d1
	bsr.w sequence
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; requireArity

; A0/A1=raw token sequence. D0/CCR=status,A6=first child/operand end.
; Other registers preserved. The shared bounded scanner owns token framing.
rawSpan	.block
	movem.l d1-d7/a2-a5, -(sp)
	moveq #0, d7
	bsr.w span
	movem.l (sp)+, d1-d7/a2-a5
	tst.l d0
	rts
	.bend  ; rawSpan

; A0/A1=whole operand. On success A0/A1 select its name and D1 gives
; one/two postfix plus signs (0/1) or one/two prefix minus signs (2/3).
; D0/CCR=status; D1 and the span are unspecified on mismatch.
rawRegisterUpdate	.block
	move.l a1, d0
	sub.l a0, d0
	subq.l #source.NAME_TOKEN_BYTES+1, d0
	cmpi.l #1, d0
	bhi.w mismatch
	move.l d0, d1
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_MINUS, (a0)
	beq.w prefix
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_PLUS, -(a1)
	bne.w mismatch
	tst.l d1
	beq.w name
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_PLUS, -(a1)
	bne.w mismatch
	bra.w name
prefix
	addq.l #1, a0
	tst.l d1
	beq.w prefixName
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_MINUS, (a0)+
	bne.w mismatch
prefixName
	addq.l #2, d1
name
	cmpi.b #RAW_NAME_MAX, (a0)
	bhi.w mismatch
	moveq #STATUS_OK, d0
	rts
mismatch
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; rawRegisterUpdate

; A0/A1=bounded raw opening group. D0/CCR=status,D1=whole group bytes.
; Other registers preserved. Reuse the same balanced scanner and opaque token
; framing as rawSpan, stopping immediately after the matching outer closer.
rawGroupBytes	.block
	movem.l d2-d7/a0-a6, -(sp)
	cmpa.l a1, a0
	bhs.w bad
	moveq #0, d0
	move.b (a0), d0
	cmpi.b #RAW_BRACKET_OPEN, d0
	beq.w group
	cmpi.b #RAW_BRACE_OPEN, d0
	beq.w group
	cmpi.b #RAW_PAREN_OPEN, d0
	bne.w bad
group
	moveq #1<<SPAN_GROUP_ONLY_BIT, d7
	bsr.w span
	bne.w done
	move.l a6, d1
	sub.l a0, d1
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; rawGroupBytes

; A0/A1=bounded raw token. D0/CCR=status,D1=framed bytes.
; Other registers preserved; payload bytes never become punctuation.
rawTokenBytes	.block
	move.l a2, -(sp)
	movea.l a0, a2
	bsr.w tokenBytes
	movea.l (sp)+, a2
	tst.l d0
	rts
	.bend  ; rawTokenBytes

; A0/A1=bounded raw tokens. D0/CCR=0 for a configured dotted builtin
; followed by an opening group, 1 otherwise. Preserve other registers.
; The expression compiler remains responsible for the call and its arguments.
builtinHead	.block
	move.l a1, d0
	sub.l a0, d0
	bcs.w no
	cmpi.l #1+source.NAME_TOKEN_BYTES+1, d0
	blo.w no
	cmpi.b #RAW_MEMBER, (a0)
	bne.w no
	cmpi.b #RAW_NAME_MAX, 1(a0)
	bhi.w no
	cmpi.b #RAW_PAREN_OPEN, 1+source.NAME_TOKEN_BYTES(a0)
	bne.w no
	move.l d1, -(sp)
	moveq #0, d1
	move.w 1+source.NameToken.Id(a0), d1
	jsr expression.isBuiltin
	move.l (sp)+, d1
	tst.l d0
	rts
no
	moveq #1, d0
	rts
	.bend  ; builtinHead

; A0/A1=exact raw tuple,D0=expected arity (0,2,3),D1=child ordinal.
; D0/CCR=status,A0/A1=selected child,D3=arity. Other registers preserved.
; A scalar prefix before '(' is child zero, as in prepared tuple transport.
rawTuple	.block
	moveq #0, d3
	bra.w rawView
	.bend  ; rawTuple

; A0/A1=exact numeric call,D1=argument ordinal. Same outputs as rawTuple.
; The callee remains opaque; only its numeric name and envelope are checked.
rawCall	.block
	moveq #1, d3
	bra.w rawView
	.bend  ; rawCall
	.priv

rawView	.block
	movem.l d1-d2/d4-d7/a2-a6, -(sp)
	move.l d1, d6
	move.l d0, d2
	move.l d3, d7
	movea.l a1, a5
	suba.l a3, a3
	suba.l a4, a4
	moveq #0, d4
	tst.l d7
	bne.w callHead
	tst.l d2
	beq.w tupleHead
	cmpi.l #2, d2
	blo.w bad
	cmpi.l #3, d2
	bhi.w bad
tupleHead
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #RAW_PAREN_OPEN, (a0)
	beq.w opening
	; A prefix can contain calls. Only the terminal group supplies tuple
	; children. Skip earlier balanced groups without evaluating their leaves.
	movea.l a0, a2
prefix
	cmpa.l a1, a2
	bhs.w bad
	cmpi.b #RAW_PAREN_OPEN, (a2)
	bne.w prefixToken
	move.l a0, -(sp)
	movea.l a2, a0
	bsr.w rawGroupBytes
	movea.l (sp)+, a0
	bne.w bad
	lea 0(a2, d1.l), a6
	cmpa.l a1, a6
	beq.w prefixReady
	movea.l a6, a2
	bra.w prefix
prefixToken
	bsr.w tokenBytes
	bne.w bad
	adda.l d1, a2
	bra.w prefix
prefixReady
	tst.l d6
	bne.w prefixCount
	movea.l a0, a3
	move.l a2, d5
prefixCount
	moveq #1, d4
	movea.l a2, a0
	bra.w opening
callHead
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #RAW_MEMBER, (a0)
	bne.w callName
	addq.l #1, a0
callName
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #5, d0
	blo.w bad
	cmpi.b #RAW_NAME_MAX, (a0)
	bhi.w bad
	tst.b 3(a0)
	bne.w bad
	addq.l #4, a0
opening
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #RAW_PAREN_OPEN, (a0)+
	bne.w bad
next
	bsr.w rawSpan
	bne.w bad
	cmpa.l a0, a6
	bne.w slotReady
	; Only raw three-slot tuples can carry omitted placeholders. A
	; call or ordinary two-element tuple still requires real children.
	tst.l d7
	bne.w bad
	tst.l d2
	beq.w omittedSlot
	cmpi.l #3, d2
	bne.w bad
omittedSlot
	movea.w #-1, a4
slotReady
	cmp.l d6, d4
	bne.w childReady
	movea.l a0, a3
	move.l a6, d5
childReady
	addq.l #1, d4
	cmpa.l a5, a6
	bhs.w bad
	movea.l a6, a0
	move.b (a0)+, d0
	cmpi.b #RAW_COMMA, d0
	beq.w next
	cmpi.b #RAW_PAREN_CLOSE, d0
	bne.w bad
	cmpa.l a5, a0
	bne.w bad
	tst.l d7
	bne.w selected
	cmpi.l #2, d4
	blo.w bad
	cmpi.l #3, d4
	bhi.w bad
	move.l a4, d0
	beq.w requiredArity
	cmpi.l #3, d4
	bne.w bad
requiredArity
	tst.l d2
	beq.w selected
	cmp.l d2, d4
	bne.w bad
selected
	move.l a3, d0
	beq.w bad
	movea.l a3, a0
	movea.l d5, a1
	move.l d4, d3
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d1-d2/d4-d7/a2-a6
	tst.l d0
	rts
	.bend  ; rawView

; D0=minimum child count, or exact count for D1=-1.
sequence	.block
	movem.l d1-d7/a2-a6, -(sp)
	move.l d0, -(sp)
	move.l d1, d6
	moveq #0, d5
	suba.l a3, a3
	suba.l a4, a4
next
	moveq #0, d7
	bsr.w span
	bne.w bad
	cmpa.l a0, a6
	beq.w bad
	cmp.l d6, d5
	bne.w tail
	movea.l a0, a3
	movea.l a6, a4
tail
	addq.l #1, d5
	cmpa.l a1, a6
	beq.w finish
	cmpi.b #RAW_COMMA, (a6)
	bne.w bad
	lea 1(a6), a0
	bra.w next
finish
	cmp.l (sp), d5
	blo.w bad
	tst.l d6
	bpl.w selected
	cmp.l (sp), d5
	beq.w valid
	bra.w bad
selected
	move.l a3, d0
	beq.w bad
	movea.l a3, a0
	movea.l a4, a1
valid
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	addq.l #4, sp
	movem.l (sp)+, d1-d7/a2-a6
	tst.l d0
	rts
	.bend  ; sequence
	.priv

; Exact node. Recursion has its own saved bounds and temporary registers.
node	.block
	movem.l d1-d4/d6-d7/a1-a2/a5-a6, -(sp)
	addq.l #1, d5
	cmpi.l #MAX_DEPTH, d5
	bhi.w bad
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #RAW_PLACEHOLDER, (a0)
	bne.w maybeTuple
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #1, d0
	bne.w maybeTuple
	moveq #1, d6
	bsr.w copy
	bra.w done
maybeTuple
	cmpi.b #RAW_PAREN_OPEN, (a0)
	bne.w suffixes
	bsr.w tupleProduct
	cmpi.l #NOT_TUPLE_PRODUCT, d0
	bne.w done
suffixes
	; Find outer suffixes while skipping bounded token payloads.
	movea.l a0, a2
	suba.l a5, a5
	moveq #0, d4
	moveq #0, d6  ; low byte: preceding token; bit 8: contains a scalar call
scan
	cmpa.l a1, a2
	bhs.w scanned
	moveq #0, d0
	move.b (a2), d0
	cmpi.b #RAW_PAREN_OPEN, d0
	beq.w open
	cmpi.b #RAW_BRACKET_OPEN, d0
	beq.w open
	cmpi.b #RAW_PAREN_CLOSE, d0
	beq.w close
	cmpi.b #RAW_BRACKET_CLOSE, d0
	beq.w close
	tst.l d4
	bne.w token
	cmpi.b #RAW_MEMBER, d0
	beq.w member
	bra.w token
open
	tst.l d4
	bne.w opened
	cmpa.l a0, a2
	beq.w opened
	; A group after an operator belongs to its expression. Track the
	; preceding token kind, since its last payload byte may be anything.
	cmpi.b #abi.PRVM_TOKEN_KIND_OPERATOR_FIRST, d6
	blo.w prefix
	cmpi.b #abi.PRVM_TOKEN_KIND_OPERATOR_LAST, d6
	bls.w opened
prefix
	movea.l a2, a5
opened
	addq.l #1, d4
	bra.w token
close
	subq.l #1, d4
	bmi.w bad
token
	move.b (a2), d6
	bsr.w tokenBytes
	bne.w bad
	adda.l d1, a2
	bra.w scan
scanned
	tst.l d4
	bne.w bad
	move.l a5, d0
	bne.w prefixTuple
	move.b (a0), d2
	cmpi.b #RAW_PAREN_OPEN, d2
	beq.w wrapper
	cmpi.b #RAW_BRACKET_OPEN, d2
	beq.w wrapper
	btst #8, d6
	bne.w scalarCall
	; As for a bare operand, binding has already assigned package identities
	; to register leaves. Compile a lone source name just like a sum or
	; literal so tuple projections can evaluate it and retain fixup identity.
	cmpi.b #RAW_NAME_MAX, d2
	bhi.w product
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	bne.w product
	movea.l d7, a2
	move.w source.NameToken.Id(a0), d0
	cmp.w package.Header.NameCount(a2), d0
	blo.w product
	jsr expression.compile
	bne.w done
	cmpa.l a1, a0
	bne.w bad
	bra.w done
product
	jsr products.prepare
	bra.w done
scalarCall
	jsr products.scalar
	bra.w done
member
	; A call inside a tuple child is one expression. Its parentheses
	; must not become a second displacement/register pair.
	move.l a0, -(sp)
	movea.l a2, a0
	bsr.w builtinHead
	movea.l (sp)+, a0
	bne.w field
	move.l a0, -(sp)
	lea 1+source.NAME_TOKEN_BYTES(a2), a0
	bsr.w rawGroupBytes
	movea.l (sp)+, a0
	bne.w bad
	lea 1+source.NAME_TOKEN_BYTES(a2, d1.l), a2
	move.b #RAW_PAREN_CLOSE, d6
	bset #8, d6
	bra.w scan
field
	; The final field is a four-byte unqualified numeric name.
	move.l a1, d0
	sub.l a2, d0
	cmpi.l #5, d0
	bne.w token
	cmpi.b #RAW_NAME_MAX, 1(a2)
	bhi.w bad
	tst.b 4(a2)
	beq.w memberField
	cmpi.b #source.SYNTAX_MEMBER_QUALIFIER, 1+source.NameToken.Qualifier(a2)
	bne.w bad
memberField
	moveq #0, d0
	move.w 2(a2), d0
	move.l a2, -(sp)
	movea.l d7, a2
	bsr.w typedField
	movea.l (sp)+, a2
	cmpi.l #2, d0
	beq.w bad
	tst.l d0
	bne.w token
	movea.l a2, a6
	movea.l a1, a5
	movea.l a2, a1
	moveq #RAW_PAREN_OPEN, d2
	bsr.w put
	bne.w done
	jsr products.prepare
	bne.w done
	moveq #RAW_PAREN_CLOSE, d2
	bsr.w put
	bne.w done
	movea.l a5, a1
	movea.l a6, a0
	moveq #5, d6
	bsr.w copy
	bne.w done
	clr.b -1(a3)  ; acquisition facet never enters persisted operand views
	bra.w done
prefixTuple
	; scalar(tuple) has the same transport as (scalar,tuple children).
	cmpi.b #RAW_PAREN_OPEN, (a5)
	bne.w bad
	movea.l a1, a6
	movea.l a5, a1
	moveq #RAW_PAREN_OPEN, d2
	bsr.w put
	bne.w done
	bsr.w node
	bne.w done
	moveq #RAW_COMMA, d2
	bsr.w put
	bne.w done
	movea.l a6, a1
	addq.l #1, a0
	bsr.w children
	bra.w done
wrapper
	bsr.w put
	bne.w done
	addq.l #1, a0
	bsr.w children
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	subq.l #1, d5
	movem.l (sp)+, d1-d4/d6-d7/a1-a2/a5-a6
	tst.l d0
	rts
	.bend  ; node

; The left factor must be a complete leading parenthesized tuple. Reuse
; the delimiter scanner to leave scalar grouping on its existing path.
; A0/A3 advance on success. NOT_TUPLE_PRODUCT leaves input/output untouched.
tupleProduct	.block
	movem.l d1-d4/d6-d7/a1-a2/a5-a6, -(sp)
	move.l d7, d6
	moveq #1<<SPAN_GROUP_ONLY_BIT, d7
	bsr.w span
	bne.w done
	btst #SPAN_OUTER_COMMA_BIT, d7
	beq.w other
	cmpa.l a1, a6
	bhs.w other
	cmpi.b #products.MULTIPLY, (a6)
	bne.w other
	move.l d6, d7
	movea.l a3, a5
	jsr products.start
	bne.w done
	move.l a1, -(sp)
	movea.l a6, a1
	bsr.w node
	movea.l (sp)+, a1
	bne.w done
	jsr products.markLeft
	bne.w done
	addq.l #1, a0
	jsr products.scalar
	bne.w done
	jsr products.finish
	bra.w done
other
	moveq #NOT_TUPLE_PRODUCT, d0
done
	movem.l (sp)+, d1-d4/d6-d7/a1-a2/a5-a6
	tst.l d0
	rts
	.bend  ; tupleProduct

; A0=first child,A1=exact wrapper end. Match the opening's close token D2.
children	.block
	movem.l d2-d4/d7/a1/a5-a6, -(sp)
	moveq #0, d4  ; number of already admitted tuple children
	moveq #RAW_PAREN_CLOSE, d3
	cmpi.b #RAW_BRACKET_OPEN, d2
	bne.w next
	moveq #RAW_BRACKET_CLOSE, d3
next
	movem.l d4/d7, -(sp)
	moveq #0, d7
	bsr.w span
	movem.l (sp)+, d4/d7
	tst.l d0
	bne.w bad
	cmpa.l a0, a6
	beq.w emptyChild
	movea.l a1, a5
	movea.l a6, a1
	bsr.w node
	movea.l a5, a1
	bne.w done
	bra.w childReady
emptyChild
	; Omitted slots are explicit placeholder leaves in prepared tuples.
	; A completely empty wrapper is not a tuple.
	cmpi.b #RAW_PAREN_CLOSE, d3
	bne.w bad
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #RAW_COMMA, (a0)
	beq.w emitPlaceholder
	cmp.b (a0), d3
	bne.w bad
	tst.l d4
	beq.w bad
emitPlaceholder
	moveq #RAW_PLACEHOLDER, d2
	bsr.w put
	bne.w done
childReady
	addq.l #1, d4
	cmpa.l a1, a0
	bhs.w bad
	moveq #0, d2
	move.b (a0)+, d2
	cmpi.b #RAW_COMMA, d2
	beq.w comma
	cmp.b d3, d2
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	bsr.w put
	bra.w done
comma
	bsr.w put
	beq.w next
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d2-d4/d7/a1/a5-a6
	tst.l d0
	rts
	.bend  ; children

; Bounded first child/operand scan. A6=end; D7 complex flag. Scratch D0-D4/A2.
; Balanced nesting uses the packed-record bound for expected closing bytes.
span	.block
	suba.w #source.MAX_LINE, sp
	movea.l a0, a6
	moveq #0, d4
next
	cmpa.l a1, a6
	bhs.w finish
	moveq #0, d0
	move.b (a6), d0
	cmpi.b #RAW_MEMBER, d0
	bne.w delimiters
	cmpa.l a0, a6
	beq.w delimiters
	bset #0, d7
delimiters
	cmpi.b #RAW_BRACKET_OPEN, d0
	beq.w bracket
	cmpi.b #RAW_BRACE_OPEN, d0
	beq.w brace
	cmpi.b #RAW_PAREN_OPEN, d0
	beq.w paren
	cmpi.b #RAW_BRACKET_CLOSE, d0
	beq.w close
	cmpi.b #RAW_BRACE_CLOSE, d0
	beq.w close
	cmpi.b #RAW_PAREN_CLOSE, d0
	beq.w close
	cmpi.b #RAW_COMMA, d0
	bne.w token
	tst.l d4
	beq.w ok
	; Only commas between the operand's outer parenthesized children select
	; tuple transport. Commas inside a scalar call remain expression syntax.
	cmpi.l #1, d4
	bne.w token
	cmpi.b #RAW_PAREN_OPEN, (a0)
	bne.w token
	bset #SPAN_OUTER_COMMA_BIT, d7
	bra.w token
bracket
	bset #1, d7
	moveq #RAW_BRACKET_CLOSE, d2
	bra.w push
brace
	moveq #RAW_BRACE_CLOSE, d2
	bra.w push
paren
	moveq #RAW_PAREN_CLOSE, d2
push
	cmpi.l #source.MAX_LINE, d4
	bhs.w bad
	move.b d2, 0(sp, d4.l)
	addq.l #1, d4
	bra.w token
close
	tst.l d4
	beq.w ok
	subq.l #1, d4
	cmp.b 0(sp, d4.l), d0
	bne.w bad
	tst.l d4
	bne.w token
	btst #SPAN_GROUP_ONLY_BIT, d7
	beq.w token
	addq.l #1, a6
	bra.w ok
token
	movea.l a6, a2
	bsr.w tokenBytes
	bne.w bad
	adda.l d1, a6
	bra.w next
finish
	tst.l d4
	bne.w bad
ok
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	adda.w #source.MAX_LINE, sp
	tst.l d0
	rts
	.bend  ; span

; A2/A1 bounded raw token. D1=byte count, D0/CCR=status.
tokenBytes	.block
	move.l a0, -(sp)
	movea.l a2, a0
	jsr expression.capsuleSpan
	movea.l (sp)+, a0
	tst.l d0
	beq.w ready
	cmpi.l #expression.STATUS_NOT_CAPSULE, d0
	bne.w bad
	moveq #1, d1
	moveq #0, d0
	move.b (a2), d0
	cmpi.b #source.TOKEN_NAME_FACTS, d0
	beq.w nameFacts
	cmpi.b #RAW_NAME_MAX, d0
	bhi.w literal
	moveq #4, d1
	bra.w bounded
literal
	cmpi.b #source.TOKEN_WIDE_NUMBER, d0
	beq.w wideNumber
	cmpi.b #RAW_NUMBER, d0
	bne.w string
	moveq #source.NUMBER_BYTES, d1
	bra.w bounded
wideNumber
	moveq #source.WIDE_NUMBER_BYTES, d1
	bra.w bounded
string
	cmpi.b #products.BINARY_TAG, d0
	beq.w payload
	cmpi.b #RAW_STRING, d0
	bne.w bounded
payload
	move.l a1, d0
	sub.l a2, d0
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d1
	move.b 1(a2), d1
	addq.l #2, d1
bounded
	move.l a1, d0
	sub.l a2, d0
	cmp.l d1, d0
	blo.w bad
	bra.w ready
nameFacts
	movem.l d2/a0, -(sp)
	movea.l a2, a0
	jsr payloads.nameFacts
	movem.l (sp)+, d2/a0
	tst.l d0
	bne.w bad
	moveq #source.NAME_FACTS_TOKEN_BYTES, d1
ready
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; tokenBytes

; D0=numeric field ID,A2=raw package header. D0=0 typed member,
; 1 ordinary field,2 malformed metadata. All other registers preserved.
typedField	.block
	movem.l d1-d4/a0, -(sp)
	move.l d0, d4
	move.l package.Header.MemberBindings(a2), d0
	move.l package.Header.MemberBindingCount(a2), d1
	cmpi.l #$ffff, d1
	bhi.w bad
	move.l d1, d2
	mulu.w #package.MEMBER_BINDING_BYTES, d2
	add.l d0, d2
	bcs.w bad
	cmp.l package.Header.Bytes(a2), d2
	bhi.w bad
	movea.l a2, a0
	adda.l d0, a0
next
	tst.l d1
	beq.w ordinary
	cmp.w package.MemberBinding.Field(a0), d4
	beq.w member
	adda.w #package.MEMBER_BINDING_BYTES, a0
	subq.l #1, d1
	bra.w next
member
	moveq #0, d0
	bra.w done
ordinary
	moveq #1, d0
	bra.w done
bad
	moveq #2, d0
done
	movem.l (sp)+, d1-d4/a0
	tst.l d0
	rts
	.bend  ; typedField

; Emit one structural byte D2, preserving input cursor.
put	.block
	cmpa.l a4, a3
	bhs.w bad
	move.b d2, (a3)+
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_OUTPUT, d0
	rts
	.bend  ; put

; Copy D6 source bytes, bounded on both sides. Advances A0/A3.
copy	.block
	move.l a1, d0
	sub.l a0, d0
	cmp.l d6, d0
	blo.w bad
	move.l a4, d0
	sub.l a3, d0
	cmp.l d6, d0
	blo.w bad
next
	move.b (a0)+, (a3)+
	subq.l #1, d6
	bne.w next
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_OUTPUT, d0
	rts
	.bend  ; copy
	.endsection
	.endmodule
