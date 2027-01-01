; Numeric expression paths over bounded prepared operands and an admitted package.
; @opforge-owner: opforge.assembler.prepare.operand_paths
	.module opforge.assembler.prepare.operand_paths
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.tuples as tuples
	.use opforge.assembler.prepare.products as products
	.use opforge.assembler.layout.hunk_references as references
	.use opforge.assembler.prepare.expression as expression
	.use opforge.vm.exprvm.runtime as runtime
	.pub
KIND = 26
STATUS_OK = 0
STATUS_MALFORMED = 1
MAX_BYTES = 32
STEP_BYTES = package.PATH_STEP_BYTES
UNWRAP_PAREN = package.PATH_UNWRAP_PAREN
UNWRAP_BRACKET = 2
TUPLE_CHILD = 3
REGISTER_VALUE = package.PATH_REGISTER_VALUE
QUALIFIED_REGISTER = 5
SCALE_VALUE = 6
MEMBER_VALUE = 7
BINARY_LEFT = 8
BINARY_RIGHT = 9
NAMED_REGISTER = package.PATH_NAMED_REGISTER
ADDITIVE_LEFT = package.PATH_ADDITIVE_LEFT
ADDITIVE_RIGHT = package.PATH_ADDITIVE_RIGHT
SIGNED_WORD = package.PATH_SIGNED_WORD
TUPLE_ARITY = package.PATH_TUPLE_ARITY
PLACEHOLDER = package.PATH_PLACEHOLDER
	.priv
ProductView	.struct
LeftStart	.long ?
LeftEnd	.long ?
RightEnd	.long ?
RightStart	.long ?
	.endstruct
PRODUCT_VIEW_BYTES = ProductView.RightStart+4
Evaluation	.struct
Observed	.word ?
Geometry	.word ?  ; bit0 placement observation, bit1 epoch stability
Stability	.word ?
	.endstruct
EVALUATION_BYTES = Evaluation.Stability+2
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0/A1=exact prepared operand,A2=admitted package.Context,A4=Projection.
; D0/CCR=status,D3=projected value,D2=unresolved (scalar terminal only).
; Preserves D4-D7/A2-A6. Containers select bounded views; terminal steps
; consume exact leaves. The package owns all class, qualifier and member IDs.
evaluate	.block
	moveq #0, d0
	bra.w evaluateMode
	.bend  ; evaluate

; Same evaluation, with D1=nonzero if any reached scalar may observe placement.
; Structural container/register mismatches do not evaluate a scalar. Failed
; scalar attempts remain observed even when another product branch succeeds.
; A2 must have POSITION_OBSERVATION_POLICY enabled for strict typed proof.
evaluateGeometry	.block
	moveq #1, d0
	bra.w evaluateMode
	.bend  ; evaluateGeometry

; Same projected scalar, additionally D4=sticky epoch instability from reached
; scalar evaluations. Structural steps never manufacture symbol observations.
evaluateWithStability	.block
	moveq #2, d0
	bra.w evaluateMode
	.bend  ; evaluateWithStability

evaluateGeometryWithStability	.block
	moveq #3, d0
	bra.w evaluateMode
	.bend  ; evaluateGeometryWithStability
	.priv
evaluateMode	.block
	movem.l d4-d7/a2-a6, -(sp)
	suba.w #EVALUATION_BYTES, sp
	clr.w Evaluation.Observed(sp)
	clr.w Evaluation.Stability(sp)
	move.w d0, Evaluation.Geometry(sp)
	cmpi.b #KIND, package.Projection.Kind(a4)
	bne.w bad
	move.w package.Projection.Reserved(a4), d0
	andi.w #$ffff-(1<<package.SCALAR_EXACT_SIGNED_BIT), d0
	bne.w bad
	moveq #0, d4
	move.w package.Projection.Class(a4), d4
	cmpi.l #STEP_BYTES, d4
	blo.w bad
	cmpi.l #MAX_BYTES, d4
	bhi.w bad
	move.l d4, d0
	andi.l #3, d0
	bne.w bad
	movea.l package.Context.Package(a2), a6
	move.l package.Projection.Literal(a4), d0
	cmpi.l #package.HEADER_BYTES, d0
	blo.w bad
	move.l d0, d1
	andi.l #3, d1
	bne.w bad
	move.l d0, d1
	add.l d4, d1
	bcs.w bad
	cmp.l package.Header.Bytes(a6), d1
	bhi.w bad
	movea.l a6, a3
	adda.l d0, a3
	movea.l a6, a5
	adda.l d1, a5
	; Projection metadata is consumed. A4 now anchors this call's proof frame
	; through nested product/scalar helpers without retaining session pointers.
	movea.l sp, a4
next
	moveq #0, d6
	move.b (a3)+, d6
	moveq #0, d7
	move.b (a3)+, d7
	moveq #0, d5
	move.w (a3)+, d5
	cmpa.l a5, a3
	beq.w terminal
	; Container step arguments are closed, with no ignored payload bits.
	tst.l d5
	bne.w bad
	cmpi.b #TUPLE_CHILD, d6
	beq.w child
	cmpi.b #ADDITIVE_LEFT, d6
	beq.w additiveChild
	cmpi.b #ADDITIVE_RIGHT, d6
	beq.w additiveChild
	tst.l d7
	bne.w bad
	cmpi.b #BINARY_LEFT, d6
	beq.w productChild
	cmpi.b #BINARY_RIGHT, d6
	beq.w productChild
	moveq #nested.RAW_PAREN_OPEN, d1
	cmpi.b #UNWRAP_PAREN, d6
	beq.w parenthesis
	cmpi.b #UNWRAP_BRACKET, d6
	bne.w bad
	moveq #nested.RAW_BRACKET_OPEN, d1
	bra.w unwrap
parenthesis
	; A scalar prefix before parentheses is tuple child zero. Consume the
	; two container steps together only for this bounded tuple spelling.
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #nested.RAW_PAREN_OPEN, (a0)
	beq.w unwrap
	cmpi.b #TUPLE_CHILD, (a3)
	bne.w bad
	tst.w 2(a3)
	bne.w bad
	moveq #0, d1
	move.b 1(a3), d1
	addq.l #STEP_BYTES, a3
	cmpa.l a5, a3
	bhs.w bad
	moveq #0, d0
	jsr tuples.select
	bne.w done
	bra.w next
unwrap
	jsr nested.unwrap
	bne.w done
	bra.w next
child
	cmpi.l #2, d7
	bhi.w bad
	move.l d7, d1
	jsr nested.select
	bne.w done
	bra.w next
productChild
	move.l a5, -(sp)
	jsr products.splitView
	bne.w productFailed
	cmpi.b #BINARY_LEFT, d6
	beq.w productReady
	movea.l a6, a0
	movea.l a5, a1
productReady
	movea.l (sp)+, a5
	bra.w next
additiveChild
	cmpi.b #products.ADD, d7
	beq.w additiveOperator
	cmpi.b #products.SUBTRACT, d7
	bne.w bad
additiveOperator
	move.l a5, -(sp)
	move.l d7, d0
	jsr products.splitOperator
	bne.w productFailed
	cmpi.b #ADDITIVE_LEFT, d6
	beq.w productReady
	movea.l a6, a0
	movea.l a5, a1
	bra.w productReady
productFailed
	movea.l (sp)+, a5
	bra.w done
terminal
	cmpi.b #PLACEHOLDER, d6
	beq.w placeholderReady
	cmpi.b #TUPLE_ARITY, d6
	beq.w tupleArity
	cmpi.b #SIGNED_WORD, d6
	beq.w signedWord
	cmpi.b #REGISTER_VALUE, d6
	beq.w plainRegister
	cmpi.b #QUALIFIED_REGISTER, d6
	beq.w qualified
	cmpi.b #SCALE_VALUE, d6
	beq.w scale
	cmpi.b #MEMBER_VALUE, d6
	beq.w member
	cmpi.b #NAMED_REGISTER, d6
	beq.w plainRegister
	bra.w bad
placeholderReady
	tst.l d7
	bne.w bad
	tst.l d5
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #1, d0
	bne.w bad
	cmpi.b #nested.RAW_PLACEHOLDER, (a0)
	bne.w bad
	moveq #0, d3
	moveq #0, d2
	moveq #0, d0
	bra.w done
tupleArity
	tst.l d7
	bne.w bad
	cmpi.l #2, d5
	blo.w bad
	cmpi.l #3, d5
	bhi.w bad
	move.l d5, d0
	jsr nested.requireArity
	bne.w done
	move.l d5, d3
	moveq #0, d2
	bra.w done
signedWord
	cmpi.l #1, d7
	bhi.w bad
	tst.l d5
	beq.w bad
	cmpi.l #32, d5
	bhi.w bad
	bne.w signedScalar
	tst.l d7
	bne.w bad
signedScalar
	bsr.w scalar
	bne.w done
	move.l d1, d3
	tst.l d2
	bne.w done
	tst.l d7
	beq.w signedRange
	neg.l d3
signedRange
	moveq #32, d0
	sub.l d5, d0
	move.l d3, d1
	lsl.l d0, d1
	asr.l d0, d1
	cmp.l d3, d1
	bne.w bad
	moveq #STATUS_OK, d0
	bra.w done
plainRegister
	tst.l d7
	bne.w bad
	bsr.w register
	bra.w done
qualified
	tst.l d7
	beq.w bad
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #products.BINARY_TAG, (a0)
	bne.w qualifiedLeaf
	bsr.w productFactor
	bne.w done
qualifiedLeaf
	bsr.w register
	bra.w done
scale
	cmpi.l #1, d7
	bhi.w bad
	tst.l d5
	bne.w bad
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #products.BINARY_TAG, (a0)
	beq.w scaleProduct
	tst.l d7
	beq.w bad
	moveq #0, d3
	bra.w known
scaleProduct
	bsr.w productFactor
	bne.w done
	tst.l expression.Frame.High(a2)
	bne.w bad
	moveq #0, d3
	cmpi.l #1, d1
	beq.w known
	moveq #1, d3
	cmpi.l #2, d1
	beq.w known
	moveq #2, d3
	cmpi.l #4, d1
	beq.w known
	moveq #3, d3
	cmpi.l #8, d1
	bne.w bad
known
	moveq #0, d2
	moveq #STATUS_OK, d0
	bra.w done
member
	tst.l d7
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #10, d0
	blo.w bad
	lea -5(a1), a6
	cmpi.b #nested.RAW_MEMBER, (a6)
	bne.w bad
	cmpi.b #nested.RAW_NAME_MAX, 1(a6)
	bhi.w bad
	tst.b 4(a6)
	bne.w bad
	cmp.w 2(a6), d5
	bne.w bad
	movea.l a6, a1
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	bne.w done
	bsr.w scalar
	bne.w done
	tst.l d2
	bne.w memberValue
	tst.l expression.Frame.High(a2)
	beq.w memberValue
	cmpi.l #-1, expression.Frame.High(a2)
	bne.w bad
	tst.l d1
	bpl.w bad
memberValue
	move.l d1, d3
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	moveq #0, d1
	move.w Evaluation.Observed(sp), d1
	btst #1, Evaluation.Geometry+1(sp)
	beq.w restored
	; The first saved register is D4; publish only the explicitly requested fact.
	clr.l EVALUATION_BYTES(sp)
	move.w Evaluation.Stability(sp), EVALUATION_BYTES+2(sp)
restored
	adda.w #EVALUATION_BYTES, sp
	movem.l (sp)+, d4-d7/a2-a6
	tst.l d0
	rts
	.bend  ; evaluateMode
	.priv

; Exact numeric register leaf. D5=class or exact name (NAMED_REGISTER).
; D7=encoded qualifier (zero plain).
; D0/CCR=status,D3=value,D2=0; scratch D1/D4/A6. Cursor remains bounded.
register	.block
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w bad
	cmpi.b #nested.RAW_NAME_MAX, (a0)
	bhi.w bad
	cmp.b 3(a0), d7
	bne.w bad
	moveq #0, d1
	move.w 1(a0), d1
	cmpi.b #NAMED_REGISTER, d6
	bne.w lookup
	cmp.w d5, d1
	bne.w bad
lookup
	movea.l package.Context.Package(a2), a6
	move.l package.Header.RegisterRows(a6), d0
	move.l package.Header.RegisterCount(a6), d2
	adda.l d0, a6
next
	tst.l d2
	beq.w bad
	cmp.w (a6), d1
	bne.w advance
	cmpi.b #NAMED_REGISTER, d6
	beq.w value
	cmp.w 2(a6), d5
	bne.w advance
value
	moveq #0, d3
	move.w 4(a6), d3
	moveq #0, d2
	moveq #STATUS_OK, d0
	rts
advance
	addq.l #6, a6
	subq.l #1, d2
	bra.w next
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; register

; A0/A1=product. Pick the opposite leaf of the first successful scalar,
; right before left. D1=value, Frame.High retains all 64 bits,D2=0.
; Preserves D4-D7/A2-A5; A6 scratch. Unknowns do not select a factor.
productFactor	.block
	movem.l a5, -(sp)
	jsr products.split
	bne.w done
	movem.l a0-a1/a5-a6, -(sp)
	movea.l ProductView.RightStart(sp), a0
	movea.l ProductView.RightEnd(sp), a1
	bsr.w scalar
	bne.w left
	tst.l d2
	beq.w chooseLeft
left
	movea.l ProductView.LeftStart(sp), a0
	movea.l ProductView.LeftEnd(sp), a1
	bsr.w scalar
	bne.w bad
	tst.l d2
	bne.w bad
	movea.l ProductView.RightStart(sp), a0
	movea.l ProductView.RightEnd(sp), a1
	bra.w chosen
chooseLeft
	movea.l ProductView.LeftStart(sp), a0
	movea.l ProductView.LeftEnd(sp), a1
chosen
	adda.w #PRODUCT_VIEW_BYTES, sp
	moveq #STATUS_OK, d0
	bra.w done
bad
	adda.w #PRODUCT_VIEW_BYTES, sp
	moveq #STATUS_MALFORMED, d0
done
	movea.l (sp)+, a5
	tst.l d0
	rts
	.bend  ; productFactor

; Evaluate one exact compiled scalar or unqualified name. D1=low64,
; D2=unresolved; Frame.High=high64 on success. Preserve A0/A1 and D3-D7.
; Names use a temporary pointer-free PUSH_SYMBOL capsule for shared ExprVM.
scalar	.block
	movem.l d4/a0-a1, -(sp)
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #3, d0
	blo.w bad
	jsr expression.capsuleSpan
	beq.w compiled
	cmpi.l #expression.STATUS_NOT_CAPSULE, d0
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w bad
	cmpi.b #nested.RAW_NAME_MAX, (a0)
	bhi.w bad
	tst.b 3(a0)
	bne.w bad
	subq.l #6, sp
	move.b #expression.COMPILED_TAG, (sp)
	move.b #4, 1(sp)
	move.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, 2(sp)
	move.b 2(a0), 3(sp)
	move.b 1(a0), 4(sp)
	move.b #runtime.EXPRVM_OPCODE_END, 5(sp)
	movea.l sp, a0
	lea 6(sp), a1
	bsr.w observeScalar
	bsr.w evaluateObserved
	adda.w #6, sp
	bra.w done
compiled
	bsr.w observeScalar
	bsr.w evaluateObserved
	bne.w done
	cmpa.l a1, a0
	bne.w bad
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d4/a0-a1
	tst.l d0
	rts
	.bend  ; scalar

; Use the reached scalar evaluation's own symbol-read observation. No extra walk
; and no callback survives the invocation. Failed alternatives remain sticky.
evaluateObserved	.block
	btst #1, Evaluation.Geometry+1(a4)
	beq.w ordinary
	jsr expression.evaluateWithStability
	tst.l d4
	beq.w done
	move.w #1, Evaluation.Stability(a4)
done
	tst.l d0
	rts
ordinary
	jmp expression.evaluate
	.bend  ; evaluateObserved

; A0/A1=actual scalar input,A4=Evaluation. Preserve evaluation inputs/status.
; This observes before ExprVM, including failures, but never before a path's
; structural steps have selected this scalar. Earlier observations are sticky.
observeScalar	.block
	btst #0, Evaluation.Geometry+1(a4)
	beq.w done
	tst.w Evaluation.Observed(a4)
	bne.w done
	movem.l d0-d1/a0, -(sp)
	jsr references.geometryExpression
	tst.l d0
	beq.w restored
	move.w #1, Evaluation.Observed(a4)
restored
	movem.l (sp)+, d0-d1/a0
done
	rts
	.bend  ; observeScalar
	.endsection
	.endmodule
