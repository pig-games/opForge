; Inspect bounded expression and operand records for section or address-target
; references before an instruction or data value is emitted.
; @opforge-owner: opforge.assembler.layout.hunk_references
	.module opforge.assembler.layout.hunk_references
	.cpu 68020
	.use opforge.vm.exprvm.runtime as runtime
	.use opforge.assembler.prepare.expression as expr
	.use opforge.assembler.prepare.products as products
	.use opforge.packages.format as pkg
	.use opforge.assembler.layout.dependencies as dependencies
	.use opforge.assembler.symbols.mutable as mutable
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.symbols.bindings as bindings
	.use opforge.assembler.values.values as values
	.pub
STATUS_CLEAR = 0
STATUS_SECTION = 1
STATUS_BAD = 2
WRAPPER = $81
NO_BASE = $ffffffff
SECTION_ID_BASE = $10010; canonical section identities occupy +1 through MAX_SECTION_ID
CURRENT_PC_BASE = $10000; distinct from every encoded 16-bit symbol ID
	.priv
SCAN_IMPORTS = 2
Cancellation	.struct
Count	.long ?
Target	.long ?
Base	.long ?
	.endstruct
CANCELLATION_BYTES = Cancellation.Base+4
; The common pair uses the expression owner's wrapper and symbol-token
; geometry. Only the operator tail differs between compact and generic VM.
ScalarPair	.struct
Header	.res expr.CAPSULE_HEADER_BYTES
Target	.res expr.SymbolLeaf.End
Base	.res expr.SymbolLeaf.End
Tail	.byte ?
	.endstruct
CompactPairTail	.struct
Operator	.byte ?
End	.byte ?
	.endstruct
GenericPairTail	.struct
Opcode	.byte ?
Operator	.byte ?
End	.byte ?
	.endstruct
COMPACT_PAIR_BYTES = ScalarPair.Tail+CompactPairTail.End+1
GENERIC_PAIR_BYTES = ScalarPair.Tail+GenericPairTail.End+1
COMPACT_PAIR_CODE_BYTES = COMPACT_PAIR_BYTES-expr.CAPSULE_HEADER_BYTES
GENERIC_PAIR_CODE_BYTES = GENERIC_PAIR_BYTES-expr.CAPSULE_HEADER_BYTES
	.pub
	.section code, kind=code

; A0=entire constant RHS,A1=end. D0/CCR=OK only for $-symbol, D1=raw ID.
; The layout owner must prove the local label and fragment before using it.
currentDifference	.block
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #expr.CAPSULE_HEADER_BYTES+1+expr.SymbolLeaf.End+2, d0
	beq.w compact
	cmpi.l #expr.CAPSULE_HEADER_BYTES+1+expr.SymbolLeaf.End+3, d0
	bne.w bad
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_BINARY, -3(a1)
	bne.w bad
	cmpi.b #runtime.EXPRVM_BINARY_SUBTRACT, -2(a1)
	bne.w bad
	bra.w leaves
compact
	cmpi.b #runtime.COMPACT_SUBTRACT, -2(a1)
	bne.w bad
leaves
	subi.l #expr.CAPSULE_HEADER_BYTES, d0
	cmp.b expr.Capsule.Length(a0), d0
	bne.w bad
	cmpi.b #WRAPPER, expr.Capsule.Tag(a0)
	bne.w bad
	cmpi.b #runtime.EXPRVM_OPCODE_END, -1(a1)
	bne.w bad
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, expr.Capsule.Payload(a0)
	bne.w bad
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, expr.Capsule.Payload+1(a0)
	bne.w bad
	moveq #0, d1
	move.b expr.Capsule.Payload+1+expr.SymbolLeaf.High(a0), d1
	lsl.w #8, d1
	move.b expr.Capsule.Payload+1+expr.SymbolLeaf.Low(a0), d1
	moveq #0, d0
	rts
bad
	moveq #STATUS_BAD, d0
	rts
	.bend  ; currentDifference

; Exact compact symbol-symbol subtraction only. A0=wrapper,A1=bounded end,
; A2=Context. STATUS_SECTION returns D1=target,D2=base canonical scalar IDs;
; A0 advances exactly one wrapper. CLEAR leaves A0 unchanged for ordinary
; evaluation; BAD rejects a recognized pair whose whole identities are unsafe.
; No partial member projection or numeric-value equality establishes identity.
scalarDifference	.block
	movem.l d3-d4/a3, -(sp)
	move.l a1, d0
	sub.l a0, d0
	bcs.w clear
	cmpi.l #COMPACT_PAIR_BYTES, d0
	blo.w clear
	cmpi.b #WRAPPER, ScalarPair.Header+expr.Capsule.Tag(a0)
	bne.w clear
	moveq #COMPACT_PAIR_BYTES, d4
	cmpi.b #COMPACT_PAIR_CODE_BYTES, ScalarPair.Header+expr.Capsule.Length(a0)
	beq.w compactOperator
	cmpi.l #GENERIC_PAIR_BYTES, d0
	blo.w clear
	cmpi.b #GENERIC_PAIR_CODE_BYTES, ScalarPair.Header+expr.Capsule.Length(a0)
	bne.w clear
	moveq #GENERIC_PAIR_BYTES, d4
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_BINARY, ScalarPair.Tail+GenericPairTail.Opcode(a0)
	bne.w clear
	cmpi.b #runtime.EXPRVM_BINARY_SUBTRACT, ScalarPair.Tail+GenericPairTail.Operator(a0)
	bne.w clear
	cmpi.b #runtime.EXPRVM_OPCODE_END, ScalarPair.Tail+GenericPairTail.End(a0)
	bne.w clear
	bra.w leaves
compactOperator
	cmpi.b #runtime.COMPACT_SUBTRACT, ScalarPair.Tail+CompactPairTail.Operator(a0)
	bne.w clear
	cmpi.b #runtime.EXPRVM_OPCODE_END, ScalarPair.Tail+CompactPairTail.End(a0)
	bne.w clear
leaves
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, ScalarPair.Target+expr.SymbolLeaf.Opcode(a0)
	bne.w clear
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, ScalarPair.Base+expr.SymbolLeaf.Opcode(a0)
	bne.w clear
	moveq #0, d1
	move.b ScalarPair.Target+expr.SymbolLeaf.High(a0), d1
	lsl.w #8, d1
	move.b ScalarPair.Target+expr.SymbolLeaf.Low(a0), d1
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	bsr.w canonicalScalar
	bne.w bad
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	move.l d1, d3
	moveq #0, d1
	move.b ScalarPair.Base+expr.SymbolLeaf.High(a0), d1
	lsl.w #8, d1
	move.b ScalarPair.Base+expr.SymbolLeaf.Low(a0), d1
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	bsr.w canonicalScalar
	bne.w bad
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	move.l d1, d2
	move.l d3, d1
	adda.l d4, a0
	moveq #STATUS_SECTION, d0
	bra.w done
clear
	moveq #STATUS_CLEAR, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d3-d4/a3
	tst.l d0
	rts
	.bend  ; scalarDifference

; A0=bounded compiled expression wrapper,A1=end,A2=Context. Classify any
; nonabsolute symbol as a target; advance A0 past the wrapper.
; D0/CCR=0 clear, 1 target, 2 malformed; D1.W=count capped at two.
; Other registers are preserved.
targets	.block
	jsr expr.requiresTyped
	tst.l d0
	beq.w compact
	bsr.w typedTarget
	moveq #0, d1
	cmpi.l #STATUS_SECTION, d0
	bne.w typedDone
	moveq #1, d1
typedDone
	tst.l d0
	rts
compact
	move.l d7, -(sp)
	moveq #1, d7
	bsr.w scanExpression
	move.l (sp)+, d7
	tst.l d0
	rts
	.bend  ; targets

; A0/A1=guard operand, A2=Context. Reject unresolved unit imports before
; their zero addends can choose a branch. Compact guards may inspect local
; addresses. Typed guards require an independent value. Preserve all but D0.
importFree	.block
	jsr expr.requiresTyped
	tst.l d0
	bne.w proveIndependent
	movem.l d1/d7/a0, -(sp)
	moveq #SCAN_IMPORTS, d7
	bsr.w scanExpression
	movem.l (sp)+, d1/d7/a0
	tst.l d0
	rts
	.bend  ; importFree

; Placement independence is stricter than relocation identity: two labels in
; one section may belong to moving fragments. Never cancel their observations.
; A0=bounded expression wrapper,A1=end,A2=Context; A0 advances past it.
; D0/CCR=clear/section/bad,D1.W=count capped at two; others preserved.
; Typed evaluation requires the private policy that
; rejects erased address observations; unresolved or malformed values fail closed.
geometryExpression	.block
	jsr expr.requiresTyped
	tst.l d0
	beq.w compact
	movem.l d2-d7/a1-a6, -(sp)
	btst #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	beq.w bad
	jsr expr.evaluate
	tst.l d0
	bne.w bad
	tst.l d2
	bne.w referenced
	move.l pkg.Context.Provenance(a2), d0
	beq.w absolute
	cmpi.l #values.MAX_SECTION_ID, d0
	bls.w referenced
	cmpi.l #source.LINKLIB_FIRST_TARGET+1, d0
	blo.w bad
	cmpi.l #source.LINKLIB_TARGET_LIMIT, d0
	bhi.w bad
referenced
	moveq #1, d1
	moveq #STATUS_SECTION, d0
	bra.w restored
absolute
	moveq #0, d1
	moveq #STATUS_CLEAR, d0
	bra.w restored
bad
	moveq #0, d1
	moveq #STATUS_BAD, d0
restored
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
compact
	move.l d7, -(sp)
	moveq #1, d7
	bsr.w scanExpression
	move.l (sp)+, d7
	tst.l d0
	rts
	.bend  ; geometryExpression

; A0/A1=whole compiled expression,A2=Context. Prove that a section
; translation cannot change its scalar value. D0/CCR=status; other registers
; and borrowed context fields are preserved. The caller checks value stability.
proveIndependent	.block
	move.l d1, -(sp)
	bsr.w proveTranslation
	beq.w done
	moveq #STATUS_BAD, d0
done
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; proveIndependent

; Same borrowed inputs; return affineTarget's status and base identity in
; D0/D1. The caller must have evaluated the whole value with stable operands.
proveTranslation	.block
	move.l a0, -(sp)
	move.l pkg.Context.High(a2), -(sp)
	move.l pkg.Context.Kind(a2), -(sp)
	move.l pkg.Context.Provenance(a2), -(sp)
	move.w pkg.Context.Relocatable(a2), -(sp)
	move.w pkg.Context.ExpressionPolicy(a2), -(sp)
	move.w #1, pkg.Context.Relocatable(a2)
	; The typed fallback must reject any address erased by projection.
	bset #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	bsr.w affineTarget
	cmpa.l a1, a0
	beq.w done
	moveq #STATUS_BAD, d0
done
	move.w (sp)+, pkg.Context.ExpressionPolicy(a2)
	move.w (sp)+, pkg.Context.Relocatable(a2)
	move.l (sp)+, pkg.Context.Provenance(a2)
	move.l (sp)+, pkg.Context.Kind(a2)
	move.l (sp)+, pkg.Context.High(a2)
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; proveTranslation
; A0=compiled wrapper,A1=end,A2=Context. Classify a bounded postfix
; expression's relocation identity without evaluating its scalar value.
; D0=STATUS_CLEAR (absolute), STATUS_SECTION (one base), STATUS_BAD;
; D1.L=symbol ID, CURRENT_PC_BASE, or NO_BASE. Other registers preserved;
; A0 advances. The proof stack never truncates a PC tag into a symbol ID.
; Undefined symbols are provisionally scalar in pass 1. The caller must evaluate
; through ExprVM and honor its unresolved flag before using the value or identity.
; Numeric evaluation remains ExprVM-owned. Only base+absolute,
; absolute+base, base-absolute and unary plus preserve a base. Subtracting
; two symbols with the same nonzero section provenance cancels their bases.
affineTarget	.block
	jsr expr.requiresTyped
	tst.l d0
	beq.w compact
	; Keep shared typed evaluation authoritative. A compact PUSH_SYMBOL may
	; require that evaluator solely because it owns a numeric qualified plan.
	; Recover its exact declaration only when the existing affine proof and
	; ordered whole-scalar binding agree with the evaluated section provenance.
	movem.l d2-d3/a3, -(sp)
	movea.l a0, a3
	bsr.w typedTarget
	cmpi.l #STATUS_SECTION, d0
	bne.w typedDone
	move.l d1, d2
	move.l a0, d3
	movea.l a3, a0
	bsr.w compactBound
	cmpi.l #STATUS_SECTION, d0
	bne.w typedSection
	move.l d1, -(sp)
	bsr.w baseSection
	bne.w sectionMismatch
	addi.l #SECTION_ID_BASE, d1
	cmp.l d2, d1
	bne.w sectionMismatch
	move.l (sp)+, d1
	moveq #STATUS_SECTION, d0
	bra.w typedCursor
sectionMismatch
	addq.l #4, sp
typedSection
	move.l d2, d1
	moveq #STATUS_SECTION, d0
typedCursor
	movea.l d3, a0
typedDone
	movem.l (sp)+, d2-d3/a3
	tst.l d0
	rts
compact
	move.l a6, -(sp)
	suba.l a6, a6
	bsr.w walkAffine
	movea.l (sp)+, a6
	rts
compactBound
	move.l a6, -(sp)
	suba.w #CANCELLATION_BYTES, sp
	movea.l sp, a6
	clr.l Cancellation.Count(a6)
	bsr.w walkAffine
	adda.w #CANCELLATION_BYTES, sp
	movea.l (sp)+, a6
	rts
	.bend  ; affineTarget

; A0/A1=single scalar operand,A2=Context. As scalarDifference, but retain
; one cancelled pair from the complete affine walk, including absolute terms.
; Only the private instruction owner may request this proof. A fixed-width
; data relocation would also have to encode the addend. On any miss restore
; the cursor and let ordinary strict evaluation decide the expression.
scalarCancellation	.block
	move.l a1, d0
	sub.l a0, d0
	bcs.w absent
	cmpi.l #GENERIC_PAIR_BYTES, d0
	bls.w absent
	movem.l a0/a6, -(sp)
	suba.w #CANCELLATION_BYTES, sp
	movea.l sp, a6
	clr.l Cancellation.Count(a6)
	bsr.w walkAffine
	bne.w restore
	cmpa.l a1, a0
	bne.w restore
	cmpi.l #1, Cancellation.Count(a6)
	bne.w restore
	move.l Cancellation.Target(a6), d1
	cmpi.l #CURRENT_PC_BASE, d1
	bhs.w restore
	move.l Cancellation.Base(a6), d2
	cmpi.l #CURRENT_PC_BASE, d2
	bhs.w restore
	adda.w #CANCELLATION_BYTES+4, sp
	movea.l (sp)+, a6
	moveq #STATUS_SECTION, d0
	rts
restore
	adda.w #CANCELLATION_BYTES, sp
	movem.l (sp)+, a0/a6
absent
	moveq #STATUS_CLEAR, d0
	rts
	.bend  ; scalarCancellation

	.priv
; A0/A1=bounded expression,A2=Context. A6=zero for a plain walk or a
; stack-owned Cancellation for canonical binding. Return as affineTarget.
walkAffine	.block
	movem.l d2-d7/a1-a5, -(sp)
	suba.w #runtime.EXPRVM_STACK_CAPACITY*4, sp
	movea.l sp, a5
	moveq #0, d6
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #3, d0
	blo.w bad
	cmpi.b #WRAPPER, (a0)+
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
	beq.w bad
	movea.l a0, a4
	adda.l d1, a4
	cmpa.l a1, a4
	bhi.w bad
next
	cmpa.l a4, a0
	bhs.w bad
	moveq #0, d3
	move.b (a0)+, d3
	cmpi.b #runtime.EXPRVM_OPCODE_END, d3
	beq.w end
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, d3
	beq.w symbol
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, d3
	beq.w currentAddress
	cmpi.b #runtime.COMPACT_I8, d3
	beq.w byte
	cmpi.b #runtime.COMPACT_I16, d3
	beq.w word
	cmpi.b #runtime.COMPACT_I32, d3
	beq.w long
	cmpi.b #runtime.COMPACT_U32, d3
	beq.w long
	cmpi.b #runtime.COMPACT_I64, d3
	beq.w pair
	cmpi.b #runtime.COMPACT_NEGATE, d3
	beq.w unaryConstant
	cmpi.b #runtime.COMPACT_ADD, d3
	beq.w add
	cmpi.b #runtime.COMPACT_SUBTRACT, d3
	beq.w subtract
	cmpi.b #runtime.COMPACT_MULTIPLY, d3
	beq.w binaryConstant
	; Ternary trees use canonical typed wrappers and shared ExprVM provenance.
	; A compact selector cannot prove an affine base without evaluating values.
	cmpi.b #runtime.SELECT, d3
	beq.w bad
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_UNARY, d3
	beq.w unary
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_BINARY, d3
	bne.w bad
	moveq #1, d1
	bsr.w available
	bne.w bad
	moveq #0, d3
	move.b (a0)+, d3
	cmpi.b #runtime.EXPRVM_BINARY_ADD, d3
	beq.w add
	cmpi.b #runtime.EXPRVM_BINARY_SUBTRACT, d3
	beq.w subtract
	bra.w binaryConstant
currentAddress
	; A PC base is session state, not a fabricated symbol or encoded pointer.
	tst.w pkg.Context.Relocatable(a2)
	beq.w absolute
	tst.w pkg.Context.CurrentSection(a2)
	beq.w absolute
	move.l #CURRENT_PC_BASE, d1
	bra.w push
byte
	moveq #1, d1
	bra.w literal
word
	moveq #2, d1
	bra.w literal
long
	moveq #4, d1
	bra.w literal
pair
	moveq #8, d1
literal
	bsr.w available
	bne.w bad
	adda.l d1, a0
	moveq #-1, d1
	bra.w push
symbol
	moveq #2, d1
	bsr.w available
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
	moveq #0, d2
	move.b (a0)+, d2
	lsl.w #8, d2
	or.w d2, d1
	cmpi.w #$ffff, d1
	beq.w bad  ; reserved encoded symbol ID cannot name a target
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	move.l a6, d0
	beq.w canonicalReady
	bsr.w canonicalScalar
	bne.w bad
canonicalReady
	movea.l pkg.Context.Defined(a2), a3
	move.l a3, d0
	beq.w bad
	cmpi.b #dependencies.ABSOLUTE, 0(a3, d1.l)
	beq.w absolute
	cmpi.b #mutable.DEFINED, 0(a3, d1.l)
	beq.w absolute
	cmpi.b #mutable.SNAPSHOT_ABSOLUTE, 0(a3, d1.l)
	beq.w absolute
	tst.b 0(a3, d1.l)
	bne.w defined
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	bra.w absolute  ; fixed-width pass-1 fixups defer value and identity together
defined
	; Flat labels are scalars. In Hunk output retain layout-dependent identity,
	; including aliases whose missing section provenance must later reject.
	tst.w pkg.Context.Relocatable(a2)
	bne.w push
absolute
	moveq #-1, d1
push
	cmpi.l #runtime.EXPRVM_STACK_CAPACITY, d6
	bhs.w bad
	move.l d6, d0
	lsl.l #2, d0
	move.l d1, 0(a5, d0.l)
	addq.l #1, d6
	bra.w next
unary
	moveq #1, d1
	bsr.w available
	bne.w bad
	moveq #0, d3
	move.b (a0)+, d3
	cmpi.b #runtime.EXPRVM_UNARY_PLUS, d3
	beq.w unaryPlus
unaryConstant
	tst.l d6
	beq.w bad
	move.l d6, d0
	subq.l #1, d0
	lsl.l #2, d0
	cmpi.l #NO_BASE, 0(a5, d0.l)
	bne.w bad
	bra.w next
unaryPlus
	tst.l d6
	beq.w bad
	bra.w next
add
	moveq #0, d3
	bra.w binary
subtract
	moveq #1, d3
	bra.w binary
binaryConstant
	moveq #2, d3
binary
	cmpi.l #2, d6
	blo.w bad
	subq.l #1, d6
	moveq #0, d7
	move.l d6, d0
	lsl.l #2, d0
	move.l 0(a5, d0.l), d7
	subq.l #4, d0
	moveq #0, d5
	move.l 0(a5, d0.l), d5
	cmpi.l #NO_BASE, d7
	beq.w rightConstant
	cmpi.l #1, d3
	beq.w difference
	tst.l d3
	bne.w bad
	cmpi.l #NO_BASE, d5
	bne.w bad
	move.l d7, 0(a5, d0.l)
	bra.w next
difference
	; Resolve both symbol and current-PC bases to actual section identities.
	; Only equal nonzero identities cancel; numeric coincidence proves nothing.
	move.l d0, -(sp)
	move.l d5, d1
	bsr.w baseSection
	bne.w differenceBad
	move.w d1, d2
	move.l d7, d1
	bsr.w baseSection
	bne.w differenceBad
	cmp.w d1, d2
	bne.w differenceBad
	cmpa.w #0, a6
	beq.w cancelled
	addq.l #1, Cancellation.Count(a6)
	move.l d5, Cancellation.Target(a6)
	move.l d7, Cancellation.Base(a6)
cancelled
	move.l (sp)+, d0
	move.l #NO_BASE, 0(a5, d0.l)
	bra.w next
differenceBad
	addq.l #4, sp
	bra.w bad
rightConstant
	cmpi.l #2, d3
	bne.w next
	cmpi.l #NO_BASE, d5
	bne.w bad
	bra.w next
end
	cmpa.l a4, a0
	bne.w bad
	cmpi.l #1, d6
	bne.w bad
	moveq #0, d1
	move.l (a5), d1
	moveq #STATUS_CLEAR, d0
	cmpi.l #NO_BASE, d1
	beq.w done
	moveq #STATUS_SECTION, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
	moveq #-1, d1
done
	adda.w #runtime.EXPRVM_STACK_CAPACITY*4, sp
	movem.l (sp)+, d2-d7/a1-a5
	tst.l d0
	rts
	.bend  ; walkAffine
; D1=source symbol,A2=Context. Resolve exact whole-scalar numeric plans;
; real member/compound projections keep the authoritative typed section proof.
; D0/CCR=status,D1=canonical symbol. Other registers preserved.
canonicalScalar	.block
	movem.l d2/a0-a1, -(sp)
	movea.l pkg.Context.Owner(a2), a0
	move.l a0, d0
	beq.w good
	jsr bindings.getBinding
	cmpi.l #values.BOUNDS, d0
	beq.w ordinary
	tst.l d0
	bne.w done
	jsr bindings.scalarIdentity
	bra.w done
ordinary
	jsr values.getKind
	tst.l d0
	bne.w done
	tst.l d2
	bne.w compound
good
	moveq #0, d0
	bra.w done
compound
	moveq #values.BOUNDS, d0
done
	movem.l (sp)+, d2/a0-a1
	tst.l d0
	rts
	.bend  ; canonicalScalar
	.pub

; D1.L=affine base identity,A2=Context. D0/CCR=0 and D1.W=one-based section,
; or STATUS_BAD when no section provenance is available. Other registers preserved.
baseSection	.block
	move.l a3, -(sp)
	cmpi.l #SECTION_ID_BASE+1, d1
	blo.w encoded
	cmpi.l #SECTION_ID_BASE+source.LINKLIB_TARGET_LIMIT, d1
	bhi.w bad
	subi.l #SECTION_ID_BASE, d1
	bra.w ready
encoded
	cmpi.l #CURRENT_PC_BASE, d1
	beq.w current
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	movea.l pkg.Context.SectionIds(a2), a3
	move.l a3, d0
	beq.w bad
	move.b 0(a3, d1.l), d0
	andi.l #$ff, d0
	move.l d0, d1
	bra.w ready
current
	moveq #0, d1
	move.w pkg.Context.CurrentSection(a2), d1
ready
	tst.l d1
	beq.w bad
	cmpi.l #values.MAX_SECTION_ID, d1
	bls.w valid
	cmpi.l #source.LINKLIB_FIRST_TARGET+1, d1
	blo.w bad
	cmpi.l #source.LINKLIB_TARGET_LIMIT, d1
	bhi.w bad
valid
	moveq #STATUS_CLEAR, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movea.l (sp)+, a3
	tst.l d0
	rts
	.bend  ; baseSection
; D1=one-based canonical section,A2=Context. Return its placed origin in D1.
; Optional absent geometry means zero origin. D0/CCR=status; others preserved.
sectionBase	.block
	move.l a3, -(sp)
	tst.l d1
	beq.w bad
	cmpi.l #values.MAX_SECTION_ID, d1
	bls.w placed
	cmpi.l #source.LINKLIB_FIRST_TARGET+1, d1
	blo.w bad
	cmpi.l #source.LINKLIB_TARGET_LIMIT, d1
	bhi.w bad
	bra.w unplaced
placed
	movea.l pkg.Context.SectionBases(a2), a3
	move.l a3, d0
	beq.w unplaced
	subq.l #1, d1
	lsl.l #2, d1
	move.l 0(a3, d1.l), d1
	bra.w good
unplaced
	moveq #0, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movea.l (sp)+, a3
	tst.l d0
	rts
	.bend  ; sectionBase
	.priv
; Canonical typed wrappers derive relocation solely from shared ExprVM execution.
; A0/A1=bounded wrapper/end,A2=Context. D0/CCR=status,D1=affine identity.
; A0 advances on success; all remaining registers are preserved.
typedTarget	.block
	movem.l d2-d7/a1-a6, -(sp)
	jsr expr.evaluate
	tst.l d0
	bne.w bad
	tst.l d2
	beq.w resolved
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	bra.w absolute
resolved
	move.l pkg.Context.Provenance(a2), d1
	beq.w absolute
	cmpi.l #values.MAX_SECTION_ID, d1
	bls.w section
	cmpi.l #source.LINKLIB_FIRST_TARGET+1, d1
	blo.w bad
	cmpi.l #source.LINKLIB_TARGET_LIMIT, d1
	bhi.w bad
section
	addi.l #SECTION_ID_BASE, d1
	moveq #STATUS_SECTION, d0
	bra.w done
absolute
	move.l #NO_BASE, d1
	moveq #STATUS_CLEAR, d0
	bra.w done
bad
	move.l #NO_BASE, d1
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
	.bend  ; typedTarget

scanExpression	.block
	movem.l d2-d7/a1-a6, -(sp)
	moveq #0, d6
	move.l a1, d1
	sub.l a0, d1
	bcs.w bad
	cmpi.l #3, d1
	blo.w bad
	cmpi.b #WRAPPER, (a0)+
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
	beq.w bad
	movea.l a0, a4
	adda.l d1, a4
	cmpa.l a1, a4
	bhi.w bad
	moveq #STATUS_CLEAR, d5
next
	cmpa.l a4, a0
	bhs.w bad
	moveq #0, d1
	move.b (a0)+, d1
	cmpi.b #runtime.EXPRVM_OPCODE_END, d1
	beq.w end
	cmpi.b #runtime.COMPACT_I8, d1
	beq.w byte
	cmpi.b #runtime.COMPACT_I16, d1
	beq.w word
	cmpi.b #runtime.COMPACT_I32, d1
	beq.w long
	cmpi.b #runtime.COMPACT_U32, d1
	beq.w long
	cmpi.b #runtime.COMPACT_I64, d1
	beq.w pair
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, d1
	beq.w current
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, d1
	beq.w symbol
	cmpi.b #runtime.COMPACT_NEGATE, d1
	beq.w next
	cmpi.b #runtime.COMPACT_ADD, d1
	beq.w next
	cmpi.b #runtime.COMPACT_SUBTRACT, d1
	beq.w next
	cmpi.b #runtime.COMPACT_MULTIPLY, d1
	beq.w next
	cmpi.b #runtime.SELECT, d1
	beq.w next
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_UNARY, d1
	beq.w byte
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_BINARY, d1
	beq.w byte
	bra.w bad
current
	cmpi.w #SCAN_IMPORTS, d7
	beq.w next
	moveq #STATUS_SECTION, d5
	bsr.w countReference
	bra.w next
symbol
	moveq #2, d1
	bsr.w available
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
	moveq #0, d2
	move.b (a0)+, d2
	lsl.w #8, d2
	or.w d2, d1
	bsr.w sectionId
	bne.w bad
	bra.w next
byte
	moveq #1, d1
	bra.w skip
word
	moveq #2, d1
	bra.w skip
long
	moveq #4, d1
	bra.w skip
pair
	moveq #8, d1
skip
	bsr.w available
	bne.w bad
	adda.l d1, a0
	bra.w next
end
	cmpa.l a4, a0
	bne.w bad
	move.l d5, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	move.w d6, d1
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
	.bend  ; scanExpression
	.pub

; A0=prepared operand tokens, A1=end, A2=Context. Conservatively require proof
; for every nonabsolute target, including an alias with missing section provenance.
; The same statuses as targets are returned; D1.W is target count, capped at two.
; A0 advances to the end. Other registers are preserved.
tokens	.block
	move.l d2, -(sp)
	bsr.w operandBase
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; tokens

; As tokens, additionally return D2=the affine base for a single
; surviving symbolic operand. Never infer identity from encoded bytes.
operandBase	.block
	movem.l d3-d7/a1-a6, -(sp)
	move.l #NO_BASE, -(sp)
	moveq #0, d3
	bra.w tokenScan
	.bend  ; operandBase

; Strict placement proof over prepared operands; same ABI as tokens. Wrapped
; expressions retain every address observation instead of affine cancellation.
geometryTokens	.block
	movem.l d2-d7/a1-a6, -(sp)
	moveq #1, d3
	bra.w tokenScan
	.bend  ; geometryTokens
	.priv
; D3 selects relocation or geometry judgment; public entries own saved frame.
tokenScan	.block
	moveq #1, d7
	movea.l a1, a4
	moveq #STATUS_CLEAR, d5
	moveq #0, d6
next
	cmpa.l a1, a0
	beq.w clear
	bhi.w bad
	moveq #0, d1
	move.b (a0)+, d1
	cmpi.b #products.BINARY_TAG, d1
	beq.w product
	cmpi.b #WRAPPER, d1
	beq.w wrapped
	cmpi.b #expr.VALUE_TAG, d1
	beq.w wrapped
	cmpi.b #1, d1
	bls.w name
	cmpi.b #2, d1
	beq.w number
	cmpi.b #source.TOKEN_WIDE_NUMBER, d1
	beq.w wideNumber
	cmpi.b #source.TOKEN_NAME_FACTS, d1
	beq.w nameFacts
	cmpi.b #source.TOKEN_BINARY_BYTES, d1
	beq.w binary
	cmpi.b #3, d1
	beq.w string
	cmpi.b #4, d1
	blo.w bad
	cmpi.b #40, d1
	bhi.w bad
	bra.w next
product
	; Validate both leaves within the declared product. Resume at the
	; left leaf so the ordinary scan visits both operands, including
	; references in a scale expression. Never skip a relocatable factor.
	cmpa.l a1, a0
	bhs.w bad
	moveq #0, d1
	move.b (a0), d1
	lea 1(a0, d1.l), a5
	cmpa.l a1, a5
	bhi.w bad
	subq.l #1, a0
	move.l a1, -(sp)
	movea.l a5, a1
	jsr products.split
	movea.l (sp)+, a1
	bne.w bad
	bra.w next
nameFacts
	subq.l #1, a0
	movem.l d1-d2, -(sp)
	jsr payloads.nameFacts
	movem.l (sp)+, d1-d2
	bne.w bad
	bra.w next

wrapped
	subq.l #1, a0
	tst.l d3
	beq.w relocation
	bsr.w geometryExpression
	bra.w classified
relocation
	; Cancelled same-section bases need no instruction relocation. Keep the
	; conservative scan for surviving bases and positional/unsupported forms;
	; the package projection still owns their fixup proof or rejection.
	move.l a0, -(sp)
	jsr affineTarget
	tst.l d0
	bne.w wrappedReferences
	addq.l #4, sp
	bra.w next
wrappedReferences
	movea.l (sp)+, a0
	cmpi.l #STATUS_SECTION, d0
	bne.w countWrapped
	move.l d1, (sp)
countWrapped
	jsr targets
classified
	cmpi.l #STATUS_BAD, d0
	beq.w bad
	tst.l d0
	beq.w next
	moveq #STATUS_SECTION, d5
	add.w d1, d6
	cmpi.w #2, d6
	bls.w next
	moveq #2, d6
	bra.w next
name
	moveq #3, d1
	bsr.w available
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
	lsl.w #8, d1  ; packed source IDs are big-endian; expression IDs are little-endian
	moveq #0, d2
	move.b (a0)+, d2
	or.w d2, d1
	tst.b (a0)+  ; qualifier is not part of the numeric ID
	; Package names are reserved operand syntax, not source scalar targets.
	movea.l pkg.Context.Package(a2), a3
	cmp.w pkg.Header.NameCount(a3), d1
	blo.w next
	move.w d6, d2
	bsr.w sectionId
	bne.w bad
	tst.l d3
	bne.w next
	cmp.w d6, d2
	beq.w next
	move.l d1, (sp)
	bra.w next
number
	moveq #source.NUMBER_BYTES-1, d1
	bra.w skipToken
wideNumber
	moveq #source.WIDE_NUMBER_BYTES-1, d1
	bra.w skipToken
binary
	subq.l #1, a0
	jsr payloads.binary
	bne.w bad
	adda.l d2, a0
	bra.w next

string
	moveq #1, d1
	bsr.w available
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
skipToken
	bsr.w available
	bne.w bad
	adda.l d1, a0
	bra.w next
clear
	move.l d5, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	move.w d6, d1
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
	.bend  ; tokenScan

; D1=bytes needed at A0. Uses the current bounded end in A4 for expression
; and A1 for tokens; callers set A4 to their own end before entry.
available	.block
	move.l a4, d0
	sub.l a0, d0
	bcs.w bad
	cmp.l d1, d0
	blo.w bad
	moveq #STATUS_CLEAR, d0
	rts
bad
	moveq #STATUS_BAD, d0
	rts
	.bend  ; available

; D1=numeric symbol ID, A2=Context, D5=accumulated reference status.
sectionId	.block
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	cmpi.w #SCAN_IMPORTS, d7
	beq.w section
	tst.w d7
	beq.w section
	movea.l pkg.Context.Defined(a2), a3
	move.l a3, d0
	beq.w bad
	moveq #0, d0
	move.b 0(a3, d1.l), d0
	beq.w found  ; an unresolved symbol may become a layout label
	cmpi.b #dependencies.ABSOLUTE, d0
	beq.w clear
	cmpi.b #mutable.DEFINED, d0
	beq.w clear
	cmpi.b #mutable.SNAPSHOT_ABSOLUTE, d0
	beq.w clear
	bra.w found
section
	movea.l pkg.Context.SectionIds(a2), a3
	move.l a3, d0
	beq.w bad
	cmpi.w #SCAN_IMPORTS, d7
	bne.w anySection
	cmpi.b #source.LINKLIB_FIRST_TARGET+1, 0(a3, d1.l)
	blo.w clear
	bra.w found
anySection
	tst.b 0(a3, d1.l)
	beq.w clear
found
	moveq #STATUS_SECTION, d5
	bsr.w countReference
clear
	moveq #STATUS_CLEAR, d0
	rts
bad
	moveq #STATUS_BAD, d0
	rts
	.bend  ; sectionId

; Saturate the reference count: callers only need zero, one, or many.
countReference	.block
	cmpi.w #2, d6
	bhs.w done
	addq.w #1, d6
done
	rts
	.bend  ; countReference
	.endsection
	.endmodule
