; Bounded tuple views over prepared numeric tokens; no target semantics.
; @opforge-owner: opforge.assembler.prepare.tuples
	.module opforge.assembler.prepare.tuples
	.cpu 68020
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.prepare.products as products
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.shapes as shapes
	.use opforge.assembler.source.records as source
	.use opforge.vm.prvm.abi as abi
	.priv
STATUS_OK = nested.STATUS_OK
STATUS_MALFORMED = nested.STATUS_MALFORMED
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0/A1=complete prepared operand, D0=expected arity (2/3, or 0 for either), D1=item index.
; D0/CCR=status, A0/A1=selected item, D3=actual arity on success.
; Failure retains A0/A1 and clears D3. Other registers preserved.
; Scalar payloads are opaque length-delimited leaves.
; Accept (item,item) and scalar(item[,item]) without changing their arity.
select	.block
	movem.l d1-d2/d4-d5/a2/a4-a5, -(sp)
	movea.l a0, a2  ; restore the original cursor on any failure
	move.l d1, d5
	moveq #0, d4
	move.l d0, d2
	beq.w expectedReady
	cmpi.l #2, d2
	blo.w bad
	cmpi.l #3, d2
	bhi.w bad
expectedReady
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	beq.w opening
	; Only a complete scalar capsule can precede the opening token.
	jsr expression.capsuleSpan
	bne.w bad
	bsr.w retain
	moveq #1, d4
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	bne.w bad
opening
	addq.l #1, a0
next
	; Names and products have their own bounded framing. A scalar is
	; decoded once, even when it supplies the displacement prefix.
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #2, d0
	blo.w bad
	moveq #abi.PRVM_PACKED_NAME_BYTES, d1
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bls.w length
	cmpi.b #products.BINARY_TAG, (a0)
	beq.w product
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	beq.w grouped
	cmpi.b #nested.RAW_PLACEHOLDER, (a0)
	beq.w placeholder
	jsr expression.capsuleSpan
	bne.w bad
	bra.w leaf
placeholder
	; Omitted items occupy one prepared token, only in three-slot tuples.
	cmpi.l #2, d2
	beq.w bad
	moveq #3, d2
	moveq #1, d1
	bra.w leaf
product
	moveq #0, d1
	move.b 1(a0), d1
	beq.w bad
	addq.l #2, d1
length
	cmp.l d1, d0
	blo.w bad
leaf
	bsr.w retain
	bra.w delimiter
grouped
	bsr.w groupedLeaf
	bne.w bad
delimiter
	addq.l #1, d4
	cmpa.l a1, a0
	bhs.w bad
	move.b (a0)+, d0
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d0
	beq.w finish
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, d0
	bne.w bad
	cmpi.l #3, d4  ; no fourth item, including a displacement prefix
	bhs.w bad
	bra.w next
finish
	cmpa.l a1, a0
	bne.w bad
	cmpi.l #2, d4
	blo.w bad
	tst.l d2
	beq.w arityReady
	cmp.l d2, d4
	bne.w bad
arityReady
	cmp.l d4, d5
	bhs.w bad
	movea.l a4, a0
	movea.l a5, a1
	move.l d4, d3
	moveq #STATUS_OK, d0
	bra.w done
bad
	movea.l a2, a0
	moveq #0, d3
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d1-d2/d4-d5/a2/a4-a5
	tst.l d0
	rts
	.bend  ; select

; A0/A1=complete numeric call, D1=argument ordinal. Select a bounded syntax child
; without interpreting the callee name. D0/CCR=status, A0/A1=leaf,D3=arity.
; Other registers preserved. Canonical call projections require an existing
; argument, not a particular callee spelling or exact argument count.
callArgument	.block
	jmp nested.rawCall
	.bend  ; callArgument

; A0/A1=complete numeric call,D1=argument ordinal. Select an indirect
; register child (name); success A0/A1=bare unqualified name,D3=call arity.
; D0/CCR=status; other registers preserved. Package owns register classes.
callWrappedRegister	.block
	bsr.w callArgument
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #abi.PRVM_PACKED_NAME_BYTES+2, d0
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, 1(a0)
	bhi.w bad
	tst.b 1+abi.PackedName.Qualifier(a0)
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, 1+abi.PRVM_PACKED_NAME_BYTES(a0)
	bne.w bad
	addq.l #1, a0
	subq.l #1, a1
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; callWrappedRegister

; A0/A1=complete prepared operand. D0/CCR=status, D3=arity (2/3).
; Other registers preserved; selected item bounds are not exposed.
count	.block
	movem.l d1/a0-a1, -(sp)
	moveq #0, d0
	moveq #0, d1
	bsr.w select
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; count
	.priv

; A0=leaf, D1=validated bytes, D4=ordinal, D5=requested ordinal.
; A0 advances to the next token. Keep the requested span in A4/A5.
retain	.block
	cmp.l d5, d4
	bne.w advance
	movea.l a0, a4
	lea 0(a0, d1.l), a5
advance
	adda.l d1, a0
	rts
	.bend  ; retain

; A0/A1=remaining sequence, D4/D5 as above. D0/CCR=status.
; Keep a complete member intact for the package's field check. A plain
; grouped scalar still exposes only its validated inner capsule.
groupedLeaf	.block
	movem.l a1/a6, -(sp)
	jsr nested.rawSpan
	bne.w done
	movea.l a6, a1
	jsr shapes.memberKind
	beq.w capsule
	cmpi.l #shapes.MEMBER_PACKAGE, d0
	beq.w selected
	; A later exact declaration won. Select the proven inner capsule
	; and retain the original outer span in A6 for advancing the cursor.
	addq.l #1, a0
	suba.w #source.TUPLE_SUFFIX_BYTES, a1
	bra.w selected
capsule
	jsr nested.capsuleView
	bne.w done
selected
	cmp.l d5, d4
	bne.w ready
	movea.l a0, a4
	movea.l a1, a5
ready
	movea.l a6, a0
	moveq #STATUS_OK, d0
done
	movem.l (sp)+, a1/a6
	tst.l d0
	rts
	.bend  ; groupedLeaf
	.endsection
	.endmodule
