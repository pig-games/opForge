; @opforge-owner: opforge.assembler.layout.encoding
; A4=projection, A2=package context. D0/CCR=status, D3=unsigned index.
; Both use the normal register lookup and clobber D1/D2/A0/A1/A6.
projectionBoundedRegister	.block
	tst.w package.BoundedRegisterProjection.Reserved(a4)
	bne.w bad
	bsr.w projectionRegister
	bne.w bad
	cmp.w package.BoundedRegisterProjection.Minimum(a4), d3
	blo.w bad
	cmp.w package.BoundedRegisterProjection.Maximum(a4), d3
	bhi.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionBoundedRegister

; Nonzero alignment selects a consecutive pair starting at argument zero.
; $ff selects distinct physical indices in the same register class.
; Check the full indices before selecting the requested bits of the first.
projectionCallIndex	.block
	cmpi.b #16, package.CallIndexProjection.Shift(a4)
	bhs.w bad
	cmpi.b #package.CALL_INDEX_DISTINCT_CHOICE, package.CallIndexProjection.Alignment(a4)
	bne.w valid
	tst.b package.CallIndexProjection.Shift(a4)
	bne.w bad
	cmpi.w #$ffff, package.CallIndexProjection.Mask(a4)
	beq.w bad
	move.w package.Projection.Class(a4), d0
	cmpi.w #$ffff, d0
	beq.w bad
	cmp.w package.CallIndexProjection.Mask(a4), d0
	beq.w bad
valid
	bsr.w operandSpan
	bne.w bad
	moveq #0, d1
	tst.b package.CallIndexProjection.Alignment(a4)
	bne.w pair
	move.w package.CallIndexProjection.Selector(a4), d1
	cmpi.w #1, d1
	bhi.w bad
	bra.w select
pair
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #6, d0
	blo.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a0)
	bne.w bad
	move.w package.CallIndexProjection.Selector(a4), d0
	cmp.w 2(a0), d0
	bne.w bad
select
	jsr tuples.callArgument
	bne.w bad
	tst.b package.CallIndexProjection.Alignment(a4)
	beq.w lookup
	cmpi.l #2, d3
	bne.w bad
lookup
	bsr.w register
	bne.w bad
	moveq #0, d1
	move.b package.CallIndexProjection.Alignment(a4), d1
	beq.w transform
	cmpi.b #package.CALL_INDEX_DISTINCT, d1
	beq.w secondArgument
	cmpi.b #package.CALL_INDEX_DISTINCT_CHOICE, d1
	beq.w secondArgument
	move.l d1, d0
	subq.l #1, d1
	and.l d1, d0
	bne.w bad
	and.l d3, d1
	bne.w bad
secondArgument
	move.l d3, -(sp)
	bsr.w operandSpan
	bne.w restore
	moveq #1, d1
	jsr tuples.callArgument
	bne.w restore
	bsr.w register
	bne.w restore
	cmpi.b #package.CALL_INDEX_DISTINCT, package.CallIndexProjection.Alignment(a4)
	beq.w distinct
	cmpi.b #package.CALL_INDEX_DISTINCT_CHOICE, package.CallIndexProjection.Alignment(a4)
	beq.w distinct
	subq.l #1, d3
	cmp.l (sp), d3
	sne d0
	bra.w restore
distinct
	cmp.l (sp), d3
	seq d0
restore
	move.l (sp)+, d3
	tst.l d0
	bne.w bad
transform
	cmpi.b #package.CALL_INDEX_DISTINCT_CHOICE, package.CallIndexProjection.Alignment(a4)
	beq.w success
	moveq #0, d1
	move.b package.CallIndexProjection.Shift(a4), d1
	lsr.l d1, d3
	and.w package.CallIndexProjection.Mask(a4), d3
success
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionCallIndex
