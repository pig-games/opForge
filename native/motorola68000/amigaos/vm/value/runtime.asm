; Stateless execution of package-owned VALUE_VM programs.
; @opforge-owner: opforge.vm.value.runtime

	.module opforge.vm.value.runtime
	.cpu 68020
	.include "../../debug/telemetry_macros.i"

	.priv
TRUNCATE_LOW_BITS = $09
EXTRACT_BITS = $0a
REQUIRE_ALIGNMENT = $0b
SCALAR_BITS = 32
; D6.b tracks a loaded value. This extra bit distinguishes u32 magnitudes
; above INT32_MAX from negative signed cells with the same low bits.
MAGNITUDE_BIT = 8
EXTRACT_OPERAND_BYTES = 2
ALIGNMENT_OPERAND_BYTES = 1
MAX_TRUNCATION_BITS = 31

	.section code, kind=code
	.pub
; Execute the compiled VALUE_VM v1 contract over signed-32 scalar transport.
; Inputs: A1/D1=program bytes, A2/D2=bounded signed-32 input cells.
; Outputs: D0 = 0 success, 1 malformed, or 2 constraint violation; D3 = value.
; On constraint failure D4 is zero for range and one for alignment.
; Clobbers D1-D2/D4-D7/A0; preserves A1-A6. CCR reflects D0.
execute	.block
	moveq #0, d6
	bra.w executeCells
	.bend  ; execute

; Same ABI as execute. The caller has proved input zero is an unsigned
; 32-bit magnitude. Literal and contextual inputs retain their signed domain.
executeUnsigned	.block
	move.l #1<<MAGNITUDE_BIT, d6
	bra.w executeCells
	.bend  ; executeUnsigned

	.priv
executeCells	.block
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_VALUE
	move.l a3, -(sp)
	cmpi.l #255, d2
	bhi.w fail
	movea.l d2, a3
	movea.l a1, a0
	move.w d1, d7
loop
	tst.w d7
	beq.w fail
	moveq #0, d0
	move.b (a0)+, d0
	subq.w #1, d7
	cmpi.b #$FF, d0
	beq.w end
	cmpi.b #$01, d0
	beq.s pushLiteral
	cmpi.b #$02, d0
	beq.s pushInput
	cmpi.b #$03, d0
	beq.w normalize
	cmpi.b #$04, d0
	beq.w requireSignedBits
	cmpi.b #$05, d0
	beq.w requireUnsignedBits
	cmpi.b #$06, d0
	beq.w requireRange
	cmpi.b #$07, d0
	beq.w encodeUpperBoundAsZero
	cmpi.b #$08, d0
	beq.w subtractWrappedField
	cmpi.b #TRUNCATE_LOW_BITS, d0
	beq.w truncateLowBits
	cmpi.b #EXTRACT_BITS, d0
	beq.w extractBits
	cmpi.b #REQUIRE_ALIGNMENT, d0
	beq.w requireAlignment
	bra.w fail

pushLiteral
	tst.b d6
	bne.w fail
	cmpi.w #8, d7
	bcs.w fail
	bsr.w readI64Le
	subi.w #8, d7
	moveq #0, d2
	tst.l d1
	bpl.w valueLiteralHighReady
	moveq #-1, d2
valueLiteralHighReady
	cmp.l d2, d0
	bne.w fail
	move.l d1, d3
	moveq #1, d6
	bra.w loop

pushInput
	tst.b d6
	bne.w fail
	bsr.w readInput
	bne.w fail
	move.l d4, d3
	bpl.w signedCell
	tst.b -1(a0)  ; ordinal consumed by readInput
	bne.w signedCell
	move.b #1, d6
	bra.w loop
signedCell
	moveq #1, d6
	bra.w loop
normalize
	tst.b d6
	beq.w fail
	tst.w d7
	beq.w fail
	moveq #0, d2
	move.b (a0)+, d2
	subq.w #1, d7
	tst.b d2
	beq.w fail
	cmpi.b #64, d2
	bhi.w fail
	cmpi.b #SCALAR_BITS, d2
	bhi.w loop
	blo.w normalizeNarrow
	moveq #1, d6  ; two's-complement normalization consumes the magnitude
	bra.w loop
normalizeNarrow
	moveq #1, d4
	subq.b #1, d2
	lsl.l d2, d4
	move.l d4, d5
	subq.l #1, d5
	cmp.l d5, d3
	ble.w loop
	addq.b #1, d2
	add.l d4, d4
	cmpi.b #31, d2
	beq.s normalizeApply
	cmp.l d4, d3
	bge.w loop
normalizeApply
	sub.l d4, d3
	bra.w loop

requireSignedBits
	tst.b d6
	beq.w fail
	tst.w d7
	beq.w fail
	moveq #0, d2
	move.b (a0)+, d2
	subq.w #1, d7
	tst.b d2
	beq.w fail
	cmpi.b #64, d2
	bhi.w fail
	cmpi.b #SCALAR_BITS, d2
	bhi.w loop
	btst #MAGNITUDE_BIT, d6
	bne.w constraintFail
	cmpi.b #SCALAR_BITS, d2
	beq.w loop
	moveq #1, d4
	subq.b #1, d2
	lsl.l d2, d4
	move.l d4, d0
	neg.l d4
	subq.l #1, d0
	cmp.l d4, d3
	blt.w constraintFail
	cmp.l d0, d3
	bgt.w constraintFail
	bra.w loop

requireUnsignedBits
	tst.b d6
	beq.w fail
	tst.w d7
	beq.w fail
	moveq #0, d2
	move.b (a0)+, d2
	subq.w #1, d7
	tst.b d2
	beq.w fail
	cmpi.b #64, d2
	bhi.w fail
	tst.l d3
	bpl.w unsignedLow
	btst #MAGNITUDE_BIT, d6
	beq.w constraintFail
	cmpi.b #SCALAR_BITS, d2
	blo.w constraintFail
	bra.w loop
unsignedLow
	cmpi.b #31, d2
	bhs.w loop
	moveq #1, d4
	lsl.l d2, d4
	subq.l #1, d4
	cmp.l d4, d3
	bhi.w constraintFail
	bra.w loop

requireRange
	tst.b d6
	beq.w fail
	cmpi.w #16, d7
	bcs.w fail
	bsr.w readI64Le
	move.l d0, d4
	move.l d1, d5
	bsr.w readI64Le
	subi.w #16, d7
	; Reject a malformed minimum greater than the maximum, matching Rust's
	; inclusive-range program validation/execution contract.
	cmp.l d4, d0
	blt.w fail
	bgt.s rangeBoundsReady
	cmp.l d5, d1
	bcs.w fail

rangeBoundsReady
	; Restore the original high word for signed i64 bounds.
	moveq #0, d2
	btst #MAGNITUDE_BIT, d6
	bne.s rangeHighReady
	tst.l d3
	bpl.s rangeHighReady
	moveq #-1, d2

rangeHighReady
	cmp.l d4, d2
	blt.w constraintFail
	bgt.s rangeMinOk
	cmp.l d5, d3
	bcs.w constraintFail

rangeMinOk
	cmp.l d0, d2
	bgt.w constraintFail
	blt.w loop
	cmp.l d1, d3
	bhi.w constraintFail
	bra.w loop

encodeUpperBoundAsZero
	tst.b d6
	beq.w fail
	tst.w d7
	beq.w fail
	moveq #0, d2
	move.b (a0)+, d2
	subq.w #1, d7
	tst.b d2
	beq.w fail
	cmpi.b #62, d2
	bhi.w fail
	btst #MAGNITUDE_BIT, d6
	beq.w packedLow
	cmpi.b #31, d2
	bhi.w loop
	blo.w constraintFail
	cmpi.l #$80000000, d3
	bne.w constraintFail
	moveq #1, d6
	moveq #0, d3
	bra.w loop
packedLow
	tst.l d3
	ble.w constraintFail
	cmpi.b #31, d2
	bhs.w loop
	moveq #1, d4
	lsl.l d2, d4
	cmp.l d4, d3
	bhi.w constraintFail
	bne.w loop
	moveq #0, d3
	bra.w loop

truncateLowBits
	tst.b d6
	beq.w fail
	tst.w d7
	beq.w fail
	moveq #0, d5
	move.b (a0)+, d5
	beq.w fail
	subq.w #1, d7
	cmpi.w #MAX_TRUNCATION_BITS, d5
	bhi.w fail
	bra.w wrapValue

extractBits
	tst.b d6
	beq.w fail
	cmpi.w #EXTRACT_OPERAND_BYTES, d7
	blo.w fail
	moveq #0, d2
	move.b (a0)+, d2
	moveq #0, d5
	move.b (a0)+, d5
	beq.w fail
	subq.w #EXTRACT_OPERAND_BYTES, d7
	move.w d2, d4
	add.w d5, d4
	cmpi.w #SCALAR_BITS, d4
	bhi.w fail
	lsr.l d2, d3
	bra.w wrapValue

requireAlignment
	tst.b d6
	beq.w fail
	cmpi.w #ALIGNMENT_OPERAND_BYTES, d7
	blo.w fail
	moveq #0, d2
	move.b (a0)+, d2
	subq.w #ALIGNMENT_OPERAND_BYTES, d7
	cmpi.w #SCALAR_BITS, d2
	bhs.w fail
	moveq #1, d4
	lsl.l d2, d4
	subq.l #1, d4
	and.l d3, d4
	bne.w alignmentFail
	bra.w loop

subtractWrappedField
	tst.b d6
	beq.w fail
	cmpi.w #5, d7
	blo.w fail
	bsr.w readInput
	bne.w fail
	moveq #0, d0
	move.b (a0)+, d0  ; source bit
	moveq #0, d1
	move.b (a0)+, d1  ; field width
	beq.w fail
	moveq #0, d2
	move.b (a0)+, d2  ; destination bit
	moveq #0, d5
	move.b (a0)+, d5  ; wrapping width
	beq.w fail
	cmpi.w #31, d5
	bhi.w fail
	subq.w #4, d7
	add.w d0, d1
	cmpi.w #32, d1
	bhi.w fail
	sub.w d0, d1
	add.w d2, d1
	cmp.w d5, d1
	bhi.w fail
	sub.w d2, d1
	lsr.l d0, d4
	moveq #1, d0
	lsl.l d1, d0
	subq.l #1, d0
	and.l d0, d4
	lsl.l d2, d4
	sub.l d4, d3
wrapValue
	moveq #1, d6
	moveq #1, d0
	lsl.l d5, d0
	subq.l #1, d0
	and.l d0, d3
	bra.w loop

end
	tst.w d7
	bne.w fail
	tst.b d6
	beq.w fail
	moveq #0, d0
	bra.s return
constraintFail
	moveq #0, d4
	bra.s rejected
alignmentFail
	moveq #1, d4
rejected
	moveq #2, d0
	bra.s return
fail
	moveq #1, d0
return
	movea.l (sp)+, a3
	.TELEMETRY_SERVICE_LEAVE
	tst.l d0
	rts
	.bend  ; executeCells

; A0/D7=remaining program bytes,A2/A3=input cells/count.
; Consume one input ordinal and return its immutable scalar in D4.
readInput	.block
	tst.w d7
	beq.w fail
	moveq #0, d0
	move.b (a0)+, d0
	subq.w #1, d7
	move.l a3, d4
	cmp.l d4, d0
	bhs.w fail
	lsl.l #2, d0
	move.l 0(a2, d0.l), d4
	moveq #0, d0
	rts
fail
	moveq #1, d0
	rts
	.bend  ; readInput

; Read one package i64 stored little-endian.  The split result preserves all
; bits for signed high-word plus unsigned low-word comparisons on 68020.
; Inputs: A0 = eight-byte value. Outputs: D0 = high 32, D1 = low 32, A0 += 8.
; Clobbers: CCR.
readI64Le	.block
	move.l (a0)+, d1
	ror.w #8, d1
	swap d1
	ror.w #8, d1
	move.l (a0)+, d0
	ror.w #8, d0
	swap d0
	ror.w #8, d0
	rts
	.bend  ; readI64Le

	.endsection
	.endmodule
