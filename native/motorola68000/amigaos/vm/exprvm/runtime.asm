; Native ExprVM bytecode runtime for AmigaOS.
;
; Owns shared ExprVM opcode contracts, signed arithmetic and string services.
; values_runtime owns the sole bytecode execution loop.
; @opforge-owner: opforge.vm.exprvm.runtime

	.module opforge.vm.exprvm.runtime
	.cpu 68020
	.use opforge.vm.exprvm.i64_math as i64_math
	.pub

EXPRVM_OPCODE_END            = $00
EXPRVM_OPCODE_PUSH_LITERAL   = $10
EXPRVM_OPCODE_PUSH_CURRENT_ADDR = $11
EXPRVM_OPCODE_PUSH_SYMBOL    = $12
EXPRVM_OPCODE_PUSH_STRING_LITERAL = $13
EXPRVM_OPCODE_APPLY_UNARY    = $20
EXPRVM_OPCODE_APPLY_BINARY   = $21
SELECT = $22
EXPRVM_OPCODE_BUILD_LIST = $51
EXPRVM_OPCODE_BUILD_RANGE = $52
EXPRVM_OPCODE_BUILD_STRUCT = $53
EXPRVM_OPCODE_GET_MEMBER = $60
EXPRVM_OPCODE_INDEX_VALUE = $61
EXPRVM_OPCODE_CALL_BUILTIN = $62
EXPRVM_OPCODE_REQUIRE_SCALAR = $70
EXPRVM_UNARY_PLUS               = 0
EXPRVM_UNARY_MINUS              = 1
EXPRVM_UNARY_BIT_NOT            = 2
EXPRVM_UNARY_LOGIC_NOT          = 3
EXPRVM_UNARY_HIGH               = 4
EXPRVM_UNARY_LOW                = 5
EXPRVM_BINARY_POWER             = 3
EXPRVM_BINARY_ADD               = 6
EXPRVM_BINARY_SUBTRACT          = 7
EXPRVM_BINARY_LOGIC_OR          = 8
EXPRVM_TERNARY_SELECT           = 9
EXPRVM_BINARY_MULTIPLY          = 10
EXPRVM_BINARY_DIVIDE            = 11
EXPRVM_BINARY_MOD               = 12
EXPRVM_BINARY_SHIFT_LEFT        = 13
EXPRVM_BINARY_SHIFT_RIGHT       = 14
EXPRVM_BINARY_EQ                = 15
EXPRVM_BINARY_NE                = 16
EXPRVM_BINARY_GE                = 17
EXPRVM_BINARY_GT                = 18
EXPRVM_BINARY_LE                = 19
EXPRVM_BINARY_LT                = 20
EXPRVM_BINARY_BIT_AND           = 21
EXPRVM_BINARY_BIT_OR            = 22
EXPRVM_BINARY_BIT_XOR           = 23
EXPRVM_BINARY_LOGIC_AND         = 24
EXPRVM_BINARY_LOGIC_XOR         = 25
; Canonical typed ExprVM operand IDs; compact execution keeps its native IDs.
CAN_BINARY_MULTIPLY = 0
CAN_BINARY_DIVIDE = 1
CAN_BINARY_MOD = 2
CAN_BINARY_POWER = 3
CAN_BINARY_SHIFT_LEFT = 4
CAN_BINARY_SHIFT_RIGHT = 5
CAN_BINARY_ADD = 6
CAN_BINARY_SUBTRACT = 7
CAN_BINARY_EQ = 8
CAN_BINARY_NE = 9
CAN_BINARY_GE = 10
CAN_BINARY_GT = 11
CAN_BINARY_LE = 12
CAN_BINARY_LT = 13
CAN_BINARY_BIT_AND = 14
CAN_BINARY_BIT_OR = 15
CAN_BINARY_BIT_XOR = 16
CAN_BINARY_LOGIC_AND = 17
CAN_BINARY_LOGIC_OR = 18
CAN_BINARY_LOGIC_XOR = 19
CAN_BINARY_COUNT = 20
EXPRVM_STACK_CAPACITY           = 8
; Latest prepared-expression format. Payloads are little-endian;
; literal widths and unsigned u32 magnitudes are explicit. Arithmetic uses one-byte operators;
; other operators retain canonical APPLY plus the one-byte operator ID.
COMPACT_I8 = $13
COMPACT_I16 = $14
COMPACT_I32 = $15
COMPACT_U32 = $16
COMPACT_I64 = $17
Value	.struct
Low	.long ?
High	.long ?
	.endstruct
VALUE_BYTES = Value.High+4
COMPACT_NEGATE = $30
COMPACT_ADD = $31
COMPACT_SUBTRACT = $32
COMPACT_MULTIPLY = $33

	.section code, kind=code
	.pub

; A0=callback,A1=user context, or A0=zero to clear. D0/CCR=0;
; others preserved. Callback A0/D1=decoded bytes/length,A1=context returns
; D0=status,D1=scalar. Providers may clobber other registers.
configureStringProvider	.block
	move.l a0, StringCallback
	move.l a1, StringContext
	moveq #0, d0
	rts
	.bend  ; configureStringProvider

; Invoke the configured session provider. A0/D1=decoded bytes/length.
; D0=status,D1=scalar; all other registers preserved; CCR reflects D0.
evaluateString	.block
	movem.l d2-d7/a0-a6, -(sp)
	move.l StringCallback, d0
	beq.w absent
	movea.l d0, a2
	movea.l StringContext, a1
	jsr (a2)
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; evaluateString

; Apply the scalar VM's unary operator directly, without a synthetic program.
; D6=operator, D2:D3=value -> D0/CCR=0 success/1 invalid, D2:D3=result.
; Other registers preserved. Does not access VM execution state.
applyUnary64	.block
	.priv
	cmpi.b #EXPRVM_UNARY_PLUS, d6
	beq.w good
	cmpi.b #EXPRVM_UNARY_MINUS, d6
	beq.w applyUnaryMinus
	cmpi.b #EXPRVM_UNARY_BIT_NOT, d6
	beq.w applyUnaryBitNot
	cmpi.b #EXPRVM_UNARY_LOGIC_NOT, d6
	beq.w applyUnaryLogicNot
	cmpi.b #EXPRVM_UNARY_HIGH, d6
	beq.w applyUnaryHigh
	cmpi.b #EXPRVM_UNARY_LOW, d6
	beq.w applyUnaryLow
	bra.w bad
applyUnaryMinus
	cmpi.l #$80000000, d2
	bne.s negate
	tst.l d3
	beq.w bad
negate
	neg.l d3
	negx.l d2
	bra.w good
applyUnaryBitNot
	not.l d2
	not.l d3
	bra.w good
applyUnaryLogicNot
	move.l d2, d0
	or.l d3, d0
	seq d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyUnaryHigh
	lsr.l #8, d3
applyUnaryLow
	andi.l #$ff, d3
	moveq #0, d2
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; applyUnary64
	.pub

; Apply the scalar VM's binary operator directly. D6=operator, D2:D3=left,
; D0:D1=right -> D0/CCR=0 success/1 invalid, D2:D3=result.
; Clobbers D1/D6; other registers preserved. No VM execution state.
applyBinary64	.block
	.priv
	cmpi.b #EXPRVM_BINARY_ADD, d6
	beq.w applyBinaryAdd
	cmpi.b #EXPRVM_BINARY_SUBTRACT, d6
	beq.w applyBinarySubtract
	cmpi.b #EXPRVM_BINARY_LOGIC_OR, d6
	beq.w applyBinaryLogicOr
	cmpi.b #EXPRVM_BINARY_POWER, d6
	beq.w applyBinaryPower
	cmpi.b #EXPRVM_BINARY_MULTIPLY, d6
	beq.w applyBinaryMultiply
	cmpi.b #EXPRVM_BINARY_DIVIDE, d6
	beq.w applyBinaryDivide
	cmpi.b #EXPRVM_BINARY_MOD, d6
	beq.w applyBinaryMod
	cmpi.b #EXPRVM_BINARY_SHIFT_LEFT, d6
	beq.w applyBinaryShiftLeft
	cmpi.b #EXPRVM_BINARY_SHIFT_RIGHT, d6
	beq.w applyBinaryShiftRight
	cmpi.b #EXPRVM_BINARY_EQ, d6
	beq.w applyBinaryEq
	cmpi.b #EXPRVM_BINARY_NE, d6
	beq.w applyBinaryNe
	cmpi.b #EXPRVM_BINARY_GE, d6
	beq.w applyBinaryGe
	cmpi.b #EXPRVM_BINARY_GT, d6
	beq.w applyBinaryGt
	cmpi.b #EXPRVM_BINARY_LE, d6
	beq.w applyBinaryLe
	cmpi.b #EXPRVM_BINARY_LT, d6
	beq.w applyBinaryLt
	cmpi.b #EXPRVM_BINARY_BIT_AND, d6
	beq.w applyBinaryBitAnd
	cmpi.b #EXPRVM_BINARY_BIT_OR, d6
	beq.w applyBinaryBitOr
	cmpi.b #EXPRVM_BINARY_BIT_XOR, d6
	beq.w applyBinaryBitXor
	cmpi.b #EXPRVM_BINARY_LOGIC_AND, d6
	beq.w applyBinaryLogicAnd
	cmpi.b #EXPRVM_BINARY_LOGIC_XOR, d6
	beq.w applyBinaryLogicXor
	bra.w bad
applyBinaryAdd
	add.l d1, d3
	addx.l d0, d2
	bra.w good
applyBinarySubtract
	sub.l d1, d3
	subx.l d0, d2
	bra.w good
applyBinaryMultiply
	jsr i64_math.multiplyV1
	bra.w good
applyBinaryPower
	jsr i64_math.powerV1
	bne.w bad
	bra.w good
applyBinaryDivide
	moveq #0, d6
	bra.s divideOrMod
applyBinaryMod
	moveq #1, d6
divideOrMod
	jsr i64_math.divideModuloV1
	bne.w bad
	bra.w good
applyBinaryShiftLeft
	andi.l #31, d1
	beq.w good
	moveq #32, d6
	sub.l d1, d6
	move.l d3, d0
	lsr.l d6, d0
	lsl.l d1, d2
	or.l d0, d2
	lsl.l d1, d3
	bra.w good
applyBinaryShiftRight
	andi.l #31, d1
	beq.w good
	moveq #32, d6
	sub.l d1, d6
	move.l d2, d0
	lsl.l d6, d0
	lsr.l d1, d3
	or.l d0, d3
	lsr.l d1, d2
	bra.w good
applyBinaryEq
	bsr.w compareI64
	seq d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryNe
	bsr.w compareI64
	sne d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryGe
	bsr.w compareI64
	sge d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryGt
	bsr.w compareI64
	sgt d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryLe
	bsr.w compareI64
	sle d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryLt
	bsr.w compareI64
	slt d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryBitAnd
	and.l d0, d2
	and.l d1, d3
	bra.w good
applyBinaryBitOr
	or.l d0, d2
	or.l d1, d3
	bra.w good
applyBinaryBitXor
	eor.l d0, d2
	eor.l d1, d3
	bra.w good
applyBinaryLogicOr
	or.l d0, d2
	or.l d1, d3
	or.l d2, d3
	sne d3
	andi.l #1, d3
	moveq #0, d2
	bra.w good
applyBinaryLogicAnd
	or.l d2, d3
	beq.s binaryFalse
	or.l d0, d1
	beq.s binaryFalse
	moveq #1, d3
	moveq #0, d2
	bra.w good
binaryFalse
	moveq #0, d3
	moveq #0, d2
	bra.w good
applyBinaryLogicXor
	or.l d2, d3
	sne d3
	andi.l #1, d3
	or.l d0, d1
	sne d1
	andi.l #1, d1
	eor.l d1, d3
	moveq #0, d2
	bra.w good
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; applyBinary64
	.pub

; Compare signed i64 left D2:D3 with right D0:D1.
; Outputs: D0=-1/0/1 for less/equal/greater. Clobbers: D0/CCR.
; CCR: reflects the signed ordering in D0; all other input registers unchanged.
compareI64	.block
	cmp.l d0, d2
	blt.s less
	bgt.s greater
	cmp.l d1, d3
	blo.s less
	bhi.s greater
	moveq #0, d0
	rts
less
	moveq #-1, d0
	rts
greater
	moveq #1, d0
	rts
	.bend  ; compareI64

	.priv

	.endsection

	.section bss, kind=bss
StringCallback	.res long, 1
StringContext	.res long, 1

	.endsection
	.endmodule
