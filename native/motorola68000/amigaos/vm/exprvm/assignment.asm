; Shared scalar compound-assignment arithmetic, matching asmline_eval.rs.
; @opforge-owner: opforge.vm.exprvm.assignment
	.module opforge.vm.exprvm.assignment
	.cpu 68020
	.use opforge.vm.exprvm.runtime as runtime
	.pub

ADD = 0
SUB = 1
MUL = 2
DIV = 3
MOD = 4
POWER = 5
BIT_OR = 6
BIT_XOR = 7
BIT_AND = 8
LOGIC_OR = 9
LOGIC_AND = 10
SHL = 11
SHR = 12
CONCAT = 13
MIN = 14
MAX = 15
MEMBER = 16
REPEAT = 17
OK = 0
ERROR = 1

	.section code, kind=code
	.pub

; Apply one scalar assignment action. Inputs: D0=action, D2:D1=left,
; D4:D3=right. Outputs: D0=OK/ERROR, D2:D1=result on success.
; Clobbers: D0-D2/CCR. CCR reflects D0. Calls the shared scalar operators
; directly; arithmetic is signed i64,
; bit/logic/shift/append operands and results are zero-extended u32.
apply	.block
	.priv
	movem.l d3-d7/a0-a6, -(sp)
	move.l d0, d7
	cmpi.l #REPEAT, d7
	bhi.w failure
	beq.w repeatValue
	cmpi.l #MEMBER, d7
	beq.w right
	cmpi.l #MIN, d7
	bhs.w minMax
	cmpi.l #CONCAT, d7
	beq.w append
	cmpi.l #POWER, d7
	bne.w domain
	tst.l d4
	bne.w failure
	cmpi.l #63, d3
	bhi.w failure
domain
	cmpi.l #BIT_OR, d7
	blo.w scalar
	moveq #0, d2
	moveq #0, d4
scalar
	move.l d1, d5
	move.l d3, d1
	move.l d5, d3
	move.l d4, d0
	moveq #0, d6
	lea Operators, a0
	move.b 0(a0, d7.w), d6
	jsr runtime.applyBinary64
	tst.l d0
	bne.w failure
	move.l d3, d1
	cmpi.l #BIT_OR, d7
	blo.w success
	moveq #0, d2
	bra.w success
minMax
	cmp.l d4, d2
	blt.w less
	bgt.w greater
	cmp.l d3, d1
	blo.w less
	bhi.w greater
	bra.w success
less
	cmpi.l #MIN, d7
	beq.w success
	bra.w right
greater
	cmpi.l #MAX, d7
	beq.w success
right
	move.l d3, d1
	move.l d4, d2
	bra.w success
append
	; Four-byte RHS discards the LHS completely; hardware shift-by-32
	; must not become shift-by-zero as it does for assignment shifts.
	cmpi.l #$ffffff, d3
	bhi.w appendRight
	moveq #24, d5
	cmpi.l #$ffff, d3
	bhi.w appendShift
	moveq #16, d5
	cmpi.l #$ff, d3
	bhi.w appendShift
	moveq #8, d5
appendShift
	lsl.l d5, d1
	or.l d3, d1
	bra.w appendDone
appendRight
	move.l d3, d1
appendDone
	moveq #0, d2
	bra.w success
repeatValue
	bsr.w repeatBytes
	bra.w success
success
	moveq #OK, d0
	bra.w done
failure
	moveq #ERROR, d0
done
	movem.l (sp)+, d3-d7/a0-a6
	rts
	.bend  ; apply

; Repeat the low byte of the left scalar up to four times. The RHS low 32 bits
; are an unsigned count; larger values are capped at the u32 result width.
; Inputs: D1=left low 32 bits, D3=right low 32 bits. Outputs: D1=result, D2=0.
; Clobbers: D5-D6/CCR.
repeatBytes	.block
	andi.l #$ff, d1
	move.l d3, d5
	cmpi.l #4, d5
	bls.w repeatCountReady
	moveq #4, d5
repeatCountReady
	moveq #0, d6
repeatByteLoop
	tst.l d5
	beq.w repeatBytesDone
	lsl.l #8, d6
	or.b d1, d6
	subq.l #1, d5
	bra.w repeatByteLoop
repeatBytesDone
	move.l d6, d1
	moveq #0, d2
	rts
	.bend  ; repeatBytes

Operators
	.byte runtime.EXPRVM_BINARY_ADD, runtime.EXPRVM_BINARY_SUBTRACT
	.byte runtime.EXPRVM_BINARY_MULTIPLY, runtime.EXPRVM_BINARY_DIVIDE
	.byte runtime.EXPRVM_BINARY_MOD, runtime.EXPRVM_BINARY_POWER
	.byte runtime.EXPRVM_BINARY_BIT_OR, runtime.EXPRVM_BINARY_BIT_XOR
	.byte runtime.EXPRVM_BINARY_BIT_AND, runtime.EXPRVM_BINARY_LOGIC_OR
	.byte runtime.EXPRVM_BINARY_LOGIC_AND, runtime.EXPRVM_BINARY_SHIFT_LEFT
	.byte runtime.EXPRVM_BINARY_SHIFT_RIGHT
	.align 2
	.endsection
	.endmodule
