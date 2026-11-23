; Focused direct native ExprVM signed-i64 evaluation harness.
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent

	.module main
	.cpu 68020
	.use opforge.vm.exprvm.runtime
	.use opforge.vm.exprvm.values_runtime as typed

SYS_BASE = 4
OPEN_LIBRARY = -552
CLOSE_LIBRARY = -414
OPEN = -30
CLOSE = -36
READ = -42
WRITE = -48
MODE_OLDFILE = 1005
MODE_NEWFILE = 1006
RETURN_FAIL = 20
CASE_CAPACITY = 512
PROGRAM_CAPACITY = 256
INPUT_CAPACITY = 143360
INPUT_BUFFER_BYTES = INPUT_CAPACITY + 1
OUTPUT_CAPACITY = CASE_CAPACITY * 24

	.section entry, kind=code
	.pub
start	.block
	move.l #RETURN_FAIL, ReturnCode
	lea DosName, a1
	moveq #36, d0
	movea.l SYS_BASE.w, a6
	jsr OPEN_LIBRARY(a6)
	tst.l d0
	beq.w done
	move.l d0, DosBase
	bsr.w readInput
	bne.w closeDos
	bsr.w evaluateCases
	bne.w closeDos
	bsr.w writeOutput
	bne.w closeDos
	clr.l ReturnCode
closeDos
	movea.l DosBase, a1
	movea.l SYS_BASE.w, a6
	jsr CLOSE_LIBRARY(a6)
done
	move.l ReturnCode, d0
	rts
	.bend  ; start

; Read the complete bounded case stream from the fixed Work: input path.
; Outputs: D0=0 success/1 failure; InputLength updated.
; Clobbers: D0-D4/A0/A6/CCR.
readInput	.block
	move.l #InputPath, d1
	move.l #MODE_OLDFILE, d2
	movea.l DosBase, a6
	jsr OPEN(a6)
	tst.l d0
	beq.s fail
	move.l d0, d4
	move.l d0, d1
	move.l #InputBuffer, d2
	move.l #INPUT_BUFFER_BYTES, d3
	jsr READ(a6)
	move.l d0, InputLength
	move.l d4, d1
	jsr CLOSE(a6)
	tst.l InputLength
	bmi.s fail
	cmpi.l #INPUT_CAPACITY, InputLength
	bhi.s fail
	moveq #0, d0
	rts
fail
	moveq #1, d0
	rts
	.bend  ; readInput

; Parse and execute all records. Multi-byte input and output fields are BE.
; Outputs: D0=0 success/1 structural failure; OutputLength updated.
; Clobbers: D0-D7/A0-A6/CCR.
evaluateCases	.block
	lea InputBuffer, a3
	movea.l a3, a4
	adda.l InputLength, a4
	movea.l a4, a0
	suba.l a3, a0
	cmpa.l #4, a0
	blo.w fail
	move.l (a3)+, d7
	cmpi.l #CASE_CAPACITY, d7
	bhi.w fail
	lea ResultBuffer, a5
caseLoop
	tst.l d7
	beq.w casesDone
	movea.l a4, a0
	suba.l a3, a0
	cmpa.l #12, a0
	blo.w fail
	move.b #1, SymbolStable
	moveq #0, d6
	move.w (a3)+, d6
	cmpi.w #1, d6
	beq.s canonicalSelector
	cmpi.w #$4001, d6
	beq.s provisionalCanonical
	cmpi.w #$c000, d6
	beq.s provisionalCompact
	cmpi.w #$c001, d6
	beq.s unavailableCompact
	; 0x8000 is a harness-only selector for compact scalar evaluation.
	; 0x4001/0xc000 select provisional canonical/compact symbols;
	; 0xc001 selects a typed-unavailable compact symbol. It is not an ExprVM bytecode version.
	cmpi.w #$8000, d6
	beq.s compactSelector
	cmpi.w #$8001, d6
	beq.s unarySelector
	cmpi.w #$8002, d6
	beq.s binarySelector
	bra.w fail
provisionalCanonical
	clr.b SymbolStable
	bra.s canonicalSelector
provisionalCompact
	clr.b SymbolStable
	bra.s compactSelector
unavailableCompact
	move.b #$ff, SymbolStable
	bra.s compactSelector
canonicalSelector
	moveq #0, d5
	bra.s selectorReady
compactSelector
	moveq #1, d5
	bra.s selectorReady
unarySelector
	moveq #2, d5
	bra.s selectorReady
binarySelector
	moveq #3, d5
selectorReady
	; Canonical records retain their 12-byte header and zero-extend the symbol
	; low word. Compact records add the symbol's high word before program bytes.
	clr.l SymbolHigh
	moveq #0, d0
	move.w (a3)+, d0
	cmpi.l #PROGRAM_CAPACITY, d0
	bhi.w fail
	move.l d0, ProgramLength
	move.l (a3)+, d2
	move.l d2, CurrentPc
	move.l (a3)+, d2
	move.l d2, SymbolValue
	cmpi.w #1, d5
	bne.s symbolHeaderReady
	movea.l a4, a0
	suba.l a3, a0
	cmpa.l #4, a0
	blo.w fail
	move.l (a3)+, d2
	move.l d2, SymbolHigh
symbolHeaderReady
	move.l d0, d1
	addq.l #1, d1
	andi.l #$fffffffe, d1
	movea.l a4, a0
	suba.l a3, a0
	cmp.l a0, d1
	bhi.w fail
	cmpi.w #2, d5
	bhs.w directOperator
	move.l #SymbolValue, ScalarFrame+typed.Frame.Values
	move.l #SymbolStable, ScalarFrame+typed.Frame.Defined
	move.l #1, ScalarFrame+typed.Frame.Count
	move.l CurrentPc, ScalarFrame+typed.Frame.Pc
	; An owner-free scalar call must fit entirely inside its borrowed scratch.
	move.l #$12345678, ScratchBefore
	move.l #$87654321, ScratchAfter
	movea.l a3, a0
	move.l ProgramLength, d0
	lea ScalarScratch, a1
	lea ScalarFrame, a2
	tst.l d5
	bne.s compactEval
	jsr typed.evaluateScalar
	bra.s evalComplete
compactEval
	jsr typed.evaluateScalarCompact
evalComplete
	; Check the public CCR contract before any instruction changes the flags.
	beq.s scalarZeroCcr
	tst.l d0
	beq.w fail
	bra.s scalarCcrReady
scalarZeroCcr
	tst.l d0
	bne.w fail
scalarCcrReady
	move.l d0, (a5)
	move.l d1, 12(a5)
	move.l d4, 16(a5)
	move.l d2, 20(a5)
	move.l ScalarFrame+typed.Frame.High, 8(a5)
	clr.l 4(a5)
	tst.l d0
	beq.s scalarGuards
	move.l #1, 4(a5)
	; The failed low value is unspecified; the actual high remains observable.
	clr.l 12(a5)
scalarGuards
	cmpi.l #$12345678, ScratchBefore
	bne.w fail
	cmpi.l #$87654321, ScratchAfter
	bne.w fail
resultReady
	adda.l #24, a5
	move.l ProgramLength, d0
	addq.l #1, d0
	andi.l #$fffffffe, d0
	adda.l d0, a3
	subq.l #1, d7
	bra.w caseLoop
; Direct entry records contain the operator followed by one/two LE i64 values.
; Compare the public arithmetic ABI with the same live Rust cases as the VM.
directOperator
	moveq #9, d0
	cmpi.w #2, d5
	beq.s directLength
	moveq #17, d0
directLength
	cmp.l ProgramLength, d0
	bne.w fail
	movea.l a3, a0
	moveq #0, d6
	move.b (a0)+, d6
	bsr.w readDirect64
	cmpi.w #2, d5
	beq.s directUnary
	movem.l d2-d3, -(sp)
	bsr.w readDirect64
	move.l d2, d0
	move.l d3, d1
	movem.l (sp)+, d2-d3
	jsr runtime.applyBinary64
	bra.s directResult
directUnary
	jsr runtime.applyUnary64
directResult
	beq.s directZeroCcr
	tst.l d0
	beq.w fail
	bra.s directCcrReady
directZeroCcr
	tst.l d0
	bne.w fail
directCcrReady
	move.l d0, (a5)
	clr.l 4(a5)
	clr.l 8(a5)
	clr.l 12(a5)
	clr.l 16(a5)
	clr.l 20(a5)
	tst.l d0
	beq.s directSuccess
	move.l #1, 4(a5)
	bra.w resultReady
directSuccess
	move.l d2, 8(a5)
	move.l d3, 12(a5)
	bra.w resultReady

casesDone
	cmpa.l a4, a3
	bne.s fail
	move.l #ResultBuffer, d0
	suba.l d0, a5
	move.l a5, OutputLength
	moveq #0, d0
	rts
fail
	moveq #1, d0
	rts
	.bend  ; evaluateCases

; Read a harness LE i64 operand; A0 advances eight bytes, D2:D3 is the value.
readDirect64 .block
	move.l (a0)+, d3
	ror.w #8, d3
	swap d3
	ror.w #8, d3
	move.l (a0)+, d2
	ror.w #8, d2
	swap d2
	ror.w #8, d2
	rts
	.bend ; readDirect64

; Write the exact result stream to the fixed Work: output path.
; Outputs: D0=0 success/1 failure. Clobbers: D0-D4/A6/CCR.
writeOutput	.block
	move.l #OutputPath, d1
	move.l #MODE_NEWFILE, d2
	movea.l DosBase, a6
	jsr OPEN(a6)
	tst.l d0
	beq.s fail
	move.l d0, d4
	move.l d0, d1
	move.l #ResultBuffer, d2
	move.l OutputLength, d3
	jsr WRITE(a6)
	move.l d0, -(sp)
	move.l d4, d1
	jsr CLOSE(a6)
	move.l (sp)+, d0
	cmp.l OutputLength, d0
	bne.s fail
	moveq #0, d0
	rts
fail
	moveq #1, d0
	rts
	.bend  ; writeOutput
	.endsection

	.section data, kind=data
DosName
	.byte "dos.library", 0
InputPath
	.byte "Work:exprvm-i64-cases.bin", 0
OutputPath
	.byte "Work:build/exprvm-i64-values.bin", 0
SymbolStable
	.byte 1
	.endsection

	.section bss, kind=bss
DosBase
	.res long, 1
ReturnCode
	.res long, 1
InputLength
	.res long, 1
OutputLength
	.res long, 1
ProgramLength
	.res long, 1
CurrentPc
	.res long, 1
SymbolValue
	.res long, 1
SymbolHigh
	.res long, 1
ScalarFrame
	.res byte, typed.FRAME_BYTES
ScratchBefore
	.res long, 1
ScalarScratch
	.res byte, typed.SCALAR_WORK_BYTES
ScratchAfter
	.res long, 1
InputBuffer
	.res byte, INPUT_BUFFER_BYTES
ResultBuffer
	.res byte, OUTPUT_CAPACITY
	.endsection

	.output "build/exprvm_i64_harness", format=hunk, sections=entry, code, data, bss
	.endmodule
