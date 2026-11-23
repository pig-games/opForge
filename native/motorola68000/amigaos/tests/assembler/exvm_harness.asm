; Direct package-controlled EXVM postfix and field-classification batch.
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent

	.module main
	.cpu 68020
	.use opforge.vm.exvm.runtime as compiler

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
CASE_CAPACITY = 128
TYPED_MODE = 9
FIELDS_MODE = 14
SYNTAX_MODE = 15
LEN_NAME_ID = 8
INPUT_CAPACITY = 98304
OUTPUT_CAPACITY = 32768
PAYLOAD_CAPACITY = 2048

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
	move.l #InputEnd-InputBuffer, InputLength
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

; Input BE: count.u32, repeated token/program/output-capacity/mode.u16,
; steps.u32, numeric tokens, package grammar, zero pad to even record end.
; Output BE: status/consumed/used/field-count.u32, payload bytes, field events
; (span/id/owner.u16 BE), and zero pad. Failed records publish no payload/events.
evaluateCases	.block
	lea InputBuffer, a3
	movea.l a3, a4
	adda.l InputLength, a4
	move.l InputLength, d0
	cmpi.l #4, d0
	blo.w fail
	move.l (a3)+, d7
	cmpi.l #CASE_CAPACITY, d7
	bhi.w fail
	lea ResultBuffer, a5
caseLoop
	tst.l d7
	beq.w casesDone
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #12, d0
	blo.w fail
	lea CompileRequest, a0
	moveq #0, d1
	move.w (a3)+, d1
	move.l d1, compiler.Request.TokenBytes(a0)
	moveq #0, d2
	move.w (a3)+, d2
	move.l d2, compiler.Request.ProgramBytes(a0)
	moveq #0, d3
	move.w (a3)+, d3
	cmpi.l #PAYLOAD_CAPACITY, d3
	bhi.w fail
	move.l d3, compiler.Request.OutputBytes(a0)
	moveq #0, d6
	move.w (a3)+, d6
	cmpi.w #SYNTAX_MODE, d6
	bhi.w fail
	clr.l compiler.Request.Mode(a0)
	cmpi.w #TYPED_MODE, d6
	bne.w fieldsMode
	move.l #compiler.MODE_TYPED, compiler.Request.Mode(a0)
fieldsMode
	cmpi.w #FIELDS_MODE, d6
	bne.w syntaxMode
	move.l #compiler.MODE_FIELDS, compiler.Request.Mode(a0)
syntaxMode
	cmpi.w #SYNTAX_MODE, d6
	bne.w inputs
	move.l #compiler.MODE_SYNTAX, compiler.Request.Mode(a0)
inputs
	move.l (a3)+, compiler.Request.StepBudget(a0)
	move.l #LEN_NAME_ID, compiler.Request.LenName(a0)
	move.l #Payload, compiler.Request.Output(a0)
	move.l #CompilerScratch, compiler.Request.Scratch(a0)
	move.l #compiler.SCRATCH_BYTES, compiler.Request.ScratchBytes(a0)
	move.l a4, d0
	sub.l a3, d0
	add.l d2, d1
	cmp.l d0, d1
	bhi.w fail
	move.l a3, compiler.Request.Tokens(a0)
	adda.l compiler.Request.TokenBytes(a0), a3
	move.l a3, compiler.Request.Program(a0)
	adda.l d2, a3
	move.l a3, d0
	btst #0, d0
	beq.w aligned
	cmpa.l a4, a3
	bhs.w fail
	tst.b (a3)+
	bne.w fail
aligned
	; Exercise public region/workspace checks before any dereference.
	cmpi.w #1, d6
	bne.w invalidMode
	move.l #$fffffffc, compiler.Request.Output(a0)
invalidMode
	cmpi.w #2, d6
	bne.w wrappingProgram
	move.l #4, compiler.Request.Mode(a0)
wrappingProgram
	cmpi.w #3, d6
	bne.w wrappingTokens
	move.l #$fffffffc, compiler.Request.Program(a0)
wrappingTokens
	cmpi.w #4, d6
	bne.w nullScratch
	move.l #$fffffffc, compiler.Request.Tokens(a0)
nullScratch
	cmpi.w #5, d6
	bne.w oddScratch
	clr.l compiler.Request.Scratch(a0)
oddScratch
	cmpi.w #6, d6
	bne.w smallScratch
	addq.l #1, compiler.Request.Scratch(a0)
smallScratch
	cmpi.w #7, d6
	bne.w wrappingScratch
	subq.l #1, compiler.Request.ScratchBytes(a0)
wrappingScratch
	cmpi.w #8, d6
	bne.w compile
	move.l #$fffffffc, compiler.Request.Scratch(a0)
compile
	jsr compiler.compile
	lea CompileRequest, a0
	move.l compiler.Request.Used(a0), d6
	move.l compiler.Request.FieldCount(a0), d5
	mulu.w #compiler.FIELD_BYTES, d5
	move.l a5, d0
	lea ResultBuffer, a1
	sub.l a1, d0
	add.l d6, d0
	add.l d5, d0
	addi.l #17, d0
	cmpi.l #OUTPUT_CAPACITY, d0
	bhi.w fail
	move.l compiler.Request.Status(a0), (a5)+
	move.l compiler.Request.Consumed(a0), (a5)+
	move.l d6, (a5)+
	move.l compiler.Request.FieldCount(a0), (a5)+
	lea Payload, a0
copyPayload
	tst.l d6
	beq.w fields
	move.b (a0)+, (a5)+
	subq.l #1, d6
	bra.w copyPayload
fields
	lea CompilerScratch+compiler.FIELDS, a0
copyFields
	tst.l d5
	beq.w copied
	move.b (a0)+, (a5)+
	subq.l #1, d5
	bra.w copyFields
copied
	move.l a5, d0
	btst #0, d0
	beq.w resultAligned
	clr.b (a5)+
resultAligned
	subq.l #1, d7
	bra.w caseLoop
casesDone
	cmpa.l a4, a3
	bne.w fail
	move.l a5, d0
	lea ResultBuffer, a1
	sub.l a1, d0
	move.l d0, OutputLength
	moveq #0, d0
	rts
fail
	moveq #1, d0
	rts
	.bend  ; evaluateCases

; Write the exact result stream to the fixed Work: output path.
; Outputs: D0=0 success/1 failure.
; Clobbers: D0-D4/A6/CCR.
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
OutputPath
	.byte "Work:binary-exvm-nodes.bin", 0
	.align 2
InputBuffer
	.incbin "binary-exvm-cases.bin"
InputEnd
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
ResultBuffer
	.res byte, OUTPUT_CAPACITY
	.align 4
CompileRequest
	.res byte, compiler.REQUEST_BYTES
Payload
	.res byte, PAYLOAD_CAPACITY
	.align 4
CompilerScratch
	.res byte, compiler.SCRATCH_BYTES
	.endsection

	.output "binary-exvm.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
