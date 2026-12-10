; Run the shared encoding operation on the native scalar ABI.
	.module opforge.tests.assembler.encoding_ieee_probe
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.packages.format as package
	.use opforge.vm.encoding.runtime as execution
	.section entry, kind=code
	.pub
; D0 returns an ABI test failure or DOS status; zero requires the output file.
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	jsr checkScalars
	bne.w failedCheck
	moveq #20, d7
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	tst.l d0
	beq.w done
	movea.l d0, a6
	move.l #OutputPath, d1
	move.l #dos.MODE_NEW_FILE, d2
	jsr dos.OPEN(a6)
	tst.l d0
	beq.w closeLibrary
	move.l d0, d6
	move.l d6, d1
	move.l #Proof, d2
	moveq #ProofEnd-Proof, d3
	jsr dos.WRITE(a6)
	cmpi.l #ProofEnd-Proof, d0
	bne.w closeFile
	moveq #0, d7
closeFile
	move.l d6, d1
	jsr dos.CLOSE(a6)
	tst.l d0
	bne.w closeLibrary
	moveq #20, d7
closeLibrary
	movea.l a6, a1
	.exec.closeLibrary
done
	move.l d7, d0
	movem.l (sp)+, d2-d7/a2-a6
	tst.l d0
	rts
failedCheck
	move.l ReturnCode, d7
	bra.w done
	.bend  ; start
	.endsection
	.section code, kind=code
	.priv
checkScalars	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea EncodingScalarCases, a5
	move.l #100, d7
next
	lea VmContext, a6
	movea.l a6, a0
	move.l #execution.CONTEXT_BYTES/2-1, d0
clear
	clr.w (a0)+
	dbra d0, clear
	clr.l VmOutput
	clr.l VmOutput+4
	move.l #VmOutput, execution.Context.Output(a6)
	movea.l (a5)+, a1
	move.l (a5)+, d1
	move.l (a5)+, execution.Context.Input(a6)
	move.l (a5)+, execution.Context.Capacity(a6)
	move.w #1, execution.Context.InputCount(a6)
	move.w #4, execution.Context.FirstInputLen(a6)
	moveq #package.PROGRAM_ENCODING, d2
	jsr execution.semantic
	tst.l (a5)+
	bne.w rejection
	tst.l d0
	bne.w bad
	cmp.l (a5)+, d1
	bne.w bad
	bra.w checkBytes
rejection
	tst.l d0
	beq.w bad
	addq.l #4, a5
checkBytes
	move.l (a5)+, d0
	cmp.l VmOutput, d0
	bne.w bad
	move.l (a5)+, d0
	cmp.l VmOutput+4, d0
	bne.w bad
	addq.l #1, d7
	cmpa.l #EncodingScalarCasesEnd, a5
	blo.w next
	moveq #0, d0
	bra.w done
bad
	move.l d7, ReturnCode
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; checkScalars
	.endsection
	.section data, kind=data
	.priv
	.align 4
; program/bytes,input,capacity,expected failure,length,two expected output longwords.
EncodingScalarCases
	.long IeeeSingleBe, 5, ScalarZero, 4, 0, 4, $00000000, $00000000
	.long IeeeSingleBe, 5, ScalarTieEvenDown, 4, 0, 4, $4b800000, $00000000
	.long IeeeSingleBe, 5, ScalarTieEvenUp, 4, 0, 4, $4b800002, $00000000
	.long IeeeSingleBe, 5, ScalarCarry, 4, 0, 4, $4c000000, $00000000
	.long IeeeSingleBe, 5, ScalarMaximum, 4, 0, 4, $4f000000, $00000000
	.long IeeeSingleLe, 5, SignedMinimum, 4, 0, 4, $000000cf, $00000000
	.long IeeeDoubleBe, 5, ScalarZero, 8, 0, 8, $00000000, $00000000
	.long IeeeDoubleBe, 5, SignedMinimum, 8, 0, 8, $c1e00000, $00000000
	.long IeeeDoubleBe, 5, ScalarMaximum, 8, 0, 8, $41dfffff, $ffc00000
	.long IeeeDoubleLe, 5, ScalarMaximum, 8, 0, 8, $0000c0ff, $ffffdf41
	.long IeeeDoubleBe, 5, ScalarMaximum, 7, 1, 0, 0, 0
	.long IeeeMissingInput, 5, ScalarMaximum, 8, 1, 0, 0, 0
	.long IeeeBadWidth, 5, ScalarMaximum, 8, 1, 0, 0, 0
	.long IeeeBadEndian, 5, ScalarMaximum, 8, 1, 0, 0, 0
	.long IeeeDoubleBe, 3, ScalarMaximum, 8, 1, 0, 0, 0
EncodingScalarCasesEnd
IeeeSingleBe	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 0, 4, 0, $ff
IeeeSingleLe	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 0, 4, 1, $ff
IeeeDoubleBe	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 0, 8, 0, $ff
IeeeDoubleLe	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 0, 8, 1, $ff
IeeeMissingInput	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 1, 8, 0, $ff
IeeeBadWidth	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 0, 2, 0, $ff
IeeeBadEndian	.byte execution.ENCODING_OP_INTEGER_TO_IEEE754, 0, 8, 2, $ff
ScalarZero	.byte 0, 0, 0, 0
ScalarTieEvenDown	.byte 1, 0, 0, 1
ScalarTieEvenUp	.byte 3, 0, 0, 1
ScalarCarry	.byte $ff, $ff, $ff, 1
ScalarMaximum	.byte $ff, $ff, $ff, $7f
SignedMinimum	.byte 0, 0, 0, $80
DosName
	.dos.libraryName
OutputPath	.byte "Work:output.bin", 0
Proof	.byte "IEEE754"
ProofEnd
	.endsection
	.section bss, kind=bss
	.priv
	.align 4
VmContext	.res byte, execution.CONTEXT_BYTES
VmOutput	.res byte, 8
ReturnCode	.res long, 1
	.endsection
	.output "encoding-ieee.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
