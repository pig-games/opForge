; Standalone provider route proof: publish a byte only after the component succeeds.
; @opforge-owner: opforge.tests.assembler.provider_resolution_harness
	.module opforge.tests.assembler.provider_resolution_harness
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.tests.assembler.provider_resolution_probe as probe
	.priv
	.pub
	.section entry, kind=code
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	jsr probe.run
	bne.w done
	jsr probe.run
	bne.w done
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	move.l d0, DosBase
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #dos.MODE_NEW_FILE, d2
	jsr dos.OPEN(a6)
	move.l d0, OutputHandle
	beq.w closeLibrary
	move.l d0, d1
	move.l #Result, d2
	moveq #1, d3
	jsr dos.WRITE(a6)
	cmpi.l #1, d0
	bne.w closeFile
	clr.l ReturnCode
closeFile
	move.l OutputHandle, d1
	jsr dos.CLOSE(a6)
	tst.l d0
	bne.w closeLibrary
	move.l #20, ReturnCode
closeLibrary
	movea.l DosBase, a1
	.exec.closeLibrary
done
	move.l ReturnCode, d0
	tst.l d0
	movem.l (sp)+, d2-d7/a2-a6
	rts
	.bend  ; start
	.endsection
	.priv
	.section data, kind=data
DosName
	.dos.libraryName
OutputName	.byte "Work:provider-resolution-probe.bin", 0
Result	.byte $5a
	.endsection
	.section bss, kind=bss
	.align 4
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
	.endsection
	.output "provider-resolution-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
