; All storage controls run; the artifact retains each independent status.
; @opforge-owner: opforge.tests.assembler.pager_components_harness
	.module opforge.tests.assembler.pager_components_harness
	.cpu 68020
	.use opforge.tests.assembler.capture_store_probe as captures
	.use opforge.tests.assembler.capture_disk_store_probe as disk
	.use opforge.tests.assembler.prepared_store_probe as prepared
	.use opforge.tests.assembler.lexical_store_probe as lexical
	.use opforge.tests.assembler.lexical_names_probe as names
	.use opforge.platform.library_vectors as vectors
	.priv
EXEC_BASE = 4
MODE_NEWFILE = 1006
RESULT_BYTES = 20
	.pub
	.section entry, kind=code
; D0/CCR=0 only after all zero statuses are written/closed; otherwise first failed
; probe ordinal (1..5) or IO error20. Callee-saved registers kept.
; Each probe owns its cleanup, including on failure. Host checks every status.
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	lea Result, a3
	jsr captures.run
	move.l d0, (a3)+
	jsr disk.run
	move.l d0, (a3)+
	jsr prepared.run
	move.l d0, (a3)+
	jsr lexical.run
	move.l d0, (a3)+
	jsr names.run
	move.l d0, (a3)+
	lea DosName, a1
	moveq #36, d0
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #MODE_NEWFILE, d2
	jsr vectors.DOS_OPEN(a6)
	move.l d0, OutputHandle
	beq.w closeLibrary
	move.l d0, d1
	move.l #Result, d2
	moveq #RESULT_BYTES, d3
	jsr vectors.DOS_WRITE(a6)
	cmpi.l #RESULT_BYTES, d0
	bne.w closeFile
	clr.l ReturnCode
closeFile
	move.l OutputHandle, d1
	jsr vectors.DOS_CLOSE(a6)
	tst.l d0
	beq.w closeFailed
	tst.l ReturnCode
	bne.w closeLibrary
	lea Result, a3
	moveq #1, d1
status
	tst.l (a3)+
	bne.w probeFailed
	addq.l #1, d1
	cmpi.l #RESULT_BYTES/4+1, d1
	blo.w status
	bra.w closeLibrary
probeFailed
	move.l d1, ReturnCode
	bra.w closeLibrary
closeFailed
	move.l #20, ReturnCode
closeLibrary
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	move.l ReturnCode, d0
	movem.l (sp)+, d2-d7/a2-a6
	tst.l d0
	rts
	.bend  ; start
	.endsection
	.priv
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "Work:pager-components.bin", 0
	.endsection
	.section bss, kind=bss
	.align 4
Result	.res byte, RESULT_BYTES
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
	.endsection
	.output "pager-components.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
