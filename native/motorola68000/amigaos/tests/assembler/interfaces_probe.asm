; Stored interface module bindings and owned-attempt cleanup probe.
; @opforge-owner: opforge.tests.assembler.interfaces_probe
	.module opforge.tests.assembler.interfaces_probe
	.cpu 68020
	.use opforge.assembler.modules.interfaces as interfaces
	.use opforge.platform.memory as memory
	.use opforge.platform.library_vectors as vectors
	.use opforge.tests.support.result_io as resultIo
EXEC_BASE = 4
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l EXEC_BASE.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w bad
	lea Attempt, a0
	lea Session, a1
	jsr interfaces.prepareAttempt
	; Root bindings retain exact local-to-stored identities. Repeating the same
	; mapping is harmless; a conflicting stored identity must preserve it.
	lea Session, a0
	moveq #2, d1
	moveq #17, d2
	jsr interfaces.addRoot
	bne.w bad
	jsr interfaces.addRoot
	bne.w bad
	moveq #18, d2
	jsr interfaces.addRoot
	beq.w bad
	moveq #2, d1
	jsr interfaces.moduleId
	bne.w bad
	cmpi.l #17, d1
	bne.w bad
	moveq #3, d1
	jsr interfaces.moduleId
	beq.w bad
	; All three actual attempt-owned vectors must retire independently.
	.for field in {interfaces.Attempt.Dependencies, interfaces.Attempt.Providers, interfaces.Attempt.Imports}
	lea Attempt+field, a0
	moveq #4, d0
	jsr memory.reserveExact
	bne.w bad
	move.l #4, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	move.l #$12345678, (a1)
	.endfor
	moveq #0, d0
	bra.w cleanup
bad
	moveq #20, d0
cleanup
	move.l d0, Result+4
	lea Attempt, a0
	jsr interfaces.releaseAttempt
	jsr interfaces.releaseAttempt
	lea Session, a0
	jsr interfaces.releaseSession
	; Every Attempt pointer/length is cleared; no provider owns a reader twice.
	lea Attempt, a0
	moveq #interfaces.ATTEMPT_BYTES/4-1, d1
checkReleased
	tst.l (a0)+
	bne.w leaked
	dbra d1, checkReleased
	bra.w write
leaked
	move.l #21, Result+4
write
	move.l DosBase, d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l Result+4, d0
	rts
	.bend  ; entry
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "output.bin", 0
	.align 4
Result	.long $49465231, 0  ; IFR1 plus checked status
	.endsection
	.section bss, kind=bss
	.align 4
Attempt	.res byte, interfaces.ATTEMPT_BYTES
Session	.res byte, interfaces.SESSION_BYTES
DosBase	.res long, 1
	.endsection
	.output "interfaces-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
