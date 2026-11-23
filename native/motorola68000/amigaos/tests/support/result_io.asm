; Exact result-file transport shared by native test probes.
; @opforge-owner: opforge.tests.support.result_io
	.module opforge.tests.support.result_io
	.cpu 68020
	.pub
OK = 0
OPEN_FAILED = 1
WRITE_FAILED = 2
CLOSE_FAILED = 3
	.priv
DOS_OPEN = -30
DOS_CLOSE = -36
DOS_WRITE = -48
MODE_NEWFILE = 1006
	.section code, kind=code
	.pub
; A6=DOSBase,D1=path,D2=payload,D3=bytes. D0/CCR=status; others preserved.
; Always close an opened file. Close failure takes precedence over short write.
; Library ownership, test failure codes and proof acceptance remain with caller.
writeExact	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d2, d6
	move.l #MODE_NEWFILE, d2
	jsr DOS_OPEN(a6)
	move.l d0, d4
	beq.w openFailed
	move.l d4, d1
	move.l d6, d2
	jsr DOS_WRITE(a6)
	moveq #WRITE_FAILED, d5
	cmp.l d3, d0
	bne.w close
	moveq #OK, d5
close
	move.l d4, d1
	jsr DOS_CLOSE(a6)
	tst.l d0
	bne.w written
	moveq #CLOSE_FAILED, d5
written
	move.l d5, d0
	bra.w done
openFailed
	moveq #OPEN_FAILED, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; writeExact
	.endsection
	.endmodule
