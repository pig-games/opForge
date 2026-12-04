; Paths owned by the assembly coordinator while it builds a missing archive.
; @opforge-owner: opforge.assembler.source.archive_build
	.module opforge.assembler.source.archive_build
	.cpu 68020
	.use opforge.assembler.source.paths as paths
	.use opforge.platform.memory as memory
	.use amigaos.dos.interface as dos
	.pub
Dependency	.struct
Candidates	.res memory.Block.Used+4
Parent	.long ?  ; borrowed dependency of the suspended producer
Source	.res paths.CAPACITY
	.endstruct
DEPENDENCY_BYTES = Dependency.Source+paths.CAPACITY
	.section code, kind=code
; A0=dependency. Retire the captured search paths and clear its producer.
release	.block
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.b Dependency.Source(a0)
	rts
	.bend  ; release

; A0=NUL output path,A1=dependency,A2=DOS. Accept exactly the paths that
; the consumer's ordinary include lookup was authorized to read.
matchesOutput	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #2*paths.CAPACITY, sp
	movea.l a1, a4
	movea.l a2, a6
	movea.l sp, a1
	bsr.w absolutePath
	bne.w bad
	move.l memory.Block.Used(a4), d7
	movea.l memory.Block.Pointer(a4), a3
candidate
	tst.l d7
	beq.w bad
	movea.l a3, a0
	lea paths.CAPACITY(sp), a1
	bsr.w absolutePath
	bne.w next
	movea.l sp, a0
	lea paths.CAPACITY(sp), a1
	jsr paths.same
	beq.w done
next
	adda.w #paths.CAPACITY, a3
	subi.l #paths.CAPACITY, d7
	bra.w candidate
bad
	moveq #1, d0
done
	adda.l #2*paths.CAPACITY, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; matchesOutput

	.priv
; A0=path,A1=bounded buffer,A6=DOS. Lookup retains relative include roots.
; Resolve both sides against the same current directory before comparing.
absolutePath	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l a1, a3
	move.w #paths.CAPACITY-1, d7
	move.w d7, d0
volume
	move.b (a0)+, d1
	beq.w relative
	cmpi.b #':', d1
	beq.w copy
	dbra d0, volume
	bra.w bad
relative
	lea Empty(pc), a0
	move.l a0, d1
	moveq #dos.READ_LOCK, d2
	.dos.lock
	move.l d0, d4
	beq.w bad
	.dos.nameFromLock lock=d4, buffer=a3, length=#paths.CAPACITY
	move.l d0, d5
	.dos.unLock lock=d4
	tst.l d5
	beq.w bad
parent
	tst.b (a3)
	beq.w separator
	addq.l #1, a3
	dbra d7, parent
	bra.w bad
separator
	cmpi.b #':', -1(a3)
	beq.w copy
	subq.w #1, d7
	bmi.w bad
	move.b #'/', (a3)+
copy
	move.b (a5)+, (a3)+
	beq.w normalize
	dbra d7, copy
	bra.w bad
normalize
	movea.l a4, a0
	jsr paths.normalize
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; absolutePath

Empty	.byte 0
	.align 2
	.endsection
	.endmodule
