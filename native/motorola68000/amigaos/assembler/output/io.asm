; File transport only; containers and source declarations belong to the caller.
; @opforge-owner: opforge.assembler.output.io
	.module opforge.assembler.output.io
	.cpu 68020
	.use amigaos.dos.interface as dos
	.use opforge.assembler.output.stream_provider as provider
	.pub
Frame	.struct
Path	.long ?
Data	.long ?
Bytes	.long ?
Prefix	.long ?
PrefixBytes	.long ?
Generator	.long ?
Context	.long ?
	.endstruct
FRAME_BYTES = Frame.Context+4
PATH_BYTES = 256
	.section code, kind=code
	.pub
; A0=Frame,A6=dos.library. Create/truncate a file, write optional container
; prefix then payload, and close on every opened path. Handles short writes;
; a zero/negative/oversized write or failed close returns D0/CCR=1, else 0.
; Path is NUL-terminated within PATH_BYTES. Creates missing parent directories.
; Optional Generator(A0=Context) uses the output stream provider ABI.
; Fixed Data/Bytes are used only
; without a generator. Other registers preserved; no ownership is transferred.
write	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	move.l Frame.Path(a5), d1
	beq.w bad
	bsr.w parents
	bne.w bad
	.dos.open name=Frame.Path(a5), accessMode=#dos.MODE_NEW_FILE
	tst.l d0
	beq.w bad
	move.l d0, d4
	move.l Frame.Prefix(a5), d5
	move.l Frame.PrefixBytes(a5), d6
	bsr.w bytes
	bne.w closeBad
	move.l Frame.Generator(a5), d7
	beq.w fixed
chunk
	movea.l d7, a2
	movea.l Frame.Context(a5), a0
	jsr (a2)
	cmpi.l #provider.END, d0
	beq.w finishFile
	tst.l d0
	bne.w closeBad
	tst.l d1
	ble.w closeBad
	move.l a0, d5
	move.l d1, d6
	bsr.w bytes
	bne.w closeBad
	bra.w chunk
fixed
	move.l Frame.Data(a5), d5
	move.l Frame.Bytes(a5), d6
	bsr.w bytes
	bne.w closeBad
finishFile
	.dos.close file=d4
	tst.l d0
	beq.w bad
	moveq #0, d0
	bra.w done
closeBad
	.dos.close file=d4
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; write

; A0=Frame,A6=DOS. Stream to an owned staging directory, then rename to
; the final path. Existing archives are preserved, including on a race.
writeIfMissing	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #MISSING_BYTES, sp
	movea.l a0, a5
	movea.l sp, a4
	movea.l Frame.Path(a5), a3
	move.l a3, d1
	bsr.w parents
	bne.w bad
	bsr.w archivePresent
	beq.w good
	bmi.w bad
	movea.l a5, a0
	lea Missing.Frame(a4), a1
	moveq #FRAME_BYTES/4-1, d0
copyFrame
	move.l (a0)+, (a1)+
	dbra d0, copyFrame
	movea.l a3, a0
	lea Missing.Directory(a4), a1
	movea.l a1, a2
	move.w #PATH_BYTES-1, d0
parent
	move.b (a0)+, d1
	beq.w parentReady
	move.b d1, (a1)+
	cmpi.b #':', d1
	beq.w separator
	cmpi.b #'/', d1
	bne.w parentByte
separator
	movea.l a1, a2
parentByte
	dbra d0, parent
	bra.w bad
parentReady
	move.l a2, d0
	sub.l a4, d0
	cmpi.l #PATH_BYTES-18, d0
	bhi.w bad
	movea.l a2, a1
	move.b #'o', (a1)+
	move.b #'p', (a1)+
	move.b #'f', (a1)+
	move.b #'-', (a1)+
	move.l sp, d5
	moveq #7, d0
digit
	rol.l #4, d5
	moveq #15, d1
	and.l d5, d1
	addi.b #'0', d1
	cmpi.b #'9', d1
	bls.w digitReady
	addi.b #'a'-'9'-1, d1
digitReady
	move.b d1, (a1)+
	dbra d0, digit
	clr.b (a1)
	.dos.createDir name=a4
	tst.l d0
	beq.w bad
	.dos.unLock lock=d0
	movea.l a4, a0
	lea Missing.Temp(a4), a1
copyDirectory
	move.b (a0)+, (a1)+
	bne.w copyDirectory
	subq.l #1, a1
	move.b #'/', (a1)+
	move.b #'a', (a1)+
	clr.b (a1)
	lea Missing.Temp(a4), a5
	lea Missing.Frame(a4), a0
	move.l a5, Frame.Path(a0)
	bsr.w write
	bne.w discard
	bsr.w archivePresent
	beq.w reuse
	bmi.w discard
	.dos.rename oldName=a5, newName=a3
	tst.l d0
	bne.w published
	bsr.w archivePresent
	bne.w discard
reuse
	.dos.deleteFile name=a5
published
	.dos.deleteFile name=a4
good
	moveq #0, d0
	bra.w done
discard
	.dos.deleteFile name=a5
	.dos.deleteFile name=a4
bad
	moveq #1, d0
done
	adda.l #MISSING_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; writeIfMissing

	.priv
Missing	.struct
Directory	.res PATH_BYTES
Temp	.res PATH_BYTES
Frame	.res FRAME_BYTES
	.endstruct
MISSING_BYTES = Missing.Frame+FRAME_BYTES

; A3=archive path,A6=DOS; zero if present, positive if absent, negative error.
archivePresent	.block
	.dos.lock name=a3, accessMode=#dos.READ_LOCK
	tst.l d0
	beq.w absent
	.dos.unLock lock=d0
	moveq #0, d0
	rts
absent
	.dos.ioErr
	cmpi.l #dos.OBJECT_NOT_FOUND, d0
	bne.w error
	moveq #1, d0
	rts
error
	moveq #-1, d0
	rts
	.bend  ; archivePresent

; D1=path,A6=dos.library; D0/CCR=status, other registers preserved.
; Copy before temporarily terminating each parent prefix; never mutate caller data.
parents	.block
	movem.l d1-d3/a0-a2, -(sp)
	lea -PATH_BYTES(sp), sp
	movea.l d1, a0
	movea.l sp, a1
	moveq #0, d3
copy
	cmpi.w #PATH_BYTES, d3
	bhs.w bad
	move.b (a0)+, (a1)+
	addq.w #1, d3
	tst.b -1(a1)
	bne.w copy
	movea.l sp, a2
scan
	move.b (a2)+, d0
	beq.w good
	cmpi.b #'/', d0
	bne.w scan
	; A leading slash denotes an AmigaDOS parent, not an empty directory name.
	lea 1(sp), a0
	cmpa.l a0, a2
	beq.w scan
	clr.b -1(a2)
	move.l sp, d1
	moveq #dos.READ_LOCK, d2
	.dos.lock
	tst.l d0
	bne.w release
	.dos.createDir name=sp
	tst.l d0
	beq.w bad
release
	.dos.unLock lock=d0
	move.b #'/', -1(a2)
	bra.w scan
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	lea PATH_BYTES(sp), sp
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; parents
; D4=file,D5=pointer,D6=bytes; D0/CCR=status, preserves D4-D6/A5-A6.
bytes	.block
	tst.l d6
	beq.w empty
	tst.l d5
	beq.w bad
loop
	.dos.write file=d4, buffer=d5, length=d6
	tst.l d0
	ble.w bad
	cmp.l d6, d0
	bhi.w bad
	add.l d0, d5
	sub.l d0, d6
	bne.w loop
empty
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; bytes
	.endsection
	.endmodule
