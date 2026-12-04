; Archive namespace enumeration; borrowed callback strings live only during visit.
; @opforge-owner: opforge.assembler.prepare.library_namespace
	.module opforge.assembler.prepare.library_namespace
	.cpu 68020
	.use opforge.platform.files as files
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.hunk_archive as archive
	.pub
Request	.struct
Path	.long ?
Stem	.long ?
StemBytes	.long ?
Alias	.long ?
AliasBytes	.long ?
Dos	.long ?
Emit	.long ?
Context	.long ?
.endstruct
REQUEST_BYTES = Request.Context+4
OK = 0
ERROR = 1
	.priv
Local	.struct
Input	.res 12
Name	.res 12
Archive	.res archive.FRAME_BYTES
.endstruct
LOCAL_BYTES = Local.Archive+archive.FRAME_BYTES
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=Request with resolved NUL path and identifier alias. D0/CCR=0 success,
; 1 transport/archive/allocation failure, or nonzero callback status. Others
; preserved. Emit receives A0=context,A1=alias.suffix,D1=length,A2=exact export,
; D2=length; returns D0/CCR status, preserving other registers. Strings must be
; copied by Emit. All temporary storage is released, including on callback error.
visit	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	lea -LOCAL_BYTES(sp), sp
	movea.l sp, a6
	movea.l sp, a1
	moveq #LOCAL_BYTES/4-1, d0
clear
	clr.l (a1)+
	dbra d0, clear
	movea.l Request.Path(a5), a0
	lea Local.Input(a6), a1
	movea.l Request.Dos(a5), a2
	jsr files.load
	bne.w done
	move.l Local.Input+memory.Block.Pointer(a6), Local.Archive+archive.Frame.Data(a6)
	move.l Local.Input+memory.Block.Used(a6), Local.Archive+archive.Frame.Bytes(a6)
	lea Local.Archive(a6), a0
	jsr archive.read
	bne.w done
	movea.l Local.Archive+archive.Frame.Records+memory.Block.Pointer(a6), a4
	move.l Local.Archive+archive.Frame.Records+memory.Block.Used(a6), d7
next
	tst.l d7
	beq.w good
	cmpi.l #archive.DEF, archive.Record.Kind(a4)
	bne.w advance
	bsr.w duplicate
	beq.w advance
	movea.l archive.Record.Name(a4), a2
	move.l archive.Record.NameBytes(a4), d2
	movea.l a2, a1
	move.l d2, d1
	bsr.w stripStem
	bsr.w identifiers
	bne.w advance
	move.l d1, d0
	add.l Request.AliasBytes(a5), d0
	bcs.w bad
	addq.l #2, d0
	bcs.w bad
	lea Local.Name(a6), a0
	jsr memory.reserve
	bne.w done
	movea.l Local.Name+memory.Block.Pointer(a6), a3
	movea.l Request.Alias(a5), a0
	move.l Request.AliasBytes(a5), d3
aliasCopy
	tst.l d3
	beq.w separator
	move.b (a0)+, (a3)+
	subq.l #1, d3
	bra.w aliasCopy
separator
	move.b #'.', (a3)+
	move.l d1, d3
suffixCopy
	tst.l d3
	beq.w emit
	move.b (a1)+, (a3)+
	subq.l #1, d3
	bra.w suffixCopy
emit
	clr.b (a3)
	add.l Request.AliasBytes(a5), d1
	addq.l #1, d1
	movea.l Request.Context(a5), a0
	movea.l Local.Name+memory.Block.Pointer(a6), a1
	movea.l Request.Emit(a5), a3
	jsr (a3)
	tst.l d0
	bne.w done
advance
	adda.l #archive.RECORD_BYTES, a4
	subi.l #archive.RECORD_BYTES, d7
	bra.w next
good
	moveq #OK, d0
	bra.w done
bad
	moveq #ERROR, d0
done
	move.l d0, -(sp)
	lea Local.Archive(a6), a0
	jsr archive.release
	lea Local.Name(a6), a0
	jsr memory.release
	lea Local.Input(a6), a0
	jsr memory.release
	move.l (sp)+, d0
	lea LOCAL_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; visit
	.priv
; A4=current record. D0/CCR=0 iff an earlier DEF has the exact byte spelling.
; Clobbers D0/D3/A0/A1/A3. The complete decoded record array stays stable.
duplicate	.block
	movea.l Local.Archive+archive.Frame.Records+memory.Block.Pointer(a6), a3
next
	cmpa.l a4, a3
	beq.w different
	cmpi.l #archive.DEF, archive.Record.Kind(a3)
	bne.w advance
	move.l archive.Record.NameBytes(a4), d3
	cmp.l archive.Record.NameBytes(a3), d3
	bne.w advance
	movea.l archive.Record.Name(a4), a0
	movea.l archive.Record.Name(a3), a1
compare
	tst.l d3
	beq.w equal
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w advance
	subq.l #1, d3
	bra.w compare
advance
	adda.l #archive.RECORD_BYTES, a3
	bra.w next
equal
	moveq #0, d0
	rts
different
	moveq #1, d0
	rts
	.bend  ; duplicate

; A1/D1=export, conditionally replace with suffix after stem and first dot.
; ASCII case folding applies only to the candidate stem; A2/D2 stay exact.
; Clobbers D0/D3/D4/A0/A3.
stripStem	.block
	move.l Request.StemBytes(a5), d3
	cmp.l d1, d3
	bhs.w done
	cmpi.b #'.', 0(a1, d3.l)
	bne.w done
	movea.l Request.Stem(a5), a0
	movea.l a1, a3
compare
	tst.l d3
	beq.w matched
	moveq #0, d0
	move.b (a0)+, d0
	bsr.w fold
	move.l d0, d4
	moveq #0, d0
	move.b (a3)+, d0
	cmpi.b #'.', d0
	beq.w done
	bsr.w fold
	cmp.l d4, d0
	bne.w done
	subq.l #1, d3
	bra.w compare
matched
	move.l Request.StemBytes(a5), d3
	addq.l #1, d3
	adda.l d3, a1
	sub.l d3, d1
done
	rts
	.bend  ; stripStem
fold	.block
	cmpi.b #'A', d0
	blo.w done
	cmpi.b #'Z', d0
	bhi.w done
	addi.b #'a'-'A', d0
done
	rts
	.bend  ; fold

; A1/D1=suffix. D0/CCR=0 iff every dot-separated component is an identifier.
; Clobbers D0/D3/D4/A0; empty components and non-ASCII bytes are rejected.
identifiers	.block
	movea.l a1, a0
	move.l d1, d3
	moveq #1, d4
next
	tst.l d3
	beq.w end
	moveq #0, d0
	move.b (a0)+, d0
	subq.l #1, d3
	cmpi.b #'.', d0
	beq.w dot
	cmpi.b #'_', d0
	beq.w accepted
	cmpi.b #'A', d0
	blo.w digit
	cmpi.b #'Z', d0
	bls.w accepted
	cmpi.b #'a', d0
	blo.w bad
	cmpi.b #'z', d0
	bls.w accepted
	bra.w bad
digit
	tst.l d4
	bne.w bad
	cmpi.b #'0', d0
	blo.w bad
	cmpi.b #'9', d0
	bhi.w bad
accepted
	moveq #0, d4
	bra.w next
dot
	tst.l d4
	bne.w bad
	moveq #1, d4
	bra.w next
end
	tst.l d4
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; identifiers
	.endsection
	.endmodule
