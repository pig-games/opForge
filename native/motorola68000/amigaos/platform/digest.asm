; Byte fingerprints used by input-package and incremental-cache validation.
; @opforge-owner: opforge.platform.digest
	.module opforge.platform.digest
	.cpu 68020
	.pub
	.section code, kind=code
; A0=bytes,D0=length. D1/D2=fingerprint. Other registers preserved.
bytes	.block
	move.l #$811c9dc5, d1
	move.l #$9e3779b9, d2
	bra.w update
	.bend  ; bytes

; As bytes, continuing from the supplied D1/D2 fingerprint.
update	.block
	movem.l d0/d3/a0, -(sp)
next
	tst.l d0
	beq.w done
	moveq #0, d3
	move.b (a0)+, d3
	eor.l d3, d1
	mulu.l #16777619, d1
	eor.l d3, d2
	ror.l #5, d2
	add.l d1, d2
	subq.l #1, d0
	bra.w next
done
	movem.l (sp)+, d0/d3/a0
	rts
	.bend  ; update
	.endsection
	.endmodule
