; Disjoint block relocation for the opt-in 68080 build.
; @opforge-owner: opforge.platform.copy_68080
	.module opforge.platform.copy_68080
	.cpu 68080
	.section code, kind=code
	.pub

; Copy D2 bytes from A0 to a disjoint destination at A1.
; A0/A1 advance. D0, D1, D2 and CCR are clobbered.
disjoint	.block
	tst.l d2
	beq.w done
	; Peel to an 8-byte destination when enough bytes remain for a quad.
	cmpi.l #16, d2
	blo.w tail
align
	move.l a1, d0
	andi.l #7, d0
	beq.w aligned
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bra.s align
aligned
	move.l d2, d1
	lsr.l #3, d1
	andi.l #7, d2
quad
	move.l (a0)+, (a1)+
	move.l (a0)+, (a1)+
	subq.l #1, d1
	bne.s quad
	tst.l d2
	beq.s done
tail
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.s tail
done
	rts
	.bend  ; disjoint
	.endsection
	.endmodule
