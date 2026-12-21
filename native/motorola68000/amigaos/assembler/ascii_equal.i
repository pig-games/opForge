; ASCII spelling equality, included in a caller-owned routine block.
; A0/A1 point to D0 bytes. Return D0/CCR=0 for equal, 1 for different.
; Advance both pointers past the last compared byte. Only D2 is scratch.
; Empty inputs compare equal without a read.
	tst.l d0
	beq.w done
next
	cmpm.b (a0)+, (a1)+
	beq.w matched
	; Only letters may differ by the ASCII case bit.
	move.b -1(a0), d2
	eori.b #$20, d2
	cmp.b -1(a1), d2
	bne.w different
	ori.b #$20, d2
	cmpi.b #'a', d2
	blo.w different
	cmpi.b #'z', d2
	bhi.w different
matched
	subq.l #1, d0
	bne.w next
	bra.w done
different
	moveq #1, d0
done
