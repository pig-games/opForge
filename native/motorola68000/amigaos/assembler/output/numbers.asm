; Bounded numeric text shared by artifact names and map rendering.
; @opforge-owner: opforge.assembler.output.numbers
	.module opforge.assembler.output.numbers
	.cpu 68020
	.include "../../debug/memory_telemetry.i"
	.pub
ADDRESS_BYTES = 8
DECIMAL_BYTES = 20
	.section code, kind=code
; A0=destination,D0=u32,D1=capacity. D0/status,D1=bytes; others preserved.
; Uppercase, exactly4/6/8 digits. No terminator, prefix or partial failure write.
address	.block
	movem.l d2-d4/a1-a2, -(sp)
	move.l d0, d4
	moveq #4, d2
	cmpi.l #$ffff, d0
	bls.w widthReady
	moveq #6, d2
	cmpi.l #$ffffff, d0
	bls.w widthReady
	moveq #8, d2
widthReady
	cmp.l d1, d2
	bhi.w bad
	move.l d2, d1
	movea.l a0, a1
	adda.l d2, a1
	lea HexDigits(pc), a2
next
	move.l d4, d3
	andi.l #15, d3
	move.b 0(a2, d3.w), -(a1)
	lsr.l #4, d4
	subq.l #1, d2
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a1-a2
	tst.l d0
	rts
	.bend  ; address

; A0=destination,D0/D1=unsigned high/low64,D2=capacity.
; D0/status,D1=bytes; others preserved. All64 bits supported, including2^32.
; Four base65536 limbs use bounded word division; no host numeric formatting.
decimal	.block
	movem.l d2-d7/a1-a3, -(sp)
	lea -28(sp), sp
	move.l d0, (sp)
	move.l d1, 4(sp)
	movea.l sp, a3
	lea 28(sp), a2
	moveq #0, d7
nextDigit
	.MEMORY_WORK #1, #1
	movea.l a3, a1
	moveq #0, d4
	moveq #3, d6
limb
	move.l d4, d3
	swap d3
	move.w (a1), d3
	divu.w #10, d3
	move.w d3, (a1)+
	swap d3
	moveq #0, d4
	move.w d3, d4
	dbra d6, limb
	addi.b #'0', d4
	move.b d4, -(a2)
	addq.l #1, d7
	move.l (a3), d3
	or.l 4(a3), d3
	bne.w nextDigit
	cmp.l d2, d7
	bhi.w bad
	move.l d7, d1
	movea.l a0, a1
copy
	move.b (a2)+, (a1)+
	subq.l #1, d7
	bne.w copy
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	lea 28(sp), sp
	movem.l (sp)+, d2-d7/a1-a3
	tst.l d0
	rts
	.bend  ; decimal
HexDigits	.byte "0123456789ABCDEF"
	.align 2
	.endsection
	.endmodule
