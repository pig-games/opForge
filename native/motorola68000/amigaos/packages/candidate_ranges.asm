; Candidate ranges for the active assembly session's immutable package.
; @opforge-owner: opforge.packages.candidate_ranges
	.module opforge.packages.candidate_ranges
	.cpu 68020
	.use opforge.packages.format as pkg
	.priv
; Each distinct byte-sized owner needs one exclusive end row ordinal.
OWNER_LIMIT = 256
	.section bss, kind=bss
BoundPackage	.res long, 1
OwnerEnds	.res word, OWNER_LIMIT
OwnerCount	.res word, 1
Cursor	.res word, 1
	.endsection
	.section code, kind=code
	.pub
; A0=package, or zero to end the lease. All registers preserved; CCR unspecified.
; Publish only after checking the complete table. Unordered or unconfigured
; inputs still use the encoder's linear scan and ordinary validation.
prepare	.block
	movem.l d0-d4/d6/a0-a2, -(sp)
	clr.l BoundPackage
	clr.w OwnerCount
	clr.w Cursor
	move.l a0, d0
	beq.w done
	cmpi.l #pkg.MAGIC, pkg.Header.Magic(a0)
	bne.w done
	move.l pkg.Header.RowCount(a0), d6
	beq.w done
	cmpi.l #$ffff, d6
	bhi.w done
	move.l pkg.Header.Rows(a0), d0
	cmpi.l #pkg.HEADER_BYTES, d0
	blo.w done
	btst #0, d0
	bne.w done
	move.l d6, d1
	mulu.w #pkg.ROW_BYTES, d1
	add.l d0, d1
	bcs.w done
	cmp.l pkg.Header.Bytes(a0), d1
	bhi.w done
	lea 0(a0, d0.l), a1
	lea OwnerEnds, a2
	moveq #0, d1
	move.b pkg.Row.Owner(a1), d1
	moveq #0, d2  ; preceding numeric mnemonic/qualifier key
	moveq #0, d3  ; ordinal of the row under examination
row
	moveq #0, d4
	move.b pkg.Row.Owner(a1), d4
	cmp.l d1, d4
	blo.w done
	beq.w sameOwner
	move.w d3, (a2)+
	addq.w #1, OwnerCount
	move.l d4, d1
	moveq #0, d2
sameOwner
	; Big-endian Row begins with Name.word, Qualifier.byte, Shape.byte.
	move.l pkg.Row.Name(a1), d0
	lsr.l #8, d0
	cmp.l d2, d0
	blo.w done
	move.l d0, d2
	adda.w #pkg.ROW_BYTES, a1
	addq.l #1, d3
	cmp.l d6, d3
	blo.w row
	move.w d3, (a2)
	addq.w #1, OwnerCount
	move.l a0, BoundPackage
done
	movem.l (sp)+, d0-d4/d6/a0-a2
	rts
	.bend  ; prepare

; A0=package, A5=validated row table, D3=row count, D6.W=name, D7.B=qualifier.
; Set A5/D3 to the first candidate span, preserving all other registers.
; The linear case exposes the entire table exactly once.
first	.block
	move.w OwnerCount, Cursor
	cmpa.l BoundPackage, a0
	bne.w linear
	clr.w Cursor
	bra.w next
linear
	rts
	.bend  ; first

; Same key and package in A0/D6/D7. A5/D3=next span, D3=0 at exhaustion.
; All candidates within a span remain in their original package order.
next	.block
	movem.l d0-d2/d4-d7/a0-a4, -(sp)
	moveq #0, d3
	moveq #0, d5
	move.w Cursor, d5
	cmp.w OwnerCount, d5
	bhs.w done
	move.l d6, d2
	andi.l #$ffff, d2
	lsl.l #8, d2
	move.b d7, d2
	movea.l a0, a1
	adda.l pkg.Header.Rows(a0), a1
	lea OwnerEnds, a2
	move.l d5, d0
	add.l d0, d0
	adda.l d0, a2
	moveq #0, d0
	tst.w d5
	beq.w owner
	move.w -2(a2), d0
owner
	moveq #0, d1
	move.w (a2)+, d1
	addq.w #1, d5
	bsr.w lowerBound
	cmp.l d1, d0
	beq.w advance
	move.l d0, d4
	mulu.w #pkg.ROW_BYTES, d0
	lea 0(a1, d0.l), a5
	move.l pkg.Row.Name(a5), d0
	lsr.l #8, d0
	cmp.l d2, d0
	bne.w advance
	move.l d4, d0
	addq.l #1, d2
	bsr.w lowerBound
	sub.l d4, d0
	move.l d0, d3
	bra.w publish
advance
	move.l d1, d0  ; the next owner starts at this exclusive end
	cmp.w OwnerCount, d5
	blo.w owner
	moveq #0, d3
publish
	move.w d5, Cursor
done
	movem.l (sp)+, d0-d2/d4-d7/a0-a4
	rts
	.bend  ; next
	.priv
; A1=table, D0/D1=half-open ordinal range, D2=packed 24-bit key.
; Return the first ordinal with key >= D2, or the exclusive end.
lowerBound	.block
	move.l d1, d7
loop
	cmp.l d7, d0
	bhs.w done
	move.l d7, d6
	add.l d0, d6
	lsr.l #1, d6
	move.l d6, d3
	mulu.w #pkg.ROW_BYTES, d3
	move.l pkg.Row.Name(a1, d3.l), d3
	lsr.l #8, d3
	cmp.l d2, d3
	bhs.w upper
	move.l d6, d0
	addq.l #1, d0
	bra.w loop
upper
	move.l d6, d7
	bra.w loop
done
	rts
	.bend  ; lowerBound
	.endsection
	.endmodule
