; Candidate ranges for the active assembly session's immutable package.
; @opforge-owner: opforge.packages.candidate_ranges
	.module opforge.packages.candidate_ranges
	.cpu 68020
	.use opforge.packages.format as pkg
	.include "../debug/telemetry_macros.i"
	.priv
; Each distinct byte-sized owner needs one exclusive end row ordinal.
OWNER_LIMIT = 256
; The numeric row range is immutable for one lease. Cache neither a selected
; instruction nor any observation about operands, placement or branch width.
SLOTS = 64
; The register table is independent of the instruction row order. Index
; inclusive spans by the low name byte, retaining duplicates and collisions.
REGISTER_SLOTS = 256
REGISTER_BYTES = 6
REGISTER_LIMIT = 255
RegisterSpanRow	.struct
Count	.byte ?
First	.byte ?
	.endstruct
REGISTER_SPAN_BYTES = RegisterSpanRow.First+1
Span	.struct
Key	.long ?
Owner	.word ?
Resume	.word ?  ; exclusive next owner, zero means uninitialized
First	.word ?
Count	.word ?
	.endstruct
SPAN_BYTES = Span.Count+2
	.section bss, kind=bss
BoundPackage	.res long, 1
OwnerEnds	.res word, OWNER_LIMIT
OwnerCount	.res word, 1
Cursor	.res word, 1
Ranges	.res byte, SLOTS*SPAN_BYTES
RegisterSpans	.res byte, REGISTER_SLOTS*REGISTER_SPAN_BYTES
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
	; Rebinding at the same address invalidates both hits and empty ranges.
	lea Ranges, a2
	moveq #SLOTS-1, d1
clear
	clr.w Span.Resume(a2)
	adda.w #SPAN_BYTES, a2
	dbra d1, clear
	bsr.w buildRegisterSpans
	bne.w done
	move.l a0, BoundPackage
done
	movem.l (sp)+, d0-d4/d6/a0-a2
	rts
	.bend  ; prepare

; A6=admitted package, D1.W=name. A6/D0=first possible register row
; and row count. The caller still checks complete names and register classes.
; D2 clobbered, other registers preserved. CCR unspecified.
registerSpan	.block
	move.l pkg.Header.RegisterCount(a6), d0
	cmpa.l BoundPackage, a6
	bne.w linear
	cmpi.l #REGISTER_LIMIT, d0
	bhi.w linear
	moveq #0, d2
	move.b d1, d2
	adda.l pkg.Header.RegisterRows(a6), a6
	moveq #0, d0
	move.l a1, -(sp)
	lea RegisterSpans, a1
	add.w d2, d2
	move.b RegisterSpanRow.Count(a1, d2.w), d0
	beq.w done
	move.b RegisterSpanRow.First(a1, d2.w), d2
	andi.w #$ff, d2
	mulu.w #REGISTER_BYTES, d2
	adda.l d2, a6
done
	movea.l (sp)+, a1
	rts
linear
	adda.l pkg.Header.RegisterRows(a6), a6
	rts
	.bend  ; registerSpan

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
	; Include the starting owner so next cannot replay an earlier span.
	move.l d2, d0
	lsr.l #8, d0
	eor.l d2, d0
	eor.l d5, d0
	andi.l #SLOTS-1, d0
	mulu.w #SPAN_BYTES, d0
	lea Ranges, a3
	adda.l d0, a3
	.TELEMETRY_COMPACT runtime_profile.compactLookup, #1
	tst.w Span.Resume(a3)
	beq.w search
	cmp.w Span.Owner(a3), d5
	bne.w search
	cmp.l Span.Key(a3), d2
	bne.w search
	move.w Span.Resume(a3), Cursor
	move.w Span.Count(a3), d3
	beq.w done
	move.w Span.First(a3), d0
	mulu.w #pkg.ROW_BYTES, d0
	lea 0(a1, d0.l), a5
	bra.w done
search
	.TELEMETRY_COMPACT runtime_profile.compactPrepare, #1
	move.l d2, Span.Key(a3)
	move.w d5, Span.Owner(a3)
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
	move.w d4, Span.First(a3)
	sub.l d4, d0
	move.l d0, d3
	bra.w publish
advance
	move.l d1, d0  ; the next owner starts at this exclusive end
	cmp.w OwnerCount, d5
	blo.w owner
	moveq #0, d3
publish
	move.w d3, Span.Count(a3)
	move.w d5, Span.Resume(a3)
	move.w d5, Cursor
done
	movem.l (sp)+, d0-d2/d4-d7/a0-a4
	rts
	.bend  ; next
	.priv
; Build against the validated package extent before publishing the lease.
; A0=package. D0/CCR=status, clobbers D1-D4/A1-A2.
buildRegisterSpans	.block
	move.l pkg.Header.RegisterCount(a0), d4
	cmpi.l #REGISTER_LIMIT, d4
	bhi.w good
	lea RegisterSpans, a1
	moveq #REGISTER_SLOTS*REGISTER_SPAN_BYTES/4-1, d0
clear
	clr.l (a1)+
	dbra d0, clear
	tst.l d4
	beq.w good
	move.l pkg.Header.RegisterRows(a0), d0
	btst #0, d0
	bne.w invalid
	cmpi.l #pkg.HEADER_BYTES, d0
	blo.w invalid
	move.l d4, d1
	mulu.w #REGISTER_BYTES, d1
	add.l d0, d1
	bcs.w invalid
	cmp.l pkg.Header.Bytes(a0), d1
	bhi.w invalid
	lea 0(a0, d0.l), a1
	lea RegisterSpans, a2
	moveq #0, d3
row
	moveq #0, d2
	move.b 1(a1), d2  ; low byte of the big-endian name ID
	add.w d2, d2
	tst.b RegisterSpanRow.Count(a2, d2.w)
	bne.w extend
	move.b d3, RegisterSpanRow.First(a2, d2.w)
extend
	addq.w #1, d3
	move.w d3, d1
	sub.b RegisterSpanRow.First(a2, d2.w), d1
	move.b d1, RegisterSpanRow.Count(a2, d2.w)
	adda.w #REGISTER_BYTES, a1
	cmp.w d4, d3
	blo.w row
good
	moveq #0, d0
	rts
invalid
	moveq #1, d0
	rts
	.bend  ; buildRegisterSpans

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
