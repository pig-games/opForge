; Ordered candidate ranges for preparation and layout.
; @opforge-owner: opforge.packages.candidate_ranges
	.module opforge.packages.candidate_ranges
	.cpu 68020
	.use opforge.packages.format as pkg
	.include "../debug/telemetry_macros.i"
	.priv
; Each distinct byte-sized owner needs one exclusive end row ordinal.
OWNER_LIMIT = 256
Owners	.struct
Count	.word ?  ; zero if empty or unordered
Ends	.res OWNER_LIMIT*2
	.endstruct
	.pub
OWNER_BYTES = Owners.Ends+OWNER_LIMIT*2
	.priv
; Plan a starting row for an exact mnemonic, qualifier and operand shape.
; The package is immutable for one lease. All live predicates, priorities
; and width decisions stay with the encoder.
SLOTS = 128
; One byte per low name byte. Zero is empty, $ff means use the full table.
; A collision includes duplicate names with distinct register classes.
REGISTER_SLOTS = 256
SHARED_SLOT = $ff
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
BoundOwners	.res byte, OWNER_BYTES
Cursor	.res word, 1
Ranges	.res byte, SLOTS*SPAN_BYTES
RegisterIndex	.res byte, REGISTER_SLOTS
	.endsection
	.section code, kind=code
	.pub
; A0=immutable package or zero. A1=caller-owned OWNER_BYTES. Preserve
; all registers. CCR unspecified. Publish only after checking every owner.
; Rebuild on every package change, even if the address stays the same.
indexOwners	.block
	movem.l d0-d6/a1-a3, -(sp)
	movea.l a1, a3
	clr.w Owners.Count(a3)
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
	lea Owners.Ends(a3), a2
	moveq #0, d5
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
	addq.w #1, d5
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
	addq.w #1, d5
	move.w d5, Owners.Count(a3)
done
	movem.l (sp)+, d0-d6/a1-a3
	rts
	.bend  ; indexOwners

; A0=package, or zero to end the layout lease. All registers preserved.
; CCR unspecified. Unordered inputs keep the encoder's linear scan.
prepare	.block
	movem.l d0-d2/d6/a1-a2, -(sp)
	clr.l BoundPackage
	clr.w Cursor
	lea BoundOwners, a1
	bsr.w indexOwners
	tst.w Owners.Count(a1)
	beq.w done
	; Rebinding at the same address invalidates both hits and empty ranges.
	lea Ranges, a2
	moveq #SLOTS-1, d1
clear
	clr.w Span.Resume(a2)
	adda.w #SPAN_BYTES, a2
	dbra d1, clear
	; Publication also covers an optional index over admitted register rows.
	; Larger tables keep the original ordered search.
	move.l pkg.Header.RegisterCount(a0), d6
	cmpi.l #SHARED_SLOT, d6
	bhs.w publish
	lea RegisterIndex, a2
	moveq #REGISTER_SLOTS/4-1, d1
clearRegisterIndex
	clr.l (a2)+
	dbra d1, clearRegisterIndex
	tst.l d6
	beq.w publish
	move.l pkg.Header.RegisterRows(a0), d0
	cmpi.l #pkg.HEADER_BYTES, d0
	blo.w done
	move.l d6, d1
	mulu.w #pkg.REGISTER_BYTES, d1
	add.l d0, d1
	bcs.w done
	cmp.l pkg.Header.Bytes(a0), d1
	bhi.w done
	lea 0(a0, d0.l), a1
	lea RegisterIndex, a2
	moveq #0, d1
	moveq #0, d2
registerRow
	addq.w #1, d1
	move.b 1(a1), d2  ; low byte of big-endian name ID
	tst.b 0(a2, d2.w)
	bne.w collision
	move.b d1, 0(a2, d2.w)
	bra.w nextRegister
collision
	st 0(a2, d2.w)
nextRegister
	adda.w #pkg.REGISTER_BYTES, a1
	cmp.w d6, d1
	blo.w registerRow
publish
	move.l a0, BoundPackage
done
	movem.l (sp)+, d0-d2/d6/a1-a2
	rts
	.bend  ; prepare

; A6=admitted package, D1.W=name. D0=count, A6=first row if nonempty.
; Preserve all other registers. CCR unspecified. Callers still compare the
; complete name and any required class, in package order.
registerSpan	.block
	move.l pkg.Header.RegisterCount(a6), d0
	cmpa.l BoundPackage, a6
	bne.w linear
	cmpi.l #SHARED_SLOT, d0
	bhs.w linear
	move.b d1, d0  ; high bytes zero from the count bound
	move.l a6, -(sp)
	lea RegisterIndex, a6
	move.b 0(a6, d0.w), d0
	movea.l (sp)+, a6
	beq.w done
	cmpi.b #SHARED_SLOT, d0
	beq.w collision
	subq.w #1, d0
	mulu.w #pkg.REGISTER_BYTES, d0
	adda.l pkg.Header.RegisterRows(a6), a6
	adda.l d0, a6
	moveq #1, d0
done
	rts
collision
	move.l pkg.Header.RegisterCount(a6), d0
linear
	adda.l pkg.Header.RegisterRows(a6), a6
	rts
	.bend  ; registerSpan

; A0=package, A5=validated row table, D3=row count, D5=Name/Qualifier/Shape
; packed as in Row. A5/D3=first span, all other registers preserved. CCR
; unspecified. The linear case exposes the entire table exactly once.
first	.block
	cmpa.l BoundPackage, a0
	bne.w linear
	clr.w Cursor
	bra.w next
linear
	move.w BoundOwners+Owners.Count, Cursor
	rts
	.bend  ; first

; Same key and package in D5/A0. A5/D3=next span, D3=0 at exhaustion.
; Preserve all other registers. CCR unspecified. Spans retain package order.
next	.block
	movem.l d0-d2/d4-d7/a1-a3, -(sp)
	moveq #0, d3
	move.l d5, d2
	moveq #0, d5
	move.w Cursor, d5
	cmp.w BoundOwners+Owners.Count, d5
	bhs.w done
	movea.l a0, a1
	adda.l pkg.Header.Rows(a0), a1
	; Include the starting owner so next cannot replay an earlier span.
	move.l d2, d0
	swap d0
	eor.w d2, d0
	move.w d2, d1
	lsr.w #5, d1  ; spread the qualifier above the common shape bits
	eor.w d1, d0
	eor.w d5, d0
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
	lsr.l #8, d2  ; only the mnemonic and qualifier are ordered
	move.w d5, Span.Owner(a3)
	lea BoundOwners+Owners.Ends, a2
	move.l d5, d0
	add.l d0, d0
	adda.l d0, a2
	moveq #0, d0
	tst.w d5
	beq.w owner
	move.w -2(a2), d0
owner
	bsr.w ownerSpan
	beq.w advance
	; Shapes need not be contiguous. Skip only a provably irrelevant prefix.
	; A diagnostic applies to every shape and must keep its original priority.
	move.l Span.Key(a3), d3
prefix
	cmp.l pkg.Row.Name(a5), d3
	beq.w usable
	cmpi.b #pkg.RECIPE_DIAGNOSTIC, pkg.Row.Recipe(a5)
	beq.w usable
	adda.w #pkg.ROW_BYTES, a5
	addq.l #1, d4
	cmp.l d4, d0
	bhi.w prefix
	bra.w advance
usable
	move.w d4, Span.First(a3)
	sub.l d4, d0
	move.l d0, d3
	bra.w publish
advance
	move.l d1, d0  ; the next owner starts at this exclusive end
	cmp.w BoundOwners+Owners.Count, d5
	blo.w owner
	moveq #0, d3
publish
	move.w d3, Span.Count(a3)
	move.w d5, Span.Resume(a3)
	move.w d5, Cursor
done
	movem.l (sp)+, d0-d2/d4-d7/a1-a3
	rts
	.bend  ; next

; A0=package, A1=its caller-owned index or zero. D0=packed Row key,
; D1.W=zero initially, then the returned resume ordinal. A5/D5 initially
; span the checked full table. Return A5/D5=next matching span, D0.W=next
; owner or zero at exhaustion. Other registers preserved. CCR unspecified.
; Preparation needs all shapes, including rows before a diagnostic. Its
; caller owns the cursor, independent of the layout lease and shape cache.
keySpan	.block
	movem.l d1-d4/d6-d7/a1-a3, -(sp)
	move.l d0, d2
	move.l a1, d0
	beq.w done  ; unindexed caller retains the full table
	movea.l a1, a3
	moveq #0, d0
	tst.w Owners.Count(a3)
	beq.w done
	lsr.l #8, d2
	movea.l a0, a1
	adda.l pkg.Header.Rows(a0), a1
	moveq #0, d5
	move.w d1, d5
	cmp.w Owners.Count(a3), d5
	bhs.w empty
	lea Owners.Ends(a3), a2
	move.w d5, d1
	add.w d1, d1
	adda.w d1, a2
	tst.w d5
	beq.w owner
	move.w -2(a2), d0
owner
	bsr.w ownerSpan
	bne.w found
	move.l d1, d0
	cmp.w Owners.Count(a3), d5
	blo.w owner
empty
	moveq #0, d5
	moveq #0, d0
	bra.w done
found
	sub.l d4, d0
	cmp.w Owners.Count(a3), d5
	blo.w resume
	moveq #0, d5
resume
	exg d0, d5
done
	movem.l (sp)+, d1-d4/d6-d7/a1-a3
	rts
	.bend  ; keySpan
	.priv
; A1=table, A2=next owner end, D5=owner cursor, D0=owner start,
; D2=24-bit mnemonic and qualifier. Advance A2/D5. D1=exclusive owner
; end. On a hit, A5=first row and [D4,D0) is its complete key range.
; Z means no hit. Clobbers D3/D6/D7.
ownerSpan	.block
	moveq #0, d1
	move.w (a2)+, d1
	addq.w #1, d5
	bsr.w lowerBound
	cmp.l d1, d0
	beq.w absent
	move.l d0, d4
	mulu.w #pkg.ROW_BYTES, d0
	lea 0(a1, d0.l), a5
	move.l pkg.Row.Name(a5), d0
	lsr.l #8, d0
	cmp.l d2, d0
	bne.w absent
	move.l d4, d0
	addq.l #1, d2
	bsr.w lowerBound
	subq.l #1, d2
	tst.l d0
	rts
absent
	moveq #0, d0
	rts
	.bend  ; ownerSpan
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
