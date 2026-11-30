; In-place ordering of caller-owned ordinals and longword pairs.
; @opforge-owner: opforge.assembler.output.ordinal_sort
	.module opforge.assembler.output.ordinal_sort
	.cpu 68020
	.pub
.ifdef OPFORGE_LINK_HUNK_SERVICES
	.priv
	.linklib "../../opforge-hunk.lib", sortFromArchive=opforge.assembler.output.ordinal_sort.sort
	.linklib "../../opforge-hunk.lib", sortLongPairsBySecondFromArchive=opforge.assembler.output.ordinal_sort.sortLongPairsBySecond
	.linklib "../../opforge-hunk.lib", listingSymbolsFromArchive=opforge.assembler.output.ordinal_sort.listingSymbols
	.section code, kind=code
	.pub
; The dispatch entries form one public veneer table with ordinary fragment addresses.
sort
	jmp sortFromArchive
sortLongPairsBySecond
	jmp sortLongPairsBySecondFromArchive
listingSymbols
	jmp listingSymbolsFromArchive
	.endsection
.else
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_sort_code, kind=code
.else
	.section code, kind=code
.endif
; A0=mutable longword ordinal array, D0=count, A1=compare callback, A2=context.
; Callback takes A0=context, D1/D2=ordinals and returns D0=status, D3=-1/0/+1.
; It preserves all other registers. Array order can be partial on failure.
; D0/CCR=0 or 1, all other registers preserved.
sort	.block
	move.l a5, -(sp)
	suba.l a5, a5
	bsr.w sortRecords
	movea.l (sp)+, a5
	rts
	.bend  ; sort

; A0=mutable array of two-longword records, D0=count. Sort by the unsigned
; second longword and move each complete record. D0/CCR=status; others preserved.
sortLongPairsBySecond	.block
	movem.l a1/a5, -(sp)
	lea compareUnsigned(pc), a1
	movea.w #4, a5
	bsr.w sortRecords
	movem.l (sp)+, a1/a5
	rts
	.bend  ; sortLongPairsBySecond

	.priv
; Shared heap traversal. A5 is the byte offset of the comparison key.
sortRecords	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a0, a4
	movea.l a1, a3
	move.l d0, d7
	beq.w good
	cmpi.l #$3fffffff, d7
	bhi.w bad
	move.l a0, d1
	beq.w bad
	lsl.l #2, d0
	cmpa.w #0, a5
	beq.w extent
	add.l d0, d0
	bcs.w bad
extent
	add.l d1, d0
	bcs.w bad
	cmpi.l #1, d7
	beq.w good
	move.l a3, d0
	beq.w bad
	move.l d7, d6
	lsr.l #1, d6
build
	subq.l #1, d6
	move.l d6, d1
	move.l d7, d2
	bsr.w sift
	bne.w done
	tst.l d6
	bne.w build
extract
	subq.l #1, d7
	moveq #0, d1
	move.l d7, d2
	bsr.w exchange
	move.l d7, d2
	bsr.w sift
	bne.w done
	cmpi.l #1, d7
	bhi.w extract
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; sortRecords

	.pub
; Same input/output ABI as sort, with A1 a listing symbol name reader.
; Read A0=context,D1=ordinal -> D0=status,A0=name pointer,D1=name bytes.
; Reader preserves other registers. Both borrowed names remain valid through
; paired reads, and must stay immutable while compared. No allocation here.
listingSymbols	.block
	movem.l a1-a2, -(sp)
	move.l a2, -(sp)
	move.l a1, -(sp)
	movea.l sp, a2
	lea compareListing(pc), a1
	bsr.w sort
	lea 8(sp), sp
	movem.l (sp)+, a1-a2
	rts
	.bend  ; listingSymbols

	.priv
; D1=root index, D2=heap length, A2=context, A3=callback, A4=array.
sift	.block
	movem.l d4-d6, -(sp)
	move.l d1, d5
	move.l d2, d6
next
	move.l d5, d4
	add.l d4, d4
	addq.l #1, d4
	cmp.l d6, d4
	bhs.w good
	move.l d4, d1
	move.l d4, d2
	addq.l #1, d2
	cmp.l d6, d2
	bhs.w chosen
	bsr.w compareAt
	bne.w done
	tst.l d3
	bge.w chosen
	addq.l #1, d4
chosen
	move.l d5, d1
	move.l d4, d2
	bsr.w compareAt
	bne.w done
	tst.l d3
	bge.w good
	move.l d5, d1
	move.l d4, d2
	bsr.w exchange
	move.l d4, d5
	bra.w next
good
	moveq #0, d0
done
	movem.l (sp)+, d4-d6
	tst.l d0
	rts
	.bend  ; sift

; Compare the two array positions in D1/D2 through the borrowed callback.
compareAt	.block
	lsl.l #2, d1
	lsl.l #2, d2
	cmpa.w #0, a5
	beq.w ordinal
	add.l d1, d1
	add.l d2, d2
	move.l 4(a4, d1.l), d1
	move.l 4(a4, d2.l), d2
	bra.w compare
ordinal
	move.l 0(a4, d1.l), d1
	move.l 0(a4, d2.l), d2
compare
	movea.l a2, a0
	jsr (a3)
	tst.l d0
	rts
	.bend  ; compareAt

; Exchange D1/D2 positions. Preserve the indices so extract can sift root D1.
exchange	.block
	move.l d1, d0
	move.l d2, d3
	lsl.l #2, d0
	lsl.l #2, d3
	cmpa.w #0, a5
	beq.w firstLong
	add.l d0, d0
	add.l d3, d3
	movea.l 4(a4, d0.l), a0
	movea.l 4(a4, d3.l), a1
	move.l a1, 4(a4, d0.l)
	move.l a0, 4(a4, d3.l)
firstLong
	movea.l 0(a4, d0.l), a0
	movea.l 0(a4, d3.l), a1
	move.l a1, 0(a4, d0.l)
	move.l a0, 0(a4, d3.l)
	rts
	.bend  ; exchange

; Compare two unsigned longwords in D1/D2 using the sorter callback ABI.
compareUnsigned	.block
	moveq #0, d0
	moveq #0, d3
	cmp.l d2, d1
	beq.w done
	blo.w less
	moveq #1, d3
	rts
less
	moveq #-1, d3
done
	rts
	.bend  ; compareUnsigned

ListingRead	.struct
Reader	.long ?
Context	.long ?
.endstruct

; Match Rust listing order: ASCII uppercase key, exact name, producer ordinal.
; D7 retains the first exact byte difference while checking the uppercase key.
compareListing	.block
	movem.l d1-d2/d4-d7/a0-a4, -(sp)
	move.l d1, d5
	move.l d2, d6
	movea.l ListingRead.Reader(a0), a3
	movea.l ListingRead.Context(a0), a2
	move.l a3, d0
	beq.w bad
	bsr.w readName
	bne.w done
	movea.l a0, a4
	move.l d1, d4
	move.l d6, d1
	bsr.w readName
	bne.w done
	movea.l a0, a1
	move.l d1, d2
	moveq #0, d7
next
	tst.l d4
	beq.w firstEnd
	tst.l d2
	beq.w greater
	moveq #0, d1
	move.b (a4)+, d1
	moveq #0, d3
	move.b (a1)+, d3
	tst.l d7
	bne.w fold
	move.l d1, d7
	sub.l d3, d7
fold
	bsr.w uppercase
	exg d1, d3
	bsr.w uppercase
	exg d1, d3
	cmp.l d3, d1
	blo.w less
	bhi.w greater
	subq.l #1, d4
	subq.l #1, d2
	bra.w next
firstEnd
	tst.l d2
	bne.w less
	tst.l d7
	bmi.w less
	bgt.w greater
	cmp.l d6, d5
	blo.w less
	bhi.w greater
	moveq #0, d3
	bra.w good
less
	moveq #-1, d3
	bra.w good
greater
	moveq #1, d3
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/d4-d7/a0-a4
	tst.l d0
	rts
	.bend  ; compareListing

; A2=context, A3=name reader, D1=ordinal. A0/D1=name view, D0/CCR=status.
readName	.block
	movea.l a2, a0
	jsr (a3)
	tst.l d0
	bne.w bad
	tst.l d1
	beq.w done
	move.l a0, d0
	beq.w bad
	add.l d1, d0
	bcs.w bad
	moveq #0, d0
done
	rts
bad
	moveq #1, d0
	rts
	.bend  ; readName

uppercase	.block
	cmpi.b #'a', d1
	blo.w done
	cmpi.b #'z', d1
	bhi.w done
	subi.b #32, d1
done
	rts
	.bend  ; uppercase
	.endsection
.endif
	.endmodule
