; Part of opforge.assembler.prepare.frontend.
; The package owns spellings and roles. This index borrows its entries until
; the next package switch. The scratch layout and capacity stay with the owner.
	.priv

; A4=validated capsule, A6=scratch with room for its dictionary.
; Preserve A4-A6. The cursor handles both shared and inline dictionary entries.
buildDictionary	.block
	lea PACKAGE_BUCKETS(a6), a0
	move.l #DICTIONARY_BUCKETS-1, d0
clearBuckets
	clr.l (a0)+
	dbra d0, clearBuckets
	movea.l a4, a0
	jsr names.begin
	move.l a4, PACKAGE_BASE(a6)
	move.l package.Header.DictionaryCount(a4), d6
	move.l d6, DICTIONARY_COUNT(a6)
	movea.l a6, a3
	adda.l #SCRATCH_BYTES, a3
collect
	tst.l d6
	beq.w indexDictionary
	jsr names.next
	move.l a2, d2
	sub.l a4, d2
	move.l d2, Node.Entry(a3)
	addq.l #NODE_BYTES, a3
	subq.l #1, d6
	bra.w collect
; Prepend in reverse so equal spellings keep their original first-match order.
indexDictionary
	move.l DICTIONARY_COUNT(a6), d6
indexLoop
	tst.l d6
	beq.w done
	subq.l #NODE_BYTES, a3
	movea.l a4, a2
	adda.l Node.Entry(a3), a2
	moveq #0, d0
	move.w package.DictionaryEntry.Length(a2), d0
	lea package.DICTIONARY_ENTRY_BYTES(a2), a0
	bsr.w dictionaryBucket
	move.l d7, Node.Next(a3)
	move.l a3, d0
	sub.l a6, d0
	move.l d0, (a1)
	subq.l #1, d6
	bra.w indexLoop
done
	rts
	.bend  ; buildDictionary

; A0/D0=bytes/count, A6=scratch. A1=bucket slot, D7=head offset or zero.
; ASCII case-insensitive hash. D0-D3/A0 scratch.
dictionaryBucket	.block
	moveq #0, d1
	tst.l d0
	beq.w done
	moveq #0, d2
loop
	move.b (a0)+, d2
	cmpi.b #'A', d2
	blo.w ready
	cmpi.b #'Z', d2
	bhi.w ready
	addi.b #32, d2
ready
	move.l d1, d3
	lsl.l #5, d1
	add.l d3, d1
	add.l d2, d1
	subq.l #1, d0
	bne.w loop
done
	andi.l #DICTIONARY_BUCKETS-1, d1
	lsl.l #2, d1
	lea PACKAGE_BUCKETS(a6), a1
	adda.l d1, a1
	move.l (a1), d7
	rts
	.bend  ; dictionaryBucket

; A2/D6=query, A6=scratch, D7=next node offset. A3=matched entry on
; D0/CCR=0, D0=1 if exhausted. D2/A0-A1 scratch. Leave D7 at the successor
; so the caller can reject an inapplicable role and resume the same chain.
nextDictionaryMatch	.block
next
	tst.l d7
	beq.w absent
	movea.l PACKAGE_BASE(a6), a3
	adda.l Node.Entry(a6, d7.l), a3
	move.l Node.Next(a6, d7.l), d7
	cmp.w package.DictionaryEntry.Length(a3), d6
	bne.w next
	movea.l a2, a0
	lea package.DICTIONARY_ENTRY_BYTES(a3), a1
	move.l d6, d0
	bsr.w equal
	bne.w next
	rts
absent
	moveq #1, d0
	rts
	.bend  ; nextDictionaryMatch

; Read-only package dictionary lookup. A0/D0=bounded bytes,A1=scratch.
; D0=0 found/1 absent,D1=name,D2=qualifier,D3=roles; CCR=D0.
; Preserve D4-D7/A2-A6. No source symbols or scope state are touched.
lookupPackage	.block
	moveq #0, d3
	bra.w lookupDictionary
	.bend  ; lookupPackage

; Same dictionary lookup for package-owned state argument spellings.
; This callback preserves the original dictionary-owner borrow in A1.
lookupStateArgument	.block
	movem.l d2-d3/a1, -(sp)
	moveq #-1, d3
	bsr.w lookupDictionary
	movem.l (sp)+, d2-d3/a1
	tst.l d0
	rts
	.bend  ; lookupStateArgument

lookupDictionary	.block
	movem.l d5-d7/a2-a3/a6, -(sp)
	move.l d3, d5
	movea.l a1, a6
	movea.l a0, a2
	move.l d0, d6
	bsr.w dictionaryBucket
next
	bsr.w nextDictionaryMatch
	bne.w done
	btst #package.DICTIONARY_STATE_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	sne d0
	cmp.b d5, d0
	bne.w next
	btst #package.DICTIONARY_CPU_ARGUMENT_BIT, package.DictionaryEntry.Roles(a3)
	bne.w next
	moveq #0, d1
	move.w package.DictionaryEntry.Name(a3), d1
	moveq #0, d2
	move.b package.DictionaryEntry.Qualifier(a3), d2
	moveq #0, d3
	move.b package.DictionaryEntry.Roles(a3), d3
	moveq #0, d0
done
	movem.l (sp)+, d5-d7/a2-a3/a6
	tst.l d0
	rts
	.bend  ; lookupDictionary

	.pub
; A0/D0=bounded spelling, A1=configured scratch for the active package.
; D0/CCR=1 on any plain entry with instruction rows, zero if absent.
; Preserve all other registers. Equal entries can have different roles.
hasInstruction	.block
	movem.l d1-d3/d6-d7/a0-a4/a6, -(sp)
	move.l d0, d6
	beq.w absent
	movea.l a1, a6
	movea.l a0, a2
	bsr.w dictionaryBucket
entry
	bsr.w nextDictionaryMatch
	bne.w absent
	tst.b package.DictionaryEntry.Roles(a3)
	bne.w entry
	move.w package.DictionaryEntry.Name(a3), d3
	; Shared directive spellings may also be in the dictionary.
	movea.l PACKAGE_BASE(a6), a4
	move.l package.Header.RowCount(a4), d2
	adda.l package.Header.Rows(a4), a4
instruction
	tst.l d2
	beq.w entry
	cmp.w package.Row.Name(a4), d3
	beq.w found
	adda.w #package.ROW_BYTES, a4
	subq.l #1, d2
	bra.w instruction
found
	moveq #1, d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/d6-d7/a0-a4/a6
	rts
	.bend  ; hasInstruction
	.priv
