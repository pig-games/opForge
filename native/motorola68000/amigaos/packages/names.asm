; Preparation-only dictionary spelling views for numeric package identities.
; @opforge-owner: opforge.packages.names
	.module opforge.packages.names
	.cpu 68020
	.use opforge.packages.format as package
	.pub
	.section code, kind=code

; A0=validated capsule. A1=first dictionary cursor, D0 scratch.
begin	.block
	move.l package.Header.Dictionary(a0), d0
	bpl.w rawDictionary
	andi.l #package.DICTIONARY_OFFSET_MASK, d0
	addi.l #package.SHARED_DICTIONARY_BYTES, d0
rawDictionary
	lea 0(a0, d0.l), a1
	rts
	.bend  ; begin

; A0=validated capsule,A1=cursor at a known entry. A2=entry, A1=next.
; D0 is scratch. Sequence order is the selected CPU's original dictionary.
next	.block
	move.l package.Header.Dictionary(a0), d0
	bmi.w shared
	movea.l a1, a2
	moveq #0, d0
	move.w package.DictionaryEntry.Length(a1), d0
	addi.l #package.DICTIONARY_ENTRY_BYTES+1, d0
	andi.l #$fffffffe, d0
	adda.l d0, a1
	rts
shared
	move.l d1, -(sp)
	andi.l #package.DICTIONARY_OFFSET_MASK, d0
	lea 0(a0, d0.l), a2
	moveq #0, d1
	move.w (a1)+, d1
	bmi.w common
	move.l package.Header.DictionaryCount(a0), d0
	add.l d0, d0
	lea package.SHARED_DICTIONARY_BYTES(a2, d0.l), a2
	bra.w offset
common
	movea.l package.CAPSULE_COMMON_POINTER(a0), a2
	andi.w #package.DICTIONARY_REFERENCE_MASK, d1
offset
	adda.l d1, a2
	move.l (sp)+, d1
	rts
	.bend  ; next
; A0=validated package,D0=numeric name ID. D0/CCR=0 found,1 absent;
; A1/D1=first borrowed unqualified dictionary witness/bytes on success.
; Aliases can share an ID: this is not the original source spelling. Other
; registers kept. Shared keyword callers require consistent witness meanings.
; The dictionary has already passed bounds/alignment validation. This view
; belongs to acquisition; runtime records retain the numeric identity only.
spelling	.block
	movem.l d2/d4/a0/a2, -(sp)
	moveq #0, d4
	move.w package.Header.NameCount(a0), d4
	cmp.l d4, d0
	bhs.w absent
	move.l d0, d4
	bsr.w begin
	move.l package.Header.DictionaryCount(a0), d2
scan
	tst.l d2
	beq.w absent
	bsr.w next
	cmp.w package.DictionaryEntry.Name(a2), d4
	bne.w advance
	tst.b package.DictionaryEntry.Qualifier(a2)
	bne.w advance
	moveq #0, d1
	move.w package.DictionaryEntry.Length(a2), d1
	lea package.DICTIONARY_ENTRY_BYTES(a2), a1
	moveq #0, d0
	bra.w done
advance
	subq.l #1, d2
	bra.w scan
absent
	moveq #1, d0
done
	movem.l (sp)+, d2/d4/a0/a2
	tst.l d0
	rts
	.bend  ; spelling
	.endsection
	.endmodule
