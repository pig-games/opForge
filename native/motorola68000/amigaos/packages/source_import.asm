; Source profile policy. The generic reader requests an optional import.
; @opforge-owner: opforge.packages.source_import
	.module opforge.packages.source_import
	.cpu 68020
	.use opforge.packages.source_profiles as profiles
	.use opforge.packages.format as package
	.use opforge.packages.names as names
	.use opforge.platform.digest as digest
	.pub
MODULE_BYTES = 10
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0/D0=physical source/bytes,D1=effective profile,A1=package. A0/D1=optional
; import and its length. Preserve all other registers; D0/CCR=status.
required	.block
	movem.l d2-d6/a1-a5, -(sp)
	cmpi.w #profiles.MOT, d1
	bne.w none
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	movea.l a1, a0
	bsr.w family
	bne.w none
	bsr.w nextWord
	beq.w none
	movea.l a0, a5
	bsr.w find
	tst.l d0
	bne.w found
	cmpi.b #'.', (a5)
	beq.w none
	bsr.w nextWord
	beq.w none
	bsr.w find
	tst.l d0
	beq.w none
found
	cmpi.l #12, d0
	beq.w none
	lea ImportText(pc), a0
	moveq #ImportEnd-ImportText, d1
	bra.w done
none
	suba.l a0, a0
	moveq #0, d1
done
	movem.l (sp)+, d2-d6/a1-a5
	moveq #0, d0
	rts
	.bend  ; required
ModuleName	.byte "compat.mot", 0
; Import only admitted standard forms. Instruction overrides, aliases and
; other exported helpers require an authored selection.
ImportText	.byte ".use compat.mot ("
ImportNames	.byte "INCLUDE,INCBIN,EVEN,CNOP,DC.B,DC.W,DC.L,DCB.B,DCB.W,DCB.L,DS.B,DS.W,DS.L"
IMPORT_NAMES_BYTES = $-ImportNames
	.byte ")"
ImportEnd
	.byte 0
	.align 2
	.include "source_review.i"
	.include "source_validation.i"
	.priv
	.include "source_operands.i"
; A2/A3=cursor/end. A0/D0=bounded word/bytes, A2 advanced.
nextWord	.block
skip
	cmpa.l a3, a2
	bhs.w begin
	cmpi.b #' ', (a2)
	bhi.w begin
	addq.l #1, a2
	bra.w skip
begin
	movea.l a2, a0
scan
	cmpa.l a3, a2
	bhs.w done
	cmpi.b #' ', (a2)
	bls.w done
	cmpi.b #';', (a2)
	beq.w done
	addq.l #1, a2
	bra.w scan
done
	move.l a2, d0
	sub.l a0, d0
	rts
	.bend  ; nextWord

; A0/D0=keyword/length. Return rule ID or zero. Preserve A2/A3.
find	.block
	lea Rules(pc), a1
row
	moveq #0, d2
	move.b (a1)+, d2
	beq.w absent
	moveq #0, d1
	move.b (a1)+, d1
	cmp.l d1, d0
	bne.w next
	moveq #0, d3
letter
	move.b 0(a0, d3.l), d4
	ori.b #$20, d4
	cmp.b 0(a1, d3.l), d4
	bne.w next
	addq.l #1, d3
	cmp.l d1, d3
	blo.w letter
	move.l d2, d0
	rts
next
	adda.l d1, a1
	bra.w row
absent
	moveq #0, d0
	rts
	.bend  ; find
Rules
	.byte 1, 4, "even"
	.byte 2, 4, "cnop"
	.byte 3, 7, "include"
	.byte 3, 6, "incbin"
	.byte 4, 4, "dc.b"
	.byte 5, 4, "dc.w"
	.byte 6, 4, "dc.l"
	.byte 7, 5, "dcb.b"
	.byte 8, 5, "dcb.w"
	.byte 9, 5, "dcb.l"
	.byte 10, 4, "ds.b"
	.byte 10, 4, "ds.w"
	.byte 10, 4, "ds.l"
	.byte 11, 10, ".statement"
	.byte 11, 6, ".macro"
	.byte 11, 8, ".segment"
	.byte 11, 4, ".for"
	.byte 11, 3, ".if"
; Reserved spellings cannot serve as aliases for different operations.
	.byte 12, 2, "ds"
	.byte 12, 3, "dcb"
	.byte 12, 7, "section"
	.byte 12, 4, "chip"
	.byte 12, 3, "bss"
	.byte 12, 4, "xdef"
	.byte 12, 4, "xref"
	.byte 12, 5, "macro"
	.byte 12, 4, "endm"
	.byte 12, 2, "if"
	.byte 12, 3, "ifd"
	.byte 12, 4, "ifnd"
	.byte 12, 4, "ifeq"
	.byte 12, 4, "ifne"
	.byte 12, 4, "else"
	.byte 12, 4, "endc"
	.byte 12, 5, "endif"
	.byte 0
	.align 2
	.endsection
	.endmodule
