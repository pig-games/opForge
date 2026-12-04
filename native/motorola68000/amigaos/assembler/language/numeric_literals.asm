; Shared core u32 literal policy; no CPU scanner or source grammar.
; @opforge-owner: opforge.assembler.language.numeric_literals
	.module opforge.assembler.language.numeric_literals
	.cpu 68020
	.use opforge.vm.tkvm.runtime as tokenizer
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=exact literal spelling,D0=bytes. D0/CCR=0 success,1 malformed/range;
; D1=u32 on success, zero on failure. Other registers preserved.
parse	.block
	movem.l d2/a1, -(sp)
	lea Rules(pc), a1
	move.l #RULE_BYTES, d1
	jsr tokenizer.normalizeLiteral
	tst.l d0
	bne.w bad
	tst.l d1
	bne.w bad
	move.l d2, d1
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2/a1
	tst.l d0
	rts
	.bend  ; parse
	.priv
; NormalizeNumbers operands: underscores/casefold; ordered core literals.
; B is binary when possible, otherwise hexadecimal, matching parse_number_text.
Rules
	.byte 3, 9
	.byte 1, 0, 16, 1, "$"
	.byte 1, 0, 2, 1, "%"
	.byte 0, 1, 16, 1, "H"
	.byte 0, 1, 2, 0, "B"
	.byte 0, 1, 16, 1, "B"
	.byte 0, 1, 8, 1, "O"
	.byte 0, 1, 8, 1, "Q"
	.byte 0, 1, 10, 1, "D"
	.byte 0, 0, 10, 1
RULE_BYTES = $-Rules
	.align 2
	.endsection
	.endmodule
