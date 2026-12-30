; A4/A5=cursor/exclusive end. D0 and NZVC report status. Only D0, D1,
; A4 and CCR may change. Short reads consume exactly the available prefix.
	.pub
STATUS_OK = 0
STATUS_MALFORMED = 1
	.priv

; Compare the last permitted start without changing X. The size check
; excludes subtraction wrap even for an empty program at address zero.
CHECK_WIDTH	.macro width, shortRead
	cmpa.l #.width, a5
	blo.s .shortRead
	subq.l #.width, a5
	cmpa.l a5, a4
	addq.l #.width, a5
	bhi.s .shortRead
	.endmacro

	.section code, kind=code
	.pub
; Return one unsigned byte in D1. Preserve X and, on failure, D1 and A4.
byte	.block
	cmpa.l a5, a4
	bhs.s bad
	.LOAD_BYTE
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; byte

; Return an unsigned LE16. The original LSL clears X on a complete word.
; On shortage leave the first byte in D1, or its input if no byte was read.
wordLe	.block
	.CHECK_WIDTH 2, shortRead
	moveq #0, d1
	.LOAD_WORD
	sub.l d0, d0
	rts
shortRead
	bsr.s byte
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; wordLe

; Return an LE32. On shortage the last successful byte or word survives
; in D1. Only a completed low word clears X, including a two-byte prefix.
longLe	.block
	.CHECK_WIDTH 4, shortRead
	.LOAD_LONG
	sub.l d0, d0
	rts
shortRead
	bsr.s wordLe
	bne.s done
	bra.s wordLe
done
	rts
	.bend  ; longLe
	.endsection
