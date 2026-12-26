; Native tokenizer VM byte classification helpers.
; @opforge-owner: opforge.vm.tkvm.char_predicates

	.module opforge.vm.tkvm.char_predicates
	.cpu 68020
	.pub

; Private to classification, independent of the JumpIfClass operand values.
MASK_SPACE = 1
MASK_START = 2
CONTINUE_BIT = 2
MASK_CONTINUE = 1<<CONTINUE_BIT
MASK_DIGIT = 8
MASK_QUOTE = 16
NUMBER_BIT = 5
MASK_NUMBER = 1<<NUMBER_BIT

	.section code, kind=code
	.priv

; Select flags by the low byte, even for callers with other bits set in D0.
; Inputs: D0 = input byte.
; Outputs: D0 = zero-extended mask.
; Clobbers: CCR.
; CCR: reflects D0.
byteFlags	.block
	andi.l #$ff, d0
	move.b ByteClasses(pc, d0.l), d0
	rts
	.bend  ; byteFlags

WORD_BYTE = MASK_START+MASK_CONTINUE+MASK_NUMBER
	.pub

; Indexed by unsigned byte. Only tab and space are inline whitespace. Number
; scanning accepts letters and underscore before radix and suffix validation.
; Dot can start a name. Dollar and at-sign can only continue one.
ByteClasses
	.fill byte, 9, 0
	.byte MASK_SPACE  ; tab
	.fill byte, ' '-10, 0
	.byte MASK_SPACE, 0, MASK_QUOTE, 0, MASK_CONTINUE, 0, 0, MASK_QUOTE  ; space through apostrophe
	.fill byte, '.'-'(', 0
	.byte MASK_START+MASK_CONTINUE, 0  ; dot and slash
	.for 10  ; 0..9
	.byte MASK_DIGIT+MASK_CONTINUE+MASK_NUMBER
	.endfor
	.fill byte, '@'-':', 0
	.byte MASK_CONTINUE  ; @
	.for 26  ; A..Z
	.byte WORD_BYTE
	.endfor
	.fill byte, '_'-'[', 0
	.byte WORD_BYTE, 0  ; underscore and backtick
	.for 26  ; a..z
	.byte WORD_BYTE
	.endfor
	.fill byte, 255-'z', 0

; Report whether D0 is intra-line whitespace for the native tokenizer slice.
; Inputs: D0 = input byte.
; Outputs: D0 = 1 when the byte is space or tab, otherwise 0.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmIsWhitespace	.block
	bsr.w byteFlags
	andi.b #MASK_SPACE, d0
	bne.w tkvmPredicateTrue
	rts
	.bend  ; tkvmIsWhitespace

; Report whether D0 can start a native tokenizer identifier.
; Inputs: D0 = input byte.
; Outputs: D0 = 1 when the byte is a valid identifier-start character,
; otherwise 0.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmIsIdentifierStart	.block
	bsr.w byteFlags
	andi.b #MASK_START, d0
	bne.w tkvmPredicateTrue
	rts
	.bend  ; tkvmIsIdentifierStart

; Report whether D0 can continue a native tokenizer identifier.
; Inputs: D0 = input byte.
; Outputs: D0 = 1 when the byte is a valid identifier-continue character,
; otherwise 0.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmIsIdentifierContinue	.block
	bsr.w byteFlags
	andi.b #MASK_CONTINUE, d0
	bne.w tkvmPredicateTrue
	rts
	.bend  ; tkvmIsIdentifierContinue

; Report whether D0 is one of the supported quote delimiters.
; Inputs: D0 = input byte.
; Outputs: D0 = 1 when the byte is `"` or `'`, otherwise 0.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmIsQuoteChar	.block
	bsr.w byteFlags
	andi.b #MASK_QUOTE, d0
	bne.w tkvmPredicateTrue
	rts
	.bend  ; tkvmIsQuoteChar

; Report whether D0 is acceptable in the permissive scanned body of a number token.
; Inputs: D0 = input byte.
; Outputs: D0 = 1 when the byte is accepted in a scanned number body,
; otherwise 0.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmIsNumberBody	.block
	bsr.w byteFlags
	andi.b #MASK_NUMBER, d0
	bne.w tkvmPredicateTrue
	rts
	.bend  ; tkvmIsNumberBody

; Report whether D0 is `_` or a hexadecimal digit.
; Inputs: D0 = input byte.
; Outputs: D0 = 1 when the byte is `_` or a hex digit, otherwise 0.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmIsHexDigitOrUnderscore	.block
	; Used only as a fast probe for deciding whether '$' begins a number or
	; remains a standalone token.
	cmpi.b #'_', d0
	beq tkvmPredicateTrue
	jsr tkvmHexDigitValue
	bmi tkvmPredicateFalse
	bra tkvmPredicateTrue
	.bend  ; tkvmIsHexDigitOrUnderscore

; Decode one hexadecimal digit in D0 into its nibble value.
; Inputs: D0 = input byte.
; Outputs: D0 = decoded nibble value 0-15, or -1 when the byte is not hex.
; Clobbers: CCR.
; CCR: reflects D0 on return.
tkvmHexDigitValue	.block
	cmpi.b #'0', d0  ; shared nibble decoder for \xHH strings and '$'-prefixed number probing
	blo tkvmHexUpper
	cmpi.b #'9', d0
	bhi tkvmHexUpper
	subi.b #'0', d0
	andi.l #$FF, d0
	rts

tkvmHexUpper
	cmpi.b #'A', d0
	blo tkvmHexLower
	cmpi.b #'F', d0
	bhi tkvmHexLower
	subi.b #'A', d0
	addi.b #10, d0
	andi.l #$FF, d0
	rts

tkvmHexLower
	cmpi.b #'a', d0
	blo tkvmHexInvalid
	cmpi.b #'f', d0
	bhi tkvmHexInvalid
	subi.b #'a', d0
	addi.b #10, d0
	andi.l #$FF, d0
	rts

tkvmHexInvalid
	moveq #-1, d0
	rts
	.bend  ; tkvmHexDigitValue

	.priv

tkvmPredicateTrue
	moveq #1, d0
	rts

tkvmPredicateFalse
	moveq #0, d0
	rts

	.endsection
	.endmodule
