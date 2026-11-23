; Text over borrowed successful listing rows. Ordering and I/O belong to the caller.
; @opforge-owner: opforge.assembler.output.listing_text
	.module opforge.assembler.output.listing_text
	.cpu 68020
	.use opforge.assembler.output.numbers as numbers

FORMAT	.macro body
	movem.l d2-d7/a0-a5, -(sp)
	lea .body(pc), a3
	bra.w render
.endmacro

	.pub
OK = 0
INVALID = 1
PLAIN = 0
EMIT = 1
EQU = 2
RESERVE = 3
Line	.struct
Source	.long ?
SourceBytes	.long ?
Data	.long ?
DataBytes	.long ?
Address	.long ?
Number	.long ?
Status	.long ?
Aux	.long ?
Section	.long ?
SectionBytes	.long ?
.endstruct
LINE_BYTES = Line.SectionBytes+4
DiagnosticLine	.struct
Number	.long ?
Source	.long ?
SourceBytes	.long ?
Column	.long ?  ; zero omits the marker, otherwise one-based byte column
.endstruct
DIAGNOSTIC_LINE_BYTES = DiagnosticLine.Column+4
Symbol	.struct
Name	.long ?
NameBytes	.long ?
Value	.long ?
Visibility	.long ?  ; 0 private, 1 public
Writable	.long ?  ; 0 label, 1 variable
.endstruct
SYMBOL_BYTES = Symbol.Writable+4
Summary	.struct
Lines	.long ?
Errors	.long ?
Warnings	.long ?
Symbols	.long ?  ; nonzero when present
.endstruct
SUMMARY_BYTES = Summary.Symbols+4
Memory	.struct
TotalHigh	.long ?
TotalLow	.long ?
Generated	.long ?  ; nonzero when present
.endstruct
MEMORY_BYTES = Memory.Generated+4
Generated	.struct
Address	.long ?
Data	.long ?
DataBytes	.long ?
.endstruct
GENERATED_BYTES = Generated.DataBytes+4

	.section code, kind=code
; All formatters take A0=borrowed record, A1=disjoint destination,
; D0=available bytes. Null A1 measures the same record with D0 ignored.
; D0/CCR=OK or INVALID, D1=length on success and zero on failure.
; Other registers are preserved. Output is LF-terminated with no NUL.
; A failed write may leave a partial prefix. Source/name text must be UTF-8.
writeLine	.block
	.FORMAT renderLine
	.bend  ; writeLine
writeDiagnosticLine	.block
	.FORMAT renderDiagnosticLine
	.bend  ; writeDiagnosticLine
writeSymbol	.block
	.FORMAT renderSymbol
	.bend  ; writeSymbol
writeSummary	.block
	.FORMAT renderSummary
	.bend  ; writeSummary
memoryFooter	.block
	.FORMAT renderMemory
	.bend  ; memoryFooter
writeGenerated	.block
	.FORMAT renderGenerated
	.bend  ; writeGenerated

; Keep these two rows the same byte width so render stays word-aligned
; without an alignment boundary between FORMAT and its PC-relative targets.
Columns	.byte "ADDR    BYTES                    LINE  SOURCE", 10
	.byte "------  -----------------------  ----  ------", 10
COLUMNS_END
COLUMN_BYTES = COLUMNS_END-Columns

	.priv
Scratch	.struct
Failed	.long ?
Number	.res numbers.DECIMAL_BYTES
.endstruct
SCRATCH_BYTES = Scratch.Number+numbers.DECIMAL_BYTES

; A5=input record, A4=destination cursor (or null), A6=scratch frame.
; D6=bytes rendered, D7=remaining capacity. A0/D0/D1/A1 are volatile.
render	.block
	move.l a0, d1
	beq.w bad
	movea.l a0, a5
	movea.l a1, a4
	move.l d0, d7
	move.l a4, d1
	bne.w span
	moveq #-1, d7
	bra.w ready
span
	add.l a1, d0
	bcs.w bad
ready
	moveq #0, d6
	move.l a6, -(sp)
	lea -SCRATCH_BYTES(sp), sp
	movea.l sp, a6
	clr.l Scratch.Failed(a6)
	jsr (a3)
	move.l Scratch.Failed(a6), d0
	lea SCRATCH_BYTES(sp), sp
	movea.l (sp)+, a6
	tst.l d0
	bne.w bad
	move.l d6, d1
	bra.w done
bad
	moveq #0, d1
	moveq #INVALID, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; render

renderLine	.block
	move.l Line.Status(a5), d3
	cmpi.l #RESERVE, d3
	bhi.w failed
	move.l d6, d5
	cmpi.l #EQU, d3
	beq.w absent
	cmpi.l #RESERVE, d3
	beq.w located
	tst.l Line.DataBytes(a5)
	beq.w absent
located
	move.l Line.Address(a5), d0
	bsr.w address
	bra.w locPadding
absent
	lea NoAddress(pc), a0
	bsr.w text
locPadding
	moveq #6, d0
	bsr.w padRight
	bsr.w pair
	move.l d6, d5
	cmpi.l #EQU, d3
	beq.w equValue
	cmpi.l #RESERVE, d3
	beq.w reserveValue
	movea.l Line.Data(a5), a0
	move.l Line.DataBytes(a5), d0
	bsr.w hexBytes
	bra.w dataPadding
equValue
	lea EquPrefix(pc), a0
	bsr.w text
	bra.w aux
reserveValue
	moveq #'+', d0
	bsr.w character
aux
	move.l Line.Aux(a5), d0
	bsr.w address
dataPadding
	moveq #23, d0
	bsr.w padRight
	bsr.w pair
	move.l Line.Number(a5), d1
	moveq #0, d0
	bsr.w makeDecimal
	moveq #4, d0
	sub.l d1, d0
	move.l d1, d5
	bsr.w spaces
	move.l d5, d0
	lea Scratch.Number(a6), a0
	bsr.w bytes
	bsr.w pair
	bsr.w source
	tst.l Line.SectionBytes(a5)
	beq.w endLine
	lea SectionPrefix(pc), a0
	bsr.w text
	movea.l Line.Section(a5), a0
	move.l Line.SectionBytes(a5), d0
	bsr.w bytes
	moveq #']', d0
	bsr.w character
endLine
	bra.w newline
failed
	bra.w failWrite
	.bend  ; renderLine

; Context lines keep the original source spelling and use four-column tabs.
renderDiagnosticLine	.block
	moveq #0, d0
	move.l DiagnosticLine.Number(a5), d1
	bsr.w makeDecimal
	move.l d1, d3
	moveq #5, d0
	sub.l d3, d0
	bsr.w spaces
	move.l d3, d0
	bsr.w bytes
	lea DiagnosticSeparator(pc), a0
	bsr.w text
	movea.l DiagnosticLine.Source(a5), a0
	move.l DiagnosticLine.SourceBytes(a5), d0
	bsr.w spanEnd
	beq.w failed
	movea.l a1, a3
	moveq #0, d3
	moveq #-1, d4
	moveq #0, d5
	suba.l a2, a2
	move.l DiagnosticLine.Column(a5), d1
	beq.w next
	subq.l #1, d1
	cmp.l d0, d1
	bls.w marker
	move.l d0, d1
marker
	lea 0(a0, d1.l), a2
next
	cmpa.l a3, a0
	beq.w endLine
	lea 1(a0), a1
continuation
	cmpa.l a3, a1
	beq.w group
	move.b (a1), d0
	andi.b #$c0, d0
	cmpi.b #$80, d0
	bne.w group
	addq.l #1, a1
	bra.w continuation
group
	cmpa.w #0, a2
	beq.w print
	cmpa.l a1, a2
	bhs.w print
	move.l d3, d4
	suba.l a2, a2
print
	; Count the raw visual column even when an escape is omitted.
	moveq #1, d2
	move.b (a0), d0
	tst.b d5
	beq.w escape
	bsr.w asciiLetter
	beq.w hide
	moveq #0, d5
	bra.w hide
escape
	cmpi.b #27, d0
	bne.w characterWidth
	cmpa.l a3, a1
	beq.w characterWidth
	cmpi.b #'[', (a1)
	bne.w characterWidth
	moveq #1, d5
hide
	moveq #0, d2
characterWidth
	cmpi.b #9, d0
	beq.w tab
	addq.l #1, d3
	tst.l d2
	beq.w advance
	move.l a1, d0
	sub.l a0, d0
	bsr.w bytes
	bra.w advance
tab
	move.l d3, d0
	andi.l #3, d0
	neg.l d0
	addq.l #4, d0
	add.l d0, d3
	tst.l d2
	beq.w advance
	bsr.w spaces
advance
	movea.l a1, a0
	bra.w next
endLine
	bsr.w newline
	tst.l DiagnosticLine.Column(a5)
	beq.w done
	tst.l d4
	bpl.w caret
	move.l d3, d4
caret
	lea DiagnosticCaret(pc), a0
	bsr.w text
	move.l d4, d0
	bsr.w spaces
	moveq #'^', d0
	bsr.w character
	bra.w newline
failed
	bra.w failWrite
done
	rts
	.bend  ; renderDiagnosticLine

renderSymbol	.block
	cmpi.l #1, Symbol.Visibility(a5)
	bhi.w failed
	cmpi.l #1, Symbol.Writable(a5)
	bhi.w failed
	movea.l Symbol.Name(a5), a0
	move.l Symbol.NameBytes(a5), d0
	bsr.w spanEnd
	beq.w failed
	moveq #15, d5
scalar
	cmpa.l a1, a0
	beq.w name
	move.b (a0)+, d1
	andi.b #$c0, d1
	cmpi.b #$80, d1
	beq.w scalar
	subq.l #1, d5
	bne.w scalar
name
	movea.l Symbol.Name(a5), a0
	bsr.w bytes
	move.l d5, d0
	bsr.w spaces
	bsr.w pair
	move.l d6, d5
	move.l Symbol.Value(a5), d0
	bsr.w address
	moveq #8, d0
	bsr.w padRight
	bsr.w pair
	lea Private(pc), a0
	tst.l Symbol.Visibility(a5)
	beq.w visibility
	lea Public(pc), a0
visibility
	bsr.w text
	bsr.w pair
	lea LabelKind(pc), a0
	tst.l Symbol.Writable(a5)
	beq.w kind
	lea VariableKind(pc), a0
kind
	bsr.w text
	bra.w newline
failed
	bra.w failWrite
	.bend  ; renderSymbol

renderSummary	.block
	lea Lines(pc), a0
	bsr.w text
	move.l Summary.Lines(a5), d1
	moveq #0, d0
	bsr.w decimal
	lea Errors(pc), a0
	bsr.w text
	move.l Summary.Errors(a5), d1
	moveq #0, d0
	bsr.w decimal
	lea Warnings(pc), a0
	bsr.w text
	move.l Summary.Warnings(a5), d1
	moveq #0, d0
	bsr.w decimal
	lea SymbolTitle(pc), a0
	bsr.w text
	lea None(pc), a0
	tst.l Summary.Symbols(a5)
	beq.w header
	lea SymbolColumns(pc), a0
header
	bra.w text
	.bend  ; renderSummary

renderMemory	.block
	lea TotalMemory(pc), a0
	bsr.w text
	move.l Memory.TotalHigh(a5), d0
	move.l Memory.TotalLow(a5), d1
	bsr.w decimal
	lea GeneratedTitle(pc), a0
	bsr.w text
	lea None(pc), a0
	tst.l Memory.Generated(a5)
	beq.w header
	lea GeneratedColumns(pc), a0
header
	bra.w text
	.bend  ; renderMemory

renderGenerated	.block
	move.l Generated.Address(a5), d0
	bsr.w address
	moveq #4, d0
	bsr.w spaces
	movea.l Generated.Data(a5), a0
	move.l Generated.DataBytes(a5), d0
	beq.w failed
	bsr.w hexBytes
	bra.w newline
failed
	bra.w failWrite
	.bend  ; renderGenerated

; Apply label-colon normalization before skipping ESC-[ sequences.
source	.block
	movea.l Line.Source(a5), a0
	move.l Line.SourceBytes(a5), d0
	bsr.w spanEnd
	beq.w failed
	movea.l a1, a3
	bsr.w labelColon
next
	cmpa.l a3, a0
	beq.w done
	cmpa.l a2, a0
	beq.w colon
	moveq #0, d0
	move.b (a0)+, d0
	cmpi.b #27, d0
	beq.w escape
ordinary
	bsr.w character
	bra.w next
colon
	addq.l #1, a0
	cmpa.l a3, a0
	beq.w done
	; With no quoted text in a leading label, ';' is an immediate comment.
	move.b (a0), d0
	cmpi.b #';', d0
	beq.w next
	cmpi.b #' ', d0
	beq.w next
	cmpi.b #9, d0
	beq.w next
	moveq #' ', d0
	bra.w ordinary
escape
	cmpa.l a3, a0
	beq.w ordinary
	cmpi.b #'[', (a0)
	bne.w ordinary
	addq.l #1, a0
skipEscape
	cmpa.l a3, a0
	beq.w done
	move.b (a0)+, d0
	bsr.w asciiLetter
	beq.w skipEscape
	bra.w next
done
	rts
failed
	bra.w failWrite
	.bend  ; source

; A0=start, A3=end. Return A2=colon address or null. Preserve A0.
labelColon	.block
	suba.l a2, a2
	movea.l a0, a1
indent
	cmpa.l a3, a1
	beq.w done
	move.b (a1)+, d0
	cmpi.b #' ', d0
	beq.w indent
	cmpi.b #9, d0
	beq.w indent
	cmpi.b #'_', d0
	beq.w scan
	bsr.w asciiLetter
	beq.w done
scan
	cmpa.l a3, a1
	beq.w done
	move.b (a1)+, d0
	cmpi.b #':', d0
	beq.w colon
	cmpi.b #'_', d0
	beq.w scan
	cmpi.b #'.', d0
	beq.w scan
	cmpi.b #'$', d0
	beq.w scan
	cmpi.b #'0', d0
	blo.w letter
	cmpi.b #'9', d0
	bls.w scan
letter
	bsr.w asciiLetter
	bne.w scan
done
	rts
colon
	lea -1(a1), a2
	rts
	.bend  ; labelColon

; D0 low byte is ASCII alphabetic iff D1 and CCR are nonzero.
asciiLetter	.block
	move.b d0, d1
	ori.b #$20, d1
	subi.b #'a', d1
	cmpi.b #'z'-'a', d1
	sls d1
	tst.b d1
	rts
	.bend  ; asciiLetter

; A0=borrowed slice start, D0=length. A1=end. Z=invalid, D0 preserved.
spanEnd	.block
	move.l a0, d1
	bne.w checkEnd
	tst.l d0
	bne.w failed
checkEnd
	add.l d0, d1
	bcs.w failed
	movea.l d1, a1
	moveq #1, d1
	rts
failed
	moveq #0, d1
	rts
	.bend  ; spanEnd

; Render an arbitrarily long byte column in one bounded reservation.
hexBytes	.block
	tst.l d0
	beq.w done
	bsr.w spanEnd
	beq.w failed
	movea.l a1, a2
	move.l d0, d2
	subq.l #1, d0
	add.l d2, d0
	bcs.w failed
	add.l d2, d0
	bcs.w failed
	bsr.w claim
	beq.w done
	lea HexDigits(pc), a1
	bra.w byte
next
	move.b #' ', (a4)+
byte
	moveq #0, d0
	move.b (a0)+, d0
	move.l d0, d1
	lsr.b #4, d0
	andi.b #15, d1
	move.b 0(a1, d0.w), (a4)+
	move.b 0(a1, d1.w), (a4)+
	cmpa.l a2, a0
	bne.w next
done
	rts
failed
	bra.w failWrite
	.bend  ; hexBytes

address	.block
	lea Scratch.Number(a6), a0
	moveq #numbers.ADDRESS_BYTES, d1
	jsr numbers.address
	move.l d1, d0
	bra.w bytes
	.bend  ; address

decimal	.block
	bsr.w makeDecimal
	move.l d1, d0
	bra.w bytes
	.bend  ; decimal

makeDecimal	.block
	lea Scratch.Number(a6), a0
	moveq #numbers.DECIMAL_BYTES, d2
	jmp numbers.decimal
	.bend  ; makeDecimal

; D0=minimum field width, D5=rendered length at start of field.
padRight	.block
	move.l d6, d1
	sub.l d5, d1
	cmp.l d1, d0
	bls.w done
	sub.l d1, d0
	bra.w fillSpaces
done
	rts
	.bend  ; padRight

pair	.block
	moveq #2, d0
	bra.w spaces
	.bend  ; pair

spaces	.block
	tst.l d0
	ble.w done
	bsr.w fillSpaces
done
	rts
	.bend  ; spaces

; D0=unsigned number of spaces. Tabs may have the full unsigned width.
fillSpaces	.block
	bsr.w claim
	beq.w done
next
	move.b #' ', (a4)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; fillSpaces

newline	.block
	moveq #10, d0
	bra.w character
	.bend  ; newline

; D0=character, preserved after appending.
character	.block
	move.l d0, d2
	moveq #1, d0
	bsr.w claim
	beq.w done
	move.b d2, (a4)+
done
	move.l d2, d0
	rts
	.bend  ; character

; A0=NUL-terminated constant, append without its terminator.
text	.block
	movea.l a0, a1
next
	tst.b (a1)+
	bne.w next
	move.l a1, d0
	sub.l a0, d0
	subq.l #1, d0
	bra.w bytes
	.bend  ; text

; A0=borrowed bytes, D0=count. Zero-length copies need no source pointer.
bytes	.block
	bsr.w claim
	beq.w done
next
	move.b (a0)+, (a4)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; bytes

; D0=count (preserved). D1/CCR nonzero only for a nonempty writable span.
; Every successful claim updates the measure, including with a null destination.
claim	.block
	move.l Scratch.Failed(a6), d1
	bne.w skip
	tst.l d0
	beq.w skip
	cmp.l d7, d0
	bhi.w failed
	sub.l d0, d7
	add.l d0, d6
	move.l a4, d1
	rts
failed
	bsr.w failWrite
skip
	moveq #0, d1
	rts
	.bend  ; claim

failWrite	.block
	move.l #INVALID, Scratch.Failed(a6)
	rts
	.bend  ; failWrite

DiagnosticSeparator	.byte " | ", 0
DiagnosticCaret	.byte "      | ", 0
NoAddress	.byte "----", 0
EquPrefix	.byte "EQU ", 0
Private	.byte "prv", 0
Public	.byte "pub", 0
LabelKind	.byte "lbl ", 0
VariableKind	.byte "var ", 0
Lines	.byte 10, "Lines: ", 0
Errors	.byte "  Errors: ", 0
Warnings	.byte "  Warnings: ", 0
SymbolTitle	.byte 10, 10, "SYMBOL TABLE", 10, 10, 0
SymbolColumns	.byte "NAME             VALUE     VIS  KIND", 10
	.byte "---------------  --------  ---  ----", 10, 0
TotalMemory	.byte 10, "Total memory is ", 0
GeneratedTitle	.byte " bytes", 10, 10, "GENERATED OUTPUT", 10, 10, 0
GeneratedColumns	.byte "ADDR    BYTES", 10, "------  -----------------------", 10, 0
None	.byte "(none)", 10, 0
SectionPrefix	.byte "  ; [section ", 0
HexDigits	.byte "0123456789ABCDEF"
	.align 2
	.endsection
	.endmodule
