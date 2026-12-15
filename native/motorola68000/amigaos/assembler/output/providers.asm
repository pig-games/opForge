; Output provider planning over parsed options and packed mode IDs.
; @opforge-owner: opforge.assembler.output.providers
	.module opforge.assembler.output.providers
	.cpu 68020
	.use opforge.assembler.source.records as source

	.pub
BIN = 1
HUNK = 2
PRG = 3
HUNK_LIBRARY = source.HUNK_LIBRARY_FORMAT

; Parsed option key IDs shared with the directive parser.
KEY_CONTIGUOUS = 3
KEY_IMAGE = 4
KEY_FILL = 5
KEY_LOAD = 6
KEY_MEMBERS = 10
KEY_EXPORTS = 11

; The preparation aggregate also carries geometry and map requests.
GEOMETRY_NAMES = 1
MAP_SYMBOLS_BIT = 1
SOURCE_LINES_BIT = 2
SYMBOLS_BIT = 3
EXPORT_ROOTS_BIT = 4
ALL_SYMBOL_ROWS_BIT = 5
OBJECT_BIT = 6

	.section code, kind=code
	.pub
; Case-insensitive format keys consumed by the ordinary directive parser.
FormatWords
	.byte BIN, 3, "bin", PRG, 3, "prg"
	.byte HUNK, 4, "hunk", HUNK_LIBRARY, 7, "hunklib"
	.byte source.HUNK_OBJECT_FORMAT, 11, "hunk-object", 0
	.align 2

; D0=format ID, D1.w=mode, D2.w=flat flags, D3=seen key mask,
; D4=option count, D5=invalid explicit load address.
; D0/CCR=status, D1.w=packed mode and D2.w=packed format on success.
; D3-D7 and address registers preserved.
plan	.block
	cmpi.w #source.HUNK_OBJECT_FORMAT, d0
	bne.w other
	moveq #1, d0  ; format, optionally sections
	btst #2, d3
	beq.w objectKeys
	addq.l #1, d0
objectKeys
	cmp.l d4, d0
	bne.w bad
	move.w #source.HUNK_OBJECT_FORMAT, d1
	moveq #HUNK, d0
	bra.w ready
other
	cmpi.w #HUNK_LIBRARY, d0
	beq.w library
	btst #KEY_MEMBERS, d3
	bne.w bad
	btst #KEY_EXPORTS, d3
	bne.w bad
	cmpi.w #HUNK, d0
	beq.w executable
	tst.w d1
	bne.w bad
	andi.w #source.OUTPUT_IMAGE+source.OUTPUT_FILL, d2
	beq.w loadPolicy
	cmpi.w #source.OUTPUT_IMAGE+source.OUTPUT_FILL, d2
	bne.w bad
loadPolicy
	cmpi.w #PRG, d0
	bne.w ready
	tst.l d5
	bne.w bad
	bra.w ready
library
	moveq #2, d0  ; format and sections
	move.w #source.HUNK_LIBRARY_FORMAT, d1
	btst #KEY_MEMBERS, d3
	beq.w exportPolicy
	addq.l #1, d0
	move.w #source.HUNK_LIBRARY_SECTIONS, d1
exportPolicy
	btst #KEY_EXPORTS, d3
	beq.w libraryKeys
	cmpi.w #source.HUNK_LIBRARY_FORMAT, d1
	bne.w bad
	addq.l #1, d0
	move.w #source.HUNK_LIBRARY_FIRST_EXPORTS, d1
libraryKeys
	cmp.l d4, d0
	bne.w bad
	moveq #HUNK, d0
	bra.w ready
executable
	move.l d3, d2
	andi.l #(1<<KEY_CONTIGUOUS)+(1<<KEY_IMAGE)+(1<<KEY_FILL)+(1<<KEY_LOAD), d2
	bne.w bad
ready
	move.w d0, d2
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; plan

; D0.w=packed mode. Return D0.l=metadata requirements; other registers preserved.
requirements	.block
	cmpi.w #source.HUNK_OBJECT_FORMAT, d0
	bne.w other
	moveq #GEOMETRY_NAMES+(1<<MAP_SYMBOLS_BIT)+(1<<OBJECT_BIT), d0
	rts
other
	cmpi.w #source.HUNK_LIBRARY_FORMAT, d0
	bhs.w exports
	cmpi.w #source.HUNK_DEBUG_LINE, d0
	beq.w lines
	cmpi.w #source.HUNK_DEBUG_FULL, d0
	beq.w symbols
	moveq #0, d0
	rts
exports
	cmpi.w #source.HUNK_LIBRARY_FIRST_EXPORTS, d0
	beq.w firstExports
	moveq #GEOMETRY_NAMES+(1<<MAP_SYMBOLS_BIT)+(1<<EXPORT_ROOTS_BIT)+(1<<ALL_SYMBOL_ROWS_BIT), d0
	rts
firstExports
	moveq #GEOMETRY_NAMES+(1<<MAP_SYMBOLS_BIT)+(1<<EXPORT_ROOTS_BIT), d0
	rts
lines
	moveq #1<<SOURCE_LINES_BIT, d0
	rts
symbols
	moveq #(1<<SOURCE_LINES_BIT)+(1<<SYMBOLS_BIT), d0
	rts
	.bend  ; requirements
	.endsection
	.endmodule
