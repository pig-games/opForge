; Prepared declaration provenance shared by the producer and traversal.
; @opforge-owner: opforge.assembler.source.occurrences
	.module opforge.assembler.source.occurrences
	.pub
; Rows are sorted by final record offset, retaining producer order at equal
; offsets. Spelling indexes an accompanying byte block.
Occurrence	.struct
Offset	.long ?
Spelling	.long ?
Id	.word ?
Length	.word ?
Role	.byte ?
Visibility	.byte ?
Reserved	.word ?
	.endstruct
OCCURRENCE_BYTES = Occurrence.Reserved+2
DECLARATION = 1
NAMED_SCOPE = 2
ANONYMOUS_SCOPE = 3
SCOPE_EXIT = 4
OCCURRENCE_BEFORE = 1
OCCURRENCE_LEXICAL_SCOPE = 2
	.endmodule
