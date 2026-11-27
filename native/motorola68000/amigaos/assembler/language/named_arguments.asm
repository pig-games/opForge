; Shared borrowed named-call transport; no parser or template dependencies.
; @opforge-owner: opforge.assembler.language.named_arguments
	.module opforge.assembler.language.named_arguments
	.cpu 68020
	.pub
Argument	.struct
Key	.word ?
Reserved	.word ?  ; OPTIONAL_BIT permits an unmatched implicit argument
Packed	.long ?
PackedEnd	.long ?
Text	.long ?
TextBytes	.long ?
	.endstruct
ARGUMENT_BYTES = Argument.TextBytes+4
OPTIONAL_BIT = 0
	.endmodule
