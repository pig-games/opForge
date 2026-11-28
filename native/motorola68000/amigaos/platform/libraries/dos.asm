; DOS library vectors, file modes and public structure layouts.
; @opforge-owner: amigaos.dos
	.module amigaos.dos
	.pub
	.include "dos_declarations.i"
	.include "dos_calls.i"
	.section library_bases, kind=bss
Base
BaseSlot	.res long, 1  ; storage shared with the public Base label
	.endsection
	.endmodule
