; DOS library vectors, file modes and public structure layouts.
; @opforge-owner: amigaos.dos
	.module amigaos.dos
	.pub
	.include "dos_declarations.i"
	.section library_bases, kind=bss
Base	.res long, 1  ; caller stores the open library or device base
	.endsection
	.endmodule
