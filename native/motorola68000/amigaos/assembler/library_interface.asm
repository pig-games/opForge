; Public Exec library vector and version for the Native assembly request API.
	.module opforge.library.interface
	.pub
VERSION = 1
REVISION = 0
; A6=opened base, A0=opforge.assembler.api.Request, A1=Result.
; D0/CCR=api status. Other registers preserved.
ASSEMBLE = -30
	.endmodule
