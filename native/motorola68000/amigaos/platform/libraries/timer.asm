; timer.device interface used for EClock timing.
; @opforge-owner: amigaos.timer
	.module amigaos.timer
	.pub
READ_ECLOCK = -60
UNIT_ECLOCK = 2
REQUEST_BYTES = 40

EClockVal	.struct
High	.long ?
Low	.long ?
	.endstruct
E_CLOCK_BYTES = EClockVal.Low+4

deviceName	.segment
	.byte "timer.device", 0
	.endsegment
	.section library_bases, kind=bss
Base	.res long, 1  ; caller stores the open library or device base
	.endsection
	.endmodule
