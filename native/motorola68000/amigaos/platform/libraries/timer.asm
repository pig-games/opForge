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

; A0=destination EClockVal. Returns D0=ticks per second.
readEClock	.segment destination=a0, base=default
	.if ".{destination}" != "a0"
	movea.l .destination, a0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.timer.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.timer.READ_ECLOCK(a6)
	.endsegment

	.section library_bases, kind=bss
Base
BaseSlot	.res long, 1  ; storage shared with the public Base label
	.endsection
	.endmodule
