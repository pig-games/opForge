; Assembly-only fixture. The base slots stand in for opened libraries.
.module main
.cpu 68000
.use amigaos.exec as exec
.use amigaos.dos as dos
.use amigaos.timer as clock
.use amigaos.calls (call, LIBCALL)
.section code,kind=code
    LIBCALL dos, OUTPUT
    .call clock, READ_ECLOCK
    LIBCALL exec, AVAIL_MEM
    rts
.endsection
.output "call.hunk",format=hunk,sections=code,library_bases
.endmodule
