; Assembly-only fixture. The base slots stand in for opened libraries.
.module main
.cpu 68000
.use amigaos.exec as exec
.use amigaos.dos as dos
.use amigaos.timer as clock
.use amigaos.calls (call)
.section code,kind=code
    .call dos, OUTPUT
    .call clock, READ_ECLOCK
    .call exec, AVAIL_MEM
    .exec.allocMem
    .exec.freeMem
    rts
.endsection
.output "call.hunk",format=hunk,sections=code,library_bases
.endmodule
