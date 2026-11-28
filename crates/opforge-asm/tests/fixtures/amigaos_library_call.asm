; Assembly-only fixture. The base slots stand in for opened libraries.
.module main
.cpu 68000
.use amigaos.exec as exec
.use amigaos.dos as dos
.use amigaos.timer as clock
.use amigaos.calls (call)
.section code,kind=code
    .call dos, OUTPUT
    .dos.output
    .dos.open #stamp, #dos.MODE_OLD_FILE
    .dos.write length=#20, base=a6, buffer=a0
    .dos.read file=(a2), buffer=4(a3), length=#20, base=a5
    .dos.dateStamp #stamp
    .clock.readEClock
    .clock.readEClock base=a6, destination=a2
    .exec.allocMem flags=#exec.MEMF_CLEAR, bytes=#64
    .exec.freeMem address=d0, base=a6
    .exec.availMem flags=#0
    .exec.openDevice flags=#0, unit=#clock.UNIT_ECLOCK, name=a2, request=a3, base=a6
    .exec.closeLibrary library=dos.base
    rts
.endsection
.section data,kind=bss
stamp .res byte, dos.DateStamp.Ticks+4
.endsection
.output "call.hunk",format=hunk,sections=code,library_bases,data
.endmodule
