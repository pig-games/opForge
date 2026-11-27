.module arith
.cpu 68000
.use amigaos.library.output as libout

.section routines, kind=code
answer .block
    moveq #42, d0
    rts
.bend

double .block
    add.l d0, d0
    rts
.bend
.endsection

.output "arith.library", format=hunk, sections=routines, prepare=libout.resident(vectors={answer, double}, revision=2, version=1)
.endmodule
