.module arith
.cpu 68000
.include "exec_library.i"

.section resident, kind=code
    .exec_library "arith.library", 1, 2, "arith.library 1.2"
    .long answer, double
    .exec_library_end
.endsection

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

.output "arith.library", format=hunk, sections=resident,routines
.endmodule
