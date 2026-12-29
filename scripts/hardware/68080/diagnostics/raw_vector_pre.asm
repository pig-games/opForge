.module main
; Observe VSTOREM -(A1) with independent seeds and one-register readbacks.
        .cpu 68080
        .fpu 68080
RegBytes = 16
        .include "repeat_start.i"
        .Trial $fea1,$e005
        .Trial $fea1,$f105
        .Trial $fea1,$e305
        .Trial $fee1,$e005
        .Trial $fee1,$ef05
Message .macro
        .byte "OBS raw_vector_pre",10,0
.endmacro
FindEnd .macro
        MOVEA.L A1,A5
.endmacro
        .include "repeat_vector.i"
        .include "repeat_rows.i"
        .endsection
        .place code in ram
        .output "build/raw_vector_pre.hunk", format=hunk, sections=code
.endmodule
