.module main
; Observe DATALDM (A0)+ with independent seeds and one-register readbacks.
        .cpu 68080
        .fpu 68080
RegBytes = 4
        .include "repeat_start.i"
        .Trial $fe98,$e002
        .Trial $fe98,$f102
        .Trial $fe98,$e302
        .Trial $fed8,$e002
        .Trial $fed8,$ef02
Message .macro
        .byte "OBS raw_data_load",10,0
.endmacro
FindEnd .macro
        MOVEA.L A0,A5
.endmacro
        .include "repeat_data.i"
        .include "repeat_rows.i"
        .endsection
        .place code in ram
        .output "build/raw_data_load.hunk", format=hunk, sections=code
.endmodule
