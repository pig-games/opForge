.module main
; Observe VLOADM (A0)+ with independent seeds and one-register readbacks.
        .cpu 68080
        .fpu 68080
RegBytes = 16
        .include "repeat_start.i"
        .Trial $fe98,$e003
        .Trial $fe98,$f103
        .Trial $fe98,$e303
        .Trial $fed8,$e003
        .Trial $fed8,$ef03
Message .macro
        .byte "OBS raw_vector_load",10,0
.endmacro
FindEnd .macro
        MOVEA.L A0,A5
.endmacro
        .include "repeat_vector.i"
        .include "repeat_rows.i"
        .endsection
        .place code in ram
        .output "build/raw_vector_load.hunk", format=hunk, sections=code
.endmodule
