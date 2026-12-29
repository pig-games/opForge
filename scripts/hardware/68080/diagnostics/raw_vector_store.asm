.module main
; Observe VSTOREM (A1)+ with independent seeds and one-register readbacks.
        .cpu 68080
        .fpu 68080
RegBytes = 16
        .include "repeat_start.i"
        .Trial $fe99,$e005
        .Trial $fe99,$f105
        .Trial $fe99,$e305
        .Trial $fed9,$e005
        .Trial $fed9,$ef05
Message .macro
        .byte "OBS raw_vector_store",10,0
.endmacro
FindEnd .macro
        MOVEA.L A1,A5
.endmacro
        .include "repeat_vector.i"
        .include "repeat_rows.i"
        .endsection
        .place code in ram
        .output "build/raw_vector_store.hunk", format=hunk, sections=code
.endmodule
