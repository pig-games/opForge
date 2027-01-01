.module main
; Observe DATASTM (A1)+ with independent seeds and one-register readbacks.
        .cpu 68080
        .fpu 68080
RegBytes = 4
        .include "repeat_start.i"
        .Trial $fe99,$e000
        .Trial $fe99,$f100
        .Trial $fe99,$e300
        .Trial $fed9,$e000
        .Trial $fed9,$ef00
Message .macro
        .byte "OBS raw_data_store",10,0
.endmacro
FindEnd .macro
        MOVEA.L A1,A5
.endmacro
        .include "repeat_data.i"
        .include "repeat_rows.i"
        .endsection
        .place code in ram
        .output "build/raw_data_store.hunk", format=hunk, sections=code
.endmodule
