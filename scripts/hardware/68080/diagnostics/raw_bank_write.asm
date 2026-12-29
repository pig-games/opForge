.module main
; Core 13020 diagnostic. Capture observations without asserting a CPU pass.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
Rows = 72
Trials .macro
        ; Run after raw_bank_read. INT 250 and 312/315/318.
        ; AA selects the source D7/D15/D23/D31. BB stays zero.
        ; Long, byte, word. Each group uses (A0), (A0)+, -(A0).
        .Banks $df90,$7104,$7108,$710c,4,16
        .Banks $df98,$7104,$7108,$710c,4,16
        .Banks $dfa0,$7104,$7108,$710c,8,20
        .Banks $df10,$7104,$7108,$710c,4,16
        .Banks $df18,$7104,$7108,$710c,4,16
        .Banks $df20,$7104,$7108,$710c,5,17
        .Banks $df50,$7104,$7108,$710c,4,16
        .Banks $df58,$7104,$7108,$710c,4,16
        .Banks $df60,$7104,$7108,$710c,6,18
.endmacro
Message .macro
        .byte "OBS raw_bank_write",10,0
.endmacro
        .include "bank_alu.i"
        .endsection
        .place code in ram
        .output "build/raw_bank_write.hunk", format=hunk, sections=code
.endmodule
