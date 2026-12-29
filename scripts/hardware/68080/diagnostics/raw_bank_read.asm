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
Rows = 144
Trials .macro
        ; INT 250, 308–310 and 281–283. AA stays zero.
        ; BB selects D7/D15/D23/D31. Each group uses (A0), (A0)+, -(A0).
        ; ADD.L, CMP.L
        .Banks $de90,$7101,$7102,$7103,4,16
        .Banks $de98,$7101,$7102,$7103,4,16
        .Banks $dea0,$7101,$7102,$7103,8,20
        .Banks $be90,$7101,$7102,$7103,4,16
        .Banks $be98,$7101,$7102,$7103,4,16
        .Banks $bea0,$7101,$7102,$7103,8,20
        ; ADD.B, CMP.B
        .Banks $de10,$7101,$7102,$7103,4,16
        .Banks $de18,$7101,$7102,$7103,4,16
        .Banks $de20,$7101,$7102,$7103,5,17
        .Banks $be10,$7101,$7102,$7103,4,16
        .Banks $be18,$7101,$7102,$7103,4,16
        .Banks $be20,$7101,$7102,$7103,5,17
        ; ADD.W, CMP.W
        .Banks $de50,$7101,$7102,$7103,4,16
        .Banks $de58,$7101,$7102,$7103,4,16
        .Banks $de60,$7101,$7102,$7103,6,18
        .Banks $be50,$7101,$7102,$7103,4,16
        .Banks $be58,$7101,$7102,$7103,4,16
        .Banks $be60,$7101,$7102,$7103,6,18
.endmacro
Message .macro
        .byte "OBS raw_bank_read",10,0
.endmacro
        .include "bank_alu.i"
        .endsection
        .place code in ram
        .output "build/raw_bank_read.hunk", format=hunk, sections=code
.endmodule
