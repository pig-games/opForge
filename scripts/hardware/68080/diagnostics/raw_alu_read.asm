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
Rows = 216
        ; INT 250. BB extends the data destination. AA stays zero.
        ; Complementary slots distinguish masked reads at every width.
Group .macro opcode,base
        .Four .opcode,$7101,$7102,$7103,.base,first,$40404040,$bfbfbfbf,$13
        .Four .opcode,$7101,$7102,$7103,.base,second,$b0a39189,$4f5c6e76,$0c
.endmacro
Trials .macro
        ; SUB.L, INT 266. (A0), (A0)+, -(A0).
        .Group $9e90,4
        .Group $9e98,4
        .Group $9ea0,8
        ; AND.L, INT 295. (A0), (A0)+, -(A0).
        .Group $ce90,4
        .Group $ce98,4
        .Group $cea0,8
        ; OR.L, INT 254. (A0), (A0)+, -(A0).
        .Group $8e90,4
        .Group $8e98,4
        .Group $8ea0,8
        ; SUB.B, INT 264. (A0), (A0)+, -(A0).
        .Group $9e10,4
        .Group $9e18,4
        .Group $9e20,5
        ; AND.B, INT 293. (A0), (A0)+, -(A0).
        .Group $ce10,4
        .Group $ce18,4
        .Group $ce20,5
        ; OR.B, INT 252. (A0), (A0)+, -(A0).
        .Group $8e10,4
        .Group $8e18,4
        .Group $8e20,5
        ; SUB.W, INT 265. (A0), (A0)+, -(A0).
        .Group $9e50,4
        .Group $9e58,4
        .Group $9e60,6
        ; AND.W, INT 294. (A0), (A0)+, -(A0).
        .Group $ce50,4
        .Group $ce58,4
        .Group $ce60,6
        ; OR.W, INT 253. (A0), (A0)+, -(A0).
        .Group $8e50,4
        .Group $8e58,4
        .Group $8e60,6
.endmacro
Message .macro
        .byte "OBS raw_alu_read",10,0
.endmacro
        .include "bank_alu.i"
        .endsection
        .place code in ram
        .output "build/raw_alu_read.hunk", format=hunk, sections=code
.endmodule
