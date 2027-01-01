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
Rows = 288
        ; INT 250. AA extends the data source. BB stays zero.
        ; Complementary slots distinguish masked reads at every width.
Group .macro opcode,base
        .Four .opcode,$7104,$7108,$710c,.base,first,$40404040,$bfbfbfbf,$13
        .Four .opcode,$7104,$7108,$710c,.base,second,$b0a39189,$4f5c6e76,$0c
.endmacro
Trials .macro
        ; Confirm raw_alu_read before running these writes.
        ; SUB.L, INT 274. (A0), (A0)+, -(A0).
        .Group $9f90,4
        .Group $9f98,4
        .Group $9fa0,8
        ; AND.L, INT 303. (A0), (A0)+, -(A0).
        .Group $cf90,4
        .Group $cf98,4
        .Group $cfa0,8
        ; OR.L, INT 260. (A0), (A0)+, -(A0).
        .Group $8f90,4
        .Group $8f98,4
        .Group $8fa0,8
        ; EOR.L, INT 289. (A0), (A0)+, -(A0).
        .Group $bf90,4
        .Group $bf98,4
        .Group $bfa0,8
        ; SUB.B, INT 268. (A0), (A0)+, -(A0).
        .Group $9f10,4
        .Group $9f18,4
        .Group $9f20,5
        ; AND.B, INT 297. (A0), (A0)+, -(A0).
        .Group $cf10,4
        .Group $cf18,4
        .Group $cf20,5
        ; OR.B, INT 256. (A0), (A0)+, -(A0).
        .Group $8f10,4
        .Group $8f18,4
        .Group $8f20,5
        ; EOR.B, INT 285. (A0), (A0)+, -(A0).
        .Group $bf10,4
        .Group $bf18,4
        .Group $bf20,5
        ; SUB.W, INT 271. (A0), (A0)+, -(A0).
        .Group $9f50,4
        .Group $9f58,4
        .Group $9f60,6
        ; AND.W, INT 300. (A0), (A0)+, -(A0).
        .Group $cf50,4
        .Group $cf58,4
        .Group $cf60,6
        ; OR.W, INT 258. (A0), (A0)+, -(A0).
        .Group $8f50,4
        .Group $8f58,4
        .Group $8f60,6
        ; EOR.W, INT 287. (A0), (A0)+, -(A0).
        .Group $bf50,4
        .Group $bf58,4
        .Group $bf60,6
.endmacro
Message .macro
        .byte "OBS raw_alu_write",10,0
.endmacro
        .include "bank_alu.i"
        .endsection
        .place code in ram
        .output "build/raw_alu_write.hunk", format=hunk, sections=code
.endmodule
