.module main
; Observe both MAC accumulators. A read clears all state, including hidden bits.
; Only the 32 visible bits can be put back with the sequence under test.
        .cpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948

Visible .macro x,y
        MOVE.L #.x,D0
        MOVE.L #$80000000,D1
        MOVE.L #.y,D2
        .word $4c00,$1c24         ; MSAC D0,D1<<,ACC0
        .word $4c02,$1c35         ; MSAC D2,D1<<,ACC1
.endmacro
Product .macro
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MOVE.L #$87654321,D2
        .word $4c00,$1030         ; MAAAC D0,D1,ACC0,ACC1
.endmacro
Tail .macro
        MOVE.L #$01000000,D0
        MOVE.L #255,D1
        MOVEQ #1,D2
        .word $4c00,$1030         ; add $FF000000 to both
.endmacro
ReadOne .macro control
        MOVEQ #-1,D3
        .word $4e7a,.control
        MOVE.L D3,(A2)+
.endmacro
Record .macro row
        MOVE.L #.row,(A2)+
        MOVE.L D0,(A2)+
        MOVE.L D1,(A2)+
        MOVE.L D2,(A2)+
        .ReadOne $381c
        .ReadOne $381c
        .ReadOne $381d
        .ReadOne $381d
.endmacro

start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        .word $4e7a,$581c         ; save visible ACC0 and clear
        .word $4e7a,$681d         ; save visible ACC1 and clear
        LEA rows,A2
        MOVE.L #$11223344,D0
        MOVE.L #$80000000,D1
        MOVE.L #$89abcdef,D2
        .Record 0
        .Visible 1,$ffffffff
        .Record 1
        .Visible $11223344,$89abcdef
        .Record 2
        .Visible $7fffffff,$80000000
        .Record 3
        .Visible 0,$13579bdf
        .Record 4
        .Visible $fedcba98,0
        .Record 5

        ; A write into a cleared accumulator cannot distinguish ignore from clear.
        MOVE.L #$12345678,D0
        MOVEQ #0,D1
        MOVE.L #$87654321,D2
        .word $4e7b,$081c,$4e7b,$281d
        .Record 6
        .Product
        .Record 7
        .Product
        .word $4e7b,$081c
        .Record 8
        .Product
        .word $4e7b,$281d
        .Record 9
        .Product
        MOVEQ #0,D0
        MOVEQ #0,D2
        .word $4e7b,$081c,$4e7b,$281d
        .Record 10
        .Visible $11223344,$89abcdef
        MOVE.L #$12345678,D0
        MOVE.L #$87654321,D2
        .word $4e7b,$081c,$4e7b,$281d
        .Record 11

        ; $FF000000 plus one $01000000 vs two $00800000 contributions.
        .Tail
        .word $4c00,$2020         ; MAAC D0,D2,ACC0
        .Record 12
        .Tail
        MOVE.L #$00800000,D0
        .word $4c00,$2020,$4c00,$2020
        .Record 13

        ; Both accumulators start equal. Read and restore only one before
        ; adding the last $01000000. A lost precision byte prevents a carry.
        .Visible $12345678,$12345678
        .Tail
        .word $4e7a,$281c
        MOVE.L #$80000000,D1
        .word $4c02,$1c24         ; MSAC D2,D1<<,ACC0
        MOVEQ #1,D1
        .word $4c00,$1030
        .Record 14
        .Visible $81234567,$81234567
        .Tail
        .word $4e7a,$281d
        MOVE.L #$80000000,D1
        .word $4c02,$1c35         ; MSAC D2,D1<<,ACC1
        MOVEQ #1,D1
        .word $4c00,$1030
        .Record 15

        LEA rows_end,A3
        SUBA.L A3,A2
        MOVE.L A2,(A3)
        ; Put back the visible parts before calling DOS. Never assume that
        ; the overflow and precision bits survived the first read.
        .word $4e7a,$381c,$4e7a,$381d
        MOVE.L D5,D0
        MOVE.L #$80000000,D1
        MOVE.L D6,D2
        .word $4c00,$1c24,$4c02,$1c35
        .include "capture.i"
observed_msg:
        .byte "OBS raw_acc",10,0
        .align 4
results:
        .long $a5a5a5a5
rows:
        .fill byte,16*32,$cc
rows_end:
        .long $cccccccc,$5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_acc.hunk", format=hunk, sections=code
.endmodule
