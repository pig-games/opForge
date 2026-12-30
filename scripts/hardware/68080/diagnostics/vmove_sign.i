; INT 31, 50 and 58. Count width and sign with low and high registers.
; D4=9 distinguishes D20 from its lower alias. Seed CCR with $15.
; Each trial has a fresh guarded 16-byte destination.
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        DATASTM D20,#0,(A0)
        LEA source,A4
        LEA observed,A2
        LEA counts,A6
        MOVEQ #9,D4
        MOVEQ #21,D6
Before .macro
        MOVE.L (A6)+,D3
        DATALDM (A6)+,D20,#0
        MOVEA.L A4,A0
        LEA 4(A2),A1
        MOVEA.L A1,A5
        MOVE D6,CCR
.endmacro
After .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        SUBA.L A4,A0
        SUBA.L A5,A1
        LEA 24(A2),A3
        MOVE.L D1,(A3)+
        MOVE.L A0,(A3)+
        MOVE.L A1,(A3)+
        MOVE.L D3,(A3)+
        MOVE.L D4,(A3)+
        DATASTM D20,#0,(A3)+
        LEA 48(A2),A2
.endmacro
CountPair .macro first
        .Before
        .word .first+Update,$3411+Update ; D3
        .After
        .Before
        .word .first+Update,$4c11+Update ; D20
        .After
.endmacro
        .for 107
        .CountPair $04d0
        .endfor
        .for 48
        .CountPair $0ad0
        .endfor
        .for 48
        .CountPair $0cd0
        .endfor
        LEA saved,A0
        DATALDM (A0),D20,#0
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .long 0
counts:
        ; D3, D20 for the first trial, then D3, D20 for the second.
        ; The same twelve high-bit inputs for all three operations.
HighCounts .macro
        .for val in {$80000000,$80000001,$80000003,$8000000f,$80000010}
        .long val,6,3,val
        .endfor
        .for val in {$ffff0000,$ffff0001,$ffffffef,$fffffff0,$fffffff1,$fffffffe,$ffffffff}
        .long val,6,3,val
        .endfor
.endmacro
        ; Plain copy. Probe each high bit alone and with low bits set.
        .for val in 0..=33
        .long val,6,3,val
        .endfor
        .for val in {35,63,64,67,127,128,129,131,255,256,257,259}
        .long val,6,3,val
        .endfor
        .for bitnum in 9..=14
        .long 1<<bitnum,6,3,1<<bitnum
        .long (1<<bitnum)+3,6,3,(1<<bitnum)+3
        .endfor
        .for val in {$7fff,$8000,$8001,$8003,$ffff,$10000,$10001,$10003}
        .long val,6,3,val
        .endfor
        .for bitnum in 17..=30
        .long 1<<bitnum,6,3,1<<bitnum
        .long (1<<bitnum)+3,6,3,(1<<bitnum)+3
        .endfor
        .long $7fffffff,6,3,$7fffffff
        .HighCounts
        ; Byte and word transparency use identical inputs.
        .for 2
        .for val in 0..=17
        .long val,6,3,val
        .endfor
        .for val in {31,32,33,63,64,127,128,129,255,256,257}
        .long val,6,3,val
        .endfor
        .for val in {$7fff,$8000,$8001,$ffff,$10000,$10001,$7fffffff}
        .long val,6,3,val
        .endfor
        .HighCounts
        .endfor
results:
        .long $a5a5a5a5
observed:
        .for 406
        .long $a5a5a5a5,$cccccccc,$cccccccc,$cccccccc,$cccccccc,$5a5a5a5a
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc,$cccccccc,$cccccccc
        .endfor
        .long $5a5a5a5a,$a5a5a5a5
source:
        .long $11002233,$f81f4400,$55667788,$99aabbee
        .long $5a5a5a5a
results_end:
