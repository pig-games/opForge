        ; A0 addresses one guarded long in the result row. A8 points
        ; to a second, valid slot. Each trial reseeds both and all aliases.
        LEA (A8),A5
        LEA saved,A0
        DATASTM D15,#0,(A0)+
        DATASTM D23,#0,(A0)+
        DATASTM D31,#0,(A0)+
        LEA observed,A1
Setup .macro seeds,slot,other,flags,base,alias
        LEA .seeds,A0
        DATALDM (A0)+,D7,#0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        MOVE.L #.slot,4(A1)
        MOVE.L #.other,16(A1)
        LEA .base(A1),A0
        LEA .alias(A1),A8
        MOVEQ #.flags,D6
        MOVE D6,CCR
.endmacro
Record .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA (A8),A2
        SUBA.L A1,A0
        SUBA.L A1,A2
        LEA 24(A1),A1
        MOVE.L D1,(A1)+
        MOVE.L A0,(A1)+
        MOVE.L A2,(A1)+
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
.endmacro
Four .macro opcode,p1,p2,p3,base,alias,seeds,slot,other,flags
        .Setup .seeds,.slot,.other,.flags,.base,.alias
        .word .opcode
        .Record
        .Setup .seeds,.slot,.other,.flags,.base,.alias
        .word .p1,.opcode
        .Record
        .Setup .seeds,.slot,.other,.flags,.base,.alias
        .word .p2,.opcode
        .Record
        .Setup .seeds,.slot,.other,.flags,.base,.alias
        .word .p3,.opcode
        .Record
.endmacro
Banks .macro opcode,p1,p2,p3,base,alias
        ; The two CCR observations for each CMP identify all eight
        ; combinations of the four D registers with either memory slot.
        .Four .opcode,.p1,.p2,.p3,.base,.alias,first,$40404040,$c0817253,$13
        .Four .opcode,.p1,.p2,.p3,.base,.alias,second,$b0a39189,$30515253,$0c
.endmacro
        .Trials
        LEA saved,A0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        LEA 0(A5),A8
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .long 0,0,0
first:
        .long $10120c10,$40404040,$90959091,$e055e0e0
second:
        .long $4f5c6e77,$92349193,$bf00bcc1,$17a52020
results:
        .long $a5a5a5a5
observed:
        .for Rows * 13
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
