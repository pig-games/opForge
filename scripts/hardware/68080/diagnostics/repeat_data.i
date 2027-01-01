        LEA saved,A2
        BSR load_one_at_a_time
        BRA capture
        ; The seed, save, restore and readback use repeat zero only.
SeedValue .macro idx
        .long $11223300+.idx
.endmacro
MemoryValue .macro idx
        .long $e1c2a300+.idx
.endmacro
load_one_at_a_time:
        MOVE.L (A2)+,D0
        MOVE.L (A2)+,D1
        MOVE.L (A2)+,D2
        MOVE.L (A2)+,D3
        MOVE.L (A2)+,D4
        MOVE.L (A2)+,D5
        MOVE.L (A2)+,D6
        MOVE.L (A2)+,D7
        DATALDM (A2)+,D8,#0
        DATALDM (A2)+,D9,#0
        DATALDM (A2)+,D10,#0
        DATALDM (A2)+,D11,#0
        DATALDM (A2)+,D12,#0
        DATALDM (A2)+,D13,#0
        DATALDM (A2)+,D14,#0
        DATALDM (A2)+,D15,#0
        DATALDM (A2)+,D16,#0
        DATALDM (A2)+,D17,#0
        DATALDM (A2)+,D18,#0
        DATALDM (A2)+,D19,#0
        DATALDM (A2)+,D20,#0
        DATALDM (A2)+,D21,#0
        DATALDM (A2)+,D22,#0
        DATALDM (A2)+,D23,#0
        DATALDM (A2)+,D24,#0
        DATALDM (A2)+,D25,#0
        DATALDM (A2)+,D26,#0
        DATALDM (A2)+,D27,#0
        DATALDM (A2)+,D28,#0
        DATALDM (A2)+,D29,#0
        DATALDM (A2)+,D30,#0
        DATALDM (A2)+,D31,#0
        RTS
store_one_at_a_time:
        MOVE.L D0,(A2)+
        MOVE.L D1,(A2)+
        MOVE.L D2,(A2)+
        MOVE.L D3,(A2)+
        MOVE.L D4,(A2)+
        MOVE.L D5,(A2)+
        MOVE.L D6,(A2)+
        MOVE.L D7,(A2)+
        DATASTM D8,#0,(A2)+
        DATASTM D9,#0,(A2)+
        DATASTM D10,#0,(A2)+
        DATASTM D11,#0,(A2)+
        DATASTM D12,#0,(A2)+
        DATASTM D13,#0,(A2)+
        DATASTM D14,#0,(A2)+
        DATASTM D15,#0,(A2)+
        DATASTM D16,#0,(A2)+
        DATASTM D17,#0,(A2)+
        DATASTM D18,#0,(A2)+
        DATASTM D19,#0,(A2)+
        DATASTM D20,#0,(A2)+
        DATASTM D21,#0,(A2)+
        DATASTM D22,#0,(A2)+
        DATASTM D23,#0,(A2)+
        DATASTM D24,#0,(A2)+
        DATASTM D25,#0,(A2)+
        DATASTM D26,#0,(A2)+
        DATASTM D27,#0,(A2)+
        DATASTM D28,#0,(A2)+
        DATASTM D29,#0,(A2)+
        DATASTM D30,#0,(A2)+
        DATASTM D31,#0,(A2)+
        RTS
