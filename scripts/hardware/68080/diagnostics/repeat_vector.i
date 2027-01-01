        LEA saved,A2
        BSR load_one_at_a_time
        BRA capture
        ; The seed, save, restore and readback use repeat zero only.
SeedValue .macro idx
        .long $11223300+.idx,$44556600+.idx,$77889900+.idx,$aabbcc00+.idx
.endmacro
MemoryValue .macro idx
        .long $e1c2a300+.idx,$98765400+.idx,$3f2e1d00+.idx,$54d87a00+.idx
.endmacro
load_one_at_a_time:
        VLOADM (A2)+,V0,#0
        VLOADM (A2)+,V1,#0
        VLOADM (A2)+,V2,#0
        VLOADM (A2)+,V3,#0
        VLOADM (A2)+,V4,#0
        VLOADM (A2)+,V5,#0
        VLOADM (A2)+,V6,#0
        VLOADM (A2)+,V7,#0
        VLOADM (A2)+,V8,#0
        VLOADM (A2)+,V9,#0
        VLOADM (A2)+,V10,#0
        VLOADM (A2)+,V11,#0
        VLOADM (A2)+,V12,#0
        VLOADM (A2)+,V13,#0
        VLOADM (A2)+,V14,#0
        VLOADM (A2)+,V15,#0
        VLOADM (A2)+,V16,#0
        VLOADM (A2)+,V17,#0
        VLOADM (A2)+,V18,#0
        VLOADM (A2)+,V19,#0
        VLOADM (A2)+,V20,#0
        VLOADM (A2)+,V21,#0
        VLOADM (A2)+,V22,#0
        VLOADM (A2)+,V23,#0
        VLOADM (A2)+,V24,#0
        VLOADM (A2)+,V25,#0
        VLOADM (A2)+,V26,#0
        VLOADM (A2)+,V27,#0
        VLOADM (A2)+,V28,#0
        VLOADM (A2)+,V29,#0
        VLOADM (A2)+,V30,#0
        VLOADM (A2)+,V31,#0
        RTS
store_one_at_a_time:
        VSTOREM V0,#0,(A2)+
        VSTOREM V1,#0,(A2)+
        VSTOREM V2,#0,(A2)+
        VSTOREM V3,#0,(A2)+
        VSTOREM V4,#0,(A2)+
        VSTOREM V5,#0,(A2)+
        VSTOREM V6,#0,(A2)+
        VSTOREM V7,#0,(A2)+
        VSTOREM V8,#0,(A2)+
        VSTOREM V9,#0,(A2)+
        VSTOREM V10,#0,(A2)+
        VSTOREM V11,#0,(A2)+
        VSTOREM V12,#0,(A2)+
        VSTOREM V13,#0,(A2)+
        VSTOREM V14,#0,(A2)+
        VSTOREM V15,#0,(A2)+
        VSTOREM V16,#0,(A2)+
        VSTOREM V17,#0,(A2)+
        VSTOREM V18,#0,(A2)+
        VSTOREM V19,#0,(A2)+
        VSTOREM V20,#0,(A2)+
        VSTOREM V21,#0,(A2)+
        VSTOREM V22,#0,(A2)+
        VSTOREM V23,#0,(A2)+
        VSTOREM V24,#0,(A2)+
        VSTOREM V25,#0,(A2)+
        VSTOREM V26,#0,(A2)+
        VSTOREM V27,#0,(A2)+
        VSTOREM V28,#0,(A2)+
        VSTOREM V29,#0,(A2)+
        VSTOREM V30,#0,(A2)+
        VSTOREM V31,#0,(A2)+
        RTS
