        ; Calculate takes src,middle,dst and records each result via A1.
        ; Save each touched vector separately. Use low address registers throughout.
        LEA saved,A0
        VSTOREM V0,#0,(A0)+
        VSTOREM V8,#0,(A0)+
        VSTOREM V15,#0,(A0)+
        VSTOREM V16,#0,(A0)+
        VSTOREM V24,#0,(A0)+
        VSTOREM V31,#0,(A0)+
        LEA observed,A1
        ; Both input halves differ. Initialize possible bank aliases as decoys.
Seed .macro middle
        LEA decoy,A0
        VLOADM (A0),V0,#0
        VLOADM (A0),V8,#0
        VLOADM (A0),V15,#0
        VLOADM (A0),V16,#0
        VLOADM (A0),V24,#0
        VLOADM (A0),V31,#0
        LEA second,A0
        VLOADM (A0),.middle,#0
        LEA first,A0
.endmacro
        ; Follow each group with both input vectors and the other destination bank.
        .Seed V31
        VLOADM (A0),V16,#0
        .Calculate V16,V31,V8
        VSTOREM V16,#0,(A1)+
        VSTOREM V31,#0,(A1)+
        VSTOREM V24,#0,(A1)+

        .Seed V15
        VLOADM (A0),V0,#0
        .Calculate V0,V15,V24
        VSTOREM V0,#0,(A1)+
        VSTOREM V15,#0,(A1)+
        VSTOREM V8,#0,(A1)+

        .Seed V31
        .Calculate((A0),V31,V24)
        VLOADM (A0),V0,#0
        VSTOREM V0,#0,(A1)+
        VSTOREM V31,#0,(A1)+
        VSTOREM V8,#0,(A1)+
        LEA saved,A0
        VLOADM (A0)+,V0,#0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V15,#0
        VLOADM (A0)+,V16,#0
        VLOADM (A0)+,V24,#0
        VLOADM (A0)+,V31,#0
