        LEA saved,A0
        DATASTM D0,#31,(A0)
        LEA observed,A1
        LEA initial,A0
        ; Each trial resets every D register. D6 supplies X, V and C set.
TestBanks .macro op,src,dst
        DATALDM (A0),D0,#31
        MOVE D6,CCR
        .op .src,.dst
        MOVE CCR,D6
        ANDI.L #$1f,D6
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
        DATASTM D0,#0,(A1)+
        DATASTM D8,#0,(A1)+
        DATASTM D16,#0,(A1)+
        DATASTM D24,#0,(A1)+
        MOVE.L D6,(A1)+
.endmacro
        ; The same low register fields select a different pair in each bank.
AllPairs .macro op
        .TestBanks .op,D7,D0
        .TestBanks .op,D7,D8
        .TestBanks .op,D7,D16
        .TestBanks .op,D7,D24
        .TestBanks .op,D15,D0
        .TestBanks .op,D15,D8
        .TestBanks .op,D15,D16
        .TestBanks .op,D15,D24
        .TestBanks .op,D23,D0
        .TestBanks .op,D23,D8
        .TestBanks .op,D23,D16
        .TestBanks .op,D23,D24
        .TestBanks .op,D31,D0
        .TestBanks .op,D31,D8
        .TestBanks .op,D31,D16
        .TestBanks .op,D31,D24
.endmacro
