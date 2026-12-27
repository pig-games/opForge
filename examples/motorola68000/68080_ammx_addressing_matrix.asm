; Motorola 68080 full supported AMMX matrix for the current opForge slice

        .cpu 68080
        .org $1000

        .apollo on

start:
        VLOADM (A0),V0,#3
        VLOADM (A7)+,V16,#3
        DATALDM (A2)+,D31,#1
        DATASTM D31,#1,(A3)+
        SPLATB D17,V31
        SPLATW (A0),V16
        SPLATL D8,V1
        VAND V0,V1,V2
        VOR V4,V5,V6
        VADD.B V0,V1,V2
        VADDUS.W V4,V5,V6
        VSUB.B V8,V9,V10
        VSUBUS.W V12,V13,V14
        BSEL V31,V16,V8
        C2P V0,V1,V2
        P2C V31,V16,V8
        MERGEB (A2),V17,V30
        MERGEW V31,V2,V0
        MERGEL V0,V2,V4
        UNPACKPIX V16,V1,V30
        UNPACKBUSW V0,V1,V2
        PACKUSWB V16,V31,(A2)+
        PACKPIX V31,V0,-(A0)
        VLSR1 V31,V2
        VLSL1 (A2),V16
        STOREMASK V3,D17,(A2)
        VSTOREM V31,#1,(A2)+
        TEX (A0,A2,A1*D3),D4
        REX D4,(A0,A2,A1*D3)
        TEX (A7,A5,A6*D2),D1
        REX D7,(A2,A0,A3*D6)
        MOVE16 ($2000).L,(A1)
        VMOVE16 (A0),(A1)
        VMOVE16.BM (A2),(A3)
        VMOVE16.WM (A4),(A5)
        VMOVE16C (A6),(A7),D3
        VMOVE16C.WM (A1),(A0),D7

        .end
