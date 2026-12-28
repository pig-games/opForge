; Motorola 68080 bounded additional surface (integer + AMMX + FPU)

        .cpu 68080
        .apollo on
        .org $1000

start:
        MOVEQ #1,D0
        CLR8 (A2)
        ADDIW.L #$1020,D0
        CMPIW.L #$1122,(A0)
        EXTUB.L E8
        EXTUW.L D1
        PERM #$0ABC,D0,E1
        MOVEC PCR,D0
        MOVEC D1,MWR
        MOVE SR,E0
        MOVE16 ($1234).L,(A1)
        DBRA.L D1,branchExtLoop
        BRA.S+ branchExtBra
        BSR.S+ branchExtBsr
        BNE.S+ branchExtBcc

        .org $10B0
branchExtLoop:
        NOP
branchExtBra:
        NOP
branchExtBsr:
        RTS
branchExtBcc:
        NOP

        MOVIW.L #$5566,D1
        MOV3Q #7,D2
        VLOADM (A0),V0,#1
        VADD.B V0,V1,V2
        VADDUS.B V0,V1,V2
        VSUB.W V8,V9,V10
        VSUBUS.B V0,V1,V2
        VAVG.B V0,V1,V2
        PACKPIX V0,V1,(A0)
        VMOVE16 V0,V1

        .fpu 68080
        FLOAD.L D0,FP1
        FMOVECR #11,FP0
        FSIN FP0,FP1
        FETOX FP0,FP1

        .end
