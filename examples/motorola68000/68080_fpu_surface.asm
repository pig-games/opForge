; Motorola 68080 FPU surface fixture

        .cpu 68080
        .fpu 68080
        .org $1000

start:
        FNOP
        FLOAD.L D0,FP1
        FMOVECR #11,FP0
        FSTOREM.D FP0,#2,(A0)
        FLOADM.D (A0)+,FP1,#2
        FLOAD.L D0,FP3
        FSTORE.L FP3,D1
        FLOAD.D (A0),FP0
        FSTORE.D FP1,(A1)

        FADD FP1,FP2,FP2
        FMUL.L D4,FP3,FP13
        FADD.L D0,FP9,FP10
        FCMP.L D4,FP13
        FABS FP12,FP13
        FNEG FP12,FP13
        FSIN FP0,FP1
        FSINCOS FP0,.pair(FP1,FP2)
        FETOX FP0,FP1
        FLOAD.L D0,FP0
        FSTORE.S FP1,D1
        FINTRZ FP0,FP0
        FINT FP1,FP1

        FBEQ after_fb
after_fb:
        FDBNE.L D0,after_fdb_long
after_fdb_long:
        FDBNE D0,after_fdb
after_fdb:
        FSNE D3

        RTS

direct_fpu:
        FADD FP0,FP1,FP2
        FSUB FP7,FP6,FP5
        FMUL.L D3,FP4,FP5
        FADD.S (A0),FP1,FP2
        FDIV.D (A3),FP6,FP31
        FSQRT FP31,FP24
        FSQRT.L D7,FP3
        FSQRT.S D0,FP3
        FSQRT.D (A0),FP3
        FADD.L 16(A2),FP16,FP17
        FMUL.S (A4)+,FP3,FP2
        FSUB.D -(A4),FP7,FP0
        FDIV.L 6(A3,D2.W),FP4,FP5
        FMUL.L -4(A4,A2.L),FP4,FP5
        FADD.S $1234.W,FP1,FP2
        FDIV.D $123456.L,FP6,FP7
        FADD.L #-7,FP1,FP2
        FMUL.S #16777219,FP1,FP2
        FDIV.D #-2147483647,FP1,FP2
        FLOAD.S #1,FP0
        FADD.D #1,FP0,FP0
        FADD.L pc_target(PC),FP1,FP2
        FADD.L pc_target(PC,D1.W),FP1,FP2
pc_target:
        .end
