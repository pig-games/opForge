; Motorola 68080 FPU surface fixture

        .cpu 68080
        .fpu 68080
        .org $1000

start:
        FNOP
        FMOVE FP0,FP1
        FMOVECR #11,FP0
        FMOVEM FP0/FP2,(A0)
        FMOVEM (A0)+,FP1/FP3
        FMOVE.L D0,FPCR
        FMOVE.L FPSR,D1
        FMOVE.D D0,FP0
        FMOVE.D FP1,D1

        FADD FP1,FP2
        FMUL.W E4,FP3,E5
        FADD.W D0,E1,E2
        FCMP.W E4,FP3,E5
        FSCALE E4,FP3,E5
        FREM E4,FP3,E5
        FSIN FP0,FP1
        FSINCOS FP0,.pair(FP1,FP2)
        FETOX FP0,FP1
        FLOADI.D D0,FP0
        FSTOREI.X FP1,D1
        FMOVERZ.L FP0,D0
        FMOVEURZ.W FP1,D1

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
        FDIV.D (B3),FP6,E23
        FSQRT E23,E15,E16
        FSQRT.L E7,FP2,FP3
        FSQRT.S E8,FP2,FP3
        FSQRT.D E16,FP2,FP3
        FADD.L 16(B2),E8,E9
        FMUL.S (A4)+,FP3,FP2
        FSUB.D -(B4),FP7,FP0
        FDIV.L 6(A3,D2.W),FP4,FP5
        FMUL.L -4(B4,A2.L),FP4,FP5
        FADD.S $1234.W,FP1,FP2
        FDIV.D $123456.L,FP6,FP7
        FADD.L #-7,FP1,FP2
        FMUL.S #16777219,FP1,FP2
        FDIV.D #-2147483647,FP1,FP2
        FMOVE.S #1.s,FP0
        FADD.D #1.d,FP0
        FADD.L pc_target(PC),FP1,FP2
        FADD.L pc_target(PC,D1.W),FP1,FP2
pc_target:
        .end
