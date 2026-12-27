; AB documented-divergence fixture: bounded 68080 FPU core and extensions

    .fpu 68080

start:
    FLOAD.L D0,FP1
    FMOVECR #11,FP0
    FSTOREM.D FP0,#2,(A0)
    FLOADM.D (A0)+,FP1,#2
    FLOAD.D (A0),FP0
    FSTORE.D FP1,(A1)
    FSIN FP0,FP1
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
    RTS
