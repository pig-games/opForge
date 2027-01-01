; AB documented-divergence fixture: bounded 68080 AMMX core

    .apollo on

start:
    VLOADM (A0),V0,#1
    VADD.B V0,V1,V2
    VSUB.W V8,V9,V10
    PACKPIX V0,V1,(A0)
    VMOVE16 V0,V1
    RTS
