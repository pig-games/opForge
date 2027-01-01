; Motorola 68080 representative AMMX slice

        .cpu 68080
        .org $1000

        .apollo on

start:
        VLOADM (A0)+,V0,#1
        VADD.B V0,V1,V2
        VSUB.W V8,V9,V10
        MERGEW V0,V1,V2
        VMOVE16 V2,(A1)+

        .end
