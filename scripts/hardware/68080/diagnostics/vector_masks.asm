.module main
; Core 13020 diagnostic. Return observations without asserting a CPU pass.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        DATASTM D0,#31,(A0)
        LEA vectors,A0
        VSTOREM V1,#0,(A0)+
        VSTOREM V17,#0,(A0)+
        LEA masks,A0
        DATALDM (A0),D0,#31
        LEA decoy,A0
        VLOADM (A0),V1,#0
        LEA input,A0
        VLOADM (A0),V17,#0
        LEA observed,A1
        VSTOREM V17,#0,(A1)+
        VSTOREM V1,#0,(A1)+
        ; One bit enabled in each low mask, its complement in the high bank.
        ; Use plain indirect with explicit slot advances, even when the count is zero.
StoreOne .macro reg
        STOREMASK V17,.reg,(A1)
        LEA 16(A1),A1
.endmacro
        .StoreOne D0
        .StoreOne D1
        .StoreOne D2
        .StoreOne D3
        .StoreOne D4
        .StoreOne D5
        .StoreOne D6
        .StoreOne D7
        .StoreOne D8
        .StoreOne D9
        .StoreOne D10
        .StoreOne D11
        .StoreOne D12
        .StoreOne D13
        .StoreOne D14
        .StoreOne D15
        .StoreOne D16
        .StoreOne D17
        .StoreOne D18
        .StoreOne D19
        .StoreOne D20
        .StoreOne D21
        .StoreOne D22
        .StoreOne D23
        .StoreOne D24
        .StoreOne D25
        .StoreOne D26
        .StoreOne D27
        .StoreOne D28
        .StoreOne D29
        .StoreOne D30
        .StoreOne D31
        VSTOREM V17,#0,(A1)+
        VSTOREM V1,#0,(A1)+
        DATASTM D0,#31,(A1)
        LEA 128(A1),A1
        LEA counts,A0
        DATALDM (A0),D0,#31
        LEA mixed,A0
        ; Count in bytes. Check odd boundaries and the transparent words.
CopyOne .macro op,reg
        .op (A0),(A1),.reg
        LEA 16(A1),A1
.endmacro
Sweep .macro op
        .CopyOne .op,D0
        .CopyOne .op,D1
        .CopyOne .op,D2
        .CopyOne .op,D3
        .CopyOne .op,D4
        .CopyOne .op,D5
        .CopyOne .op,D6
        .CopyOne .op,D7
        .CopyOne .op,D8
        .CopyOne .op,D9
        .CopyOne .op,D10
        .CopyOne .op,D11
        .CopyOne .op,D12
        .CopyOne .op,D13
        .CopyOne .op,D14
        .CopyOne .op,D15
        .CopyOne .op,D16
        .CopyOne .op,D17
        .CopyOne .op,D31
.endmacro
        .Sweep VMOVE16C.BM
        .Sweep VMOVE16C.WM
        DATASTM D0,#31,(A1)
        LEA vectors,A0
        VLOADM (A0)+,V1,#0
        VLOADM (A0)+,V17,#0
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS vector_masks",10,0
        .align 4
saved:
        .for 32
        .long 0
        .endfor
vectors:
        .for 8
        .long 0
        .endfor
masks:
        .long $a5a58000,$a5a54000,$a5a52000,$a5a51000
        .long $a5a50800,$a5a50400,$a5a50200,$a5a50100
        .long $a5a50080,$a5a50040,$a5a50020,$a5a50010
        .long $a5a50008,$a5a50004,$a5a50002,$a5a50001
        .long $5a5a7fff,$5a5abfff,$5a5adfff,$5a5aefff
        .long $5a5af7ff,$5a5afbff,$5a5afdff,$5a5afeff
        .long $5a5aff7f,$5a5affbf,$5a5affdf,$5a5affef
        .long $5a5afff7,$5a5afffb,$5a5afffd,$5a5afffe
counts:
        .long $00000000,$00000001,$00000002,$00000003
        .long $00000004,$00000005,$00000006,$00000007
        .long $00000008,$00000009,$0000000a,$0000000b
        .long $0000000c,$0000000d,$0000000e,$0000000f
        .long $00000010,$00000011,$00000012,$00000013
        .long $00000014,$00000015,$00000016,$00000017
        .long $00000018,$00000019,$0000001a,$0000001b
        .long $0000001c,$0000001d,$0000001e,$0000001f
decoy:
        .long $f0f1f2f3,$f4f5f6f7,$f8f9fafb,$fcfdfeff
input:
        .long $01020304,$05060708,$090a0b0c,$0d0e0f10
mixed:
        .long $0011f81f,$f81e0022,$331f4400,$f81f5566
results:
        .long $a5a5a5a5
observed:
        .for 360
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_masks.hunk", format=hunk, sections=code
.endmodule
