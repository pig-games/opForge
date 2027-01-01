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
        VSTOREM V0,#0,(A0)+
        VSTOREM V1,#0,(A0)+
        VSTOREM V2,#0,(A0)+
        VSTOREM V14,#0,(A0)+
        VSTOREM V15,#0,(A0)+
        VSTOREM V17,#0,(A0)+
        VSTOREM V18,#0,(A0)+
        VSTOREM V30,#0,(A0)+
        VSTOREM V31,#0,(A0)+
        LEA decoy,A0
        VLOADM (A0),V0,#0
        VLOADM (A0),V1,#0
        VLOADM (A0),V2,#0
        VLOADM (A0),V14,#0
        VLOADM (A0),V15,#0
        VLOADM (A0),V17,#0
        VLOADM (A0),V18,#0
        VLOADM (A0),V30,#0
        VLOADM (A0),V31,#0
        LEA observed,A1
        LEA background,A0
        VLOADM (A0),V17,#0
        LEA foreground,A0
        VLOADM (A0),V2,#0
        ; Alpha 0, 1, 128 and 255. Observe both register and memory forms.
        VMULA V2,V17,V14
        VSTOREM V14,#0,(A1)+
        VMULA (A0),V17,V30
        VSTOREM V30,#0,(A1)+
        ; Reverse both input registers. Advance the output separately.
        PACKPIX V17,V2,(A1)
        LEA 16(A1),A1
        PACKPIX V2,V17,(A1)
        LEA 16(A1),A1
        ; Use independent RGB565 words. Read each member individually.
        LEA rgb565,A0
        VLOADM (A0),V18,#0
        UNPACKPIX V18,V0,V30
        VSTOREM V30,#0,(A1)+
        VSTOREM V31,#0,(A1)+
        UNPACKPIX (A0),V0,V14
        VSTOREM V14,#0,(A1)+
        VSTOREM V15,#0,(A1)+
        ; Verify the input and decoy registers.
        VSTOREM V0,#0,(A1)+
        VSTOREM V1,#0,(A1)+
        VSTOREM V2,#0,(A1)+
        VSTOREM V17,#0,(A1)+
        VSTOREM V18,#0,(A1)+
        LEA saved,A0
        VLOADM (A0)+,V0,#0
        VLOADM (A0)+,V1,#0
        VLOADM (A0)+,V2,#0
        VLOADM (A0)+,V14,#0
        VLOADM (A0)+,V15,#0
        VLOADM (A0)+,V17,#0
        VLOADM (A0)+,V18,#0
        VLOADM (A0)+,V30,#0
        VLOADM (A0)+,V31,#0
        .include "capture.i"
observed_msg:
        .byte "OBS vector_pixels",10,0
        .align 4
saved:
        .for 36
        .long 0
        .endfor
foreground:
        .long $00122039,$010508a1,$80fa3cd9,$ff123456
background:
        .long $00c73c01,$00ffffe0,$00bb8df1,$00798596
rgb565:
        .long $f80007e0,$001fffff,$08417763,$82490000
decoy:
        .long $08672345,$12457800,$f0e1d2c3,$b4a59687
results:
        .long $a5a5a5a5
observed:
        .for 52
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_pixels.hunk", format=hunk, sections=code
.endmodule
