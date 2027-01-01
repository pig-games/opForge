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
        FSTORE.D FP8,(A0)+
        FSTORE.D FP20,(A0)+
        FSTORE.D FP24,(A0)
        LEA two,A0
        FLOAD.D (A0),FP8
        MOVEQ #1,D1
        LEA samples,A0
        ; Raw controls followed by the same layout with symbolic operands.
        ; D1*4 selects the third word of each indexed table.
        ; The words on either side expose a two-byte base error.
        ; raw_load forward d16 and brief, backward d16, brief, full word and long.
        .word $fcba,$4001,$001c
        FSTORE.L FP20,(A0)+
        .word $fcbb,$4001,$140e
        FSTORE.L FP20,(A0)+
        BRA.W raw_load_back
        .word $1111,$2222
raw_load_base:
        .word $0001,$0002
raw_load_value:
        .word $0003,$0004,$0005,$0006,$0007,$0008
raw_load_back:
        .word $fcba,$4001,$fff0
        FSTORE.L FP20,(A0)+
        .word $fcbb,$4001,$14e2
        FSTORE.L FP20,(A0)+
        .word $fcbb,$4001,$1520,$ffd8
        FSTORE.L FP20,(A0)+
        .word $fcbb,$4001,$1d30,$ffff,$ffcc
        FSTORE.L FP20,(A0)+
        ; raw_add forward d16 and brief, backward d16, brief, full word and long.
        .word $fc7a,$8808,$001c
        FSTORE.L FP24,(A0)+
        .word $fc7b,$8808,$140e
        FSTORE.L FP24,(A0)+
        BRA.W raw_add_back
        .word $1111,$2222
raw_add_base:
        .word $0001,$0002
raw_add_value:
        .word $0003,$0004,$0005,$0006,$0007,$0008
raw_add_back:
        .word $fc7a,$8808,$fff0
        FSTORE.L FP24,(A0)+
        .word $fc7b,$8808,$14e2
        FSTORE.L FP24,(A0)+
        .word $fc7b,$8808,$1520,$ffd8
        FSTORE.L FP24,(A0)+
        .word $fc7b,$8808,$1d30,$ffff,$ffcc
        FSTORE.L FP24,(A0)+
        ; sym_load forward d16 and brief, backward d16, brief, full word and long.
        FLOAD.L sym_load_value(PC),FP20
        FSTORE.L FP20,(A0)+
        FLOAD.L sym_load_base(PC,D1.W*4),FP20
        FSTORE.L FP20,(A0)+
        BRA.W sym_load_back
        .word $1111,$2222
sym_load_base:
        .word $0001,$0002
sym_load_value:
        .word $0003,$0004,$0005,$0006,$0007,$0008
sym_load_back:
        FLOAD.L sym_load_value(PC),FP20
        FSTORE.L FP20,(A0)+
        FLOAD.L sym_load_base(PC,D1.W*4),FP20
        FSTORE.L FP20,(A0)+
        FLOAD.L sym_load_base.W(PC,D1.W*4),FP20
        FSTORE.L FP20,(A0)+
        FLOAD.L sym_load_base.L(PC,D1.L*4),FP20
        FSTORE.L FP20,(A0)+
        ; sym_add forward d16 and brief, backward d16, brief, full word and long.
        FADD.L sym_add_value(PC),FP8,FP24
        FSTORE.L FP24,(A0)+
        FADD.L sym_add_base(PC,D1.W*4),FP8,FP24
        FSTORE.L FP24,(A0)+
        BRA.W sym_add_back
        .word $1111,$2222
sym_add_base:
        .word $0001,$0002
sym_add_value:
        .word $0003,$0004,$0005,$0006,$0007,$0008
sym_add_back:
        FADD.L sym_add_value(PC),FP8,FP24
        FSTORE.L FP24,(A0)+
        FADD.L sym_add_base(PC,D1.W*4),FP8,FP24
        FSTORE.L FP24,(A0)+
        FADD.L sym_add_base.W(PC,D1.W*4),FP8,FP24
        FSTORE.L FP24,(A0)+
        FADD.L sym_add_base.L(PC,D1.L*4),FP8,FP24
        FSTORE.L FP24,(A0)+
        LEA saved,A0
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0)+,FP20
        FLOAD.D (A0),FP24
        .include "capture.i"
observed_msg:
        .byte "OBS fp_pc_pairs",10,0
        .align 4
saved:
        .long 0,0,0,0,0,0
two:
        .long $40000000,0
results:
        .long $a5a5a5a5
samples:
        .for 24
        .long 0
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/fp_pc_pairs.hunk", format=hunk, sections=code
.endmodule
