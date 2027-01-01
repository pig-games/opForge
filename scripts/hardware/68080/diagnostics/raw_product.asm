.module main
; Core 13035 observations. Record all bank aliases in each trial.
        .cpu 68080
        .fpu 68080
Rows = 60
Trials .macro
        ; MULS.L D17,D26:D19
        .for 15
        .FirstTrial
        .word $4C01,$3E9A
        .SecondTrial
        .word $4C01,$3E9A
        BSR record_pair
        .endfor
        ; MULU.L D17,D26:D19
        .for 15
        .FirstTrial
        .word $4C01,$369A
        .SecondTrial
        .word $4C01,$369A
        BSR record_pair
        .endfor
.endmacro
Seeds .macro
        ; Each row sets D17, D26, D19. Reuse for CCR $00 and $1F.
        ; MULS.L
        .long $00000000,$12345678,$00000025
        .long $00000025,$12345678,$00000000
        .long $00000001,$12345678,$00000001
        .long $00000003,$12345678,$80000003
        .long $ffffffff,$12345678,$00000001
        .long $ffffffff,$12345678,$ffffffff
        .long $fffffffe,$12345678,$00000003
        .long $fffffffe,$12345678,$fffffffd
        .long $00000002,$12345678,$80000000
        .long $00010000,$12345678,$00010000
        .long $80000000,$12345678,$80000000
        .long $40000000,$12345678,$00000003
        .long $7fffffff,$12345678,$7fffffff
        .long $80000000,$12345678,$ffffffff
        .long $fffffffe,$12345678,$10000001
        ; MULU.L
        .long $00000000,$12345678,$00000025
        .long $00000025,$12345678,$00000000
        .long $00000001,$12345678,$00000001
        .long $00000003,$12345678,$80000003
        .long $ffffffff,$12345678,$00000001
        .long $ffffffff,$12345678,$ffffffff
        .long $fffffffe,$12345678,$00000003
        .long $fffffffe,$12345678,$fffffffd
        .long $00000002,$12345678,$80000000
        .long $00010000,$12345678,$00010000
        .long $80000000,$12345678,$80000000
        .long $40000000,$12345678,$00000003
        .long $7fffffff,$12345678,$7fffffff
        .long $80000000,$12345678,$ffffffff
        .long $fffffffe,$12345678,$10000001
.endmacro
Message .macro
        .byte "OBS raw_product",10,0
.endmacro
        .include "pair_ccr.i"
        .output "build/raw_product.hunk", format=hunk, sections=code
.endmodule
