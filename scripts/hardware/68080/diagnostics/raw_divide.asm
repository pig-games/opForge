.module main
; Core 13035 observations. Record all bank aliases in each trial.
        .cpu 68080
        .fpu 68080
Rows = 108
Trials .macro
        ; DIVS.L D17,D26:D19
        .for 22
        .FirstTrial
        .word $4C41,$3E9A
        .SecondTrial
        .word $4C41,$3E9A
        BSR record_pair
        .endfor
        ; DIVSL.L D17,D26:D19
        .for 14
        .FirstTrial
        .word $4C41,$3A9A
        .SecondTrial
        .word $4C41,$3A9A
        BSR record_pair
        .endfor
        ; DIVU.L D17,D26:D19
        .for 12
        .FirstTrial
        .word $4C41,$369A
        .SecondTrial
        .word $4C41,$369A
        BSR record_pair
        .endfor
        ; DIVUL.L D17,D26:D19
        .for 6
        .FirstTrial
        .word $4C41,$329A
        .SecondTrial
        .word $4C41,$329A
        BSR record_pair
        .endfor
.endmacro
Seeds .macro
        ; Each row sets D17, D26, D19. Reuse for CCR $00 and $1F.
        ; DIVS.L
        .long $0000000b,$00000000,$00000025
        .long $0000000b,$ffffffff,$ffffffdb
        .long $0000000b,$00000000,$00000021
        .long $0000000b,$ffffffff,$ffffffdf
        .long $0000000b,$00000000,$00000003
        .long $0000000b,$ffffffff,$fffffffd
        .long $0000000b,$00000000,$00000000
        .long $0000000b,$00000001,$00000025
        .long $0000000b,$fffffffe,$ffffffdb
        .long $0000000b,$00000000,$80000003
        .long $0000000b,$ffffffff,$00000003
        .long $fffffff5,$00000000,$00000025
        .long $fffffff5,$ffffffff,$ffffffdb
        .long $fffffff5,$00000000,$00000021
        .long $fffffff5,$ffffffff,$ffffffdf
        .long $fffffff5,$00000000,$00000003
        .long $fffffff5,$ffffffff,$fffffffd
        .long $fffffff5,$00000000,$00000000
        .long $fffffff5,$00000001,$00000025
        .long $fffffff5,$fffffffe,$ffffffdb
        .long $fffffff5,$00000000,$80000003
        .long $fffffff5,$ffffffff,$00000003
        ; DIVSL.L
        .long $0000000b,$00000001,$00000025
        .long $0000000b,$fffffffe,$ffffffdb
        .long $0000000b,$00000001,$00000021
        .long $0000000b,$fffffffe,$ffffffdf
        .long $0000000b,$00000001,$00000003
        .long $0000000b,$fffffffe,$fffffffd
        .long $0000000b,$00000001,$00000000
        .long $fffffff5,$00000001,$00000025
        .long $fffffff5,$fffffffe,$ffffffdb
        .long $fffffff5,$00000001,$00000021
        .long $fffffff5,$fffffffe,$ffffffdf
        .long $fffffff5,$00000001,$00000003
        .long $fffffff5,$fffffffe,$fffffffd
        .long $fffffff5,$00000001,$00000000
        ; DIVU.L
        .long $0000000b,$00000000,$00000025
        .long $0000000b,$00000001,$00000025
        .long $0000000b,$00000000,$00000021
        .long $0000000b,$00000001,$00000021
        .long $0000000b,$00000000,$00000003
        .long $0000000b,$00000001,$00000003
        .long $0000000b,$00000000,$00000000
        .long $0000000b,$00000001,$00000000
        .long $0000000b,$00000000,$80000003
        .long $0000000b,$00000001,$80000003
        .long $0000000b,$00000000,$ffffffff
        .long $0000000b,$00000001,$ffffffff
        ; DIVUL.L
        .long $0000000b,$00000001,$00000025
        .long $0000000b,$00000001,$00000021
        .long $0000000b,$00000001,$00000003
        .long $0000000b,$00000001,$00000000
        .long $0000000b,$00000001,$80000003
        .long $0000000b,$00000001,$ffffffff
.endmacro
Message .macro
        .byte "OBS raw_divide",10,0
.endmacro
        .include "pair_ccr.i"
        .output "build/raw_divide.hunk", format=hunk, sections=code
.endmodule
