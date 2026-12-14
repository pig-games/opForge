.syntax mot
.cpu 68020
    XDEF _C,_D,_B
    XREF _E

    SECTION text,CODE_F
    nop
_C:
    DC.L _D+4,_E
    rts
.endsection

    SECTION gfx,DATA_C
    DC.L _B
_D:
    DC.L _E-4,_C
    DC.B $23
.endsection

    SECTION work,BSS
    .res byte,6
_B:
    .res byte,2
.endsection

.output "out.bin",format=hunk-object,sections=text,gfx,work
