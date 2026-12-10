; SPDX-License-Identifier: GPL-3.0-or-later
; MOVE2 test for an AmigaOS shell on Apollo V4. Build one candidate per executable.
; PROBE_OPCODE and PROBE_EXTENSION are raw instruction words supplied with -D.

        .module main
        .cpu 68020

SysBase         = 4
OpenLibrary     = -552
CloseLibrary    = -414
VPrintf         = -954
RETURN_OK       = 0
RETURN_FAIL     = 20

        .section code, kind=code
start:
        MOVEM.L D2-D3/A5-A6,-(SP)
        LEA buffer(PC),A1
        MOVE.L #$7A6B5948,D2
        MOVE.L #$C1D2E3F4,D3
instruction:
        .word PROBE_OPCODE,PROBE_EXTENSION
        LEA result_registers(PC),A0
        MOVE.L D2,(A0)
        MOVE.L D3,4(A0)

        LEA dos_name(PC),A1
        MOVEQ #36,D0
        MOVEA.L SysBase.W,A6
        JSR OpenLibrary(A6)
        TST.L D0
        BEQ failed

        MOVEA.L D0,A5
        MOVEA.L A5,A6
        LEA result_format(PC),A0
        MOVE.L A0,D1
        LEA report(PC),A0
        MOVE.L A0,D2
        JSR VPrintf(A6)
        MOVE.L D0,D3
        MOVEA.L A5,A1
        MOVEA.L SysBase.W,A6
        JSR CloseLibrary(A6)
        TST.L D3
        BMI failed
        MOVEQ #RETURN_OK,D0
        BRA done

failed:
        MOVEQ #RETURN_FAIL,D0
done:
        MOVEM.L (SP)+,D2-D3/A5-A6
        RTS

        .align 4
report:
        .long (PROBE_OPCODE << 16) | PROBE_EXTENSION
result_registers:
        .long 0,0
        .long $11223344
buffer:
        .long $1234FEDC,$56789ABC
        .long $55667788
dos_name:
        .null "dos.library"
result_format:
        .byte "words=%08lx D2=%08lx D3=%08lx memory=%08lx [%08lx %08lx] %08lx",10,0
        .endsection
        .output "move2", format=hunk, sections=code
        .endmodule
