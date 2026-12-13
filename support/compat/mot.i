; SPDX-License-Identifier: GPL-3.0-or-later
; Import explicitly with .use compat.mot (EVEN, DCB.B).
; The 68000 mot adapter checks the call before these statements expand.
.syntax opforge
.module compat.mot
    .pub
    .statement EVEN
        .fill byte, $ & 1, 0
    .endstatement

    .statement DCB.B word:count "," byte:value
        .fill byte, .count, .value
    .endstatement
.endmodule
