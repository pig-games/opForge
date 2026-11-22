; RV32I malformed operands, invalid immediates, alignment, and excluded extensions.
        .cpu rv32i

        lw a0, sp
        addi a0, a1, 2048
        beq a0, a1, 3
        mul a0, a1, a2

        .end