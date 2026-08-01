; RV32I loads, stores, control transfer, fence, and system forms.
        .cpu rv32i

        lb a0, (0, sp)
        lh a1, (4, sp)
        lw a2, (8, sp)
        lbu a3, (4, sp)
        lhu a4, (8, sp)
        sb a5, (12, sp)
        sh a6, (16, sp)
        sw a7, (20, sp)

        beq a0, a1, 8
        bne a2, a3, 6
        blt a4, a5, 10
        bge a6, a7, 14
        bltu s0, s1, 12
        bgeu s2, s3, 16
        jal ra, 16
        jalr zero, (0, ra)

        fence 15, 15
        ecall
        ebreak

        .end