; RV32I upper-immediate, register-immediate, and register-register forms.
        .cpu rv32i

        lui t0, 74565
        auipc t1, 1048575

        addi a0, a1, 2047
        slti a2, a3, 7
        sltiu a4, a5, 8
        xori a6, a7, 85
        ori s0, s1, 1
        andi s2, s3, 16
        slli s4, s5, 31
        srli s6, s7, 30
        srai s8, s9, 29

        add t0, t1, t2
        sub t3, t4, t5
        sll t6, a0, a1
        slt a2, a3, a4
        sltu a5, a6, a7
        xor s0, s1, s2
        srl s3, s4, s5
        sra s6, s7, s8
        or s9, s10, s11
        and t0, t1, t2

        .end