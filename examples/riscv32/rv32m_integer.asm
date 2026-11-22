; RV32M integer multiply, divide, and remainder forms.
        .cpu rv32i

        mul x1, x2, x3
        mulh ra, sp, gp
        mulhsu t0, t1, t2
        mulhu s0, s1, a0
        div a1, a2, a3
        divu a4, a5, a6
        rem s2, s3, s4
        remu t3, t4, t5

        .end