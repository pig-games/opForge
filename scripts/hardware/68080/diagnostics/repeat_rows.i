        ; A4 is the row start. A2 walks the 32 individual registers.
        ; A0 or A1 addresses the middle of two full 32-register buffers.
prepare:
        LEA seed,A2
        BSR load_one_at_a_time
        LEA OriginOffset(A4),A0
        LEA OriginOffset(A4),A1
        RTS
capture_row:
        .FindEnd
        LEA OriginOffset(A4),A3
        SUBA.L A3,A5
        MOVE.L A5,(A4)
        LEA 8(A4),A2
        BSR store_one_at_a_time
        LEA 8(A4),A3
        SUBA.L A3,A2
        MOVE.L A2,4(A4)
        LEA RowBytes(A4),A4
        RTS
capture:
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .fill byte,BlockBytes,0
seed:
        .for i in 0..=31
        .SeedValue i
        .endfor
results:
        .long $a5a5a5a5
observed:
        .for 5
        .long $cccccccc,$cccccccc
        .fill byte,BlockBytes,$cc
        .long $a5a5a5a5
        .fill byte,BlockBytes,$dd
        .for j in 0..=31
        .MemoryValue j
        .endfor
        .long $5a5a5a5a
        .endfor
        .long $5a5a5a5a
results_end:
