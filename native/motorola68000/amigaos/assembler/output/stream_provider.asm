; Shared Native output stream ABI. The format defines the frame layout.
	.module opforge.assembler.output.stream_provider
	.pub
; beginStream: A0=caller-owned frame. D0/CCR=0 on success or ERROR.
; Other registers are preserved. Call nextChunk only after a successful begin.
; nextChunk: A0=the same frame. D0/CCR=ITEM, END or ERROR.
; ITEM returns A0=borrowed data and D1=positive byte count. Consume or copy
; the bytes before calling again. Other registers are preserved.
; Keep the frame, scratch buffer and immutable inputs alive through END.
ITEM = 0
END = 1
ERROR = 2
	.endmodule
