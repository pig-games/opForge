; Forward byte copy body, included inside a caller-owned routine .block.
; Inputs: A0/A1=readable/writable ranges, D0=validated unsigned byte count.
; Outputs: A0/A1 advanced by count; D0=0. Other registers preserved.
; Zero count accesses neither range. Forward copy order is preserved, including
; overlapping ranges; callers requiring memmove semantics must reject overlap.
; No capacity checks or error status. CCR: N/V/C clear, Z set; X unchanged for
; zero count, otherwise cleared by the final subtract. No extra call boundary.
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
