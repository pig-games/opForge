; Forward longword/tail copy body, inside a caller-owned routine .block.
; Inputs: A0/A1=validated readable/writable ranges, D0=unsigned byte count.
; Longword accesses require aligned pointers when count >= 4.
; Outputs: A0/A1 advanced by count; D0=0. Other registers preserved.
; Zero count accesses neither range. Preserve this longword-then-byte order;
; this is not memmove, and callers remain responsible for overlap policy.
; No capacity checks or error status. CCR: N/V/C clear, Z set; X unchanged for
; zero count, otherwise cleared by the final subtract. No extra call boundary.
longs
	cmpi.l #4, d0
	blo.w tail
	move.l (a0)+, (a1)+
	subq.l #4, d0
	bra.w longs
tail
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
