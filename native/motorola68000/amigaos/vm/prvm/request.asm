; Shared OPRP header and packed-record transport checks. Entries own grammar rules.
; @opforge-owner: opforge.vm.prvm.request
	.module opforge.vm.prvm.request
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.section code, kind=code
	.pub

; A4 points to a readable request of at least PRVM_REQUEST_FRAME_SIZE bytes.
; Return D0 = OK or INVALID_ARGUMENT, with CCR reflecting D0. No other clobbers.
header	.block
	cmpi.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a4)
	bne.s invalid
	cmpi.w #abi.PRVM_REQUEST_FRAME_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a4)
	blo.s invalid
	moveq #abi.PRVM_STATUS_OK, d0
	rts
invalid
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; header

; Specialized services accept START for their own entry kind. The caller checks
; for null and applies its alignment policy before passing A4 here.
; D0 = available bytes (unsigned), D1.w = expected kind.
; Return D0 = OK or INVALID_ARGUMENT, with CCR reflecting D0. No other clobbers.
start	.block
	cmpi.l #abi.PRVM_REQUEST_FRAME_SIZE, d0
	blo.s invalid
	bsr.w header
	bne.s done
	cmp.w abi.PRVM_FRAME_ENTRY_KIND(a4), d1
	bne.s invalid
	tst.w abi.PRVM_FRAME_CALL_MODE(a4)  ; START is zero
	bne.s invalid
done
	rts
invalid
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; start

; A4=validated START request for a packed-record service. Check its shared
; transport bounds; each entry retains its own request/record flag policy.
; D0/CCR=status. Success A6=source,D6=record bytes,A5=program; others kept.
packed	.block
	tst.l abi.PRVM_FRAME_TOKEN_PTR(a4)
	bne.w invalid
	tst.l abi.PRVM_FRAME_TOKEN_COUNT(a4)
	bne.w invalid
	move.l abi.PRVM_FRAME_STEP_BUDGET(a4), d0
	bmi.w invalid
	move.l abi.PRVM_FRAME_RESULT_CAPACITY(a4), d0
	bmi.w invalid
	move.l abi.PRVM_FRAME_SOURCE_PTR(a4), d0
	beq.w invalid
	movea.l d0, a6
	move.l abi.PRVM_FRAME_SOURCE_LEN(a4), d6
	cmpi.l #abi.PRVM_PACKED_RECORD_BYTES, d6
	blo.w invalid
	cmpi.l #abi.PRVM_PACKED_MAX_RECORD_BYTES, d6
	bhi.w invalid
	moveq #0, d0
	move.b (a6), d0
	addq.l #1, d0
	cmp.l d6, d0
	bne.w invalid
	move.l abi.PRVM_FRAME_PROGRAM_PTR(a4), d0
	beq.w invalid
	movea.l d0, a5
	moveq #abi.PRVM_STATUS_OK, d0
	rts
invalid
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; packed

	.endsection
	.endmodule
