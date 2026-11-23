; Executable OPRP header regression matrix, reached by the native smoke proof.
; @opforge-owner: opforge.tests.prvm.prvm_frame_harness
	.module opforge.tests.prvm.prvm_frame_harness
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.runtime as runtime
	.use opforge.vm.prvm.macro_runtime as dispatcher
	.use opforge.vm.prvm.macro_descriptors as macro_descriptors
	.use opforge.vm.prvm.macro_fragments as macro_fragments
	.use opforge.vm.prvm.packed_file as packed_file
	.use opforge.vm.prvm.packed_data as packed_data
	.use opforge.vm.prvm.packed_metadata as packed_metadata
	.use opforge.vm.prvm.target_bootstrap as target_bootstrap
	.use opforge.vm.prvm.packed_declaration as packed_declaration
	.use opforge.vm.prvm.packed_text as packed_text
PATH_DIRECT = 0
PATH_DISPATCH = 1
PATH_RUNTIME = 2
PATH_COUNT = 3
LAST_RUNTIME_MACRO = abi.PRVM_ENTRY_KIND_MACRO_FRAGMENTS
	.pub
	.section code, kind=code
; D0=zero iff every direct service and both public dispatch paths preserve their
; exact rejection policy. All other registers preserved. A deliberately invalid
; zero-length program proves START gets beyond the common frame header; RESUME
; and unknown modes must fail earlier. No test depends on production validators.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.l ProbeCount
	; OPASM accepts both defined modes; program validation precedes resume state.
	moveq #abi.PRVM_ENTRY_KIND_OPASM_STATEMENT, d7
	moveq #PATH_RUNTIME, d4
	bsr.w baseline
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d5
	bsr.w probe
	bne.w failed
	move.w #abi.PRVM_CALL_MODE_RESUME, abi.PRVM_FRAME_CALL_MODE(a4)
	bsr.w probe
	bne.w failed
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
	move.w #2, abi.PRVM_FRAME_CALL_MODE(a4)
	bsr.w probe
	bne.w failed
	lea Services, a5
entry
	move.l (a5)+, d7
	beq.w entriesDone
	movea.l (a5)+, a6
	moveq #PATH_DIRECT, d4
path
	clr.l ProbeCount
	bsr.w baseline
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d5
	cmpi.l #PATH_RUNTIME, d4
	bne.w start
	cmpi.l #LAST_RUNTIME_MACRO, d7
	bls.w start
	moveq #abi.PRVM_STATUS_ENTRY_BOUNDARY, d5
start
	bsr.w probe
	bne.w failed
	cmpi.l #abi.PRVM_ENTRY_KIND_TARGET_BOOTSTRAP, d7
	bne.w bootstrapReady
	cmpi.l #PATH_RUNTIME, d4
	beq.w bootstrapReady
	; Canonical word stride plus zero padding is rejected by this long reader.
	move.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	clr.w abi.PRVM_FRAME_TOKEN_PADDING(a4)
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
	bsr.w probe
	bne.w failed
	bsr.w baseline
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d5
bootstrapReady
	; Direct services use unsigned available bytes, public dispatch uses signed.
	move.l #$80000000, d6
	cmpi.l #PATH_DIRECT, d4
	beq.w highSize
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
highSize
	bsr.w probe
	bne.w failed
	bsr.w baseline
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d5
	cmpi.l #PATH_RUNTIME, d4
	bne.w oddCopy
	cmpi.l #LAST_RUNTIME_MACRO, d7
	bls.w oddCopy
	moveq #abi.PRVM_STATUS_ENTRY_BOUNDARY, d5
oddCopy
	; 68020 supports odd word access. Preserve each entry's existing policy.
	movea.l a4, a0
	lea OddFrame+1, a1
	move.l d6, d0
	subq.l #1, d0
copy
	move.b (a0)+, (a1)+
	dbra d0, copy
	lea OddFrame+1, a4
	cmpi.l #abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, d7
	beq.w oddProbe
	cmpi.l #PATH_RUNTIME, d4
	bne.w oddRejected
	cmpi.l #LAST_RUNTIME_MACRO, d7
	bhi.w oddProbe
oddRejected
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
oddProbe
	bsr.w probe
	bne.w failed
	bsr.w baseline
	moveq #abi.PRVM_STATUS_INVALID_PROGRAM, d5
	cmpi.l #PATH_RUNTIME, d4
	bne.w sized
	cmpi.l #LAST_RUNTIME_MACRO, d7
	bls.w sized
	moveq #abi.PRVM_STATUS_ENTRY_BOUNDARY, d5
sized
	; Larger caller storage and declared frame sizes remain accepted.
	addq.l #4, d6
	move.w d6, abi.PRVM_FRAME_FRAME_SIZE(a4)
	bsr.w probe
	bne.w failed
	bsr.w baseline
	; Reserved words retain their existing ignored policy.
	move.l #-1, abi.PRVM_FRAME_RESERVED_FIRST(a4)
	move.l #-1, abi.PRVM_FRAME_RESERVED_LAST(a4)
	bsr.w probe
	bne.w failed
	bsr.w baseline
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
	move.w #abi.PRVM_CALL_MODE_RESUME, abi.PRVM_FRAME_CALL_MODE(a4)
	; runtime rejects non-OPASM entries 5..10 as entry boundaries after mode.
	cmpi.l #PATH_RUNTIME, d4
	bne.w resume
	cmpi.l #LAST_RUNTIME_MACRO, d7
	bls.w resume
	moveq #abi.PRVM_STATUS_ENTRY_BOUNDARY, d5
resume
	bsr.w probe
	bne.w failed
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
	move.w #2, abi.PRVM_FRAME_CALL_MODE(a4)
	bsr.w probe
	bne.w failed
	move.w #-1, abi.PRVM_FRAME_CALL_MODE(a4)
	bsr.w probe
	bne.w failed
	bsr.w baseline
	; Bad entry has a distinct OPASM status, but bad magic and bad mode win.
	clr.w abi.PRVM_FRAME_ENTRY_KIND(a4)
	cmpi.l #PATH_RUNTIME, d4
	bne.w wrongEntry
	moveq #abi.PRVM_STATUS_ENTRY_BOUNDARY, d5
wrongEntry
	bsr.w probe
	bne.w failed
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d5
	clr.l abi.PRVM_FRAME_MAGIC(a4)
	bsr.w probe
	bne.w failed
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a4)
	move.w #2, abi.PRVM_FRAME_CALL_MODE(a4)
	bsr.w probe
	bne.w failed
	bsr.w baseline
	move.l d6, d0
	subq.l #1, d0
	move.w d0, abi.PRVM_FRAME_FRAME_SIZE(a4)
	bsr.w probe
	bne.w failed
	bsr.w baseline
	clr.l abi.PRVM_FRAME_MAGIC(a4)
	bsr.w probe
	bne.w failed
	bsr.w baseline
	subq.l #1, d6
	bsr.w probe
	bne.w failed
	moveq #0, d6
	bsr.w probe
	bne.w failed
	; Packed services share transport bounds while retaining entry flag policies.
	cmpi.l #abi.PRVM_ENTRY_KIND_PACKED_FILE, d7
	blo.w outerBounds
	cmpi.l #abi.PRVM_ENTRY_KIND_TARGET_BOOTSTRAP, d7
	beq.w outerBounds
	cmpi.l #PATH_RUNTIME, d4
	beq.w outerBounds
	lea PackedInvalid, a3
packedBounds
	bsr.w baseline
	moveq #0, d0
	move.w (a3)+, d0
	bmi.w outerBounds
	movea.l a4, a0
	adda.l d0, a0
	move.l (a3)+, (a0)
	move.l a3, -(sp)
	bsr.w probe
	movea.l (sp)+, a3
	bne.w failed
	bra.w packedBounds
outerBounds
	; Null frame must be rejected before any field access, even with full size.
	move.l #abi.PRVM_REQUEST_FRAME_SIZE, d6
	suba.l a4, a4
	bsr.w probe
	bne.w failed
	addq.l #1, d4
	cmpi.l #PATH_COUNT, d4
	bne.w path
	bra.w entry
entriesDone
	moveq #0, d0
	bra.w done
failed
	lea FailureWords, a0
	lea FailureDigits, a1
	moveq #7, d6
word
	move.l (a0)+, d0
	moveq #7, d2
digit
	rol.l #4, d0
	move.l d0, d3
	andi.b #15, d3
	cmpi.b #10, d3
	blo.w decimal
	addi.b #7, d3
decimal
	addi.b #'0', d3
	move.b d3, (a1)+
	dbra d2, digit
	addq.l #1, a1
	dbra d6, word
	moveq #1, d0
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend
	.priv
; Minimal valid outer service input, with a bounded but invalid empty program.
; Entry 2 owns the 112-byte macro extension; other entries use the common prefix.
baseline	.block
	lea Frame, a4
	movea.l a4, a0
	moveq #abi.PRVM_MACRO_REQUEST_FRAME_SIZE/2-1, d0
clear
	clr.w (a0)+
	dbra d0, clear
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a4)
	moveq #abi.PRVM_REQUEST_FRAME_SIZE, d6
	cmpi.l #abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, d7
	bne.w sizeReady
	moveq #abi.PRVM_MACRO_REQUEST_FRAME_SIZE, d6
sizeReady
	move.w d6, abi.PRVM_FRAME_FRAME_SIZE(a4)
	move.w d7, abi.PRVM_FRAME_ENTRY_KIND(a4)
	move.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	; Bootstrap's existing entry contract reads this field as a longword.
	cmpi.l #abi.PRVM_ENTRY_KIND_TARGET_BOOTSTRAP, d7
	bne.w tokenReady
	move.l #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
tokenReady
	move.l #Source, abi.PRVM_FRAME_SOURCE_PTR(a4)
	move.l #4, abi.PRVM_FRAME_SOURCE_LEN(a4)
	move.l #Program, abi.PRVM_FRAME_PROGRAM_PTR(a4)
	move.l #Output, abi.PRVM_FRAME_RESULT_PTR(a4)
	move.l #32, abi.PRVM_FRAME_RESULT_CAPACITY(a4)
	move.l #1000, abi.PRVM_FRAME_STEP_BUDGET(a4)
	rts
	.bend
; Require exact status and zero publication; caller storage stays untouched.
probe	.block
	addq.l #1, ProbeCount
	move.l #$a5a5a5a5, Output
	movea.l a4, a0
	move.l d6, d0
	move.l #$deadbeef, d2
	cmpi.l #PATH_DISPATCH, d4
	beq.w dispatch
	cmpi.l #PATH_RUNTIME, d4
	beq.w runtime
	jsr (a6)
	bra.w returned
dispatch
	jsr dispatcher.run
	bra.w returned
runtime
	jsr runtime.prvmRun68000
returned
	cmp.l d5, d0
	bne.w failed
	tst.l d2
	bne.w failed
	tst.l d1
	bne.w failed
	tst.l d3
	bne.w failed
	cmpi.l #$a5a5a5a5, Output
	bne.w failed
	moveq #0, d0
	rts
failed
	lea FailureWords, a0
	move.l d7, (a0)+
	move.l d4, (a0)+
	move.l ProbeCount, (a0)+
	move.l d5, (a0)+
	move.l d0, (a0)+
	move.l d1, (a0)+
	move.l d2, (a0)+
	move.l d3, (a0)+
	moveq #1, d0
	rts
	.bend
	.endsection
	.section code, kind=code
	.align 2
Services
	.long abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, macro_descriptors.run
	.long abi.PRVM_ENTRY_KIND_MACRO_FRAGMENTS, macro_fragments.run
	.long abi.PRVM_ENTRY_KIND_PACKED_FILE, packed_file.run
	.long abi.PRVM_ENTRY_KIND_PACKED_DATA, packed_data.run
	.long abi.PRVM_ENTRY_KIND_PACKED_METADATA, packed_metadata.run
	.long abi.PRVM_ENTRY_KIND_TARGET_BOOTSTRAP, target_bootstrap.run
	.long abi.PRVM_ENTRY_KIND_PACKED_DECLARATION, packed_declaration.run
	.long abi.PRVM_ENTRY_KIND_PACKED_TEXT, packed_text.run
	.long 0
	.pub
FailureText	.byte "OPFORGE-PRVM frame FAIL entry/path/probe/expected/status/count/offset/bytes: "
FailureDigits	.byte "00000000 00000000 00000000 00000000 00000000 00000000 00000000 00000000", 10, 0
	.priv
	.align 2
PackedInvalid
	.word abi.PRVM_FRAME_TOKEN_PTR
	.long 1
	.word abi.PRVM_FRAME_TOKEN_COUNT
	.long 1
	.word abi.PRVM_FRAME_STEP_BUDGET
	.long -1
	.word abi.PRVM_FRAME_RESULT_CAPACITY
	.long -1
	.word abi.PRVM_FRAME_SOURCE_PTR
	.long 0
	.word abi.PRVM_FRAME_SOURCE_LEN
	.long 3
	.word abi.PRVM_FRAME_SOURCE_LEN
	.long 257
	.word abi.PRVM_FRAME_SOURCE_LEN
	.long 5  ; bounded, but does not match the packed length byte
	.word abi.PRVM_FRAME_PROGRAM_PTR
	.long 0
	.word -1
	.align 2
ProbeCount	.long 0
FailureWords	.fill long, 8, 0
Source	.byte 3, 0, 0, 1
Program	.byte 0, 0
	.endsection
	.section code, kind=code
	.align 2
Frame	.fill byte, abi.PRVM_MACRO_REQUEST_FRAME_SIZE+4, 0
OddFrame	.fill byte, abi.PRVM_MACRO_REQUEST_FRAME_SIZE+4, 0
Output	.fill byte, 32, 0
	.endsection
	.endmodule
