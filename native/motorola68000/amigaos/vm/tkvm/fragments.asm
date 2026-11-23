; VM-owned logical line materialization. Fragment pointers are transient request
; views; persisted spelling recipes must retain offsets into owned storage.
; @opforge-owner: opforge.vm.tkvm.fragments
	.module opforge.vm.tkvm.fragments
	.cpu 68020
	.include "../../debug/memory_telemetry.i"
	.pub
	.use opforge.vm.tkvm.runtime
	.use opforge.vm.tkvm.abi as lexical

Frame	.struct
Fragments	.long ?
Count	.long ?
InputBytes	.long ?
Tokens	.long ?
TokenCapacity	.long ?
Lexemes	.long ?
LexemeCapacity	.long ?
Program	.long ?
ProgramBytes	.long ?
	.endstruct
Fragment	.struct
Bytes	.long ?
Length	.long ?
	.endstruct
FRAME_BYTES = Frame.ProgramBytes+4
FRAGMENT_BYTES = Fragment.Length+4
MAX_BYTES = 1024
; Four writable ranges (tokens, lexemes, private stack, optional raw source).
RANGES = 0
JOIN = 32
LINE = 36
LOCAL_BYTES = LINE+MAX_BYTES

	.section code, kind=code
; A0 = readable aligned Frame. Nonempty fragment/table/program views must be
; readable; nonempty outputs must be writable. Pointer accessibility remains a
; caller obligation. Counts/capacities are unsigned nonnegative signed longs.
; D0 = lexical.STATUS_*; D1 = tokens; D2 = logical cursor; D3 = lexeme bytes.
; Clobbers A0-A3/CCR; preserves D4-D7/A4-A6. CCR reflects D0.
; Joins <=1024 bytes privately on stack, including boundaries inside a token;
; package-selected runtime program/state determines all token semantics. The
; caller installs the same TKVM state as for runtime.tkvmRun68000. No pointer to
; joined text escapes. CR/LF and partial-progress statuses come from that VM.
; Invalid requests return INVALID_ARGUMENT and zero progress without VM writes.
; Writable ranges cannot overlap each other, this call's stack frame, request,
; fragment table, bytecode or fragment bytes. Zero-length ranges do not alias.
run	.block
	clr.l -(sp)  ; source capacity
	clr.l -(sp)  ; source pointer
	clr.l -(sp)  ; private materialization
	bra.w execute
	.bend  ; run

; Same request/result contract as run; A1/D0 additionally supply a caller-owned
; raw join buffer/capacity (<=1024). The unchanged Frame needs no new fields.
; Raw bytes retain exact case. Validation rejects overlaps/bounds before writes;
; D4 returns the original code end, or zero on failure. Other results as in run.
runWithSource	.block
	move.l d0, -(sp)
	move.l a1, -(sp)
	move.l #1, -(sp)
	bra.w execute
	.bend  ; runWithSource
	.priv
execute	.block
	movem.l d4-d7/a4-a6, -(sp)
	suba.l #LOCAL_BYTES, sp
	movea.l sp, a6
	movea.l a0, a4
	move.l a0, d0
	beq invalid
	btst #0, d0
	bne invalid
	moveq #FRAME_BYTES, d1
	jsr rangeEnd
	bne invalid
	move.l Frame.Count(a4), d7
	cmpi.l #MAX_BYTES, d7
	bhi invalid
	move.l Frame.InputBytes(a4), d0
	cmpi.l #MAX_BYTES, d0
	bhi invalid

	move.l Frame.Tokens(a4), d0
	btst #0, d0
	bne invalid
	move.l Frame.TokenCapacity(a4), d1
	cmpi.l #$06666666, d1  ; 20*capacity must fit a signed long
	bhi invalid
	move.l d1, d2
	lsl.l #2, d1
	lsl.l #4, d2
	add.l d2, d1
	jsr rangeEnd
	bne invalid
	move.l d2, RANGES(a6)
	move.l d3, RANGES+4(a6)
	move.l Frame.Lexemes(a4), d0
	move.l Frame.LexemeCapacity(a4), d1
	jsr rangeEnd
	bne invalid
	move.l d2, RANGES+8(a6)
	move.l d3, RANGES+12(a6)
	move.l a6, RANGES+16(a6)
	lea LOCAL_BYTES+44(a6), a0  ; saved registers, owned arguments and return
	move.l a0, RANGES+20(a6)

	clr.l RANGES+24(a6)
	clr.l RANGES+28(a6)
	lea LINE(a6), a0
	move.l a0, JOIN(a6)
	tst.l LOCAL_BYTES+28(a6)  ; this entry's private/external argument
	beq.w outputs
	move.l LOCAL_BYTES+36(a6), d1
	cmpi.l #MAX_BYTES, d1
	bhi.w invalid
	cmp.l Frame.InputBytes(a4), d1
	blo.w invalid
	move.l LOCAL_BYTES+32(a6), d0
	beq.w invalid
	move.l d0, JOIN(a6)
	jsr rangeEnd
	bne.w invalid
	move.l d2, RANGES+24(a6)
	move.l d3, RANGES+28(a6)
outputs
	; All output pairs, including the caller source and private stack.
	moveq #0, d6
outerPair
	move.l d6, d7
	addq.l #8, d7
innerPair
	move.l RANGES(a6, d6.l), d4
	move.l RANGES+4(a6, d6.l), d5
	move.l RANGES(a6, d7.l), d2
	move.l RANGES+4(a6, d7.l), d3
	jsr disjoint
	bne.w invalid
	addq.l #8, d7
	cmpi.l #32, d7
	blo.w innerPair
	addq.l #8, d6
	cmpi.l #24, d6
	blo.w outerPair
	move.l Frame.Count(a4), d7

	move.l a4, d0
	moveq #FRAME_BYTES, d1
	jsr readable
	bne invalid
	move.l Frame.Fragments(a4), d0
	btst #0, d0
	bne invalid
	move.l d7, d1
	lsl.l #3, d1
	jsr readable
	bne invalid
	move.l Frame.Program(a4), d0
	move.l Frame.ProgramBytes(a4), d1
	jsr readable
	bne invalid
	movea.l Frame.Fragments(a4), a5
	moveq #0, d6
validateFragment
	tst.l d7
	beq validated
	move.l Fragment.Bytes(a5), d0
	move.l Fragment.Length(a5), d1
	cmpi.l #MAX_BYTES, d1
	bhi invalid
	add.l d1, d6
	cmpi.l #MAX_BYTES, d6
	bhi invalid
	jsr readable
	bne invalid
	adda.l #FRAGMENT_BYTES, a5
	subq.l #1, d7
	bra validateFragment
validated
	cmp.l Frame.InputBytes(a4), d6
	bne invalid
	; Validate the complete request before writing even private materialization.
	movea.l Frame.Fragments(a4), a5
	move.l Frame.Count(a4), d7
	movea.l JOIN(a6), a1
copyFragment
	tst.l d7
	beq tokenize
	movea.l Fragment.Bytes(a5), a0
	move.l Fragment.Length(a5), d0
	.TOKEN_WORK #3, d0  ; source reads for private materialization
copyByte
	tst.l d0
	beq nextFragment
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bra copyByte
nextFragment
	adda.l #FRAGMENT_BYTES, a5
	subq.l #1, d7
	bra copyFragment
tokenize
	movea.l JOIN(a6), a0
	move.l Frame.InputBytes(a4), d0
	movea.l Frame.Tokens(a4), a1
	move.l Frame.TokenCapacity(a4), d1
	movea.l Frame.Lexemes(a4), a2
	move.l Frame.LexemeCapacity(a4), d2
	movea.l Frame.Program(a4), a3
	move.l Frame.ProgramBytes(a4), d3
	jsr runtime.tkvmRun68000
	bra result
invalid
	moveq #lexical.STATUS_INVALID_ARGUMENT, d0
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
result
	tst.l LOCAL_BYTES+28(a6)  ; runWithSource also returns the code extent
	beq return
	move.l d4, LOCAL_BYTES(a6)  ; D4's saved register slot
return
	adda.l #LOCAL_BYTES, sp
	movem.l (sp)+, d4-d7/a4-a6
	adda.w #12, sp
	tst.l d0
	rts
	.bend  ; execute

	.priv
; D0 base/D1 length -> D2 base/D3 exclusive end; D0 status, CCR reflects it.
rangeEnd	.block
	move.l d0, d2
	move.l d0, d3
	tst.l d1
	bmi invalid
	beq valid
	tst.l d0
	beq invalid
	add.l d1, d3
	bcs invalid
valid
	moveq #0, d0
	rts
invalid
	moveq #lexical.STATUS_INVALID_ARGUMENT, d0
	rts
	.bend  ; rangeEnd

; D4/D5 and D2/D3 half-open ranges; D0 status, CCR reflects it.
disjoint	.block
	cmp.l d4, d5
	beq valid
	cmp.l d2, d3
	beq valid
	cmp.l d3, d4
	bcc valid
	cmp.l d5, d2
	bcc valid
	moveq #lexical.STATUS_INVALID_ARGUMENT, d0
	rts
valid
	moveq #0, d0
	rts
	.bend  ; disjoint

; Check D0 base/D1 length against all writable ranges. Clobbers D0-D5/A0;
; D6/D7 and A4-A6 retain orchestration state. CCR reflects D0.
readable	.block
	jsr rangeEnd
	bne return
	move.l d2, d4
	move.l d3, d5
	lea RANGES(a6), a0
	move.l (a0)+, d2
	move.l (a0)+, d3
	jsr disjoint
	bne return
	move.l (a0)+, d2
	move.l (a0)+, d3
	jsr disjoint
	bne return
	move.l (a0)+, d2
	move.l (a0)+, d3
	jsr disjoint
	bne return
	move.l (a0)+, d2
	move.l (a0)+, d3
	jsr disjoint
return
	rts
	.bend  ; readable
	.endsection
	.endmodule
