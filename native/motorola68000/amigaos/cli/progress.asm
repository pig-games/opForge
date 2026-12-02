; Shell progress owns no semantic state or heap allocation.
; @opforge-owner: opforge.cli.progress
	.module opforge.cli.progress
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.api as api
	.pub
LABEL_BYTES = 256
BUFFER_BYTES = 384
Frame	.struct
DosBase	.long ?
Enabled	.word ?
Reserved	.word ?
Started	.long ?
Active	.word ?
ActiveReserved	.word ?
Label	.res LABEL_BYTES
Stamp	.res dos.DATE_STAMP_BYTES
Buffer	.res BUFFER_BYTES
Decimal	.res 12
	.endstruct
FRAME_BYTES = Frame.Decimal+12
SESSION_BYTES = 2*FRAME_BYTES
	.priv
TICKS_SECOND = 50
TICKS_MINUTE = 3000
MINUTES_DAY = 1440
	.section code, kind=code
	.pub
; api progress callback. Context owns two Frame records (build, module).
notify	.block
	cmpi.l #api.INCREMENTAL, d0
	beq.w incremental
	cmpi.l #api.MODULE, d1
	bne.w selected
	adda.w #FRAME_BYTES, a0
selected
	move.l a2, Frame.DosBase(a0)
	move.w #1, Frame.Enabled(a0)
	cmpa.w #0, a1
	beq.w ended
	jmp begin
ended
	jmp finish
	.bend  ; notify

; api diagnostic sink. Write exactly the borrowed text to Shell Output.
emitText	.block
	move.l a6, -(sp)
	movem.l d2-d3, -(sp)
	move.l a1, d2
	move.l d0, d3
	movea.l a2, a6
	.dos.output
	tst.l d0
	beq.w failed
	.dos.write file=d0
	cmp.l d3, d0
	bne.w failed
	moveq #0, d0
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d2-d3
	movea.l (sp)+, a6
	rts
	.bend  ; emitText

	.priv
; A1=Result, A2=DOS base. Use the existing diagnostic sink.
incremental	.block
	move.l api.Result.Reused(a1), d0
	lea ReusedDigits, a0
	bsr.w hexCounter
	move.l api.Result.Rebuilt(a1), d0
	lea RebuiltDigits, a0
	bsr.w hexCounter
	lea Counts, a1
	moveq #CountsEnd-Counts, d0
	jmp emitText
	.bend  ; incremental

; D0=value, A0=eight writable bytes. Preserve the borrowed result in A1.
hexCounter	.block
	move.l d2, -(sp)
	moveq #7, d2
digit
	rol.l #4, d0
	move.l d0, d1
	andi.l #15, d1
	cmpi.b #9, d1
	bls.w decimal
	addq.b #7, d1
decimal
	addi.b #'0', d1
	move.b d1, (a0)+
	dbra d2, digit
	move.l (sp)+, d2
	rts
	.bend  ; hexCounter

; Begin one visible phase. A0=caller-owned Frame, A1=NUL label, D0=action.
; Caller initializes DosBase/Enabled; begin replaces the active label/timestamp.
; Disabled or unavailable DOS is a no-op. All registers and incoming CCR kept.
; Writes immediately to process ErrorOutput, falling back to Output.
begin	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a5
	tst.w Frame.Enabled(a5)
	beq.w done
	tst.l Frame.DosBase(a5)
	beq.w done
	move.l d0, d7
	lea Frame.Label(a5), a2
	move.w #LABEL_BYTES-2, d2
copyLabel
	move.b (a1)+, (a2)+
	beq.w copied
	dbra d2, copyLabel
	clr.b (a2)
copied
	bsr.w tick
	move.l d0, Frame.Started(a5)
	move.w #1, Frame.Active(a5)
	bsr.w heading
	move.b #10, (a3)+
	bsr.w emit
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; begin

; Finish the active phase. A0=Frame, D0=action (normally FINISHED/FAILED).
; Emits elapsed seconds to hundredths at the AmigaDOS 50 Hz resolution.
; Clears Active; inactive/disabled frames emit nothing. All registers/CCR kept.
finish	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a5
	tst.w Frame.Active(a5)
	beq.w done
	clr.w Frame.Active(a5)
	tst.w Frame.Enabled(a5)
	beq.w done
	tst.l Frame.DosBase(a5)
	beq.w done
	move.l d0, d7
	bsr.w tick
	sub.l Frame.Started(a5), d0
	move.l d0, d6
	bsr.w heading
	move.b #' ', (a3)+
	move.b #'[', (a3)+
	move.l d6, d0
	moveq #TICKS_SECOND, d1
	divu.l d1, d0
	move.l d0, d2
	mulu.l #TICKS_SECOND, d2
	sub.l d2, d6
	bsr.w decimal
	move.b #'.', (a3)+
	add.l d6, d6
	move.l d6, d0
	moveq #10, d1
	divu.l d1, d0
	move.l d0, d2
	addi.b #'0', d0
	move.b d0, (a3)+
	mulu.l #10, d2
	sub.l d2, d6
	addi.b #'0', d6
	move.b d6, (a3)+
	move.b #'s', (a3)+
	move.b #']', (a3)+
	move.b #10, (a3)+
	bsr.w emit
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; finish
	.priv
; A5=Frame. D0=wrapping 50 Hz tick; clobbers D1-D2/A6/CCR.
tick	.block
	lea Frame.Stamp(a5), a0
	move.l a0, d1
	movea.l Frame.DosBase(a5), a6
	.dos.dateStamp
	lea Frame.Stamp(a5), a0
	move.l dos.DateStamp.Days(a0), d2
	mulu.l #MINUTES_DAY, d2
	add.l dos.DateStamp.Minutes(a0), d2
	mulu.l #TICKS_MINUTE, d2
	move.l dos.DateStamp.Ticks(a0), d0
	add.l d2, d0
	rts
	.bend  ; tick

; A5=Frame,D7=action. A3=buffer end; clobbers D0/A1-A2/CCR.
heading	.block
	lea Frame.Buffer(a5), a3
	cmpi.l #api.PREPARED, d7
	bls.w known
	moveq #api.PROGRESS_FAILED, d7
known
	lea Actions, a1
	lsl.l #2, d7
	movea.l 0(a1, d7.l), a1
	bsr.w append
	lea Frame.Label(a5), a1
	bsr.w append
	rts
	.bend  ; heading

; A1=NUL text,A3=destination cursor; clobbers D0/A1/A3/CCR.
append	.block
next
	move.b (a1)+, d0
	beq.w done
	move.b d0, (a3)+
	bra.w next
done
	rts
	.bend  ; append

; D0=unsigned value,A3=destination cursor,A5=Frame.
; Clobbers D0-D3/A1-A3/CCR. At most ten digits.
decimal	.block
	lea Frame.Decimal+12(a5), a1
	moveq #10, d1
digit
	move.l d0, d2
	divu.l d1, d0
	move.l d0, d3
	mulu.l #10, d3
	sub.l d3, d2
	addi.b #'0', d2
	move.b d2, -(a1)
	tst.l d0
	bne.w digit
copy
	move.b (a1)+, (a3)+
	lea Frame.Decimal+12(a5), a2
	cmpa.l a2, a1
	blo.w copy
	rts
	.bend  ; decimal

; A5=Frame,A3=buffer end. Write failures do not affect assembly status.
; Clobbers D0-D3/A0-A1/A6/CCR; preserves A3/A5.
emit	.block
	suba.l a1, a1
	.exec.findTask
	tst.l d0
	beq.w done
	movea.l d0, a0
	move.l dos.PROCESS_ERROR_OUTPUT(a0), d1
	bne.w handle
	move.l dos.PROCESS_OUTPUT(a0), d1
	beq.w done
handle
	lea Frame.Buffer(a5), a0
	move.l a0, d2
	move.l a3, d3
	sub.l d2, d3
	movea.l Frame.DosBase(a5), a6
	.dos.write
done
	rts
	.bend  ; emit
	.endsection
	.section data, kind=data
Actions	.long TextPreparing, TextProcessing, TextReused, TextLinking, TextFinished, TextFailed, TextAssembled, TextDeferred, TextLinked, TextPrepared
TextPreparing	.byte "   Preparing ", 0
TextProcessing	.byte "  Processing ", 0
TextReused	.byte "      Reused ", 0
TextLinking	.byte "     Linking ", 0
TextFinished	.byte "    Finished ", 0
TextFailed	.byte "      Failed ", 0
TextAssembled	.byte "   Assembled ", 0
TextDeferred	.byte "    Deferred ", 0
TextLinked	.byte "      Linked ", 0
TextPrepared	.byte "    Prepared ", 0
Counts	.byte "incremental: reused=0x"
ReusedDigits	.byte "00000000"
	.byte " rebuilt=0x"
RebuiltDigits	.byte "00000000", 10
CountsEnd
	.endsection
	.endmodule
