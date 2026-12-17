; Dedicated bounded passive accounting, imported only by gated macros.
; @opforge-owner: opforge.debug.memory_profile
	.module opforge.debug.memory_profile
	.cpu 68020
	.use amigaos.timer as timer
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
TOKEN_OPCODE_COUNT = 21
TOKEN_OPCODE_MAX = TOKEN_OPCODE_COUNT-1
STAGE_COUNT = 7
DETAIL_COUNT = 7

Fields	.struct
Magic	.long ?
Live	.long ?
Peak	.long ?
Allocated	.long ?
Freed	.long ?
PreparedLive	.long ?
PreparedFreed	.long ?
FreeAtEntry	.long ?
LargestAtEntry	.long ?
ExecVersion	.long ?
AssemblyLive	.long ?
CleanupLive	.long ?
DosVersion	.long ?
RuntimeBytes	.long ?
RecordBytes	.long ?
SourceBytes	.long ?
Compiled	.long ?
Evaluated	.long ?
ProgramBytes	.long ?
Clocks	.res 9*4
Frequency	.long ?
Error	.long ?
Elapsed	.res STAGE_COUNT*8
Entries	.res STAGE_COUNT*4
Opcodes	.res TOKEN_OPCODE_COUNT*4
Pairs	.res TOKEN_OPCODE_COUNT*TOKEN_OPCODE_COUNT*4
TokenWork	.res 7*4
TokenElapsed	.res 2*8
Failures	.long ?
LastFailRequest	.long ?
LastFailCapacity	.long ?
LastFailUsed	.long ?
DetailElapsed	.res DETAIL_COUNT*8
DetailEntries	.res DETAIL_COUNT*4
BindingElapsed	.res 8
BindingCalls	.long ?
BindingSamples	.long ?
TemplateWork	.res 12*4
InputElapsed	.res 8
InputCalls	.long ?
InputBytes	.long ?
InputReads	.long ?
	.endstruct
RECORD_BYTES = Fields.InputReads+4
RECORD_MAGIC = $4d454d44
.ifdef OPFORGE_GROWTH_TELEMETRY
.ifdef OPFORGE_BINDING_DETAIL_TELEMETRY
	.error "growth and binding detail need separate measurement runs"
.endif
GROWTH_COUNT = 4
PROGRESS_ENABLED = 1
.else
.ifdef OPFORGE_PREPARATION_PROGRESS
PROGRESS_ENABLED = 1
.else
PROGRESS_ENABLED = 0
.endif
.endif
.if PROGRESS_ENABLED
PROGRESS_BYTES = 64; five fixed eight-digit fields and a newline
.endif
	.section data, kind=data
	.priv
.ifdef OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT
Path	.byte "memory.bin", 0
.else
Path	.byte "Work:memory.bin", 0
.endif
TimerName
	.timer.deviceName
.if PROGRESS_ENABLED
ProgressLine	.byte "progress p="
ProgressPhase	.byte "00000000"
	.byte " f="
ProgressSource	.byte "00000000"
	.byte " l="
ProgressSourceLine	.byte "00000000"
	.byte " r="
ProgressRecords	.byte "00000000"
	.byte " m="
ProgressLive	.byte "00000000", 10
.endif
	.endsection
	.section bss, kind=bss
	.align 4
Record	.res byte, RECORD_BYTES
Port	.res long, 1
Request	.res long, 1
Timer	.res long, 1
Active	.res long, 1
Current	.res long, 1
Previous	.res byte, timer.E_CLOCK_BYTES
Stamp	.res long, 2
PreviousOpcode	.res long, 1
ScopeActive	.res long, 2
ScopeStamp	.res long, 4
DetailActive	.res long, 1
DetailIndex	.res long, 1
DetailStamp	.res long, 2
.ifdef OPFORGE_GROWTH_TELEMETRY
GrowthEntries	.res long, GROWTH_COUNT
GrowthBytes	.res long, GROWTH_COUNT
GrowthElapsed	.res long, GROWTH_COUNT*2
.endif
BindingSampleActive	.res long, 1
BindingSampleStamp	.res long, 2
InputActive	.res long, 1
InputStamp	.res long, 2
InputStart	.res long, 1
	.endsection
	.section code, kind=code
	.pub
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
; Read the already-open E-clock without changing accounting or timer ownership.
; A0=caller-owned eight-byte timestamp (high long, low long).
; D0=frequency, or zero with a cleared timestamp when the device is unavailable.
; Other registers and stack depth preserved; CCR reflects D0 (Z means unavailable).
; Available after clock 0 until save closes the device, including assembly.
readClock	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.l timer.EClockVal.High(a0)
	clr.l timer.EClockVal.Low(a0)
	moveq #0, d0
	tst.l Timer
	beq.w done
	.timer.readEClock base=Timer
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; readClock
.endif
.endif
; D0=actual allocation capacity. All registers/CCR preserved; no request storage.
allocate	.block
	move.w ccr, -(sp)
	movem.l d0-d1/a0, -(sp)
	lea Record, a0
	add.l d0, Fields.Live(a0)
	add.l d0, Fields.Allocated(a0)
	move.l Fields.Live(a0), d1
	cmp.l Fields.Peak(a0), d1
	bls.w done
	move.l d1, Fields.Peak(a0)
done
	movem.l (sp)+, d0-d1/a0
	move.w (sp)+, ccr
	rts
	.bend  ; allocate
; D0=freed capacity. Same passive ABI.
release	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	lea Record, a0
	sub.l d0, Fields.Live(a0)
	add.l d0, Fields.Freed(a0)
	movea.l (sp)+, a0
	move.w (sp)+, ccr
	rts
	.bend  ; release
; D0=64 for block limit, 128 for Exec allocation; D1=requested bytes,
; D2=existing block capacity, D3=used bytes. Passive ABI.
failure	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	lea Record, a0
	or.l d0, Fields.Error(a0)
	addq.l #1, Fields.Failures(a0)
	move.l d1, Fields.LastFailRequest(a0)
	move.l d2, Fields.LastFailCapacity(a0)
	move.l d3, Fields.LastFailUsed(a0)
	movea.l (sp)+, a0
	move.w (sp)+, ccr
	rts
	.bend  ; failure
.if PROGRESS_ENABLED
; A0=dos.library, D0=phase, D1=source ordinal, D2=line, D3=packed bytes.
; Gated progress is diagnostic only; all registers and CCR are preserved.
progress	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d1, d4
	move.l d2, d5
	move.l d3, d6
	lea ProgressPhase, a0
	bsr.w progressHex
	move.l d4, d0
	lea ProgressSource, a0
	bsr.w progressHex
	move.l d5, d0
	lea ProgressSourceLine, a0
	bsr.w progressHex
	move.l d6, d0
	lea ProgressRecords, a0
	bsr.w progressHex
	lea Record, a0
	move.l Fields.Live(a0), d0
	lea ProgressLive, a0
	bsr.w progressHex
	.dos.output
	tst.l d0
	beq.w done
	move.l d0, d1
	move.l #ProgressLine, d2
	moveq #PROGRESS_BYTES, d3
	.dos.write
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; progress
.endif

; D0=0 start,1 prepared/reclaimed,2 assembled,3 cleaned. Passive ABI.
phase	.block
	move.w ccr, -(sp)
	movem.l d0-d2/a0-a2/a6, -(sp)
	lea Record, a2
	tst.l d0
	bne.w later
	move.l #RECORD_MAGIC, Fields.Magic(a2)
	movea.l exec.BASE_ADDRESS.w, a6
	moveq #0, d0
	move.w exec.LIB_VERSION(a6), d0
	move.l d0, Fields.ExecVersion(a2)
	moveq #0, d1
	.exec.availMem base=a6
	move.l d0, Fields.FreeAtEntry(a2)
	.exec.availMem flags=#$20000, base=a6
	move.l d0, Fields.LargestAtEntry(a2)
	bra.w done
later
	cmpi.l #1, d0
	bne.w assembled
	move.l Fields.Live(a2), Fields.PreparedLive(a2)
	move.l Fields.Freed(a2), Fields.PreparedFreed(a2)
	bra.w done
assembled
	cmpi.l #2, d0
	bne.w cleaned
	move.l Fields.Live(a2), Fields.AssemblyLive(a2)
	bra.w done
cleaned
	move.l Fields.Live(a2), Fields.CleanupLive(a2)
done
	movem.l (sp)+, d0-d2/a0-a2/a6
	move.w (sp)+, ccr
	rts
	.bend  ; phase
; A0=dos.library. Export only the dedicated immutable terminal record.
; All registers/CCR preserved. Missing/partial telemetry fails host validation.
save	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	move.l a0, -(sp)
	bsr.w closeTimer
	movea.l (sp)+, a6
	lea Record, a0
	moveq #0, d0
	move.w exec.LIB_VERSION(a6), d0
	move.l d0, Fields.DosVersion(a0)
.ifdef OPFORGE_GROWTH_TELEMETRY
	bsr.w reportGrowth
.ifdef OPFORGE_GROWTH_LOG_ONLY
	bra.w done
.endif
.endif
	.dos.open name=#Path, accessMode=#dos.MODE_NEW_FILE
	tst.l d0
	beq.w done
	move.l d0, d4
	.dos.write file=d4, buffer=#Record, length=#RECORD_BYTES
	.dos.close file=d4
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; save
.ifdef OPFORGE_GROWTH_TELEMETRY
	.priv
; A6=DOS base inside save. Emit metadata, four elapsed tick pairs and byte
; totals through the existing terminal progress format, outside timed scopes.
reportGrowth	.block
	movea.l a6, a0
	move.l #$47520000, d0
	move.l Record+Fields.Frequency, d1
	move.l Record+Fields.Error, d2
	move.l Record+Fields.Failures, d3
	bsr.w progress
	moveq #0, d4
	lea GrowthEntries, a4
	lea GrowthElapsed, a5
next
	movea.l a6, a0
	move.l #$47520001, d0
	add.l d4, d0
	move.l (a4)+, d1
	move.l (a5)+, d2
	move.l (a5)+, d3
	bsr.w progress
	addq.l #1, d4
	cmpi.l #GROWTH_COUNT, d4
	blo.s next
	movea.l a6, a0
	move.l #$47520005, d0
	move.l GrowthBytes+4, d1
	move.l GrowthBytes+8, d2
	move.l GrowthBytes+12, d3
	bra.w progress
	.bend  ; reportGrowth
	.pub
.endif
; D0=runtime prefix bytes,D1=packed bytes,D2=source bytes. Passive ABI.
layout	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	lea Record, a0
	move.l d0, Fields.RuntimeBytes(a0)
	move.l d1, Fields.RecordBytes(a0)
	move.l d2, Fields.SourceBytes(a0)
	movea.l (sp)+, a0
	move.w (sp)+, ccr
	rts
	.bend  ; layout
; D0=work counter 0..2, D1=amount. Passive ABI, bounded dedicated storage.
work	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	cmpi.l #2, d0
	bhi.w done
	lsl.l #2, d0
	lea Record, a0
	lea Fields.Compiled(a0), a0
	adda.l d0, a0
	add.l d1, (a0)
done
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; work
; D0=template-work counter 0..11,D1=amount. Passive, bounded aggregate.
templateWork	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	lea Record, a0
	cmpi.l #11, d0
	bhi.w invalid
	lsl.l #2, d0
	lea Fields.TemplateWork(a0), a1
	adda.l d0, a1
	add.l d1, (a1)
	bcs.w overflow
	bra.w done
invalid
	ori.l #2, Fields.Error(a0)
	bra.w done
overflow
	ori.l #8, Fields.Error(a0)
done
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; templateWork
; A0=dos.library, D0=phase 0..2. Save DOS DateStamp (50 ticks/s), separately
; from uninstrumented START-to-DONE timing. All registers/CCR preserved.
clock	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	cmpi.l #2, d0
	bhi.w done
	move.l d0, d7
	movea.l a0, a5
	tst.l d7
	bne.w finish
	bsr.w openTimer
	bra.w stamp
finish
	cmpi.l #1, d7
	bne.w stamp
	moveq #0, d0
	bsr.w stage
	clr.l Active
stamp
	movea.l a5, a6
	move.l d7, d0
	mulu.w #12, d0
	lea Record, a0
	lea Fields.Clocks(a0), a0
	adda.l d0, a0
	.dos.dateStamp ds=a0
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; clock
; D0=new stage 0..6. Exclusive, non-nesting; passive ABI.
; Disabled after preparation clock 1, so assembly cannot enter these totals.
stage	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	tst.l Active
	beq.w done
	lea Record, a2
	cmpi.l #STAGE_COUNT-1, d0
	bhi.w invalid
	move.l d0, d7
	movea.l Timer, a6
	lea Stamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	lea Stamp, a0
	lea Previous, a1
	move.l (a0), d2
	move.l 4(a0), d3
	sub.l 4(a1), d3
	move.l (a1), d4
	subx.l d4, d2
	bcs.w overflow
	move.l (a0), (a1)
	move.l 4(a0), 4(a1)
	move.l Current, d0
	lsl.l #3, d0
	lea Fields.Elapsed(a2), a0
	adda.l d0, a0
	add.l d3, 4(a0)
	move.l (a0), d4
	addx.l d2, d4
	bcs.w overflow
	move.l d4, (a0)
	move.l d7, Current
	lsl.l #2, d7
	lea Fields.Entries(a2), a0
	adda.l d7, a0
	addq.l #1, (a0)
	bcs.w overflow
	bra.w done
invalid
	ori.l #2, Fields.Error(a2)
	bra.w stop
frequency
	ori.l #4, Fields.Error(a2)
	bra.w stop
overflow
	ori.l #8, Fields.Error(a2)
stop
	clr.l Active
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; stage
; Seven bounded, non-nesting preparation scopes. They complement the exclusive
; stages without changing the stage clock or running on release builds.
; D0=scope 0..6 on entry/exit. All registers and CCR preserved.
; The separate growth build shares the clock and nesting checks but uses
; private counters for the entire timer lifetime. D1=amount, zero skips
; the interval. Slots are empty control, allocate, copy and old release.
	.pub
detailBegin	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
.ifdef OPFORGE_GROWTH_TELEMETRY
	tst.l Timer
	beq.w done
	lea Record, a2
	cmpi.l #GROWTH_COUNT-1, d0
	bhi.w invalid
	tst.l DetailActive
	bne.w mismatch
	tst.l d1
	beq.w done
	move.l d0, d2
	lsl.l #2, d2
	lea GrowthBytes, a0
	adda.l d2, a0
	add.l d1, (a0)
	bcs.w overflow
.else
	tst.l Active
	beq.w done
	lea Record, a2
	cmpi.l #DETAIL_COUNT-1, d0
	bhi.w invalid
	tst.l DetailActive
	bne.w mismatch
.endif
	move.l d0, DetailIndex
	movea.l Timer, a6
	lea DetailStamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	move.l #1, DetailActive
	move.l DetailIndex, d0
	lsl.l #2, d0
.ifdef OPFORGE_GROWTH_TELEMETRY
	lea GrowthEntries, a0
.else
	lea Fields.DetailEntries(a2), a0
.endif
	addq.l #1, 0(a0, d0.l)
	bcs.w overflow
	bra.w done
invalid
	ori.l #2, Fields.Error(a2)
	bra.w done
mismatch
	ori.l #256, Fields.Error(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; detailBegin
detailEnd	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	tst.l DetailActive
	beq.w done
	clr.l DetailActive
	lea Record, a2
	cmp.l DetailIndex, d0
	bne.w mismatch
	movea.l Timer, a6
	lea Stamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	lea Stamp, a0
	lea DetailStamp, a1
	move.l (a0), d2
	move.l 4(a0), d3
	sub.l 4(a1), d3
	move.l (a1), d4
	subx.l d4, d2
	bcs.w overflow
	move.l DetailIndex, d0
	lsl.l #3, d0
.ifdef OPFORGE_GROWTH_TELEMETRY
	lea GrowthElapsed, a0
.else
	lea Fields.DetailElapsed(a2), a0
.endif
	adda.l d0, a0
	add.l d3, 4(a0)
	move.l (a0), d4
	addx.l d2, d4
	bcs.w overflow
	move.l d4, (a0)
	bra.w done
mismatch
	ori.l #256, Fields.Error(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; detailEnd
; Every binding callback is counted; one in 64 is timed from after entry to
; before exit. The sample is nested within detail scope 0 (packed writer).
bindSampleBegin	.block
	move.w ccr, -(sp)
	movem.l d0-d2/a0-a2/a6, -(sp)
	tst.l Active
	beq.w done
	lea Record, a2
	addq.l #1, Fields.BindingCalls(a2)
	bcs.w overflow
	move.l Fields.BindingCalls(a2), d1
	andi.l #63, d1
	cmpi.l #1, d1
	bne.w done
	movea.l Timer, a6
	lea BindingSampleStamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	move.l #1, BindingSampleActive
	addq.l #1, Fields.BindingSamples(a2)
	bcs.w overflow
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d2/a0-a2/a6
	move.w (sp)+, ccr
	rts
	.bend  ; bindSampleBegin
bindSampleEnd	.block
	move.w ccr, -(sp)
	movem.l d0-d4/a0-a2/a6, -(sp)
	tst.l BindingSampleActive
	beq.w done
	clr.l BindingSampleActive
	lea Record, a2
	movea.l Timer, a6
	lea Stamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	lea Stamp, a0
	lea BindingSampleStamp, a1
	move.l (a0), d2
	move.l 4(a0), d3
	sub.l 4(a1), d3
	move.l (a1), d4
	subx.l d4, d2
	bcs.w overflow
	add.l d3, Fields.BindingElapsed+4(a2)
	move.l Fields.BindingElapsed(a2), d4
	addx.l d2, d4
	bcs.w overflow
	move.l d4, Fields.BindingElapsed(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d4/a0-a2/a6
	move.w (sp)+, ccr
	rts
	.bend  ; bindSampleEnd
; D0=cumulative source bytes at entry. Passive, non-nesting collection clock.
inputBegin	.block
	move.w ccr, -(sp)
	movem.l d0-d2/a0-a2/a6, -(sp)
	tst.l Active
	beq.w done
	lea Record, a2
	tst.l InputActive
	bne.w mismatch
	move.l d0, InputStart
	movea.l Timer, a6
	lea InputStamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	move.l #1, InputActive
	addq.l #1, Fields.InputCalls(a2)
	bcs.w overflow
	bra.w done
mismatch
	ori.l #512, Fields.Error(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d2/a0-a2/a6
	move.w (sp)+, ccr
	rts
	.bend  ; inputBegin
; D0=cumulative bytes after collection, including LF or an overflow byte.
; Timer ticks include scoped probe cost. All registers and CCR preserved.
inputEnd	.block
	move.w ccr, -(sp)
	movem.l d0-d4/a0-a2/a6, -(sp)
	tst.l InputActive
	beq.w done
	clr.l InputActive
	lea Record, a2
	sub.l InputStart, d0
	bcs.w overflow
	add.l d0, Fields.InputBytes(a2)
	bcs.w overflow
	movea.l Timer, a6
	lea Stamp, a0
	.timer.readEClock base=a6
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	lea Stamp, a0
	lea InputStamp, a1
	move.l (a0), d2
	move.l 4(a0), d3
	sub.l 4(a1), d3
	move.l (a1), d4
	subx.l d4, d2
	bcs.w overflow
	add.l d3, Fields.InputElapsed+4(a2)
	move.l Fields.InputElapsed(a2), d4
	addx.l d2, d4
	bcs.w overflow
	move.l d4, Fields.InputElapsed(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d4/a0-a2/a6
	move.w (sp)+, ccr
	rts
	.bend  ; inputEnd
; Count physical DOS reads within collection, including the final EOF read.
; Discovery and other reads outside the collection clock are not included.
inputRead	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	tst.l InputActive
	beq.w done
	lea Record, a0
	addq.l #1, Fields.InputReads(a0)
	bcc.w done
	ori.l #8, Fields.Error(a0)
done
	movea.l (sp)+, a0
	move.w (sp)+, ccr
	rts
	.bend  ; inputRead

; D0=source-line bytes. Reset adjacency at each VM invocation. Passive ABI.
tokenBegin	.block
	move.w ccr, -(sp)
	movem.l d0-d1, -(sp)
	move.l #-1, PreviousOpcode
	move.l d0, d1
	moveq #0, d0
	bsr.w tokenWork
	movem.l (sp)+, d0-d1
	move.w (sp)+, ccr
	rts
	.bend  ; tokenBegin
; D0=dense opcode 0..20. Count ordered pairs within an invocation only.
tokenOpcode	.block
	move.w ccr, -(sp)
	movem.l d0-d1/a0-a1, -(sp)
	lea Record, a0
	cmpi.l #TOKEN_OPCODE_MAX, d0
	bhi.w invalid
	move.l d0, d1
	lsl.l #2, d1
	lea Fields.Opcodes(a0), a1
	adda.l d1, a1
	addq.l #1, (a1)
	bcs.w overflow
	move.l PreviousOpcode, d1
	move.l d0, PreviousOpcode
	tst.l d1
	bmi.w done
	mulu.w #TOKEN_OPCODE_COUNT, d1
	add.l d0, d1
	lsl.l #2, d1
	lea Fields.Pairs(a0), a1
	adda.l d1, a1
	addq.l #1, (a1)
	bcs.w overflow
	bra.w done
invalid
	move.l #-1, PreviousOpcode
	bra.w done
overflow
	ori.l #8, Fields.Error(a0)
done
	movem.l (sp)+, d0-d1/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; tokenOpcode
; D0=work index 0..6, D1=amount. Passive ABI.
; Line bytes, committed tokens/lexemes, source reads, taken EOL/byte/class.
tokenWork	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	lea Record, a0
	cmpi.l #6, d0
	bhi.w invalid
	lsl.l #2, d0
	lea Fields.TokenWork(a0), a1
	adda.l d0, a1
	add.l d1, (a1)
	bcs.w overflow
	bra.w done
invalid
	ori.l #2, Fields.Error(a0)
	bra.w done
overflow
	ori.l #8, Fields.Error(a0)
done
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; tokenWork
; D0=scope 0 scanner+commit,1 commit only. Different scopes may nest.
; Timing includes probe overhead and is separate from exclusive stage totals.
tokenScopeBegin	.block
	move.w ccr, -(sp)
	movem.l d0-d4/d7/a0-a3/a6, -(sp)
	lea Record, a2
	cmpi.l #1, d0
	bhi.w invalid
	tst.l Active
	beq.w done
	move.l d0, d7
	lsl.l #2, d0
	lea ScopeActive, a3
	adda.l d0, a3
	tst.l (a3)
	bne.w mismatch
	move.l #1, (a3)
	lsl.l #3, d7
	lea ScopeStamp, a0
	adda.l d7, a0
	.timer.readEClock base=Timer
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	bra.w done
invalid
	ori.l #2, Fields.Error(a2)
	bra.w done
mismatch
	ori.l #32, Fields.Error(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
done
	movem.l (sp)+, d0-d4/d7/a0-a3/a6
	move.w (sp)+, ccr
	rts
	.bend  ; tokenScopeBegin
tokenScopeEnd	.block
	move.w ccr, -(sp)
	movem.l d0-d4/d7/a0-a3/a6, -(sp)
	lea Record, a2
	cmpi.l #1, d0
	bhi.w invalid
	tst.l Active
	beq.w done
	move.l d0, d7
	lsl.l #2, d0
	lea ScopeActive, a3
	adda.l d0, a3
	tst.l (a3)
	beq.w mismatch
	clr.l (a3)
	lea Stamp, a0
	.timer.readEClock base=Timer
	cmp.l Fields.Frequency(a2), d0
	bne.w frequency
	lsl.l #3, d7
	lea ScopeStamp, a1
	adda.l d7, a1
	lea Stamp, a0
	move.l (a0), d2
	move.l 4(a0), d3
	sub.l 4(a1), d3
	move.l (a1), d4
	subx.l d4, d2
	bcs.w overflow
	lea Fields.TokenElapsed(a2), a0
	adda.l d7, a0
	add.l d3, 4(a0)
	move.l (a0), d4
	addx.l d2, d4
	bcs.w overflow
	move.l d4, (a0)
	bra.w done
invalid
	ori.l #2, Fields.Error(a2)
	bra.w done
mismatch
	ori.l #32, Fields.Error(a2)
	bra.w done
frequency
	ori.l #4, Fields.Error(a2)
	bra.w done
overflow
	ori.l #8, Fields.Error(a2)
done
	movem.l (sp)+, d0-d4/d7/a0-a3/a6
	move.w (sp)+, ccr
	rts
	.bend  ; tokenScopeEnd
; D0=scope 0..1. Close only if active; passive ABI, safe at common returns.
tokenScopeClose	.block
	move.w ccr, -(sp)
	movem.l d0-d1/a0, -(sp)
	cmpi.l #1, d0
	bhi.w invalid
	move.l d0, d1
	lsl.l #2, d1
	lea ScopeActive, a0
	adda.l d1, a0
	tst.l (a0)
	beq.w done
	bsr.w tokenScopeEnd
	bra.w done
invalid
	lea Record, a0
	ori.l #2, Fields.Error(a0)
done
	movem.l (sp)+, d0-d1/a0
	move.w (sp)+, ccr
	rts
	.bend  ; tokenScopeClose
	.priv
.if PROGRESS_ENABLED
; A0=eight-byte destination, D0=value; clobbers D0-D2/A0.
progressHex	.block
	moveq #7, d2
digit
	move.l d0, d1
	rol.l #4, d1
	andi.b #15, d1
	cmpi.b #10, d1
	blo.w decimal
	addi.b #'A'-10, d1
	bra.w store
decimal
	addi.b #'0', d1
store
	move.b d1, (a0)+
	lsl.l #4, d0
	dbra d2, digit
	rts
	.bend  ; progressHex
.endif
; No I/O requests are submitted. Private helpers clobber D0-D1/A0-A2/A6/CCR.
; Exec V36 port/request vectors; timer ReadEClock is the V36 -60 vector.
openTimer	.block
	.exec.createMsgPort
	move.l d0, Port
	beq.w failed
	movea.l d0, a0
	moveq #timer.REQUEST_BYTES, d0
	.exec.createIORequest base=a6
	move.l d0, Request
	beq.w failed
	movea.l d0, a1
	lea TimerName, a0
	moveq #timer.UNIT_ECLOCK, d0
	moveq #0, d1
	.exec.openDevice base=a6
	tst.l d0
	bne.w failed
	movea.l Request, a0
	move.l exec.IO_DEVICE(a0), Timer
	movea.l Timer, a6
	lea Previous, a0
	.timer.readEClock base=a6
	lea Record, a2
	move.l d0, Fields.Frequency(a2)
	beq.w failed
	clr.l Current
	move.l #1, Active
	move.l #1, Fields.Entries(a2)
	rts
failed
	lea Record, a2
	ori.l #1, Fields.Error(a2)
	rts
	.bend  ; openTimer
closeTimer	.block
	lea Record, a2
	tst.l Active
	beq.w device
	ori.l #16, Fields.Error(a2)
	clr.l Active
device
	lea ScopeActive, a0
	move.l (a0), d0
	or.l 4(a0), d0
	beq.w scopesClosed
	ori.l #32, Fields.Error(a2)
scopesClosed
	move.l DetailActive, d0
	or.l BindingSampleActive, d0
	or.l InputActive, d0
	beq.w detailClosed
	ori.l #256, Fields.Error(a2)
detailClosed
	movea.l exec.BASE_ADDRESS.w, a6
	tst.l Timer
	beq.w freeRequest
	.exec.closeDevice request=Request, base=a6
	clr.l Timer
freeRequest
	tst.l Request
	beq.w freePort
	.exec.deleteIORequest request=Request, base=a6
	clr.l Request
freePort
	tst.l Port
	beq.w done
	.exec.deleteMsgPort port=Port, base=a6
	clr.l Port
done
	rts
	.bend  ; closeTimer
	.endsection
	.endmodule
