; Relocated captures replay after source destruction into independent owners.
; @opforge-owner: opforge.tests.assembler.replay_owner_probe
	.module opforge.tests.assembler.replay_owner_probe
	.cpu 68020
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.capture as capture
	.use opforge.platform.paged_store as store
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.source.record_sink as sink
	.use opforge.assembler.source.control as control
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.packages.validation as validation
	.use opforge.platform.memory as memory
	.use opforge.platform.library_vectors as vectors
	.use opforge.vm.prvm.abi as abi
	.use opforge.tests.support.result_io as resultIo
EXEC_BASE = 4
Role	.struct
Frame	.res frontend.FRAME_BYTES
Scratch	.res memory.Block.Used+4
Records	.res memory.Block.Used+4
Replay	.res replay.STATE_BYTES
Sink	.res sink.STATE_BYTES
Buffer	.res 256
Started	.long ?
	.endstruct
ROLE_BYTES = Role.Started+4
Line	.struct
Text	.long ?
Bytes	.long ?
	.endstruct
LINE_BYTES = Line.Bytes+4
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #20, ExitCode
	; Validate the immutable fixture once before trusted frontend entry.
	lea Package, a0
	move.l #PackageEnd-Package, d0
	suba.l a1, a1
	jsr validation.validate
	bne.w cleanup
	lea CaptureRole, a0
	bsr.w initialize
	bne.w cleanup
	lea Captures, a0
	moveq #1, d1
	moveq #0, d2
	jsr captures.newRegion
	bne.w cleanup
	lea Lines, a4
	moveq #1, d5
captureNext
	move.l Line.Text(a4), d0
	beq.w captured
	lea CaptureRole, a0
	move.l d0, frontend.Frame.Source(a0)
	move.l Line.Bytes(a4), frontend.Frame.SourceBytes(a0)
	move.l #1, frontend.Frame.Origin(a0)
	move.l d5, d0
	jsr frontend.setLine
	bne.w cleanup
	movea.l a0, a1
	lea Captures, a0
	jsr captures.tokenize
	bne.w cleanup
	lea Captures+captures.State.Line, a0
	move.l memory.Block.Used(a0), d0
	movea.l memory.Block.Pointer(a0), a1
	lea Captures, a0
	jsr captures.append
	bne.w cleanup
	addq.l #1, d5
	adda.w #LINE_BYTES, a4
	bra.w captureNext
captured
	move.l #31, ExitCode
	bsr.w regionLookup
	bne.w cleanup
	move.l #29, ExitCode
	bsr.w relocateCapturedStorage
	bne.w cleanup
	move.l #30, ExitCode
	bsr.w destroySource
	bne.w cleanup
	move.l #21, ExitCode
	move.l Captures+captures.State.Bytes, Span+sink.Span.End
	lea Root, a0
	bsr.w initialize
	bne.w cleanup
	lea Root+Role.Sink, a0
	move.l #OriginRuns, sink.State.Origins(a0)
	move.l #22, ExitCode
	lea Root+Role.Replay, a0
	jsr replay.begin
	bne.w cleanup
	lea Span, a1
	jsr replay.span
	bne.w cleanup
	cmpi.l #1, Root+Role.Sink+sink.State.OriginCount
	bne.w cleanup
	move.l #23, ExitCode
	lea Private, a0
	bsr.w initialize
	bne.w cleanup
	lea Private+Role.Replay, a0
	jsr replay.begin
	bne.w cleanup
	lea Span, a1
	jsr replay.span
	bne.w cleanup
	; Independent outputs must own distinct allocations. Acceptance/provenance
	; and exact relocation/poison witnesses below do not use a same-path oracle.
	move.l Root+Role.Records+memory.Block.Used, d2
	beq.w cleanup
	tst.l Private+Role.Records+memory.Block.Used
	beq.w cleanup
	move.l Root+Role.Records+memory.Block.Pointer, d0
	cmp.l Private+Role.Records+memory.Block.Pointer, d0
	beq.w cleanup
	move.l #24, ExitCode
	; A private source action rejects before altering pending state or copying.
	move.l #$777, Private+Role.Replay+replay.State.PendingOrigin
	lea Private, a0
	lea FilePlan, a1
	move.l #abi.FILE_ACTION_SOURCE, abi.PRVM_FILE_ACTION(a1)
	jsr replay.fileAction
	beq.w cleanup
	tst.w Private+frontend.Frame.SourcePending
	bne.w cleanup
	cmpi.l #$777, Private+Role.Replay+replay.State.PendingOrigin
	bne.w cleanup
	move.l #25, ExitCode
	; Independent contexts keep a suspended root's slots while another begins.
	move.w #3, Root+Role.Replay+replay.State.Control+control.State.Depth
	lea Root+Role.Replay+replay.State.Control+control.State.Slots, a0
	move.l #3*control.SLOT_BYTES, d0
	jsr memory.reserveExact
	bne.w cleanup
	movea.l memory.Block.Pointer(a0), a1
	move.l #$76543210, control.Slot.Header(a1)
	lea Private, a0
	jsr control.begin
	bne.w cleanup
	jsr control.finish
	cmpi.w #3, Root+Role.Replay+replay.State.Control+control.State.Depth
	bne.w cleanup
	movea.l Root+Role.Replay+replay.State.Control+control.State.Slots+memory.Block.Pointer, a0
	cmpi.l #$76543210, control.Slot.Header(a0)
	bne.w cleanup
	move.l #26, ExitCode
	; A nonzero global offset must survive the pager's numeric lease output.
	; This fixture occupies one shared physical row and one complete region.
	lea Captures, a0
	moveq #2, d1
	moveq #1, d2
	jsr captures.locate
	bne.w cleanup
	movea.l a0, a1
	lea Captures, a0
	jsr captures.acquire
	bne.w cleanup
	cmpi.l #3, d1
	bne.w cleanup
	cmp.l Captures+captures.State.Bytes, d2
	bne.w cleanup
	lea Captures, a0
	moveq #2, d1
	jsr captures.releaseView
	; Release preserves a failing consumer's status and complete CCR.
	lea Captures, a0
	moveq #0, d1
	moveq #1, d2
	jsr captures.locate
	bne.w cleanup
	movea.l a0, a1
	lea Captures, a0
	jsr captures.acquire
	bne.w cleanup
	lea Captures, a0
	moveq #0, d1
	moveq #7, d0
	tst.l d0
	move.w ccr, BeforeFlags
	jsr captures.releaseView
	move.w ccr, AfterFlags
	cmpi.l #7, d0
	bne.w cleanup
	move.w BeforeFlags, d6
	cmp.w AfterFlags, d6
	bne.w cleanup
	clr.l ExitCode
cleanup
	lea CaptureRole, a0
	bsr.w releaseRole
	lea Root, a0
	bsr.w releaseRole
	lea Private, a0
	bsr.w releaseRole
	lea Relocated, a0
	jsr memory.release
	lea Original, a0
	jsr memory.release
	lea OriginRuns, a0
	jsr memory.release
	lea Captures, a0
	jsr captures.cleanup
	move.l Root+frontend.Frame.SourceContext, d0
	or.l Private+frontend.Frame.SourceContext, d0
	or.l Captures+captures.State.Count, d0
	or.l Captures+captures.State.Bytes, d0
	or.l Captures+captures.State.Regions+memory.Block.Pointer, d0
	or.l Captures+captures.State.Line+memory.Block.Pointer, d0
	beq.w cleaned
	move.l #27, ExitCode
cleaned
	move.l ExitCode, Result+4
	movea.l EXEC_BASE.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	tst.l d0
	beq.w ioFailed
	movea.l d0, a6
	move.l a6, DosBase
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #16, d3
	jsr resultIo.writeExact
	tst.l d0
	beq.w close
	move.l #28, ExitCode
close
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
	bra.w done
ioFailed
	move.l #28, ExitCode
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l ExitCode, d0
	rts
	.bend  ; entry

; A following region can reuse the scan result. An empty region at the
; boundary, a rewind, and an earlier region extended by nested acquisition
; must still resolve in directory order.
regionLookup	.block
	lea HintCaptures, a0
	moveq #1, d1
	moveq #0, d2
	jsr captures.newRegion
	bne.w done
	bsr.w appendFixture
	bne.w done
	move.l HintCaptures+captures.State.Bytes, d5
	lea HintCaptures, a0
	moveq #2, d1
	moveq #0, d2
	jsr captures.newRegion
	bne.w done
	moveq #3, d1
	jsr captures.newRegion
	bne.w done
	bsr.w appendFixture
	bne.w done
	move.l d5, d1
	moveq #3, d2
	bsr.w expectRegion
	bne.w done
	addq.l #2, d1
	bsr.w expectRegion
	bne.w done
	moveq #0, d1
	moveq #1, d2
	bsr.w expectRegion
	bne.w done
	move.l d5, d1
	moveq #2, d2
	bsr.w expectRegion
	bne.w done
	lea HintCaptures, a0
	moveq #0, d1
	jsr captures.select
	bne.w done
	bsr.w appendFixture
	bne.w done
	move.l d5, d1
	addq.l #2, d1
	moveq #1, d2
	bsr.w expectRegion
done
	lea HintCaptures, a0
	jsr captures.cleanup
	tst.l d0
	rts
	.bend  ; regionLookup

appendFixture	.block
	lea Captures+captures.State.Line, a0
	move.l memory.Block.Used(a0), d0
	movea.l memory.Block.Pointer(a0), a1
	lea HintCaptures, a0
	jmp captures.append
	.bend  ; appendFixture

; D1=offset,D2=expected file. D0/CCR=status. D1/D2 preserved.
expectRegion	.block
	lea HintCaptures, a0
	jsr captures.locate
	bne.w done
	cmp.l capture.Region.File(a0), d2
	beq.w done  ; D0 is still zero
	moveq #1, d0
done
	rts
	.bend  ; expectRegion

; Move every resident capture chunk while its old allocation is still live.
; Transfer the replacement descriptor only after byte comparison, then free the
; original. No lease is open and no directory append occurs in this operation.
; D0/CCR=status; other registers preserved.
relocateCapturedStorage .block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Captures+captures.State.Store+store.State.Directory+memory.Block.Pointer, a4
	move.l Captures+captures.State.Store+store.State.Directory+memory.Block.Used, d7
	beq.w bad
next
	cmpi.l #store.ROW_BYTES, d7
	blo.w bad
	tst.l store.Row.Pins(a4)
	bne.w bad
	move.l store.Row.Storage+memory.Block.Used(a4), d6
	beq.w bad
	lea Relocated, a0
	move.l store.Row.Storage+memory.Block.Capacity(a4), d0
	jsr memory.reserveExact
	bne.w bad
	move.l memory.Block.Capacity(a0), d0
	cmp.l store.Row.Storage+memory.Block.Capacity(a4), d0
	bne.w bad
	move.l d6, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a2
	movea.l store.Row.Storage+memory.Block.Pointer(a4), a1
	cmpa.l a1, a2
	beq.w bad
	move.l d6, d5
copy
	move.b (a1)+, (a2)+
	subq.l #1, d5
	bne.w copy
	movea.l Relocated+memory.Block.Pointer, a2
	movea.l store.Row.Storage+memory.Block.Pointer(a4), a1
	move.l d6, d5
compare
	move.b (a1)+, d0
	cmp.b (a2)+, d0
	bne.w bad
	subq.l #1, d5
	bne.w compare
	; Both allocations are distinct and live until ownership is transferred.
	move.l store.Row.Storage+memory.Block.Pointer(a4), Original+memory.Block.Pointer
	move.l store.Row.Storage+memory.Block.Capacity(a4), Original+memory.Block.Capacity
	move.l d6, Original+memory.Block.Used
	move.l Relocated+memory.Block.Pointer, store.Row.Storage+memory.Block.Pointer(a4)
	move.l Relocated+memory.Block.Capacity, store.Row.Storage+memory.Block.Capacity(a4)
	move.l Relocated+memory.Block.Used, store.Row.Storage+memory.Block.Used(a4)
	clr.l Relocated+memory.Block.Pointer
	clr.l Relocated+memory.Block.Capacity
	clr.l Relocated+memory.Block.Used
	lea Original, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	tst.l memory.Block.Pointer(a0)
	bne.w bad
	addq.l #1, MovedChunks
	adda.l #store.ROW_BYTES, a4
	subi.l #store.ROW_BYTES, d7
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend ; relocateCapturedStorage

; Destroy all physical source bytes and the temporary token/capture frontend.
; Successful replay must use the moved committed captures, with no live source
; or temporary line arena remaining. D0/CCR=status; others preserved.
destroySource .block
	movem.l d1-d7/a0-a6, -(sp)
	lea Lines, a4
next
	move.l Line.Text(a4), d0
	beq.w destroyed
	movea.l d0, a1
	move.l Line.Bytes(a4), d6
	beq.w bad
	add.l d6, PoisonedBytes
	move.l d6, d5
poison
	move.b #$a5, (a1)+
	subq.l #1, d5
	bne.w poison
	movea.l Line.Text(a4), a1
verify
	cmpi.b #$a5, (a1)+
	bne.w bad
	subq.l #1, d6
	bne.w verify
	adda.l #LINE_BYTES, a4
	bra.w next
destroyed
	tst.l PoisonedBytes
	beq.w bad
	clr.l CaptureRole+frontend.Frame.Source
	clr.l CaptureRole+frontend.Frame.SourceBytes
	lea Captures+captures.State.Line, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea CaptureRole, a0
	bsr.w releaseRole
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend ; destroySource

; A0=zero Role. Own scratch, inline line buffer and borrowed replay/sink views.
initialize	.block
	movem.l d1/a0-a2/a5, -(sp)
	movea.l a0, a5
	lea Package, a0
	jsr frontend.scratchSize
	bne.w done
	move.l d1, d0
	lea Role.Scratch(a5), a0
	jsr memory.reserveExact
	bne.w done
	move.l memory.Block.Pointer(a0), frontend.Frame.Scratch(a5)
	move.l #Package, frontend.Frame.Package(a5)
	lea Role.Buffer(a5), a0
	move.l a0, frontend.Frame.Output(a5)
	move.l #256, frontend.Frame.Capacity(a5)
	move.w #1, frontend.Frame.RootFile(a5)
	movea.l a5, a0
	move.l #1, Role.Started(a5)
	jsr frontend.begin
	bne.w done
	lea Role.Sink(a5), a1
	lea Role.Records(a5), a0
	move.l a0, sink.State.Records(a1)
	lea Role.Replay(a5), a0
	move.l a1, replay.State.Sink(a0)
	move.l a5, replay.State.Front(a0)
	move.l #Captures, replay.State.Captures(a0)
	move.l #Origins, replay.State.Origins(a0)
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a2/a5
	tst.l d0
	rts
	.bend  ; initialize

releaseRole	.block
	movem.l d0/a0/a5, -(sp)
	movea.l a0, a5
	tst.l Role.Started(a5)
	beq.w allocations
	lea Role.Replay(a5), a0
	jsr replay.finish
	movea.l a5, a0
	jsr frontend.finish
	clr.l Role.Started(a5)
allocations
	lea Role.Scratch(a5), a0
	jsr memory.release
	lea Role.Records(a5), a0
	jsr memory.release
	movem.l (sp)+, d0/a0/a5
	rts
	.bend  ; releaseRole
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "output.bin", 0
	.align 4
Result	.long $43525031, 20  ; CRP1, status, moved chunk count, poisoned byte count
MovedChunks	.long 0
PoisonedBytes	.long 0
Span	.long 0, 0, 1
Origins	.long OriginRows, 2*replay.PATH_BYTES, 2*replay.PATH_BYTES
OriginRows
	.for replay.PATH_BYTES
	.byte 0
	.endfor
OriginPath	.byte "Work:source.asm", 0
OriginPathEnd
	.for replay.PATH_BYTES-(OriginPathEnd-OriginPath)
	.byte 0
	.endfor
	.align 4
Lines
	.long Text0, Text0End-Text0
	.long Text1, Text1End-Text1
	.long Text2, Text2End-Text2
	.long Text3, Text3End-Text3
	.long Text4, Text4End-Text4
	.long 0, 0
Text0	.byte ".module leaf"
Text0End
Text1	.byte ".section code,kind=code"
Text1End
Text2	.byte ".byte $2a"
Text2End
Text3	.byte ".endsection"
Text3End
Text4	.byte ".endmodule"
Text4End
	.align 4
Package	.incbin "replay_owner_package.bin"
PackageEnd
	.endsection
	.section bss, kind=bss
	.align 4
Relocated	.res byte, memory.Block.Used+4
Original	.res byte, memory.Block.Used+4
Captures	.res byte, captures.STATE_BYTES
HintCaptures	.res byte, captures.STATE_BYTES
CaptureRole	.res byte, ROLE_BYTES
Root	.res byte, ROLE_BYTES
Private	.res byte, ROLE_BYTES
OriginRuns	.res byte, memory.Block.Used+4
FilePlan	.res byte, abi.PRVM_FILE_PREFIX_BYTES+4
ExitCode	.res long, 1
DosBase	.res long, 1
BeforeFlags	.res word, 1
AfterFlags	.res word, 1
	.endsection
	.output "replay-owner-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
