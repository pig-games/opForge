; Real program coordinator planning, synchronous publication and failure ownership.
; @opforge-owner: opforge.tests.assembler.module_order_probe
	.module opforge.tests.assembler.module_order_probe
	.cpu 68020
	.use opforge.assembler.source.program as program
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.acquisition as acquisition
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.source.record_sink as sink
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.packages.validation as validation
	.use opforge.platform.memory as memory
	.use opforge.platform.library_vectors as vectors
	.use opforge.tests.support.result_io as resultIo
	.priv
EXEC_BASE = 4
	.include "module_order_fixture.i"
	.section entry, kind=code
entry .block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #1, d7
	movea.l EXEC_BASE.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w bad
	; Rejected publication must leave the selected work unacknowledged.
	move.l #1, Reject
	bsr.w prepare
	bne.w bad
	moveq #2, d7
	lea First, a0
	lea Options, a1
	jsr program.run
	cmpi.l #program.PUBLICATION_FAILED, d0
	bne.w bad
	tst.l First+program.State.ScheduleIndex
	bne.w bad
	tst.l First+program.State.Failed
	beq.w bad
	tst.l First+program.State.View+program.View.Row
	bne.w bad
	.if PROBE_STREAM
	tst.l First+program.State.Retired
	bne.w bad
	tst.l First+program.State.ConfigLive
	beq.w bad
	.endif
	bsr.w captureReadable
	bne.w bad
	bsr.w cleanup
	; Same stationary owner is reusable after the failed callback.
	clr.l Reject
	bsr.w prepare
	bne.w bad
	moveq #3, d7
	move.l First+program.State.PathCount, Result+8
	lea First, a0
	lea Options, a1
	jsr program.run
	bne.w bad
	cmpi.l #2, ReadyCount
	bne.w bad
	move.l ReadyCount, Result+12
	move.l First+program.State.ScheduleCount, d0
	cmp.l First+program.State.ScheduleIndex, d0
	bne.w bad
	tst.l First+program.State.ConfigLive
	bne.w bad
	tst.l Records+memory.Block.Used
	beq.w bad
	bsr.w captureReadable
	beq.w bad
	lea First, a0
	jsr program.failureView
	tst.l acquisition.Result.Owner(a1)
	bne.w bad
	tst.l acquisition.Result.Line(a1)
	bne.w bad
	bsr.w cleanup
	; An explicit one-file plan resets back to discovery after finish.
	moveq #4, d7
	lea Paths, a0
	move.l #program.PATH_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	move.l #program.PATH_BYTES, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	lea RootPath, a0
copyPath
	move.b (a0)+, (a1)+
	bne.w copyPath
	lea First, a0
	lea Paths, a1
	moveq #1, d1
	moveq #program.SINGLE, d2
	jsr program.adoptPaths
	bne.w bad
	tst.l Paths+memory.Block.Pointer
	bne.w bad
	jsr program.finish
	lea RootPath, a1
	jsr program.addEntry
	bne.w bad
	jsr program.sealPaths
	bne.w bad
	cmpi.l #program.DISCOVERY, First+program.State.PathMode
	bne.w bad
	jsr program.finish
	; Real missing-dependency diagnostics survive acquisition and configuration.
	moveq #5, d7
	bsr.w prepare
	bne.w bad
	lea First, a0
	jsr program.finish
	lea MissingPath, a1
	jsr program.addEntry
	bne.w bad
	jsr program.sealPaths
	bne.w bad
	lea Options, a1
	jsr program.run
	cmpi.l #program.INVALID, d0
	bne.w bad
	jsr program.failureView
	cmpi.l #1, acquisition.Result.Owner(a1)
	bne.w bad
	cmpi.l #1, acquisition.Result.Origin(a1)
	bne.w bad
	cmpi.l #MISSING_EOF_LINE, acquisition.Result.Line(a1)
	bne.w bad
	lea acquisition.Result.Path(a1), a0
	lea MissingPath, a1
checkPath
	move.b (a1)+, d0
	cmp.b (a0)+, d0
	bne.w bad
	tst.b d0
	bne.w checkPath
	clr.l Result+4
	bra.w report
bad
	move.l d7, Result+4
report
	bsr.w cleanup
	move.l DosBase, d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #16, d3
	jsr resultIo.writeExact
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l Result+4, d0
	rts
	.bend  ; entry
prepare .block
	movem.l d1-d6/a0-a6, -(sp)
	clr.l ReadyCount
	lea First, a0
	lea RootPath, a1
	jsr program.addEntry
	bne.w done
	lea LeafPath, a1
	jsr program.addEntry
	bne.w done
	jsr program.sealPaths
	bne.w done
	cmpi.l #2, d1
	bne.w invalid
	jsr program.configurationContext
	move.l a1, PhysicalOptions+acquisition.Request.Configuration
	move.l DosBase, PhysicalOptions+acquisition.Request.Dos
	move.l #2, PhysicalOptions+acquisition.Request.OriginSeed
	lea Physical, a0
	lea PhysicalOptions, a1
	jsr acquisition.configure
	bne.w done
	; Construct the real semantic frontend independently, with the same package.
	; Validate the immutable fixture once before trusted frontend entry.
	lea Package, a0
	move.l #PackageEnd-Package, d0
	suba.l a1, a1
	jsr validation.validate
	bne.w bad
	lea Package, a0
	jsr frontend.scratchSize
	bne.w bad
	move.l d1, d0
	lea RootScratch, a0
	jsr memory.reserveExact
	bne.w bad
	move.l memory.Block.Pointer(a0), RootFront+frontend.Frame.Scratch
	move.l #Package, RootFront+frontend.Frame.Package
	lea Physical, a0
	jsr acquisition.writer
	move.l a1, RootFront+frontend.Frame.Output
	move.l #acquisition.RECORD_BYTES, RootFront+frontend.Frame.Capacity
	move.l #1, FrontStarted
	lea RootFront, a0
	jsr frontend.begin
	bne.w bad
	move.l #Records, RootSink+sink.State.Records
	lea RootSink, a0
	jsr sink.begin
	move.l #RootFront, RootReplay+replay.State.Front
	move.l #RootSink, RootReplay+replay.State.Sink
	lea Physical, a0
	jsr acquisition.captureOwner
	move.l a1, RootReplay+replay.State.Captures
	jsr acquisition.originOwner
	move.l a1, RootReplay+replay.State.Origins
	move.l #1, ReplayStarted
	lea RootReplay, a0
	jsr replay.begin
	bne.w bad
	move.l #Package, Options+program.Request.Package
	move.l #Physical, Options+program.Request.Acquisition
	move.l DosBase, Options+program.Request.Dos
	move.l #program.DISCOVERY, Options+program.Request.Mode
	move.l #PROBE_STREAM, Options+program.Request.Stream
	move.l #1, Options+program.Request.Retire
	move.l #RootFront, Options+program.Request.RootFront
	move.l #publish, Options+program.Request.Publish
	moveq #0, d0
	bra.w done
bad
invalid
	moveq #1, d0
done
	movem.l (sp)+, d1-d6/a0-a6
	tst.l d0
	rts
	.bend  ; prepare
; Borrowed view is consumed synchronously; no pointers escape this callback.
publish .block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l program.View.Row(a1), a4
	move.l program.Work.Start(a4), SavedStart
	move.l program.Work.File(a4), SavedFile
	tst.l Reject
	bne.w bad
	tst.l program.View.SeedScope(a1)
	beq.w bad
	moveq #3, d0
	tst.l ReadyCount
	beq.w line
	moveq #1, d0
line
	cmp.l program.Work.Line(a4), d0
	bne.w bad
	moveq #2, d0
	sub.l ReadyCount, d0
	cmp.l program.Work.File(a4), d0
	bne.w bad
	cmpi.l #4, program.Work.NameBytes(a4)
	bne.w bad
	movea.l program.View.Names(a1), a2
	adda.l program.Work.Name(a4), a2
	move.l #$6c656166, d0
	tst.l ReadyCount
	beq.w name
	move.l #$6d61696e, d0
name
	cmp.l (a2), d0
	bne.w bad
	lea RootFront, a0
	jsr frontend.activate
	bne.w bad
	lea RootReplay, a0
	movea.l a4, a1
	jsr replay.span
	bne.w bad
	addq.l #1, ReadyCount
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; publish
captureReadable .block
	movem.l d1-d7/a0-a6, -(sp)
	lea Physical, a0
	jsr acquisition.captureOwner
	movea.l a1, a0
	move.l SavedStart, d1
	move.l SavedFile, d2
	movea.l a0, a3
	jsr captures.locate
	bne.w done
	movea.l a0, a1
	movea.l a3, a0
	jsr captures.acquire
	bne.w done
	movea.l a3, a0
	move.l SavedStart, d1
	jsr captures.releaseView
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureReadable
cleanup .block
	movem.l d0-d7/a0-a6, -(sp)
	lea First, a0
	jsr program.finish
	tst.l ReplayStarted
	beq.w front
	lea RootReplay, a0
	jsr replay.finish
	clr.l ReplayStarted
front
	tst.l FrontStarted
	beq.w buffers
	lea RootFront, a0
	jsr frontend.finish
	clr.l FrontStarted
buffers
	lea RootScratch, a0
	jsr memory.release
	lea Records, a0
	jsr memory.release
	lea Paths, a0
	jsr memory.release
	lea Physical, a0
	jsr acquisition.finish
	movem.l (sp)+, d0-d7/a0-a6
	rts
	.bend  ; cleanup
	.endsection
	.section data, kind=data
DosName .byte "dos.library",0
OutputName .byte "output.bin",0
MissingPath .byte "Work:order-missing.asm",0
RootPath .byte "Work:order-entry.asm",0
LeafPath .byte "Work:order-leaf.asm",0
	.align 4
Package .incbin "module_order_package.bin"
PackageEnd
	.align 4
Result .byte 'M','O','R','1',0,0,0,0
	.long 0,0
	.endsection
	.section bss, kind=bss
Options .res byte, program.REQUEST_BYTES
DosBase .res long, 1
First .res byte, program.STATE_BYTES
Paths .res byte, memory.Block.Used+4
Physical .res byte, acquisition.STATE_BYTES
PhysicalOptions .res byte, acquisition.REQUEST_BYTES
RootFront .res byte, frontend.FRAME_BYTES
RootScratch .res byte, memory.Block.Used+4
RootReplay .res byte, replay.STATE_BYTES
RootSink .res byte, sink.STATE_BYTES
Records .res byte, memory.Block.Used+4
FrontStarted .res long,1
ReplayStarted .res long,1
ReadyCount .res long,1
Reject .res long,1
SavedStart .res long,1
SavedFile .res long,1
	.endsection
	.output "module-order-probe.hunk", format=hunk, sections=entry,code,data,bss
	.endmodule
