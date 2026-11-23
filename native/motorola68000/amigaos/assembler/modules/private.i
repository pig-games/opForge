; Sequential private compilation before retained semantic publication.
PROGRESS_PRIVATE_COMPILE = 454
PROGRESS_PRIVATE_FAILURE = 455
PROGRESS_PRIVATE_POSITION = 456
PROGRESS_PRIVATE_SECTIONS = 457
PROGRESS_PRIVATE_SELECTION = 458
; Existing progress ABI: F=captured file ordinal,L=returned status,R=zero.
; Snapshot D0/D7 before MEMORY_PROGRESS loads its own argument registers.
; Execution failure adds only retained scalar snapshots: 455 F=file,L=stage,
; R=name; 456 F=pass,L=sweep,R=mode; 457 F=mode,L=section,R=count;
; 458 F=priority,L=recipe,R=projection. No released record pointers are read.
; The three existing gates keep both call and preservation absent in release.
PRIVATE_RESULT	.macro phase, status
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_PREPARATION_PROGRESS
	move.w ccr, -(sp)
	move.l d4, -(sp)
	move.l .status, d4
	.MEMORY_PROGRESS DosBase, .phase, ProducerAttempt+REQUEST_SPAN+Span.File, d4, #0
	cmpi.l #moduleCompile.INVALID, d4
	bne.w executionFailure
	; The existing preparation stage is scalar evidence and survives retirement.
	.MEMORY_PROGRESS DosBase, #PROGRESS_PRIVATE_FAILURE, ProducerAttempt+REQUEST_SPAN+Span.File, frontend.PreparationStage, #0
	.BINDING_DIAGNOSTIC_REPORT DosBase
	bra.w done
executionFailure
	cmpi.l #moduleCompile.EXECUTION_INVALID, d4
	bne.w done
	.MEMORY_PROGRESS DosBase, #PROGRESS_PRIVATE_FAILURE, ProducerAttempt+REQUEST_SPAN+Span.File, assembly.FailureStage, assembly.FailureName
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_PRIVATE_POSITION, assembly.Position, AssemblyPosition.Pass, AssemblyPosition.Sweep, AssemblyPosition.Mode
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_PRIVATE_SECTIONS, assembly.Position, AssemblyPosition.Mode, AssemblyPosition.Section, AssemblyPosition.Count
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_PRIVATE_SELECTION, encoding.Selection, SelectionPosition.Priority, SelectionPosition.Recipe, SelectionPosition.Projection
done
	move.l (sp)+, d4
	move.w (sp)+, ccr
.endif
.endif
.endif
.endmacro
; Active semantic Front at a file boundary. D0=status,D1=handled (0 fallback).
; Tentative work owns separate scopes/records. Only a successful image can
; enter retained module ownership; unsupported inputs replay normally.
tryPrivateModule	.block
	movem.l d2-d7/a0-a6, -(sp)
	moveq #0, d1
	tst.w ReferenceModules
	bne.w fallback
	bsr.w privateCheckText
	bne.w fallback
	bsr.w privateReleaseAttempt
	bsr.w beginStoredInterfaces
	bne.w failed
	tst.l ProducerAttempt+REQUEST_NAME_BYTES
	beq.w fallback
	bsr.w prepareProducer
	bne.w failed
	clr.w PrivateReused
	lea ModuleProgress, a0
	lea ProducerAttempt+REQUEST_NAME, a1
	move.l ProducerAttempt+REQUEST_NAME_BYTES, d0
	clr.b 0(a1, d0.l)
	moveq #progress.PROCESSING, d0
	jsr progress.begin
	bsr.w incrementalTry
	bne.w failed
	tst.l d1
	beq.w compileFresh
	move.w #1, PrivateReused
	bra.w candidate
compileFresh
	bsr.w materializeSourceBody
	bne.w failed
	; Install the selected replay span on every miss, including retained bodies.
	lea ProducerAttempt+producer.Attempt.Request+producer.Request.Span, a1
	moveq #SPAN_BYTES, d0
	bsr.w copy
	lea ProducerAttempt, a0
	jsr producer.compile
	move.l d0, d7
	.PRIVATE_RESULT #PROGRESS_PRIVATE_COMPILE, d1
	tst.l d7
	bmi.w failed
	bne.w fallback
candidate
	lea ProducerAttempt, a0
	jsr producer.needsSymbolReplay
	beq.w selected
	tst.w RequireMapSymbols
	bne.w fallback
	move.w #1, PrivateSourceSymbols
selected
	tst.w PrivateReused
	beq.w save
	bsr.w incrementalAccepted
	bra.w publish
save
	bsr.w incrementalSave
	bne.w failed
publish
	lea ProducerAttempt, a0
	jsr producer.publish
	bne.w failed
	bsr.w incrementalPublished
	bne.w failed
	addq.l #1, PrivatePublishedCount
	moveq #1, d1
	moveq #0, d0
	bra.w release
fallback
	moveq #0, d1
	moveq #0, d0
	bra.w release
failed
	moveq #0, d1
	moveq #1, d0
release
	bsr.w finishModuleProgress
	move.l d0, d7
	bsr.w privateReleaseAttempt
	bsr.w incrementalReleaseAttempt
	move.l d7, d0
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; tryPrivateModule

; Reference modules may register encodings before a later private candidate.
; Inspect only newly retained records; a registry effect keeps later modules
; on ordinary replay because private text registries do not inherit definitions.
privateCheckText	.block
	movem.l d1-d2/a0-a1, -(sp)
	tst.l PrivateTextUnsafe
	bne.w bad
	move.l Records+memory.Block.Used, d2
	move.l d2, d0
	sub.l PrivateTextChecked, d0
	bcs.w hazard
	beq.w good
	tst.l CaptureDirectory
	bne.w stored
	movea.l Records+memory.Block.Pointer, a0
	adda.l PrivateTextChecked, a0
	movea.l Front+frontend.Frame.Package, a1
	jsr moduleAdmission.textSafe
	bne.w hazard
	move.l d2, PrivateTextChecked
	bra.w good
stored
	bsr.w privateCheckStoredText
	bne.w hazard
	move.l d2, PrivateTextChecked
good
	moveq #0, d0
	bra.w done
hazard
	move.l #1, PrivateTextUnsafe
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; privateCheckText

; Disk prepared ownership has no contiguous Records payload. Inspect only the
; appended suffix through bounded read leases; never leave a page borrowed.
; D0/CCR=status; other registers preserved.
privateCheckStoredText	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea PreparedView, a0
	lea PreparedStore, a1
	jsr views.initStore
	bne.w done
	move.l PrivateTextChecked, d4
next
	cmp.l Records+memory.Block.Used, d4
	bhs.w good
	move.l d4, d1
	lea PreparedView, a0
	jsr views.seek
	bne.w failed
	move.l d2, d5
	movea.l a1, a0
	move.l d2, d0
	movea.l Front+frontend.Frame.Package, a1
	jsr moduleAdmission.textSafe
	bne.w failed
	add.l d5, d4
	bra.w next
good
	moveq #0, d7
	bra.w finish
failed
	moveq #1, d7
finish
	lea PreparedView, a0
	jsr views.finish
	or.l d7, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; privateCheckStoredText

; Configure borrowed roots and copy a typed selected-module request. The
; producer owns all compile/replay/publication scratch after begin succeeds.
prepareProducer	.block
	movem.l d1-d3/a0-a4, -(sp)
	lea ProducerSession, a0
	move.l #Front, producer.Session.RootFront(a0)
	move.l #RootRecordSink, producer.Session.RootSink(a0)
	movea.l Front+frontend.Frame.Scratch, a1
	adda.l #frontend.SCOPE_STATE, a1
	move.l a1, producer.Session.RootScope(a0)
	move.l #PrivateRegistry, producer.Session.Registry(a0)
	move.l #InterfaceSession, producer.Session.Interfaces(a0)
	move.l #SourceAcquisition+acquisition.State.Captures, producer.Session.Captures(a0)
	move.l #SourceAcquisition, producer.Session.Acquisition(a0)
	move.l #SourceAcquisition+acquisition.State.Origins, producer.Session.Origins(a0)
	move.l DosBase, producer.Session.Dos(a0)
	move.l CaptureDirectory, producer.Session.ScratchDirectory(a0)
	move.l #persistProducer, producer.Session.Persist(a0)
	suba.w #producer.REQUEST_BYTES, sp
	movea.l sp, a3
	lea ProducerAttempt+REQUEST_NAME, a0
	lea producer.Request.Name(a3), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	move.l ProducerAttempt+REQUEST_NAME_BYTES, producer.Request.NameBytes(a3)
	move.l SourceLine, producer.Request.Line(a3)
	; Only publishSource calls this adapter. Seed the attempt from its live
	; graph view, never from a retired tentative request (also used by preflight).
	movea.l PublicationView, a4
	movea.l program.View.Row(a4), a0
	lea producer.Request.Span(a3), a1
	moveq #SPAN_BYTES, d0
	bsr.w copy
	move.l program.View.SeedScope(a4), producer.Request.SeedScope(a3)
	movea.l program.View.Row(a4), a0
	move.l program.Work.DepStart(a0), d0
	move.l program.Work.DepEnd(a0), d1
	sub.l d0, d1
	move.l d1, producer.Request.RowBytes(a3)
	add.l program.View.Rows(a4), d0
	move.l d0, producer.Request.Rows(a3)
	move.l program.View.Names(a4), producer.Request.Names(a3)
	move.l program.View.NameBytes(a4), producer.Request.NamePoolBytes(a3)
	lea ProducerAttempt, a0
	lea ProducerSession, a1
	movea.l a3, a2
	jsr producer.begin
	adda.w #producer.REQUEST_BYTES, sp
	movem.l (sp)+, d1-d3/a0-a4
	tst.l d0
	rts
	.bend  ; prepareProducer

; Accepted producer already transferred its image into the registry. Cache
; transaction owner chooses store/adopt; failure remains fatal before append.
persistProducer	.block
	movem.l a0-a1, -(sp)
	lea PrivateRegistry, a0
	bsr.w storeModuleObject
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; persistProducer

privateReleaseAttempt	.block
	movem.l a0, -(sp)
	lea ProducerAttempt, a0
	jsr producer.release
	movem.l (sp)+, a0
	rts
	.bend  ; privateReleaseAttempt

; The producer validates the immutable object before accepting live handles.
; Cache parsing remains outside the driver.
incrementalRestorePublication	.block
	movem.l a0-a1, -(sp)
	lea ProducerAttempt, a0
	jsr producer.hydrate
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; incrementalRestorePublication

	.include "private_seed.i"
