; Image accepted. All subsequent failure is a real publication/storage error;
; no reference replay may run against partially installed module ownership.
_publish	.block
	movem.l d1-d7/a0-a6, -(sp)
	movem.l a1, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.RootScope(a1), a0
	movea.l (sp)+, a1
	lea Attempt.Request+Request.Name(a5), a1
	move.l Attempt.Request+Request.NameBytes(a5), d0
	jsr moduleInterfaces.declareModule
	bne.w bad
	move.l d1, Attempt.InstalledModule(a5)
dependencies
	movea.l Attempt.Dependencies+memory.Block.Pointer(a5), a4
	move.l Attempt.Dependencies+memory.Block.Used(a5), d7
	; Both live configuration links and copied request rows are newest-first.
	; seedDependency prepends. Feed it
	; source order, including repeated aliases, to preserve first-use ordering.
	adda.l d7, a4
nextDependency
	tst.l d7
	beq.w register
	move.l -(a4), d1
	subq.l #1, d1
	move.l Attempt.InstalledModule(a5), d0
	movem.l a1, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.RootScope(a1), a0
	movea.l (sp)+, a1
	jsr imports.seedDependency
	bne.w bad
	subq.l #4, d7
	bra.w nextDependency
register
	; The object now owns its complete assembly interface. Publication below
	; must not discard it when retiring the producer's private frontend.
	movem.l a1, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.Registry(a1), a0
	movea.l (sp)+, a1
	lea Attempt.Image(a5), a1
	lea Attempt.Request+Request.Name(a5), a2
	move.l Attempt.Request+Request.NameBytes(a5), d2
	jsr moduleRegistry.add
	bne.w bad
	move.l d1, Attempt.ModuleId(a5)
	lea Attempt.Request+Request.Name(a5), a1
	move.l Attempt.Request+Request.NameBytes(a5), d2
	jsr moduleRegistry.name
	bne.w bad
	lea Attempt.Interface+moduleInterfaces.Attempt.Providers(a5), a1
	jsr moduleRegistry.installProviders
	bne.w bad
	bsr.w mapSections
	bne.w bad
	movem.l a1, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.Interfaces(a1), a0
	movea.l (sp)+, a1
	move.l Attempt.ModuleId(a5), d2
	move.l Attempt.InstalledModule(a5), d1
	jsr moduleInterfaces.addRoot
	bne.w bad
store
	movem.l a1, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.Registry(a1), a0
	movea.l (sp)+, a1
	move.l Attempt.ModuleId(a5), d1
	bsr.w persist
	bne.w bad
append
	bsr.w appendObject
	bne.w bad
	movem.l a1, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.RootScope(a1), a0
	movea.l (sp)+, a1
	jsr scopes.count
	movea.l Attempt.Session(a5), a0
	movea.l Session.RootFront(a0), a0
	move.l d0, frontend.Frame.NameCount(a0)
	move.l #1, Attempt.Published(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _publish
mapSections	.block
	movem.l d1-d7/a0-a4/a6, -(sp)
	movea.l Attempt.Session(a5), a0
	movea.l Session.RootScope(a0), a6
	movea.l Session.Registry(a0), a4
	move.l Attempt.ModuleId(a5), d0
	mulu.l #moduleRegistry.MODULE_BYTES, d0
	movea.l moduleRegistry.State.Modules+memory.Block.Pointer(a4), a4
	adda.l d0, a4
	move.l Attempt.InstalledModule(a5), moduleRegistry.Module.Binding(a4)
	movea.l moduleRegistry.Module.Image+memory.Block.Pointer(a4), a3
	move.l moduleImage.Header.SectionCount(a3), d7
	adda.l moduleImage.Header.Sections(a3), a3
	lea moduleRegistry.Module.Sections(a4), a4
next
	tst.l d7
	beq.w good
	clr.w layout.State.Current(a6)
	movea.l a3, a0
	move.l moduleImage.Section.Bytes(a3), d0
	movea.l a6, a1
	jsr scopes.bindSectionName
	bne.w bad
	movea.l a6, a0
	lea scopes.SECTION_STATE(a6), a1
	movea.l a3, a2
	move.l moduleImage.Section.Bytes(a3), d2
	jsr sectionPrepare.bindCompiledSlot
	bne.w bad
	move.l d1, (a4)+
	adda.l #moduleImage.SECTION_BYTES, a3
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4/a6
	tst.l d0
	rts
	.bend  ; mapSections
clear	.block
	movem.l d0/a1, -(sp)
	tst.l d0
	beq.w done
next
	clr.b (a1)+
	subq.l #1, d0
	bne.w next
done
	movem.l (sp)+, d0/a1
	rts
	.bend  ; clear
_release	.block
	movem.l d0/a0, -(sp)
	lea Attempt.Interface(a5), a0
	jsr moduleInterfaces.releaseAttempt
	.for field in {Attempt.Image, Attempt.Dependencies}
	lea field(a5), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	.endfor
	clr.l Attempt.Admitted(a5)
	clr.l Attempt.Published(a5)
	movem.l (sp)+, d0/a0
	rts
	.bend  ; _release
; Append one numeric compiled-module occurrence through the ordinary sink.
appendObject	.block
	movem.l d1-d3/a0-a2, -(sp)
	suba.l #frontend.FRAME_BYTES+8, sp
	movea.l sp, a1
	lea frontend.FRAME_BYTES(sp), a2
	move.l a2, frontend.Frame.Output(a1)
	move.l #moduleRecords.OBJECT_BYTES, frontend.Frame.Used(a1)
	clr.w frontend.Frame.OccurrenceCount(a1)  ; the object marker has no source declarations
	move.b #moduleRecords.OBJECT_BYTES-1, source.RecordHeader.Length(a2)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a2)
	move.l Attempt.Request+Request.Line(a5), d0
	move.w d0, source.RecordHeader.Line(a2)
	move.b #moduleRecords.OP_OBJECT, moduleRecords.Object.Opcode(a2)
	move.l Attempt.ModuleId(a5), d0
	move.w d0, moduleRecords.Object.Module(a2)
	movea.l Attempt.Session(a5), a0
	movea.l Session.RootSink(a0), a0
	move.l Attempt.Request+Request.Span+record_sink.Span.File(a5), d1
	jsr record_sink.append
	adda.l #frontend.FRAME_BYTES+8, sp
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; appendObject
