; Independent producer attempts, hydration and real compile ABI/error return.
; @opforge-owner: opforge.tests.assembler.producer_probe
	.module opforge.tests.assembler.producer_probe
	.cpu 68020
	.use opforge.assembler.modules.producer as producer
	.use opforge.assembler.modules.interfaces as interfaces
	.use opforge.assembler.modules.compiler as compiler
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.modules.image as image
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.platform.memory as memory
	.use opforge.platform.library_vectors as vectors
	.use opforge.tests.support.result_io as resultIo
EXEC_BASE = 4
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l EXEC_BASE.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w bad
	move.l #Interface, Session+producer.Session.Interfaces
	move.l #4, Request+producer.Request.NameBytes
	move.l #$74657374, Request+producer.Request.Name
	lea First, a0
	lea Session, a1
	lea Request, a2
	; Every request uses bounded Dependency rows, including an empty dependency set.
	move.l #1, Request+producer.Request.RowBytes
	jsr producer.begin
	cmpi.l #producer.INVALID, d0
	bne.w bad
	move.l #producer.DEPENDENCY_BYTES, Request+producer.Request.RowBytes
	move.l #$fffffffc, Request+producer.Request.Rows
	jsr producer.begin
	cmpi.l #producer.INVALID, d0
	bne.w bad
	clr.l Request+producer.Request.RowBytes
	clr.l Request+producer.Request.Rows
	jsr producer.begin
	bne.w bad
	; Begin copies the bounded request; later caller scratch edits cannot alias it.
	clr.l Request+producer.Request.Name
	cmpi.l #$74657374, First+producer.Attempt.Request+producer.Request.Name
	bne.w bad
	move.l #$74657374, Request+producer.Request.Name
	lea Second, a0
	jsr producer.begin
	bne.w bad
	; Each attempt owns its cached image independently.
	lea Second+producer.Attempt.Image, a0
	moveq #4, d0
	jsr memory.reserveExact
	bne.w bad
	move.l #4, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	move.l #$12345678, (a1)
	; A missing image is a cache miss without admission.
	lea First, a0
	jsr producer.hydrate
	cmpi.l #producer.MISS, d0
	bne.w bad
	tst.l First+producer.Attempt.Admitted
	bne.w bad
	; Construct a genuine empty OFMI with its single flat interface. Cached admission
	; rebuilds only First's live configured dependency handles.
	lea First+producer.Attempt.Image, a0
	move.l #FixtureEnd-Fixture, d0
	jsr memory.reserveExact
	bne.w bad
	move.l #FixtureEnd-Fixture, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
copyFixture
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyFixture
	lea First, a0
	jsr producer.hydrate
	bne.w bad
	cmpi.l #1, First+producer.Attempt.Admitted
	bne.w bad
	tst.l First+producer.Attempt.Dependencies+memory.Block.Pointer
	bne.w bad
	tst.l Second+producer.Attempt.Admitted
	bne.w bad
	; Releasing one attempt cannot alter the unrelated image owner.
	lea First, a0
	moveq #1, d0
	tst.l d0
	move.w ccr, -(sp)
	jsr producer.release
	move.w ccr, -(sp)
	move.w (sp)+, d5
	move.w (sp)+, d4
	cmp.w d4, d5
	bne.w bad
	tst.l First+producer.Attempt.Image+memory.Block.Pointer
	bne.w bad
	tst.l Second+producer.Attempt.Image+memory.Block.Pointer
	beq.w bad
	movea.l Second+producer.Attempt.Image+memory.Block.Pointer, a0
	cmpi.l #$12345678, (a0)
	bne.w bad
	; Reattach the released attempt before exercising a fresh compile failure.
	lea First, a0
	lea Session, a1
	lea Request, a2
	jsr producer.begin
	bne.w bad
	; Invoke the real compiler with an occupied destination. It must return
	; its own INVALID status before package access; absent root scratch makes reactivation
	; fatal. This crosses compile's complete register/stack return boundary.
	move.l #InvalidFront, Session+producer.Session.RootFront
	move.l #1, First+producer.Attempt.Image+memory.Block.Used
	move.l #Fixture, First+producer.Attempt.Frontend
	move.l #Fixture, First+producer.Attempt.InventoryRecords
	move.l #Fixture, First+producer.Attempt.Replay+replay.State.Front
	move.l #Fixture, First+producer.Attempt.Replay+replay.State.Sink
	move.l sp, CompileSp
	move.l #$23456789, d2
	move.l #$3456789a, d3
	move.l #$456789ab, d4
	move.l #$56789abc, d5
	move.l #$6789abcd, d6
	move.l #$789abcde, d7
	lea First, a0
	lea Fixture, a1
	lea Second, a2
	lea Request, a3
	lea Interface, a4
	lea Session, a5
	lea InvalidFront, a6
	moveq #77, d1
	jsr producer.compile
	cmpi.l #producer.ACTIVATION_INVALID, d0
	bne.w bad
	clr.l First+producer.Attempt.Image+memory.Block.Used
	cmpi.l #compiler.INVALID, d1
	bne.w bad
	cmpa.l CompileSp, sp
	bne.w bad
	cmpi.l #$23456789, d2
	bne.w bad
	cmpi.l #$3456789a, d3
	bne.w bad
	cmpi.l #$456789ab, d4
	bne.w bad
	cmpi.l #$56789abc, d5
	bne.w bad
	cmpi.l #$6789abcd, d6
	bne.w bad
	cmpi.l #$789abcde, d7
	bne.w bad
	cmpa.l #First, a0
	bne.w bad
	cmpa.l #Fixture, a1
	bne.w bad
	cmpa.l #Second, a2
	bne.w bad
	cmpa.l #Request, a3
	bne.w bad
	cmpa.l #Interface, a4
	bne.w bad
	cmpa.l #Session, a5
	bne.w bad
	cmpa.l #InvalidFront, a6
	bne.w bad
	tst.l First+producer.Attempt.Frontend
	bne.w bad
	tst.l First+producer.Attempt.InventoryRecords
	bne.w bad
	tst.l First+producer.Attempt.Replay+replay.State.Front
	bne.w bad
	tst.l First+producer.Attempt.Replay+replay.State.Sink
	bne.w bad
	tst.l First+producer.Attempt.Admitted
	bne.w bad
	tst.l Second+producer.Attempt.Image+memory.Block.Pointer
	beq.w bad
	moveq #0, d0
	bra.w cleanup
bad
	moveq #20, d0
cleanup
	move.l d0, Result+4
	lea First, a0
	jsr producer.release
	jsr producer.release
	lea Second, a0
	jsr producer.release
	move.l DosBase, d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l Result+4, d0
	rts
	.bend  ; entry
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "output.bin", 0
	.align 4
Result	.long $50524431, 0
	.align 8
Fixture
	.long image.MAGIC, FixtureEnd-Fixture, 0, image.HEADER_BYTES
	.long 0, image.HEADER_BYTES, image.HEADER_BYTES
	.long FixtureInterface-Fixture, FixtureEnd-FixtureInterface
	.long image.HEADER_BYTES, 0, 0
FixtureInterface
	.long assemblyInterface.MAGIC, FixtureEnd-FixtureInterface
	.long 0, assemblyInterface.HEADER_BYTES, 0, assemblyInterface.HEADER_BYTES
	.long 0, assemblyInterface.HEADER_BYTES, 0, assemblyInterface.HEADER_BYTES
	.long 0, 0, assemblyInterface.HEADER_BYTES, 0, assemblyInterface.HEADER_BYTES
	.long 0, assemblyInterface.HEADER_BYTES
	.long assemblyInterface.HEADER_BYTES, 0, FixtureEnd-FixtureInterface, 0
	.long FixtureEnd-FixtureInterface, 0
	.long 0  ; align empty value/data arenas after the 92-byte directory
FixtureEnd
	.endsection
	.section bss, kind=bss
	.align 4
First	.res byte, producer.ATTEMPT_BYTES
Second	.res byte, producer.ATTEMPT_BYTES
Session	.res byte, producer.SESSION_BYTES
Request	.res byte, producer.REQUEST_BYTES
Interface	.res byte, interfaces.SESSION_BYTES
InvalidFront	.res byte, frontend.FRAME_BYTES
CompileSp	.res long, 1
DosBase	.res long, 1
	.endsection
	.output "producer-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
