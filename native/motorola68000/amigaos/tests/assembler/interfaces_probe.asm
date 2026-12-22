; Stored interface module bindings and owned-attempt cleanup probe.
; @opforge-owner: opforge.tests.assembler.interfaces_probe
	.module opforge.tests.assembler.interfaces_probe
	.cpu 68020
	.use opforge.assembler.modules.interfaces as interfaces
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.modules.assembly_interface as interface
	.use opforge.assembler.modules.image as image
	.use opforge.assembler.modules.interface_store as reader
	.use opforge.assembler.modules.registry as registry
	.use opforge.assembler.values.values as values
	.use opforge.platform.memory as memory
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.tests.support.result_io as resultIo
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l exec.BASE_ADDRESS.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr exec.OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w bad
	jsr retainedBlock
	bne.w cleanup
	lea Attempt, a0
	lea Session, a1
	jsr interfaces.prepareAttempt
	; Root handles index the consumer's lexical entries, starting at one.
	lea Scratch+frontend.SCOPE_STATE, a0
	moveq #1, d0
	moveq #0, d1
	jsr scopes.begin
	bne.w bad
	move.l #Scratch, Front+frontend.Frame.Scratch
	lea Session, a0
	lea Front, a1
	lea Registry, a2
	jsr interfaces.beginRoot
	bne.w bad
	lea Scratch+frontend.SCOPE_STATE, a0
	lea ObjectName, a1
	moveq #5, d0
	jsr interfaces.declareModule
	bne.w bad
	lea ConsumerName, a1
	moveq #8, d0
	jsr interfaces.declareModule
	bne.w bad
	cmpi.l #2, d1
	bne.w bad
	; Root bindings retain exact local-to-stored identities. Repeating the same
	; mapping is harmless; a conflicting stored identity must preserve it.
	lea Session, a0
	moveq #2, d1
	moveq #17, d2
	jsr interfaces.addRoot
	bne.w bad
	jsr interfaces.addRoot
	bne.w bad
	moveq #18, d2
	jsr interfaces.addRoot
	beq.w bad
	moveq #2, d1
	jsr interfaces.moduleId
	bne.w bad
	cmpi.l #17, d1
	bne.w bad
	moveq #3, d1
	jsr interfaces.moduleId
	beq.w bad
	; All three actual attempt-owned vectors must retire independently.
	.for field in {interfaces.Attempt.Dependencies, interfaces.Attempt.Providers, interfaces.Attempt.Imports}
	lea Attempt+field, a0
	moveq #4, d0
	jsr memory.reserveExact
	bne.w bad
	move.l #4, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	move.l #$12345678, (a1)
	.endfor
	moveq #0, d0
	bra.w cleanup
bad
	moveq #20, d0
cleanup
	move.l d0, Result+4
	lea Attempt, a0
	jsr interfaces.releaseAttempt
	jsr interfaces.releaseAttempt
	lea Session, a0
	jsr interfaces.releaseSession
	lea Scratch+frontend.SCOPE_STATE, a0
	jsr scopes.release
	; Every Attempt pointer/length is cleared; no provider owns a reader twice.
	lea Attempt, a0
	moveq #interfaces.ATTEMPT_BYTES/4-1, d1
checkReleased
	tst.l (a0)+
	bne.w leaked
	dbra d1, checkReleased
	bra.w write
leaked
	move.l #21, Result+4
write
	move.l DosBase, d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	movea.l DosBase, a1
	.exec.closeLibrary
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l Result+4, d0
	rts
	.bend  ; entry
	.endsection
	.section code, kind=code
; Publish a real validated object, release its full image and borrow its OFMA.
retainedBlock	.block
	lea Registry, a0
	movea.l DosBase, a1
	lea ObjectDirectory, a2
	jsr registry.configure
	bne.w bad
	move.l #InterfaceBuild, Build+image.Frame.Semantics
	move.l #EmptyValues, InterfaceBuild+interface.Frame.Owner
	lea ObjectName, a2
	moveq #5, d2
	bsr.w addObject
	bne.w bad
	jsr registry.store
	bne.w bad
	jsr registry.pending
	cmpi.l #registry.INVALID, d0
	bne.w bad
	jsr registry.retainedInterface
	bne.w bad
	movea.l a1, a3
	move.l a3, d0
	beq.w bad
	movea.l a0, a1
	lea Reader, a0
	jsr reader.select
	bne.w bad
	tst.l reader.State.Window+memory.Block.Pointer(a0)
	bne.w bad
	moveq #0, d2
	moveq #interface.HEADER_BYTES, d3
	jsr reader.read
	bne.w bad
	cmpa.l a3, a1
	bne.w bad
	cmpi.l #interface.MAGIC, interface.Header.Magic(a1)
	bne.w bad
	bsr.w preparedProviders
	move.l d0, d7
	bra.w cleanup
bad
	moveq #22, d7
cleanup
	lea Reader, a0
	jsr reader.release
	lea Registry, a0
	jsr registry.release
	or.l d0, d7
	lea Owner, a0
	jsr memory.release
	move.l d7, d0
	rts
	.bend  ; retainedBlock

; Build a second object whose dependency zero refers to real provider ID zero.
; The registry owns the numeric map even after its producer and image retire.
preparedProviders	.block
	movea.l Registry+registry.State.Modules+memory.Block.Pointer, a0
	lea registry.Module.FileName(a0), a0
	lea Dependency, a1
	move.l a0, interface.Dependency.Name(a1)
	moveq #0, d0
length
	tst.b (a0)+
	beq.w named
	addq.l #1, d0
	bra.w length
named
	move.l d0, interface.Dependency.NameBytes(a1)
	move.l a1, InterfaceBuild+interface.Frame.Dependencies
	move.l #1, InterfaceBuild+interface.Frame.DependencyCount
	lea ConsumerName, a2
	moveq #8, d2
	bsr.w addObject
	bne.w bad
	lea Providers, a1
	jsr registry.installProviders
	beq.w bad
	clr.l ProviderId
	jsr registry.installProviders
	bne.w bad
	move.l #-1, ProviderId
	jsr registry.store
	bne.w bad
	movea.l a0, a1
	lea Reader, a0
	jsr reader.select
	bne.w bad
	moveq #1, d1
	jsr reader.dependencyProvider
	beq.w bad
	moveq #0, d1
	jsr reader.dependencyProvider
	bne.w bad
	tst.l d1
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #23, d0
	rts
	.bend  ; preparedProviders

; A2=name,D2=length; A0=registry,D1=module ID on success.
addObject	.block
	lea Build, a0
	clr.l image.Frame.Output(a0)
	jsr image.build
	bne.w done
	move.l image.Frame.Used(a0), d0
	lea Owner, a0
	jsr memory.reserveExact
	bne.w done
	move.l Build+image.Frame.Used, memory.Block.Used(a0)
	move.l memory.Block.Pointer(a0), Build+image.Frame.Output
	move.l memory.Block.Capacity(a0), Build+image.Frame.Capacity
	lea Build, a0
	jsr image.build
	bne.w done
	lea Registry, a0
	lea Owner, a1
	jsr registry.add
done
	rts
	.bend  ; addObject
	.endsection
	.section data, kind=data
DosName
	.dos.libraryName
OutputName	.byte "output.bin", 0
ObjectDirectory	.byte "Work:interface-proof", 0
ObjectName	.byte "probe"
ConsumerName	.byte "consumer"
	.align 4
Providers	.long ProviderId, 4, 4
ProviderId	.long -1
Result	.long $49465231, 0  ; IFR1 plus checked status
	.endsection
	.section bss, kind=bss
	.align 4
Attempt	.res byte, interfaces.ATTEMPT_BYTES
Session	.res byte, interfaces.SESSION_BYTES
Front	.res byte, frontend.FRAME_BYTES
Scratch	.res byte, frontend.SCRATCH_BYTES
DosBase	.res long, 1
Build	.res byte, image.FRAME_BYTES
InterfaceBuild	.res byte, interface.FRAME_BYTES
Dependency	.res byte, interface.DEPENDENCY_BYTES
EmptyValues	.res byte, values.OWNER_BYTES
Owner	.res byte, memory.Block.Used+4
Registry	.res byte, registry.STATE_BYTES
Reader	.res byte, reader.STATE_BYTES
	.endsection
	.output "interfaces-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
