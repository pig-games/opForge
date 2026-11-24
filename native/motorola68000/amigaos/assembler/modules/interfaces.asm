; Stored dependency values/templates and private fragment import recipes.
; @opforge-owner: opforge.assembler.modules.interfaces
	.module opforge.assembler.modules.interfaces
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.modules.provider as moduleProvider
	.use opforge.assembler.modules.registry as moduleRegistry
	.use opforge.assembler.modules.interface_store as moduleInterfaceStore
	.use opforge.assembler.modules.object_store as moduleObjectStore
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.assembler.modules.semantic_exports as moduleInterface
	.use opforge.assembler.modules.templates as moduleTemplates
	.use opforge.assembler.modules.template_names as templateNames
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.values.values as values
	.pub
Session	.struct
Registry	.long ?  ; borrowed; outlives consumers and object dependency names
Root	.res moduleProvider.STATE_BYTES
Private	.res moduleProvider.STATE_BYTES
	.endstruct
SESSION_BYTES = Session.Private+moduleProvider.STATE_BYTES
Attempt	.struct
Session	.long ?  ; borrowed owning session
Dependencies	.res memory.Block.Used+4
Providers	.res memory.Block.Used+4  ; registry IDs in object-local dependency order
Imports	.res memory.Block.Used+4
	.endstruct
ATTEMPT_BYTES = Attempt.Imports+memory.Block.Used+4
	.section code, kind=code
; A0=Session; D1=lexical ID -> stored ID.
; D0/CCR=status; other registers preserved except documented outputs.
moduleId	.block
	movem.l a4-a5, -(sp)
	movea.l a0, a5
	bsr.w _moduleId
	movem.l (sp)+, a4-a5
	tst.l d0
	rts
	.bend  ; moduleId

; A0=Attempt; D1=provider -> dependency ordinal.
; D0/CCR=status; other registers preserved except documented outputs.
dependency	.block
	movem.l a4-a5, -(sp)
	movea.l a0, a4
	movea.l Attempt.Session(a4), a5
	bsr.w _dependency
	movem.l (sp)+, a4-a5
	tst.l d0
	rts
	.bend  ; dependency

; A0=Attempt; D1=consumer,D2=facet -> A1=borrowed row; copy before mutation.
; D0/CCR=status; other registers preserved except documented outputs.
binding	.block
	movem.l a4-a5, -(sp)
	movea.l a0, a4
	movea.l Attempt.Session(a4), a5
	bsr.w _binding
	movem.l (sp)+, a4-a5
	tst.l d0
	rts
	.bend  ; binding

; A1=Attempt; normalize demanded foreign closure identities.
; D0/CCR=status; other registers preserved except documented outputs.
closeTemplates	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a4
	movea.l Attempt.Session(a4), a5
	movea.l memory.Block.Pointer(a0), a6
	move.l moduleTemplates.CaptureState.Bindings+memory.Block.Used(a6), d7
	moveq #templateNames.ROW_BYTES, d1
	divu.l d1, d7
	movea.l moduleTemplates.CaptureState.Bindings+memory.Block.Pointer(a6), a6
next
	tst.l d7
	beq.w good
	move.l templateNames.Row.Facets(a6), d0
	andi.l #templateNames.VALUE_FACET, d0
	beq.w template
	move.l templateNames.Row.ValueEntity(a6), d1
	moveq #moduleProvider.VALUE, d2
	bsr.w _binding
	bne.w template
	move.l moduleProvider.Binding.Entity(a1), d6
	move.l moduleProvider.Binding.Provider(a1), d1
	bsr.w _dependency
	bne.w bad
	addq.l #1, d1
	move.l d1, templateNames.Row.ValueDependency(a6)
	move.l d6, templateNames.Row.ValueEntity(a6)
template
	move.l templateNames.Row.Facets(a6), d0
	andi.l #templateNames.TEMPLATE_FACET, d0
	beq.w advance
	move.l templateNames.Row.TemplateEntity(a6), d1
	moveq #moduleProvider.TEMPLATE, d2
	bsr.w _binding
	bne.w advance
	move.l moduleProvider.Binding.Entity(a1), d6
	move.l moduleProvider.Binding.Provider(a1), d1
	bsr.w _dependency
	bne.w bad
	addq.l #1, d1
	move.l d1, templateNames.Row.TemplateDependency(a6)
	move.l d6, templateNames.Row.TemplateEntity(a6)
advance
	adda.w #templateNames.ROW_BYTES, a6
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; closeTemplates

; A0=prepared semantic Frame,A1=Attempt; close imported nominal identities
; before the final interface is serialized.
; D0/CCR=status; other registers preserved except documented outputs.
closeRows	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a4
	movea.l Attempt.Session(a4), a5
	move.l moduleInterface.Frame.ExportCount(a0), d7
	movea.l moduleInterface.Frame.Exports(a0), a6
next
	tst.l d7
	beq.w good
	cmpi.l #values.STRUCT_TYPE, moduleInterface.Export.Kind(a6)
	bne.w advance
	move.l moduleInterface.Export.Id(a6), d1
	moveq #moduleProvider.VALUE, d2
	bsr.w _binding
	bne.w advance
	move.l moduleProvider.Binding.Entity(a1), d6
	move.l moduleProvider.Binding.Provider(a1), d1
	bsr.w _dependency
	bne.w bad
	move.l #moduleInterface.FORWARDED_ENTITY, moduleInterface.Export.Kind(a6)
	move.l d1, moduleInterface.Export.Low(a6)
	move.l d6, moduleInterface.Export.High(a6)
	clr.l moduleInterface.Export.Provenance(a6)
advance
	adda.w #moduleInterface.EXPORT_BYTES, a6
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; closeRows

; A1=Attempt; detach private lexical borrows before frontend destruction.
; Other registers preserved; D0/CCR=0.
seal	.block
	movem.l a0/a5, -(sp)
	movea.l Attempt.Session(a1), a5
	lea Session.Private(a5), a0
	jsr moduleProvider.seal
	movem.l (sp)+, a0/a5
	moveq #0, d0
	rts
	.bend  ; seal

; A0=Attempt; D1=module ID; publish exactly matched import identities.
; D0/CCR=status; other registers preserved except documented outputs.

; A0=scope,A1=name,D0=bytes -> D0/CCR=status,D1=lexical module identity.
declareModule	.block
	movem.l d2/a0-a2, -(sp)
	movea.l a0, a2
	jsr scopes.beginFileDerived
	bne.w done
	move.l d1, d2
	movea.l a2, a0
	jsr scopes.endFileDerived
	bne.w done
	movea.l a2, a0
	moveq #0, d0
	jsr scopes.endFile
	move.l d2, d1
done
	movem.l (sp)+, d2/a0-a2
	tst.l d0
	rts
	.bend  ; declareModule

; A0=zero Session,A1=root frontend,A2=borrowed registry. Idempotent.
; D0/CCR=status; others preserved. Session owns both providers and publication.
beginRoot	.block
	movem.l a0/a5, -(sp)
	movea.l a0, a5
	tst.l Session.Registry(a5)
	bne.w good
	lea Session.Root(a5), a0
	jsr moduleProvider.begin
	bne.w done
	move.l a2, Session.Registry(a5)
	move.l #rootAddress, Session.Root+moduleProvider.State.Address(a5)
	move.l a5, Session.Root+moduleProvider.State.AddressContext(a5)
good
	moveq #0, d0
done
	movem.l (sp)+, a0/a5
	tst.l d0
	rts
	.bend  ; beginRoot

; A0=zero Attempt,A1=private frontend,A2=live Session.
; D0/CCR=status; others preserved. A Session has one active Attempt at a time.
beginAttempt	.block
	movem.l a0-a2/a4-a5, -(sp)
	movea.l a0, a4
	movea.l a2, a5
	move.l a5, Attempt.Session(a4)
	movea.l Session.Registry(a5), a2
	lea Session.Private(a5), a0
	jsr moduleProvider.begin
	bne.w done
	move.l #privateAddress, Session.Private+moduleProvider.State.Address(a5)
	move.l a4, Session.Private+moduleProvider.State.AddressContext(a5)
	tst.l Session.Root+moduleProvider.State.Reader+moduleInterfaceStore.State.Window+memory.Block.Pointer(a5)
	beq.w done
	bsr.w _swapCache
done
	movem.l (sp)+, a0-a2/a4-a5
	tst.l d0
	rts
	.bend  ; beginAttempt

	.priv
_moduleId	.block
	movem.l d2/a0, -(sp)
	move.l Session.Root+moduleProvider.State.Modules+memory.Block.Used(a5), d2
	movea.l Session.Root+moduleProvider.State.Modules+memory.Block.Pointer(a5), a0
next
	tst.l d2
	beq.w bad
	cmp.l moduleProvider.Module.Local(a0), d1
	beq.w found
	adda.w #moduleProvider.MODULE_BYTES, a0
	subi.l #moduleProvider.MODULE_BYTES, d2
	bra.w next
found
	move.l moduleProvider.Module.Stored(a0), d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a0
	tst.l d0
	rts
	.bend  ; _moduleId

_dependency	.block
	movem.l d2-d6/a0-a2, -(sp)
	move.l d1, d6
	move.l Attempt.Providers+memory.Block.Used(a4), d5
	movea.l Attempt.Providers+memory.Block.Pointer(a4), a1
	moveq #0, d4
find
	cmp.l d5, d4
	bhs.w append
	cmp.l 0(a1, d4.l), d6
	beq.w found
	addq.l #4, d4
	bra.w find
append
	move.l d6, d0
	mulu.l #moduleRegistry.MODULE_BYTES, d0
	move.l d0, d2
	addi.l #moduleRegistry.MODULE_BYTES, d0
	movea.l Session.Registry(a5), a0
	cmp.l moduleRegistry.State.Modules+memory.Block.Used(a0), d0
	bhi.w bad
	movea.l moduleRegistry.State.Modules+memory.Block.Pointer(a0), a2
	adda.l d2, a2
	lea moduleRegistry.Module.FileName(a2), a2
	moveq #0, d3
name
	cmpi.l #moduleObjectStore.NAME_BYTES, d3
	bhs.w bad
	tst.b 0(a2, d3.l)
	beq.w nameReady
	addq.l #1, d3
	bra.w name
nameReady
	tst.l d3
	beq.w bad
	lea Attempt.Dependencies(a4), a0
	move.l memory.Block.Used(a0), d0
	addi.l #assemblyInterface.DEPENDENCY_BYTES, d0
	jsr memory.reserve
	bne.w bad
	lea Attempt.Providers(a4), a0
	move.l d5, d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.l d6, 0(a1, d5.l)
	addq.l #4, memory.Block.Used(a0)
	lea Attempt.Dependencies(a4), a0
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l a2, assemblyInterface.Dependency.Name(a1)
	move.l d3, assemblyInterface.Dependency.NameBytes(a1)
	addi.l #assemblyInterface.DEPENDENCY_BYTES, memory.Block.Used(a0)
found
	move.l d4, d1
	lsr.l #2, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d6/a0-a2
	tst.l d0
	rts
	.bend  ; _dependency

_binding	.block
	movem.l d3/a0, -(sp)
	move.l Session.Private+moduleProvider.State.Bindings+memory.Block.Used(a5), d3
	movea.l Session.Private+moduleProvider.State.Bindings+memory.Block.Pointer(a5), a1
next
	tst.l d3
	beq.w bad
	cmp.l moduleProvider.Binding.Consumer(a1), d1
	bne.w advance
	cmp.l moduleProvider.Binding.Kind(a1), d2
	beq.w found
advance
	adda.w #moduleProvider.BINDING_BYTES, a1
	subi.l #moduleProvider.BINDING_BYTES, d3
	bra.w next
found
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3/a0
	tst.l d0
	rts
	.bend  ; _binding

_swapCache	.block
	movem.l a0-a1, -(sp)
	lea Session.Root+moduleProvider.State.Reader+moduleInterfaceStore.State.Window(a5), a0
	lea Session.Private+moduleProvider.State.Reader+moduleInterfaceStore.State.Window(a5), a1
	bsr.w swapBlocks
	clr.l memory.Block.Used(a0)
	clr.l memory.Block.Used(a1)
	moveq #0, d0
	movem.l (sp)+, a0-a1
	rts
	.bend  ; _swapCache

; A0=Session,D0=provider,D1=entity,D2=consumer,D3=fragment,D4=offset.
; D0/CCR=status,D5=0; only actual root demand installs an address binding.
rootAddress	.block
	movem.l d1-d4/a0-a1/a5, -(sp)
	movea.l a0, a5
	move.l d0, d1
	move.l d2, -(sp)
	move.l d3, d2
	move.l d4, d3
	move.l (sp)+, d4
	movea.l Session.Registry(a5), a0
	jsr moduleRegistry.bindAddress
	bne.w done
	moveq #0, d5
done
	movem.l (sp)+, d1-d4/a0-a1/a5
	tst.l d0
	rts
	.bend  ; rootAddress

; A0=Attempt,D0=provider,D1=entity,D2=consumer; fragment/offset are recipes
; in the immutable interface, never private block spans. D0/CCR=status,D5=0.
privateAddress	.block
	moveq #0, d5
	moveq #0, d0
	rts
	.bend  ; privateAddress

; Swap complete allocation ownership; cache contents are invalidated by caller.
swapBlocks	.block
	movem.l d0-d2/a0-a1, -(sp)
	moveq #(memory.Block.Used+4)/4-1, d2
next
	move.l (a0), d0
	move.l (a1), d1
	move.l d1, (a0)+
	move.l d0, (a1)+
	dbra d2, next
	movem.l (sp)+, d0-d2/a0-a1
	rts
	.bend  ; swapBlocks

	.pub
; A0=Attempt; release private consumer before its frontend/registry owners.
; Releases owned blocks and clears borrows. D0/CCR=0; others preserved.
releaseAttempt	.block
	movem.l a0/a4-a5, -(sp)
	movea.l a0, a4
	movea.l Attempt.Session(a4), a5
	cmpa.w #0, a5
	beq.w blocks
	lea Session.Private(a5), a0
	jsr moduleProvider.release
blocks
	.for field in {Attempt.Dependencies, Attempt.Providers, Attempt.Imports}
	lea field(a4), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	.endfor
	clr.l Attempt.Session(a4)
	moveq #0, d0
	movem.l (sp)+, a0/a4-a5
	rts
	.bend  ; releaseAttempt

; A0=Session; all attempts must have retired first. D0/CCR=0; others preserved.
releaseSession	.block
	movem.l a0/a5, -(sp)
	movea.l a0, a5
	lea Session.Private(a5), a0
	jsr moduleProvider.release
	lea Session.Root(a5), a0
	jsr moduleProvider.release
	clr.l Session.Registry(a5)
	moveq #0, d0
	movem.l (sp)+, a0/a5
	rts
	.bend  ; releaseSession
; A0=Session,D1=local module,D2=stored module. D0/CCR=status; others preserved.
addRoot	.block
	move.l a0, -(sp)
	lea Session.Root(a0), a0
	jsr moduleProvider.add
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; addRoot

; A0=Attempt,D1=local module,D2=stored module. D0/CCR=status; others preserved.
addPrivate	.block
	move.l a0, -(sp)
	movea.l Attempt.Session(a0), a0
	lea Session.Private(a0), a0
	jsr moduleProvider.add
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; addPrivate

; A0=Session,A1=assembly. D0/CCR=status; others preserved.
seedRoot	.block
	move.l a0, -(sp)
	lea Session.Root(a0), a0
	jsr moduleProvider.seed
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; seedRoot

; A0=Session,no additional inputs. D0/CCR=status; others preserved.
sealRoot	.block
	move.l a0, -(sp)
	lea Session.Root(a0), a0
	jsr moduleProvider.seal
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; sealRoot

; Private seed A0=assembly,A1=Attempt. D0/CCR=status; others preserved.
seedPrivate	.block
	movem.l a0-a1, -(sp)
	movea.l Attempt.Session(a1), a1
	exg a0, a1
	lea Session.Private(a0), a0
	jsr moduleProvider.seed
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; seedPrivate

; Compiler resolver A0=Attempt,D1=consumer,D3=addend.
; D0/CCR=status,D1=bit31|import ordinal,D2=addend; others preserved.
external	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l Attempt.Session(a4), a5
	tst.l d3
	bmi.w bad
	move.l d3, d7
	moveq #moduleProvider.VALUE, d2
	bsr.w _binding
	bne.w bad
	move.l moduleProvider.Binding.Provider(a1), d6
	move.l moduleProvider.Binding.Entity(a1), d5
	; Address certification belongs to the immutable export, never the
	; presence of an arbitrary scalar binding in the private consumer.
	lea Session.Private+moduleProvider.State.Reader(a5), a0
	movea.l Session.Registry(a5), a1
	move.l d6, d1
	jsr moduleInterfaceStore.select
	bne.w bad
	move.l d5, d1
	jsr moduleInterfaceStore.valueRow
	bne.w bad
	cmpi.l #moduleInterface.FRAGMENT_ADDRESS, moduleInterface.Export.Kind(a1)
	bne.w bad
	move.l d6, d1
	bsr.w _dependency
	bne.w bad
	move.l d1, d6
	moveq #0, d4
	move.l Attempt.Imports+memory.Block.Used(a4), d3
	movea.l Attempt.Imports+memory.Block.Pointer(a4), a1
next
	cmp.l d3, d4
	bhs.w append
	cmp.l assemblyInterface.Import.Dependency(a1), d6
	bne.w advance
	cmp.l assemblyInterface.Import.Entity(a1), d5
	beq.w found
advance
	adda.w #assemblyInterface.IMPORT_BYTES, a1
	addi.l #assemblyInterface.IMPORT_BYTES, d4
	bra.w next
append
	lea Attempt.Imports(a4), a0
	move.l d4, d0
	addi.l #assemblyInterface.IMPORT_BYTES, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d4, a1
	move.l d6, assemblyInterface.Import.Dependency(a1)
	move.l d5, assemblyInterface.Import.Entity(a1)
	addi.l #assemblyInterface.IMPORT_BYTES, memory.Block.Used(a0)
found
	move.l d4, d1
	lsr.l #3, d1
	ori.l #$80000000, d1
	move.l d7, d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; external

; A0=zero/released Attempt,A1=Session. Attach before cache restore or compilation.
; D0/CCR=0; others preserved. Call releaseAttempt before preparing it again.
prepareAttempt	.block
	move.l a1, Attempt.Session(a0)
	moveq #0, d0
	rts
	.bend  ; prepareAttempt

	.endsection
	.endmodule
