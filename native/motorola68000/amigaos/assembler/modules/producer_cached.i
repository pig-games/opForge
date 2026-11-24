; Cached objects carry all immutable publication inputs. Configuration owns
; the live lexical dependency order, including repeated aliases.
_restore	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Attempt.Image+memory.Block.Pointer(a5), a0
	move.l Attempt.Image+memory.Block.Used(a5), d0
	jsr moduleImage.validate
	bne.w bad
	bsr.w eligible
	bne.w bad
	movea.l Attempt.Image+memory.Block.Pointer(a5), a4
	move.l moduleImage.Header.SemanticsBytes(a4), d0
	beq.w bad
	adda.l moduleImage.Header.Semantics(a4), a4
	move.l assemblyInterface.Header.DependencyCount(a4), d7
	move.l d7, d6
	lsl.l #2, d6
	lea Attempt.Interface+moduleInterfaces.Attempt.Providers(a5), a0
	move.l d6, d0
	jsr memory.reserve
	bne.w failed
	movea.l memory.Block.Pointer(a0), a6
	movea.l a6, a2
	movea.l a4, a3
	adda.l assemblyInterface.Header.Dependencies(a4), a3
providerNext
	tst.l d7
	beq.w imports
	move.l assemblyInterface.Dependency.NameBytes(a3), d2
	movea.l a4, a1
	adda.l assemblyInterface.Dependency.Name(a3), a1
	bsr.w provider
	bne.w bad
	move.l d1, (a2)+
	adda.w #assemblyInterface.DEPENDENCY_BYTES, a3
	subq.l #1, d7
	bra.w providerNext
imports
	move.l d6, memory.Block.Used(a0)
	move.l assemblyInterface.Header.ImportCount(a4), d7
	movea.l a4, a3
	adda.l assemblyInterface.Header.Imports(a4), a3
importNext
	tst.l d7
	beq.w configured
	move.l assemblyInterface.Import.Entity(a3), d5
	move.l assemblyInterface.Import.Dependency(a3), d0
	lsl.l #2, d0
	move.l 0(a6, d0.l), d1
	move.l d5, d2
	movea.l Attempt.Session(a5), a0
	movea.l Session.Interfaces(a0), a0
	lea moduleInterfaces.Session.Private+moduleProvider.State.Reader(a0), a0
	movea.l Attempt.Session(a5), a1
	movea.l Session.Registry(a1), a1
	jsr moduleInterfaceStore.resolveEntity
	bne.w bad
	adda.w #assemblyInterface.IMPORT_BYTES, a3
	subq.l #1, d7
	bra.w importNext
configured
	moveq #0, d7
next
	cmp.l Attempt.Request+Request.RowBytes(a5), d7
	beq.w good
	movea.l Attempt.Request+Request.Rows(a5), a0
	adda.l d7, a0
	move.l Dependency.Bytes(a0), d0
	move.l d0, Attempt.DependencyBytes(a5)
	move.l Dependency.Name(a0), d1
	movea.l Attempt.Request+Request.Names(a5), a0
	adda.l d1, a0
	lea Attempt.DependencyName(a5), a1
	bsr.w copy
	bsr.w findGlobalModule
	bne.w bad
	move.l d1, d5
	bsr.w moduleId
	bne.w bad
	lea Attempt.Dependencies(a5), a0
	move.l memory.Block.Used(a0), d6
	move.l d6, d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w failed
	movea.l memory.Block.Pointer(a0), a1
	move.l d5, 0(a1, d6.l)
	addq.l #4, memory.Block.Used(a0)
	addi.l #DEPENDENCY_BYTES, d7
	bra.w next
good
	move.l #1, Attempt.Admitted(a5)
	moveq #0, d0
	bra.w done
bad
	clr.l Attempt.Interface+moduleInterfaces.Attempt.Providers+memory.Block.Used(a5)
	lea Attempt.Dependencies(a5), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	moveq #MISS, d0
	bra.w done
failed
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _restore
