; Private implementation of modules.incremental; A6=explicit Session.

_configureModuleObjects	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -PATH_BYTES(sp), sp
	tst.l Session.Enabled(a6)
	beq.w scratch
	movea.l Session.Config+Settings.Directory(a6), a2
	bra.w configure
scratch
	movea.l a0, a4
	movea.l a1, a5
	movea.l sp, a1
	move.w #PATH_BYTES-1, d0
copyParent
	move.b (a2)+, (a1)+
	beq.w copied
	dbra d0, copyParent
	bra.w bad
copied
	lea ObjectDirectoryName, a0
	movea.l sp, a1
	bsr.w join
	bne.w bad
	movea.l a4, a0
	movea.l a5, a1
	movea.l sp, a2
configure
	jsr moduleRegistry.configure
	bne.w done
	move.l Session.Enabled(a6), Session.Shared(a6)
	bra.w done
bad
	moveq #1, d0
done
	lea PATH_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _configureModuleObjects

_storeModuleObject	.block
	movem.l d1-d7/a0-a6, -(sp)
	tst.l Session.Shared(a6)
	beq.w store
	tst.l Session.Enabled(a6)
	beq.w invalidate
	tst.l Session.Hit(a6)
	bne.w adopt
	tst.l Session.Saved(a6)
	bne.w adopt
invalidate
	; Source recording can disable reuse after the directory was configured.
	; Recompute from the admitted module ID, never a previous attempt's path.
	bsr.w _modulePaths
	bne.w done
	bsr.w _invalidateModuleCache
	bne.w done
store
	jsr moduleRegistry.store
	bra.w done
adopt
	lea Session.FileName(a6), a2
	jsr moduleRegistry.adoptStored
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _storeModuleObject

_invalidateModuleCache	.block
	movem.l d1-d7/a0-a6, -(sp)
	pea Session.MetaPath(a6)
	move.l (sp)+, d1
	.enterDos
	.dos.deleteFile
	.leaveDos
	tst.l d0
	bne.w good
	.enterDos
	.dos.ioErr
	.leaveDos
	cmpi.l #dos.OBJECT_NOT_FOUND, d0
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _invalidateModuleCache
