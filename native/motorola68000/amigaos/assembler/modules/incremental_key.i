; Private implementation of modules.incremental; A6=explicit Session.

_buildKey	.block
	movem.l d1-d7/a0-a5, -(sp)
	clr.l Session.Key+memory.Block.Used(a6)
	bsr.w _invariantKey
	bne.w done
	movea.l Session.Current+Request.Name(a6), a0
	move.l Session.Current+Request.NameBytes(a6), d0
	bsr.w _keyField
	bne.w done
	; The owner phase changes which live configuration scope is seeded.
	move.l Session.Current+Request.Kind(a6), d0
	bsr.w _keyNumber
	bne.w done
	movea.l Session.Invariant+memory.Block.Pointer(a6), a0
	move.l Session.Invariant+memory.Block.Used(a6), d0
	bsr.w _keyField
	bne.w done
	movea.l Session.Current+Request.Scope(a6), a5
	move.l a5, d0
	beq.w bad
	lea layout.VALUE_STATE(a5), a0
	jsr preparationValues.parameterView
	bne.w done
	; Preserve the existing two length-delimited key fields: rows, then arena.
	move.l d1, d0
	mulu.w #package.PARAMETER_BYTES, d0
	movea.l a1, a0
	bsr.w _keyField
	bne.w done
	move.l d2, d0
	movea.l a2, a0
	bsr.w _keyField
	bne.w done
	; Persist the numeric section state, up to the exact-name bank. The
	; seeded maps' literal spellings follow through _configurationInputs.
	lea scopes.SECTION_STATE+sectionPrepare.State.Active(a5), a0
	move.l #sectionPrepare.NAME_ROWS-sectionPrepare.State.Active, d0
	bsr.w _keyField
	bne.w done
	bsr.w _configurationInputs
	bne.w done
	bsr.w _providerInputs
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _buildKey

_invariantKey	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Session.Package(a6), a0
	cmpa.l Session.DigestPackage(a6), a0
	bne.w build
	tst.l Session.Invariant+memory.Block.Used(a6)
	bne.w good
build
	; Borrow the key writer without losing the caller's current module prefix.
	lea Session.Key(a6), a0
	lea Session.Invariant(a6), a1
	bsr.w swapBlocks
	clr.l Session.Key+memory.Block.Used(a6)
	lea Session.WorkingPath(a6), a0
	bsr.w _keyString
	bne.w done
	lea Session.CanonicalRoot(a6), a0
	bsr.w _keyString
	bne.w done
	lea Session.Config+Settings.Mode(a6), a0
	moveq #2, d0
	bsr.w _keyAppend
	bne.w done
	lea Session.Config+Settings.WarningsAsErrors(a6), a0
	moveq #2, d0
	bsr.w _keyAppend
	bne.w done
	lea Session.Config+Settings.OutputKind(a6), a0
	moveq #2, d0
	bsr.w _keyAppend
	bne.w done
	lea Session.Config+Settings.StartSet(a6), a0
	moveq #2, d0
	bsr.w _keyAppend
	bne.w done
	lea Session.Config+Settings.Start(a6), a0
	moveq #4, d0
	bsr.w _keyAppend
	bne.w done
	movea.l Session.Config+Settings.Cpu(a6), a0
	bsr.w _keyString
	bne.w done
	; Store the resolved profile ID. Physical overrides participate through
	; the source dependency records, including selected child files.
	lea Session.Config+Settings.Syntax(a6), a0
	moveq #4, d0
	bsr.w _keyAppend
	bne.w done
	movea.l Session.Config+Settings.Dialect(a6), a0
	bsr.w _keyString
	bne.w done
	movea.l Session.Config+Settings.RootPackage(a6), a0
	bsr.w _keyString
	bne.w done
	movea.l Session.Config+Settings.ModuleRoots(a6), a5
	move.l Session.Config+Settings.ModuleCount(a6), d7
	move.l d7, d0
	bsr.w _keyNumber
	bne.w done
moduleRoot
	tst.l d7
	beq.w moduleReady
	movea.l a5, a0
	bsr.w _keyString
	bne.w done
	adda.w #PATH_BYTES, a5
	subq.l #1, d7
	bra.w moduleRoot
moduleReady
	movea.l Session.Config+Settings.IncludeRoots(a6), a5
	move.l Session.Config+Settings.IncludeCount(a6), d7
	move.l d7, d0
	bsr.w _keyNumber
	bne.w done
includeRoot
	tst.l d7
	beq.w includeReady
	movea.l a5, a0
	bsr.w _keyString
	bne.w done
	adda.w #PATH_BYTES, a5
	subq.l #1, d7
	bra.w includeRoot
includeReady
	move.l Session.Config+Settings.DefineBytes(a6), d0
	beq.w definitionsReady
	movea.l Session.Config+Settings.Defines(a6), a0
	bsr.w _keyField
	bne.w done
definitionsReady
	; An old descriptor must miss even when source and package bytes agree.
	move.l #moduleImage.FRAGMENT_LAYOUT, d0
	bsr.w _keyNumber
	bne.w done
	lea Session.ToolInfo(a6), a0
	moveq #8, d0
	bsr.w _keyAppend
	bne.w done
	movea.l Session.Package(a6), a0
	move.l package.Header.Bytes(a0), d0
	bsr.w _digest
	move.l d1, Session.PackageDigest(a6)
	move.l d2, Session.PackageDigest+4(a6)
	lea Session.PackageDigest(a6), a0
	moveq #8, d0
	bsr.w _keyAppend
	bne.w done
	move.l Session.Package(a6), Session.DigestPackage(a6)
	bra.w done
good
	moveq #0, d0
	bra.w restore
done
	move.l d0, d7
	lea Session.Key(a6), a0
	lea Session.Invariant(a6), a1
	bsr.w swapBlocks
	tst.l d7
	beq.w good
	clr.l Session.Invariant+memory.Block.Used(a6)
	move.l d7, d0
restore
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _invariantKey

_keyString	.block
	movem.l d1/a0-a1, -(sp)
	moveq #0, d0
	move.l a0, d1
	beq.w append
	movea.l a0, a1
scan
	cmpi.l #PATH_BYTES, d0
	bhs.w bad
	addq.l #1, d0
	tst.b (a1)+
	bne.w scan
append
	bsr.w _keyField
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; _keyString

_keyNumber	.block
	move.l a0, -(sp)
	move.l d0, -(sp)
	movea.l sp, a0
	moveq #4, d0
	bsr.w _keyAppend
	addq.l #4, sp
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; _keyNumber

_keyField	.block
	move.l d1, -(sp)
	move.l d0, d1
	bsr.w _keyNumber
	bne.w done
	move.l d1, d0
	bsr.w _keyAppend
done
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; _keyField

_keyAppend	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a2
	move.l d0, d2
	beq.w good
	move.l a2, d0
	beq.w bad
	move.l Session.Key+memory.Block.Used(a6), d3
	move.l d3, d0
	add.l d2, d0
	bcs.w bad
	lea Session.Key(a6), a0
	jsr memory.reserve
	bne.w done
	movea.l Session.Key+memory.Block.Pointer(a6), a1
	adda.l d3, a1
copy
	move.b (a2)+, (a1)+
	subq.l #1, d2
	bne.w copy
	; Reserve returns status, so derive the committed extent from the end pointer.
	suba.l Session.Key+memory.Block.Pointer(a6), a1
	move.l a1, Session.Key+memory.Block.Used(a6)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; _keyAppend

	.include "incremental_inputs.i"
