; Selected graph recipes keep unbound records and the provider in the retained
; parameter scope, when present. Configuration rebinds them on retry.
; @opforge-owner: opforge.assembler.source.program
	.pub
NEW_USE = 2
UseRecipe	.struct
Seen	.long ?
Owner	.res records.NAME_BYTES
Path	.res PATH_BYTES
SiblingBytes	.long ?
Sibling	.res records.NAME_BYTES
File	.long ?  ; assigned anew from the current graph's origin range
Parameters	.long ?  ; provider binding in Request.ParameterScope or zero
Record	.byte ?
	.endstruct
	.priv
USE_RECIPE_BYTES = UseRecipe.Record

	.pub
; A0=recipe Block,D0=zero resets, nonzero verifies selected occurrences.
; D0/CCR=status; other registers preserved.
checkAcquiredUses	.block
	movem.l d1-d2/a0-a1, -(sp)
	move.l memory.Block.Used(a0), d1
	movea.l memory.Block.Pointer(a0), a1
next
	tst.l d1
	beq.w good
	tst.l d0
	beq.w reset
	tst.l UseRecipe.Seen(a1)
	beq.w bad
	bra.w advance
reset
	clr.l UseRecipe.Seen(a1)
advance
	move.l UseRecipe.Record+capture.Record.Bytes(a1), d2
	addi.l #USE_RECIPE_BYTES, d2
	adda.l d2, a1
	sub.l d2, d1
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; checkAcquiredUses

; A0=recipe Block. D0=number of acquired module origins. Other registers kept.
countAcquiredModules	.block
	movem.l d1-d2/a0-a1, -(sp)
	move.l memory.Block.Used(a0), d1
	movea.l memory.Block.Pointer(a0), a1
	moveq #0, d0
next
	tst.l d1
	beq.w done
	tst.l UseRecipe.SiblingBytes(a1)
	beq.w advance
	addq.l #1, d0
advance
	move.l UseRecipe.Record+capture.Record.Bytes(a1), d2
	addi.l #USE_RECIPE_BYTES, d2
	adda.l d2, a1
	sub.l d2, d1
	bra.w next
done
	movem.l (sp)+, d1-d2/a0-a1
	rts
	.bend  ; countAcquiredModules

; A0=recipe Block,A1=physical record,A2=canonical owner,A3=normalized path,
; D1=owner bytes,A4/D2=optional sibling spelling/bytes.
; D0/CCR=0 verified occurrence, NEW_USE appended, 1 failure.
; A0=appended recipe for NEW_USE; expires on next append. Other registers kept.
; No semantic scope handles or capture borrows survive this call.
observeUse	.block
	movem.l d1-d7/a1-a6, -(sp)
	move.l a4, -(sp)
	move.l d2, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	movea.l a2, a4
	move.l d1, d7
	tst.l d7
	beq.w bad
	cmpi.l #records.NAME_BYTES, d7
	bhs.w bad
	move.l memory.Block.Used(a6), d6
	moveq #0, d5
next
	cmp.l d6, d5
	beq.w append
	movea.l memory.Block.Pointer(a6), a2
	adda.l d5, a2
	tst.l UseRecipe.Seen(a2)
	bne.w advance
	movea.l a4, a0
	lea UseRecipe.Owner(a2), a1
	move.l d7, d0
	bsr.w sameOwner
	bne.w advance
	movea.l a3, a0
	lea UseRecipe.Path(a2), a1
	jsr paths.same
	bne.w append
	lea UseRecipe.Record(a2), a1
	move.w capture.Record.Line(a5), d0
	cmp.w capture.Record.Line(a1), d0
	bne.w append
	move.b capture.Record.Count(a5), d0
	cmp.b capture.Record.Count(a1), d0
	bne.w append
	move.l capture.Record.LexemeBytes(a5), d3
	cmp.l capture.Record.LexemeBytes(a1), d3
	bne.w append
	andi.l #255, d0
	mulu.w #capture.TOKEN_BYTES, d0
	add.l d3, d0
	lea capture.Record.Tokens(a5), a0
	adda.w #capture.Record.Tokens, a1
	bsr.w sameBytes
	bne.w append
	move.l #1, UseRecipe.Seen(a2)
	moveq #OK, d0
	bra.w done
advance
	add.l UseRecipe.Record+capture.Record.Bytes(a2), d5
	addi.l #USE_RECIPE_BYTES, d5
	bra.w next
append
	move.l capture.Record.Bytes(a5), d4
	move.l d4, d5
	addi.l #USE_RECIPE_BYTES, d5
	add.l d6, d5
	move.l d5, d0
	movea.l a6, a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a6), a2
	adda.l d6, a2
	clr.l UseRecipe.Seen(a2)
	clr.l UseRecipe.File(a2)
	clr.l UseRecipe.Parameters(a2)
	movea.l a4, a0
	lea UseRecipe.Owner(a2), a1
	move.l d7, d0
	bsr.w copy
	clr.b (a1)
	movea.l a3, a0
	lea UseRecipe.Path(a2), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	move.l (sp), d0
	move.l d0, UseRecipe.SiblingBytes(a2)
	beq.w copyRecord
	movea.l 4(sp), a0
	lea UseRecipe.Sibling(a2), a1
	bsr.w copy
copyRecord
	movea.l a5, a0
	lea UseRecipe.Record(a2), a1
	move.l d4, d0
	bsr.w copy
	move.l d5, memory.Block.Used(a6)
	movea.l a2, a0
	moveq #NEW_USE, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	addq.l #8, sp
	movem.l (sp)+, d1-d7/a1-a6
	tst.l d0
	rts
	.bend  ; observeUse

	.priv
; A6=program. Read only previously selected module blocks as ordinary
; configuration spans. Their physical origins remain separate from root.
indexAcquiredModules	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l State.Settings+Request.Uses(a6), a5
	move.l a5, d0
	beq.w good
	move.l memory.Block.Used(a5), d7
	beq.w good
	movea.l memory.Block.Pointer(a5), a5
	move.l State.PathCount(a6), d6
	move.l State.SelectedFile(a6), -(sp)
next
	tst.l d7
	beq.w restore
	tst.l UseRecipe.SiblingBytes(a5)
	beq.w advance
	addq.l #1, d6
	move.l d6, UseRecipe.File(a5)
	move.l d6, State.SelectedFile(a6)
	lea UseRecipe.Path(a5), a0
	bsr.w setFileSpec
	move.l UseRecipe.SiblingBytes(a5), State.File+acquisition.FileSpec.SelectedBytes(a6)
	lea UseRecipe.Sibling(a5), a0
	move.l a0, State.File+acquisition.FileSpec.SelectedName(a6)
	clr.l State.SelectedDerived(a6)
	bsr.w openConfiguration
	bne.w release
	movea.l State.Settings+Request.Acquisition(a6), a0
	lea State.File(a6), a1
	lea State.Front(a6), a2
	jsr acquisition.readSelected
	bne.w release
	lea State.Configuration(a6), a0
	jsr configuration.endIndex
	bne.w release
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	jsr graph.endFile
	bne.w release
	lea UseRecipe.Owner(a5), a0
	moveq #0, d0
ownerLength
	tst.b 0(a0, d0.l)
	beq.w bindOwner
	addq.l #1, d0
	bra.w ownerLength
bindOwner
	movea.l State.Configuration+configuration.Frame.Scope(a6), a1
	jsr scopes.bind
	bne.w release
	movea.l State.Configuration+configuration.Frame.Scope(a6), a1
	sub.w layout.State.Base(a1), d1
	bcs.w badBinding
	andi.l #65535, d1
	addq.l #1, d1
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	move.l d6, d2
	jsr graph.attachSibling
	bne.w release
advance
	move.l UseRecipe.Record+capture.Record.Bytes(a5), d0
	addi.l #USE_RECIPE_BYTES, d0
	adda.l d0, a5
	sub.l d0, d7
	bra.w next
badBinding
	moveq #INVALID, d0
	bra.w release
restore
	moveq #OK, d0
release
	move.l (sp)+, State.SelectedFile(a6)
	tst.l d0
	bne.w done
	bsr.w pathForFile
	bra.w done
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; indexAcquiredModules

; A6=program. A0=path of selected sibling, or invalid status.
acquiredModulePath	.block
	movem.l d1-d2/a1, -(sp)
	movea.l State.Settings+Request.Uses(a6), a0
	move.l a0, d0
	beq.w bad
	move.l memory.Block.Used(a0), d1
	movea.l memory.Block.Pointer(a0), a0
next
	tst.l d1
	beq.w bad
	move.l UseRecipe.File(a0), d2
	cmp.l State.SelectedFile(a6), d2
	beq.w found
	move.l UseRecipe.Record+capture.Record.Bytes(a0), d2
	addi.l #USE_RECIPE_BYTES, d2
	adda.l d2, a0
	sub.l d2, d1
	bra.w next
found
	lea UseRecipe.Path(a0), a0
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	rts
	.bend  ; acquiredModulePath

; A6=program, the ordinary module configuration is complete. Use the same
; binder/import operation for each selected acquired record of this consumer.
configureAcquiredUses	.block
	movem.l d1-d5/a0-a3, -(sp)
	movea.l State.Settings+Request.Uses(a6), a3
	move.l a3, d0
	beq.w good
	move.l memory.Block.Used(a3), d5
	beq.w good
	move.l State.Configuration+configuration.Frame.Binding(a6), d1
	bsr.w bindingName
	bne.w done
	moveq #0, d4
next
	cmp.l d5, d4
	beq.w good
	movea.l memory.Block.Pointer(a3), a2
	adda.l d4, a2
	tst.l UseRecipe.SiblingBytes(a2)
	bne.w advance
	lea State.Name(a6), a0
	lea UseRecipe.Owner(a2), a1
	move.l State.NameBytes(a6), d0
	bsr.w sameOwner
	bne.w advance
	lea State.Configuration(a6), a0
	movea.l a3, a1
	move.l d4, d1
	addi.l #USE_RECIPE_BYTES, d1
	move.l UseRecipe.Parameters(a2), d2
	move.l a2, -(sp)
	movea.l State.Settings+Request.ParameterScope(a6), a2
	jsr configuration.acquiredUse
	movea.l (sp)+, a2
	bne.w done
advance
	add.l UseRecipe.Record+capture.Record.Bytes(a2), d4
	addi.l #USE_RECIPE_BYTES, d4
	bra.w next
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d5/a0-a3
	tst.l d0
	rts
	.bend  ; configureAcquiredUses

; Compare a bounded canonical owner to the stored NUL-terminated owner.
sameOwner	.block
	tst.b 0(a1, d0.l)
	bne.w different
	bra.w sameBytes
different
	moveq #1, d0
	rts
	.bend  ; sameOwner

; A0/A1=bytes,D0=length. D0/CCR=status; A0/A1 advance.
sameBytes	.block
	tst.l d0
	beq.w done
next
	cmpm.b (a0)+, (a1)+
	bne.w different
	subq.l #1, d0
	bne.w next
done
	rts
different
	moveq #1, d0
	rts
	.bend  ; sameBytes
