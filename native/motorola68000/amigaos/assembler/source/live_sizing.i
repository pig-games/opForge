; Root replay borrows the actual assembly engine within one module publication.
; Prepared records stay with their existing sink. Keep a contiguous immutable
; prefix for the published sizing cursor and for the final binding comparison.

; A0=Front,A1/A2=guard,D1=iteration,D2=line,D3/D4=tail. D0/status,D1=truth.
; Source control decides whether to acquire a file only after this returns.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
testAcquisitionWhile	.block
	moveq #decisions.WHILE_GUARD, d0
	bra.w testAcquisitionGuard
	.bend  ; testAcquisitionWhile

; A0=Front,A1/A2=guard,D2=line. Select a flat branch at the current PC.
; D0/CCR=status,D1=truth. Preserve the other registers.
testAcquisitionIf	.block
	moveq #decisions.IF_GUARD, d0
	moveq #0, d1
	bra.w testAcquisitionGuard
	.bend  ; testAcquisitionIf

; A0=Front,A1/A2=raw extent,D2=line,D3=0 selector, 1 compare, 2 availability.
; D0/CCR=status,D1=low 32 bits or availability,A1=consumed raw end on success.
; Other registers preserved.
testAcquisitionMatch	.block
	moveq #decisions.MATCH_SELECTOR, d0
	add.l d3, d0
	moveq #0, d1
	bra.w testAcquisitionGuard
	.bend  ; testAcquisitionMatch

testAcquisitionGuard	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	move.l a1, -(sp)
	suba.w #source.MAX_LINE, sp
	movea.l a0, a6
	movea.l d1, a5
	move.l d0, d6
	move.l d2, d7
	cmpa.l #Front, a0
	bne.w bad
	tst.l PublicationView
	beq.w bad
	tst.l d6
	bne.w compileGuard
	bsr.w previewAcquisitionPlace
compileGuard
	movea.l a1, a0
	movea.l a2, a1
	lea source.RECORD_HEADER_BYTES(sp), a3
	lea source.MAX_LINE(sp), a4
	jsr expression.compileUnfolded
	bne.w bad
	cmpi.w #decisions.MATCH_OPERAND, d6
	bhs.w matchRange
	cmpa.l a1, a0
	bne.w bad
	cmpi.w #decisions.MATCH_SELECTOR, d6
	blo.w compiled
matchRange
	movea.l a0, a5
compiled
	movea.l sp, a4
	move.l a3, d5
	sub.l a4, d5
	move.l d5, d0
	subq.l #1, d0
	clr.l (a4)
	move.b d0, source.RecordHeader.Length(a4)
	bsr.w openAcquisitionSizing
	bne.w bad
	movea.l a6, a0
	movea.l a4, a1
	move.l d5, d0
	move.l Context+package.Context.Count, d1
	jsr acquisitionBindings.check
	bne.w bindingUnavailable
	bsr.w publishAcquisitionPrefix
	bne.w bad
	lea Work, a0
	lea source.RECORD_HEADER_BYTES(a4), a1
	movea.l a3, a2
	move.l d7, d2
	moveq #0, d3
	cmpi.w #decisions.MATCH_SELECTOR, d6
	bhs.w iterationReady
	move.l a5, d3
iterationReady
	move.l SourceReplay+replay.State.Origin, d4
	move.l d6, d5
	jsr assembly.selectGuardAtFrontier
	bne.w bad
	cmpi.w #decisions.MATCH_SELECTOR, d6
	blo.w done
returnEnd
	move.l a5, source.MAX_LINE(sp)  ; return the raw boundary from EXVM
	bra.w done
bindingUnavailable
	cmpi.w #decisions.MATCH_SELECTOR, d6
	beq.w matchSelectorUnavailable
	cmpi.w #decisions.MATCH_AVAILABLE, d6
	bne.w bad
	moveq #0, d1
	moveq #0, d0
	bra.w returnEnd
matchSelectorUnavailable
	moveq #source_control.MATCH_SELECTOR_UNAVAILABLE, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #source.MAX_LINE, sp
	movea.l (sp)+, a1
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; testAcquisitionGuard

; A6=Front,D3/D4=tail. Retain one bounded numeric proof before the session
; pins its inputs. Missing proof leaves the section-relative path available.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
previewAcquisitionPlace	.block
	tst.w AcquisitionSizing
	bne.w done
	tst.w frontend.Frame.SourceIteration(a6)
	bne.w done
	movem.l d1-d2/a0-a2, -(sp)
	movea.l a6, a0
	jsr frontend.scopeState
	lea scopes.SECTION_STATE(a1), a2
	cmpi.w #2, sectionPrepare.State.Active(a2)
	bne.w restored
	tst.w sectionPrepare.State.MapCount(a2)
	bne.w restored
	lea AcquisitionPlace, a1
	move.l d3, d1
	move.l d4, d2
	jsr replay.previewPlacement
	bne.w restored
	move.l #AcquisitionPlace, Work+assembly.Frame.AcquisitionPlace
	move.w #1, SourceReplay+replay.State.Control+source_control.State.FixedPlacement
restored
	movem.l (sp)+, d1-d2/a0-a2
done
	rts
	.bend  ; previewAcquisitionPlace

; A6=Front. Replay the known shared prefix, including the active module entry.
; Private objects require another ordinary shared preparation before selection.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
openAcquisitionSizing	.block
	movem.l d1-d2/a0-a2, -(sp)
	tst.w AcquisitionSizing
	bne.w good
	tst.l PrivatePublishedCount
	bne.w requireShared
	clr.l LiveRecords+memory.Block.Used
	bsr.w acquisitionModuleEntries
	bne.w done
	move.w #1, AcquisitionSizing
	lea Work, a0
	move.l #Context, assembly.Frame.Context(a0)
	move.l #AcquisitionDecisions, assembly.Frame.Acquisition(a0)
	move.l PackageSource+loader.Frame.Data, Context+package.Context.Package
	move.w frontend.Frame.AsciiName(a6), assembly.Frame.AsciiName(a0)
	move.w frontend.Frame.PetsciiName(a6), assembly.Frame.PetsciiName(a0)
	move.l #ValueOwner, Context+package.Context.Owner
	bset #package.STABLE_SELECTION_POLICY_BIT, Context+package.Context.ExpressionPolicy+1
	movea.l a6, a0
	jsr frontend.scopeState
	movea.l a1, a0
	jsr scopes.count
	lea ValueOwner, a0
	jsr values.init
	bne.w done
	; values.init consumes D0, storage.grow uses the initialized owner count.
	move.l values.Owner.Count(a0), d0
	lea SymbolStorage, a0
	lea Context, a1
	jsr storage.grow
	bne.w done
	lea SymbolStorage+storage.State.MemberKeys, a0
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Used(a0), d0
	move.l a1, Work+assembly.Frame.MemberKeys
	movea.l a6, a0
	jsr frontend.copyMemberKeys
	bne.w done
	lea Work, a0
	jsr assembly.beginGrowingSizing
	bra.w done
good
	moveq #0, d0
	bra.w done
requireShared
	move.w #1, AcquiredGraphShared
	move.w #1, AcquiredGraphPending
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; openAcquisitionSizing

; Expose the completed shared entries and the active entry to the live
; sizing session. Normal publication still owns ModuleStarts.Used.
acquisitionModuleEntries	.block
	clr.l Work+assembly.Frame.ModuleStarts
	clr.l Work+assembly.Frame.ModuleCount
	movea.l PublicationView, a0
	movea.l program.View.Row(a0), a0
	tst.l program.Work.NameBytes(a0)
	beq.w good
	lea ModuleStarts, a0
	move.l memory.Block.Used(a0), d1
	move.l d1, d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	move.l PublicationStart, 0(a1, d1.l)
	move.l a1, Work+assembly.Frame.ModuleStarts
	lsr.l #2, d1
	addq.l #1, d1
	move.l d1, Work+assembly.Frame.ModuleCount
good
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; acquisitionModuleEntries

; A6=Front. Copy and validate just the newly published suffix. Work holds
; offsets across relocation. No paged view crosses admission or execution.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
publishAcquisitionPrefix	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l Records+memory.Block.Used, d7
	move.l LiveRecords+memory.Block.Used, d6
	cmp.l d6, d7
	blo.w bad
	beq.w good
	move.l d7, d0
	move.l #source.RECORD_LIMIT, d1
	lea LiveRecords, a0
	jsr memory.reserveBounded
	bne.w done
	bsr.w acquisitionRecordView
	bne.w done
	movea.l LiveRecords+memory.Block.Pointer, a4
	adda.l d6, a4
	movea.l a4, a3
	move.l d6, d1
next
	cmp.l d7, d1
	beq.w copied
	lea PreparedView, a0
	jsr views.seek
	bne.w viewError
	move.l d2, d4
	movea.l a1, a0
	movea.l a3, a1
	move.l d2, d0
	bsr.w copy
	movea.l a1, a3
	add.l d4, d1
	bra.w next
copied
	lea PreparedView, a0
	jsr views.finish
	bne.w done
	movea.l a6, a0
	movea.l a4, a1
	move.l d7, d0
	sub.l d6, d0
	move.l Context+package.Context.Count, d1
	jsr acquisitionBindings.check
	bne.w done
	tst.l d6
	bne.w publish
	move.l d7, d0
	movea.l a4, a0
	bsr.w normalizeAcquisitionLayout
	bne.w done
publish
	lea Work, a0
	move.l LiveRecords+memory.Block.Pointer, assembly.Frame.Records(a0)
	move.l d7, assembly.Frame.RecordBytes(a0)
	jsr assembly.publish
	bne.w done
	move.l d7, LiveRecords+memory.Block.Used
	move.l d7, d0
	moveq #0, d1
	jsr assembly.advance
	bne.w done
	cmpi.l #assemblySession.FRONTIER, d1
	bne.w bad
good
	moveq #0, d0
	bra.w done
viewError
	lea PreparedView, a0
	jsr views.finish
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; publishAcquisitionPrefix

; Current preparation may still have an open section. Normalize its copied
; prefix through the ordinary resolver, with no writes to the live scope.
; A0=prefix,D0=bytes,A6=Front. D0/CCR=status; other registers preserved.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
normalizeAcquisitionLayout	.block
	movem.l d1-d2/a0-a3, -(sp)
	move.l d0, d2
	movea.l a0, a3
	movea.l a6, a0
	jsr frontend.scopeState
	lea scopes.SECTION_STATE(a1), a2
	tst.w sectionPrepare.State.Active(a2)
	beq.w good
	tst.w sectionPrepare.State.MapCount(a2)
	bne.w bad
	suba.w #sectionPrepare.SNAPSHOT_BYTES, sp
	move.l a1, -(sp)
	movea.l a2, a0
	lea 4(sp), a1
	move.l #sectionPrepare.SNAPSHOT_BYTES, d0
	bsr.w copy
	lea 4(sp), a0
	jsr sectionPrepare.beginResolution
	movea.l (sp)+, a1
	movea.l sp, a2
	movea.l a3, a0
	move.l d2, d0
	jsr sectionPrepare.resolveBatch
	adda.w #sectionPrepare.SNAPSHOT_BYTES, sp
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a3
	tst.l d0
	rts
	.bend  ; normalizeAcquisitionLayout

; Reborrow the root sink's current logical extent, sealed or still writable.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
acquisitionRecordView	.block
	lea PreparedView, a0
	move.l RootRecordSink+record_sink.State.Prepared, d0
	beq.w resident
	movea.l d0, a1
	jmp views.initStore
resident
	movea.l Records+memory.Block.Pointer, a1
	move.l Records+memory.Block.Used, d0
	jmp views.initBuffer
	.bend  ; acquisitionRecordView

; Retire the session before the publication callback can begin another module.
; Preserve the measured prefix and transcript through authoritative completion.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
retireAcquisitionSizing	.block
	move.l d0, -(sp)
	tst.w AcquisitionSizing
	beq.w done
	clr.w AcquisitionSizing
	lea Work, a0
	jsr assembly.release
	clr.l assembly.Frame.Records(a0)
	clr.l assembly.Frame.RecordBytes(a0)
	clr.l assembly.Frame.ModuleStarts(a0)
	clr.l assembly.Frame.ModuleCount(a0)
	lea SymbolStorage, a0
	jsr storage.release
	lea ValueOwner, a0
	jsr values.release
	clr.l Context+package.Context.Count
	bclr #package.STABLE_SELECTION_POLICY_BIT, Context+package.Context.ExpressionPolicy+1
done
	move.l (sp)+, d0
	tst.l d0
	rts
	.bend  ; retireAcquisitionSizing

; After final binding/layout rewriting, require byte identity for every record
; consumed while choosing a file. The normal completion pipeline stays authoritative.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
sealAcquisitionBindings	.block
	movem.l d1-d3/a0-a2, -(sp)
	move.l LiveRecords+memory.Block.Used, d3
	beq.w good
	cmp.l Records+memory.Block.Used, d3
	bhi.w bad
	bsr.w acquisitionRecordView
	bne.w done
	movea.l LiveRecords+memory.Block.Pointer, a2
	moveq #0, d1
next
	lea PreparedView, a0
	jsr views.seek
	bne.w viewError
	move.l d3, d0
	sub.l d1, d0
	cmp.l d2, d0
	bhs.w compare
	move.l d0, d2
compare
	add.l d2, d1
bytes
	cmpm.b (a1)+, (a2)+
	bne.w viewError
	subq.l #1, d2
	bne.w bytes
	cmp.l d3, d1
	blo.w next
	lea PreparedView, a0
	jsr views.finish
	bne.w done
	lea LiveRecords, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
good
	moveq #0, d0
	bra.w done
viewError
	lea PreparedView, a0
	jsr views.finish
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; sealAcquisitionBindings
