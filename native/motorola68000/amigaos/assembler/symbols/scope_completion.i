; Part of opforge.assembler.symbols.scopes; not an independent module.
; Staged layout/output completion, forward binding and nominal identities.
; Complete Begin, Layouts, LayoutsEnd, Outputs, Bindings, Records, End in that order.

; A0=packed records, D0=bytes, A1=state. Complete binding then patch IDs in
; records and compact expressions. D0/CCR=status; other registers preserved.
; No source string survives this preparation boundary.
finish	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	move.l d0, d7
	movea.l a6, a0
	bsr.w finishBegin
	bne.w done
	movea.l a5, a0
	movea.l a6, a1
	move.l d7, d0
	bsr.w finishLayouts
	bne.w done
	movea.l a6, a0
	bsr.w finishLayoutsEnd
	bne.w done
	movea.l a5, a0
	movea.l a6, a1
	move.l d7, d0
	bsr.w finishOutputs
	bne.w done
	movea.l a6, a0
	bsr.w finishBindings
	bne.w done
	movea.l a5, a0
	movea.l a6, a1
	move.l d7, d0
	bsr.w finishRecords
	bne.w done
	movea.l a6, a0
	bsr.w finishEnd
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finish

; Staged completion preserves the contiguous adapter's semantic/error order:
; Begin, all Layouts batches, LayoutsEnd, all Outputs batches, Bindings,
; all Records batches, End. Batches contain only complete records. No stage
; retains a batch pointer. All APIs return D0/CCR=status, preserving others.
; A0=scope. Validate the closed source frontier and resolve global imports.
finishBegin	.block
	movem.l d1-d7/a0-a6, -(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a0, a6
	.BINDING_DIAGNOSTIC_CLEAR
	.BINDING_ATTEMPT #binding_diagnostic.CURRENT, #-1, #-1
	tst.w layout.State.Current(a6)
	bne.w bad
	tst.w layout.State.LoopDepth(a6)
	bne.w bad
	lea bindCanonical, a1
	lea forwardBinding, a2
	lea lookupTemplate, a3
	.BINDING_ATTEMPT #binding_diagnostic.IMPORTS, #-1, #-1
	jsr imports.finish
	bne.w bad
	movea.l a6, a0
	adda.l #SECTION_STATE, a0
	jsr sections.beginResolution
	bra.w done
bad
	moveq #1, d0
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishBegin

; A0=mutable batch,D0=bytes,A1=scope. Carry layout state across batches.
finishLayouts	.block
	movem.l d1-d7/a0-a6, -(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a1, a6
	movea.l a6, a2
	adda.l #SECTION_STATE, a2
	jsr sections.resolveBatch
	bra.w done
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishLayouts

; A0=scope. Seal layout traversal, then perform section/region validation.
finishLayoutsEnd	.block
	movem.l d1-d7/a0-a6, -(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a0, a6
	adda.l #SECTION_STATE, a0
	.BINDING_ATTEMPT #binding_diagnostic.SECTIONS, #-1, #-1
	jsr sections.finishResolution
	bne.w bad
	jsr sections.finish
	bra.w done
bad
	moveq #1, d0
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishLayoutsEnd

; A0=mutable batch,D0=bytes,A1=scope. Resolve output section references.
finishOutputs	.block
	movem.l d1-d7/a0-a6, -(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a1, a6
	movea.l a6, a2
	adda.l #SECTION_STATE, a2
	.BINDING_ATTEMPT #binding_diagnostic.OUTPUTS, #-1, #-1
	jsr sections.resolveOutputs
	bra.w done
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishOutputs

; A0=scope. Resolve canonical identities and occurrence proxies once.
finishBindings	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	moveq #0, d7
resolve
	cmp.w layout.State.Count(a6), d7
	bhs.w rewrite
	.BINDING_ATTEMPT #binding_diagnostic.BINDING_IDENTITY, d7, #-1
	move.l d7, d0
	.VIEW_READ a6, d0, a4, ViewFrame.Entry4, a6, bad
	movea.l a4, a0
	bsr.w templateOriginEntry
	bne.w ordinaryReference
	; Keep the spelling/template identity while refreshing only numeric Target.
	; Canonical spelling entries precede their unindexed metadata origins.
	moveq #0, d0
	move.w records.Entry.OriginalId(a4), d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	moveq #0, d5
	move.w layout.State.Count(a6), d5
originTarget
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a2, ViewFrame.Entry2, a6, bad
	moveq #0, d1
	move.w records.Entry.Target(a2), d1
	add.w layout.State.Base(a6), d0
	cmp.w d0, d1
	beq.w originReady
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	subq.l #1, d5
	beq.w bad
	bra.w originTarget
originReady
	cmp.w records.Entry.Target(a4), d1
	beq.w ordinaryReference
	move.w d1, records.Entry.Target(a4)
	.VIEW_WRITE a6, a4, bad
	move.w #1, layout.State.Changed(a6)
ordinaryReference
	btst #records.ENCODING_NAME_HIGH_BIT, records.Entry.Flags(a4)
	bne.w next  ; text identities never canonicalize through value owners
	move.w records.Entry.Flags(a4), d0
	andi.w #records.BINDING_PROXY, d0
	bne.w next
	btst #records.ITERATOR_HIGH_BIT, records.Entry.Flags(a4)
	bne.w next  ; lexical temporaries never canonicalize through imports/parents
	move.w records.Entry.Flags(a4), d0
	andi.w #DECLARED+REFERENCED+OPTIONAL_REFERENCED, d0
	beq.w next
	tst.w MODULE_STATE+modules.State.Selection(a6)
	beq.w selectedReference
	move.l d7, d1
	add.l d1, d1
	movea.l MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d1, a0
	btst #1, 1(a0)
	suba.l d1, a0
	beq.w selectedReference  ; a declaration may serve a selected module
	adda.l d1, a0
	btst #2, 1(a0)
	suba.l d1, a0
	bne.w selectedReference  ; mixed origins need normal validation
	movea.l MODULE_STATE+modules.ORIGINS_POINTER(a6), a0
	moveq #0, d0
	move.w 0(a0, d1.l), d0
	beq.w selectedReference
	subq.w #1, d0
	add.l d0, d0
	movea.l MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	btst #4, 1(a0)
	suba.l d0, a0
	beq.w next
selectedReference
	; A prepared spelling origin can already name its canonical target without
	; declaring a value. Keep the ordinary module privacy check authoritative.
	move.l d7, d0
	add.w layout.State.Base(a6), d0
	cmp.w records.Entry.Target(a4), d0
	beq.w unresolvedIdentity
	moveq #0, d0
	move.w records.Entry.Target(a4), d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	bra.w access
unresolvedIdentity
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a4)
	bne.w access
	.BINDING_ATTEMPT #binding_diagnostic.EXPLICIT, d7, #-1
	btst #records.EXPLICIT_BIT, records.Entry.Flags+1(a4)
	bne.w unresolvedReference
	moveq #0, d3
	move.w records.Entry.Owner(a4), d3
parent
	.BINDING_ATTEMPT #binding_diagnostic.UNRESOLVED, d7, #-1
	tst.w d3
	beq.w unresolvedReference
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d3
	move.w records.Entry.Owner(a3), d3
	btst #records.UPDATE_LOCAL_HIGH_BIT, records.Entry.Flags(a4)
	beq.w parentVisible
	bsr.w updateParentVisible
	bne.w unresolvedReference
parentVisible
	.VIEW_NAME a6, a4, a0, ViewFrame.Name1, a6, bad
	moveq #0, d1
	move.w records.Entry.Leaf(a4), d1
	adda.l d1, a0
	moveq #0, d0
	move.w records.Entry.Length(a4), d0
	sub.w records.Entry.Leaf(a4), d0
	movem.l d7/a4, -(sp)
	bsr.w compose
	bne.w lookupFailed
	bsr.w lookup
lookupFailed
	movem.l (sp)+, d7/a4
	tst.l d0
	bne.w parent
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	beq.w parent
	move.w records.Entry.Target(a3), records.Entry.Target(a4)
	.VIEW_WRITE a6, a4, bad
	move.w #1, layout.State.Changed(a6)
access
	move.l d7, d0
	moveq #0, d1
	move.w records.Entry.Target(a4), d1
	sub.w layout.State.Base(a6), d1
	lea MODULE_STATE(a6), a0
	.BINDING_ATTEMPT #binding_diagnostic.VISIBILITY, d7, d1
	jsr modules.check
	bne.w bad
	bra.w next
unresolvedReference
	; Optional skipped RHS names do not require a scalar definition. A later
	; ordinary reference to the same entry retains the usual hard error.
	btst #records.REFERENCED_BIT, records.Entry.Flags+1(a4)
	bne.w bad
next
	addq.w #1, d7
	bra.w resolve
rewrite
	bsr.w finalizeBindingProxies
	bne.w bad
	bra.w done
bad
	moveq #1, d0
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishBindings

; A0=mutable batch,D0=bytes,A1=scope. Rewrite finalized numeric identities.
finishRecords	.block
	movem.l d1-d7/a0-a6, -(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a1, a6
	tst.w layout.State.Changed(a6)
	beq.w unchanged
	lea layout.LEXICAL_STATE(a6), a1
	lea lexical.readEntry, a2
	moveq #0, d1
	move.w layout.State.Base(a6), d1
	moveq #0, d2
	move.w layout.State.Count(a6), d2
	.BINDING_ATTEMPT #binding_diagnostic.REMAP, #-1, #-1
	jsr records.remap
	bra.w done
unchanged
	moveq #0, d0
	bra.w done
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishRecords

; A0=scope. Finalize value plans and typed nominal identities once.
finishEnd	.block
	movem.l d1-d7/a0-a6, -(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a0, a6
	adda.l #BINDING_PLANS, a0
	lea layout.LEXICAL_STATE(a6), a1
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	jsr plans.finalize
	bne.w done
	movea.l a6, a0
	adda.l #layout.VALUE_STATE, a0
	jsr prep.knownOwner
	lea structNominal, a1
	jsr struct_values.remapNominals
	bne.w done
	movea.l a6, a0
	adda.l #layout.VALUE_STATE, a0
	jsr prep.parameterOwner
	jsr struct_values.remapNominals
	bne.w done
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.check
	bra.w done
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finishEnd
	.priv

; Imports.finish callback: D7=unresolved proxy index,A6=scope.
; D0/CCR=status,D1=acquired (0/1). Resolve only identities without an earlier
; occurrence plan, after declarations are known. Copy spelling
; before capture can grow either owner arena; rebuild Entry views afterwards.
; Other registers preserved, including the enclosing finish scan's A4.
forwardBinding	.block
	movem.l d2-d6/a0-a5, -(sp)
	.VIEW_ENTER a6
	suba.w #layout.NAME_BYTES, sp
	move.l d7, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #1, d4
	; After declarations are known, wildcard fallback gives the original
	; unqualified spelling its ordinary exact and ancestor lookup first.
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a3)
	beq.w capture
	cmpi.w #$ffff, records.Entry.Leaf(a3)
	bne.w capture
	moveq #0, d6
	move.w records.Entry.ScopeKind(a3), d6
	beq.w bad
	subq.w #1, d6
	cmp.w layout.State.Count(a6), d6
	bhs.w bad
	move.l d6, d0
	.VIEW_READ a6, d0, a4, ViewFrame.Entry4, a6, bad
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a4)
	beq.w wildcardAncestor
	moveq #0, d1
	move.w records.Entry.Target(a4), d1
	bra.w acquired
wildcardAncestor
	add.w layout.State.Base(a6), d6
	clr.l (sp)
	move.w d6, source.NameToken.Id(sp)
	movea.l sp, a0
	bsr.w bindEarlier
	bne.w bad
	moveq #0, d1
	move.w source.NameToken.Id(sp), d1
	cmp.w d6, d1
	bne.w acquired
capture
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, bad
	moveq #0, d2
	move.w records.Entry.Length(a3), d2
	beq.w bad
	cmpi.l #layout.NAME_BYTES-1, d2
	bhi.w bad
	move.l d2, d0
	move.l d2, d5
	movea.l sp, a1
copy
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w copy
	move.w layout.State.Current(a6), -(sp)
	move.w records.Entry.Owner(a3), layout.State.Current(a6)
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a3)
	beq.w lexicalOwner
	move.w records.Entry.ProxyOriginScope(a3), layout.State.Current(a6)
lexicalOwner
	; Shared capture owns complete-name/import precedence as well as prefixes.
	; Completion runs after .endmodule. Prefix reachability and private access
	; must still use the importing occurrence's module, not the closed session.
	move.l d7, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w MODULE_STATE+modules.State.Active(a6), -(sp)
	move.w records.Entry.Owner(a3), MODULE_STATE+modules.State.Active(a6)
	move.l d7, d1
	add.w layout.State.Base(a6), d1
	move.l d1, d6
	lea 4(sp), a0
	move.l d5, d0
	movea.l a6, a1
	bsr.w captureBinding
	move.w (sp)+, MODULE_STATE+modules.State.Active(a6)
	move.w (sp)+, layout.State.Current(a6)
	tst.l d0
	bne.w done
	cmp.l d6, d1
	beq.w absent
	moveq #0, d4
acquired
	move.l d7, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w d1, records.Entry.Target(a3)
	tst.w d4
	beq.w acquiredPlan
	; Keep the wildcard occurrence origin and validate it like an import.
	ori.w #DECLARED, records.Entry.Flags(a3)
	bra.w publish
acquiredPlan
	andi.w #$ffff-REFERENCED-OPTIONAL_REFERENCED-records.IMPORT_PROXY, records.Entry.Flags(a3)
publish
	.VIEW_WRITE a6, a3, bad
	move.w #1, layout.State.Changed(a6)
	moveq #1, d1
	moveq #0, d0
	bra.w done
absent
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #layout.NAME_BYTES, sp
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d6/a0-a5
	tst.l d0
	rts
	.bend  ; forwardBinding

; D0=preparation nominal ID,A6=scope. D0/CCR=status,D1=canonical ID;
; other registers preserved. Bare field keys have a separate immutable identity.
structNominal	.block
	movem.l d2/a0, -(sp)
	.VIEW_ENTER a6
	move.l d0, d1
	sub.w layout.State.Base(a6), d0
	bcs.w good
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a0, ViewFrame.Entry0, a6, bad
	moveq #0, d1
	move.w records.Entry.Target(a0), d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2/a0
	tst.l d0
	rts
	.bend  ; structNominal

