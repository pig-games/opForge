; Part of opforge.assembler.symbols.scopes; not an independent module.
; Occurrence plans, member proxies and declaration/configuration availability.
; Plans retain numeric identities; lexical entries are borrowed through VIEW frames.

	.pub

; A0/D0=complete spelling, A1=scope. D0/CCR=0 for a visible declaration
; or known configuration value, 1 otherwise. No identities are allocated.
; Other registers preserved.
probeDeclaration	.block
	movem.l d1-d3/a0-a3/a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	bsr.w declaredName
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d3/a0-a3/a6
	tst.l d0
	rts
	.bend  ; probeDeclaration

; A0/D0=complete spelling, A1=scope, D1=already bound candidate base.
; Return an occurrence ID until later declarations are known. The base is
; optional since a declaration for the full spelling takes precedence.
; D0/CCR=status, D1=ID. Other registers preserved.
deferTupleMember	.block
	movem.l d2-d5/a0-a4/a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	move.l d1, d5
	cmp.w layout.State.Base(a6), d1
	blo.w unchanged
	tst.w layout.State.PreviewBinding(a6)
	bne.w unchanged
	bsr.w bindOrigin
	bne.w bad
	move.l d1, d0
	bsr.w createBindingProxy
	bne.w bad
	move.l d1, d4
	move.l d5, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	ori.w #OPTIONAL_REFERENCED, records.Entry.Flags(a3)
	.VIEW_WRITE a6, a3, bad
	lea MODULE_STATE(a6), a0
	move.l d5, d0
	sub.w layout.State.Base(a6), d0
	jsr modules.reference
	move.l d4, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w #records.PROXY_TUPLE_MEMBER, records.Entry.ScopeKind(a3)
	addq.w #1, d5
	beq.w bad
	move.w d5, records.Entry.MemberBase(a3)
	.VIEW_WRITE a6, a3, bad
	move.l d4, d1
unchanged
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d5/a0-a4/a6
	tst.l d0
	rts
	.bend  ; deferTupleMember

; A0=scope,A1=configured values Owner. Publish finalized immutable numeric plans;
; unchanged bytes may reuse this destination owner's validated installation.
; D0/CCR=status; others preserved. Names and preparation storage never escape.
exportBindings	.block
	movem.l d1/a0-a2, -(sp)
	movea.l a1, a2
	adda.l #BINDING_PLANS, a0
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Used(a0), d0
	movea.l a2, a0
	jsr bindings.installOwned
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; exportBindings

; A0=completed scope,A1=source-indexed owner slots,D0=slot count.
; The finalized numeric plan owner maps occurrence proxies once, after all
; declaration owners are known. Unknown/mutable prefixes retain possible
; owners; differing possibilities reject only if the proxy becomes reachable.
; D0/CCR=status; other registers preserved. No borrowed pointer is retained.
indexBindingOwners	.block
	movem.l d1/a0-a4/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	moveq #0, d1
	move.w layout.State.Count(a0), d1
	cmp.l d1, d0
	bne.w bad
	cmp.l layout.LEXICAL_STATE+lexical.State.Count(a0), d1
	bne.w bad
	lea layout.LEXICAL_STATE(a0), a4
entriesReady
	movea.l a1, a2
	movem.l a0/a2, -(sp)
	lea layout.VALUE_STATE(a0), a0
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	jsr prep.knownView
	movem.l (sp)+, a0/a2
	bne.w bad
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	adda.l #BINDING_PLANS, a0
	jsr plans.indexOwners
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d1/a0-a4/a6
	tst.l d0
	rts
	.bend  ; indexBindingOwners

; A0=bound scoped-loop header,A1=scope. Declare its collection once, even
; when no iterations are selected. D0/CCR=status,D1=label or $ffff.
materializedCollection	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	move.l #source.MAX_LINE, d0
	bsr.w normalizeLabel
	bne.w done
	moveq #0, d0
	move.b source.RecordHeader.Length(a0), d0
	cmpi.l #9, d0
	blo.w bad
	lea source.RECORD_HEADER_BYTES(a0), a0
	move.l #$ffff, d1
	cmpi.b #1, source.NameToken.Kind(a0)
	bhi.w good
	cmpi.b #5, source.DECLARATION_MARKER(a0)
	bne.w good
	bsr.w declare
	bne.w done
	moveq #0, d1
	move.w source.NameToken.Id(a0), d1
	andi.w #$ffff-records.LABEL_VALUE, records.Entry.Flags(a3)
	ori.w #records.COMPOUND_LABEL, records.Entry.Flags(a3)
	.VIEW_WRITE a6, a3, bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; materializedCollection

CaptureBindingLocal	.struct
Fields	.res FIELD_BUFFER_BYTES
Origin	.long ?
Scope	.word ?
Imported	.word ?
.endstruct
CAPTURE_BINDING_BYTES = CaptureBindingLocal.Imported+2

; A0/D0=full value spelling,A1=scope,D1=bound full origin ID.
; Capture earlier declared value prefixes longest first. Entire ordinary name
; remains bound; shared ExprVM selects actual records at execution.
; D0/CCR=status,D1=occurrence proxy ID when candidates exist, else original ID.
; Other registers preserved. Earlier ordinary references keep their own IDs.
captureBinding	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	suba.w #CAPTURE_BINDING_BYTES, sp
	move.l d1, CaptureBindingLocal.Origin(sp)
	move.w layout.State.Current(a6), CaptureBindingLocal.Scope(sp)
	clr.w CaptureBindingLocal.Imported(sp)
	moveq #0, d6
	movea.l a0, a4
	move.l d0, d4
	move.l d1, d7
	cmpi.l #3, d4
	blo.w good
	cmpi.l #layout.NAME_BYTES-1, d4
	bhi.w bad
	movea.l a4, a2
	move.l d4, d5
hasDot
	cmpi.b #'.', (a2)+
	beq.w dotted
	subq.l #1, d5
	bne.w hasDot
	bra.w good
dotted
	move.l d7, d0
	sub.w layout.State.Base(a6), d0
	bcs.w good
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	movea.l a3, a0
	movea.l a6, a1
	move.l d7, d1
	jsr imports.admit
	cmpi.l #imports.DEFERRED, d0
	beq.w good
	cmpi.l #imports.ADMITTED, d0
	beq.w imported
	tst.l d0
	bne.w bad
	bra.w declaration
imported
	; Only actual imported acquisition changes the lookup spelling. Its
	; canonical identity is absolute; local aliases never become plan owners.
	move.w #1, CaptureBindingLocal.Imported(sp)
	clr.w layout.State.Current(a6)
	move.l d1, d7
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	.VIEW_NAME a6, a3, a4, ViewFrame.Name1, a6, bad
	moveq #0, d4
	move.w records.Entry.Length(a3), d4
declaration
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	beq.w capturePrefixes
	move.w records.Entry.Flags(a3), d0
	andi.w #records.CONDITIONAL_VALUE, d0
	beq.w good
capturePrefixes
	tst.w CaptureBindingLocal.Imported(sp)
	bne.w prefixes
	; Complete qualified targets precede lexical value projections. A failed
	; lookup leaves compound-member alternatives and their ambiguity intact.
	movea.l a3, a0
	movea.l a6, a1
	jsr imports.qualification
	beq.w good
prefixes
	moveq #0, d6
	move.l d4, d5
component
	subq.l #1, d5
	beq.w exhausted
	cmpi.b #'.', 0(a4, d5.l)
	bne.w component
	movea.l a4, a0
	move.l d5, d0
	bsr.w declaredName
	beq.w prefixFound
	tst.w CaptureBindingLocal.Imported(sp)
	bne.w component
	; Alias spellings need the import owner's canonical target. Keep lexical
	; precedence and reuse the same numeric plan/visibility checks below.
	move.l d7, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	movea.l a3, a0
	move.l d5, d0
	movea.l a6, a1
	jsr imports.qualifiedTarget
	bne.w component
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	bra.w prefixFound
exhausted
	; A missing export can still be a field of a bare lexical value. Only
	; inspect that base after the canonical name and its prefixes have
	; supplied no plan. Never rebind the dotted alias as a local name.
	tst.l d6
	bne.w good
	tst.w CaptureBindingLocal.Imported(sp)
	beq.w good
	move.l CaptureBindingLocal.Origin(sp), d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	.VIEW_NAME a6, a3, a4, ViewFrame.Name1, a6, bad
	moveq #0, d4
	move.w records.Entry.Length(a3), d4
head
	cmp.l d4, d5
	bhs.w good
	cmpi.b #'.', 0(a4, d5.l)
	beq.w lexicalBase
	addq.l #1, d5
	bra.w head
lexicalBase
	tst.l d5
	beq.w good
	move.w CaptureBindingLocal.Scope(sp), layout.State.Current(a6)
	movea.l a4, a0
	move.l d5, d0
	bsr.w declaredName
	clr.w layout.State.Current(a6)
	tst.l d0
	bne.w good
	tst.w records.Entry.ScopeKind(a3)
	bne.w good
prefixFound
	tst.w records.Entry.ScopeKind(a3)
	bne.w component
	move.l View.Index-View.Entry(a3), d0
	move.l d0, -(sp)
	ori.w #REFERENCED, records.Entry.Flags(a3)
	.VIEW_WRITE a6, a3, bad
	move.l d0, d1
	movea.l a6, a0
	adda.l #MODULE_STATE, a0
	move.l d1, d0
	jsr modules.reference
	move.l (sp)+, d0
	move.l d0, -(sp)
	move.l d0, d1
	jsr modules.check
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	move.l d1, d0
	moveq #0, d1
	move.w layout.State.Base(a6), d1
	add.l d1, d0
	move.l d0, -(sp)
	tst.l d6
	bne.w collect
	move.l d7, d0
	bsr.w createBindingProxy
	bne.w failedBase
	move.l d1, d7
	movea.l a6, a0
	adda.l #BINDING_PLANS, a0
	move.l d7, d0
	jsr plans.start
	bne.w failedBase
	moveq #1, d6
collect
	move.w layout.State.Current(a6), -(sp)
	move.w layout.State.FirstBound(a6), -(sp)
	move.w layout.State.FirstExplicit(a6), -(sp)
	clr.w layout.State.Current(a6)
	lea 1(a4, d5.l), a2
	move.l d4, d2
	sub.l d5, d2
	subq.l #1, d2
	movea.l sp, a5
	adda.w #SAVED_FIELD_STATE_BYTES+SAVED_BASE_BYTES, a5
	moveq #0, d3
field
	movea.l a2, a3
	moveq #0, d1
scanField
	tst.l d2
	beq.w bindField
	cmpi.b #'.', (a3)
	beq.w bindField
	addq.l #1, a3
	addq.l #1, d1
	subq.l #1, d2
	bra.w scanField
bindField
	tst.l d1
	beq.w failedField
	move.l d2, -(sp)
	movea.l a2, a0
	move.l d1, d0
	movea.l a6, a1
	bsr.w bindOrigin
	move.l (sp)+, d2
	tst.l d0
	bne.w failedField
	move.w d1, (a5)+
	addq.l #1, d3
	tst.l d2
	beq.w append
	lea 1(a3), a2
	subq.l #1, d2
	bra.w field
append
	move.w (sp)+, layout.State.FirstExplicit(a6)
	move.w (sp)+, layout.State.FirstBound(a6)
	move.w (sp)+, layout.State.Current(a6)
	move.l (sp)+, d0
	move.l d3, d1
	movea.l sp, a1
	movea.l a6, a0
	adda.l #BINDING_PLANS, a0
	jsr plans.append
	bne.w bad
	bra.w component
failedField
	move.w (sp)+, layout.State.FirstExplicit(a6)
	move.w (sp)+, layout.State.FirstBound(a6)
	move.w (sp)+, layout.State.Current(a6)
failedBase
	addq.l #SAVED_BASE_BYTES, sp
bad
	moveq #1, d0
	bra.w done
good
	move.l d7, d1
	tst.l d6
	bne.w captured
	; Without a member plan, ordinary reference resolution still owns the
	; original alias spelling (including missing/private target diagnostics).
	move.l CaptureBindingLocal.Origin(sp), d1
captured
	moveq #0, d0
done
	move.w CaptureBindingLocal.Scope(sp), layout.State.Current(a6)
	adda.w #CAPTURE_BINDING_BYTES, sp
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureBinding
	.priv
; A6=scope,D0=original full ID. D0/CCR=status,D1=new unlinked proxy ID.
; Proxy names share stable arena bytes; only numeric origin/context differ.
createBindingProxy	.block
	movem.l d2-d5/a0-a3, -(sp)
	.VIEW_ENTER a6
	move.l d0, d5
	moveq #0, d4
	move.w layout.State.Count(a6), d4
	move.l d4, d0
	addq.l #1, d0
	movea.l a6, a0
	bsr.w reserveIdentities
	bne.w done
	move.l d5, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a2, ViewFrame.Entry2, a6, bad
	move.l d4, d0
	movea.l VIEWS(a6), a3
	lea ViewFrame.Entry3+View.Entry(a3), a3
	move.l d0, View.Index-View.Entry(a3)
	movea.l a3, a1
	moveq #records.ENTRY_BYTES/4-1, d2
copy
	move.l (a2)+, (a1)+
	dbf d2, copy
	move.w layout.State.Current(a6), records.Entry.Owner(a3)
	move.w #records.BINDING_PROXY+EXPLICIT, records.Entry.Flags(a3)
	clr.w records.Entry.Next(a3)
	clr.w records.Entry.ScopeKind(a3)
	move.w d5, records.Entry.Target(a3)
	move.w d5, records.Entry.OriginalId(a3)
	move.w #$ffff, records.Entry.MemberId(a3)
	moveq #0, d1
	move.w layout.State.Base(a6), d1
	add.l d4, d1
	movem.l d0-d1/a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	movea.l a3, a1
	move.l View.Index-View.Entry(a3), d0
	jsr lexical.appendEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w bad
	addq.w #1, layout.State.Count(a6)
	move.w #1, layout.State.Changed(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d5/a0-a3
	tst.l d0
	rts
	.bend  ; createBindingProxy

; A6=scope. Prefer complete declared names, otherwise retain each proxy ID.
; D0/CCR=status; other registers preserved. Called after normal target binding.
finalizeBindingProxies	.block
	movem.l d1-d7/a0-a5, -(sp)
	.VIEW_ENTER a6
	moveq #0, d7
scan
	cmp.w layout.State.Count(a6), d7
	bhs.w good
	move.l d7, d0
	.VIEW_READ a6, d0, a4, ViewFrame.Entry4, a6, bad
	move.w records.Entry.Flags(a4), d0
	andi.w #records.BINDING_PROXY, d0
	beq.w next
	.BINDING_ATTEMPT #binding_diagnostic.PROXY, d7, #-1
	moveq #0, d0
	move.w records.Entry.OriginalId(a4), d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, bad
	moveq #0, d0
	move.w records.Entry.Length(a3), d0
	move.w layout.State.Current(a6), -(sp)
	move.w records.Entry.Owner(a4), layout.State.Current(a6)
	bsr.w declaredName
	move.w (sp)+, layout.State.Current(a6)
	tst.l d0
	bne.w fallback
	moveq #0, d1
	move.w records.Entry.Target(a3), d1
	cmpi.w #records.PROXY_TUPLE_MEMBER, records.Entry.ScopeKind(a4)
	beq.w completeDeclaration
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a2, ViewFrame.Entry2, a6, bad
	move.w records.Entry.Flags(a2), d0
	andi.w #records.CONDITIONAL_VALUE, d0
	beq.w completeDeclaration
	move.l d7, d0
	add.w layout.State.Base(a6), d0
	movea.l a6, a0
	adda.l #BINDING_PLANS, a0
	jsr plans.prependWhole
	bne.w done
	tst.l d2
	beq.w fallback
	move.w #1, layout.State.Changed(a6)
	bra.w fallback
completeDeclaration
	move.w d1, records.Entry.Target(a4)
	.VIEW_WRITE a6, a4, bad
	move.l d7, d0
	moveq #0, d1
	move.w records.Entry.Target(a4), d1
	sub.w layout.State.Base(a6), d1
	lea MODULE_STATE(a6), a0
	.BINDING_ATTEMPT #binding_diagnostic.VISIBILITY, d7, d1
	jsr modules.check
	bne.w done
	bra.w next
fallback
	cmpi.w #records.PROXY_TUPLE_MEMBER, records.Entry.ScopeKind(a4)
	bne.w valueProxy
	; No exact field. Resolve the saved base and retain the package suffix.
	clr.w records.Entry.ScopeKind(a4)
	moveq #0, d0
	move.w records.Entry.MemberBase(a4), d0
	beq.w bad
	subq.w #1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d1
	move.w records.Entry.Target(a3), d1
	bra.w completeDeclaration
valueProxy
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	add.l d7, d0
	move.w d0, records.Entry.Target(a4)
	.VIEW_WRITE a6, a4, bad
next
	addq.w #1, d7
	bra.w scan
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; finalizeBindingProxies

; A0/D0=spelling,A6=scope. D0/CCR=0 declared,A3=entry,1 absent.
; Search current then enclosing owners without allocating provisional identities.
; Preserves D4-D7/A4-A6; clobbers D1-D3/A0-A2.
declaredName	.block
	movem.l d4-d7/a4-a5, -(sp)
	movea.l a0, a4
	movea.l d0, a5
	moveq #0, d3
	move.w layout.State.Current(a6), d3
owner
	movea.l a4, a0
	move.l a5, d0
	bsr.w compose
	cmpi.l #COMPOSE_OVERFLOW, d0
	beq.w parent
	tst.l d0
	bne.w absent
	bsr.w lookup
	bne.w relative
	bsr.w availableConfigurationName
	beq.w found
relative
	tst.l d5
	beq.w parent
	tst.l d3
	beq.w parent
	move.l d3, d0
	subq.l #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, absent
	moveq #0, d4
	move.w records.Entry.Length(a3), d4
	move.l a5, d6
	add.l d4, d6
	addq.l #1, d6
	cmpi.l #layout.NAME_BYTES-1, d6
	bhi.w parent
	.VIEW_NAME a6, a3, a0, ViewFrame.Name0, a6, absent
	lea BUFFER(a6), a1
	move.l d4, d0
prefix
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w prefix
	move.b #'.', (a1)+
	movea.l a4, a0
	move.l a5, d0
suffix
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w suffix
	lea BUFFER(a6), a2
	bsr.w lookup
	bne.w parent
	bsr.w availableConfigurationName
	beq.w found
parent
	tst.l d3
	beq.w absent
	move.l d3, d0
	subq.l #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, absent
	moveq #0, d3
	move.w records.Entry.Owner(a3), d3
	bra.w owner
found
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d4-d7/a4-a5
	tst.l d0
	rts
	.bend  ; declaredName

; A3=entry,A6=scope. Declared symbols and earlier known configuration snapshots
; can provide a dotted prefix. D0/CCR=0 when available; other registers kept.
availableConfigurationName	.block
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	bne.w good
	movem.l d1-d4/d7/a0, -(sp)
	move.l View.Index-View.Entry(a3), d7
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	add.l d0, d7
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	lea layout.VALUE_STATE(a6), a0
	jsr prep.known
	bne.w missing
	tst.l d4
	beq.w missing
	moveq #0, d0
	bra.w restored
missing
	moveq #1, d0
restored
	movem.l (sp)+, d1-d4/d7/a0
	tst.l d0
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; availableConfigurationName
