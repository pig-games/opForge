; Part of opforge.assembler.symbols.scopes; not an independent module.
; Session lifetime, identity allocation and the common name binder.
; Binding mode lives below the nested VIEW frame; keep the saved-register ABI.

; A0=zero-initialized caller-owned SCRATCH_BYTES (or released prior session),
; D0=first source ID, D1=.end ID. D0/CCR=status; other registers preserved.
; Owned arena pointers are preparation-only; stored names/links are offsets/IDs.
begin	.block
	movem.l d1/a0-a1, -(sp)
	movea.l a0, a1
	cmpi.l #65535, d0
	bhi.w bad
	; begin accepts fresh/released storage, never clears live edge owners.
	tst.w layout.State.Active(a0)
	bne.w bad
	tst.l IMPORT_STATE+imports.ITEMS_POINTER(a0)
	bne.w bad
	tst.l IMPORT_STATE+imports.SELECTIONS_POINTER(a0)
	bne.w bad
	move.w d0, layout.State.Base(a0)
	move.w d1, layout.State.EndDirective(a0)
	clr.w layout.State.Changed(a0)
	clr.w layout.State.TemplateOwner(a0)
	clr.w layout.State.FileContent(a0)
	clr.w layout.State.MaterializedLoops(a0)
	clr.w layout.State.LoopDepth(a0)
	clr.w layout.State.Deferred(a0)
	clr.l layout.State.Package(a0)
	move.w #-1, PACKAGE_ID(a0)
	clr.l layout.State.DependencyResolve(a0)
	clr.l layout.State.DependencyTemplateProbe(a0)
	clr.l layout.State.DependencyContext(a0)
	clr.l layout.State.DependencyOwners(a0)
	clr.l layout.State.DependencyBinder(a0)
	clr.w layout.State.DependencyFailed(a0)
	clr.l layout.State.AcquiredUse(a0)
	clr.w layout.State.SeededUse(a0)
	move.l a0, -(sp)
	adda.l #BINDING_PLANS, a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	clr.l plans.State.Current(a0)
	movea.l (sp)+, a0
	lea reserveIdentities, a1
	move.l a1, layout.State.ReserveRoutine(a0)
	lea earlierReference, a1
	move.l a1, layout.State.EarlierReference(a0)
	movea.l a0, a1
	clr.w layout.State.Count(a0)
	clr.w layout.State.Current(a0)
	clr.w layout.State.Ended(a0)
	clr.l layout.State.ArenaUsed(a0)
	; This independent Block remains empty until numeric block indexing.
	clr.l INDEX+memory.Block.Pointer(a0)
	clr.l INDEX+memory.Block.Capacity(a0)
	clr.l INDEX+memory.Block.Used(a0)
	movea.l a0, a1
	clr.l layout.State.DeclarationFlags(a0)
	clr.w layout.State.BindingNamespace(a0)
	clr.w layout.State.PreviewBinding(a0)
	clr.w layout.State.FirstBound(a0)
	clr.w layout.State.FirstExplicit(a0)
	clr.l VIEWS(a0)
	move.w #1, layout.State.Active(a0)
	lea MODULE_STATE(a1), a0
	moveq #0, d0
	move.w layout.State.Base(a1), d0
	jsr modules.begin
	lea layout.VALUE_STATE(a1), a0
	jsr prep.begin
	bne.w bad
	lea IMPORT_STATE(a1), a0
	jsr imports.begin
	bne.w bad
	movea.l a1, a0
	adda.l #SECTION_STATE, a0
	jsr sections.begin
	move.l #bindSectionName, sections.State.NameBinder(a0)
	movea.l a1, a0
	adda.l #STRUCT_STATE, a0
	jsr structs.begin
	move.l #memberIdentity, structs.State.FieldBinder(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; begin

; A0=scope state,A1=validated package. Keep only the preparation policy owner.
; D0/CCR=0; other registers preserved. No pointers enter packed output.
configureLoops	.block
	; A reattached capsule can reuse the previous address and numeric IDs.
	move.w #-1, PACKAGE_ID(a0)
	move.l a1, layout.State.Package(a0)
	moveq #0, d0
	rts
	.bend  ; configureLoops

; A0=preparation scope state. Release all owned preparation tables.
; All registers preserved; CCR unspecified. Safe for empty/released storage.
release	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	clr.w layout.State.Active(a1)
	clr.l layout.State.Package(a1)
	move.w #-1, PACKAGE_ID(a1)
	lea layout.LEXICAL_STATE(a1), a0
	jsr lexical.release
	lea INDEX(a1), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea MODULE_STATE(a1), a0
	jsr modules.release
	lea layout.VALUE_STATE(a1), a0
	jsr prep.release
	lea IMPORT_STATE(a1), a0
	jsr imports.release
	movea.l a1, a0
	adda.l #SECTION_STATE, a0
	jsr sections.release
	movea.l a1, a0
	adda.l #STRUCT_STATE, a0
	jsr structs.release
	clr.l layout.State.ArenaUsed(a1)
	clr.l layout.State.DependencyResolve(a1)
	clr.l layout.State.DependencyTemplateProbe(a1)
	clr.l layout.State.DependencyContext(a1)
	clr.l layout.State.DependencyOwners(a1)
	clr.l layout.State.DependencyBinder(a1)
	clr.w layout.State.DependencyFailed(a1)
	movea.l a1, a0
	adda.l #BINDING_PLANS, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, a0-a1
	rts
	.bend  ; release

; A0=scope state,D0=minimum identity slots. Grow all owned per-ID tables.
; D0/CCR=status; other registers preserved. Existing logical entries survive failure.
reserveIdentities	.block
	movem.l d1-d2/a0-a1, -(sp)
	movea.l a0, a1
	move.l d0, d2
	cmpi.l #LIMIT, d0
	bhi.w bad
	moveq #0, d1
	move.w layout.State.Base(a1), d1
	add.l d0, d1
	cmpi.l #65536, d1
	bhi.w bad
	lea layout.LEXICAL_STATE(a1), a0
	jsr lexical.reserve
	bne.w bad
	move.l d2, d0
	lea MODULE_STATE(a1), a0
	jsr modules.reserve
	bne.w bad
	move.l d2, d0
	lea IMPORT_STATE(a1), a0
	jsr imports.reserve
	bne.w bad
	move.l d2, d0
	moveq #0, d1
	move.w layout.State.Base(a1), d1
	lea layout.VALUE_STATE(a1), a0
	jsr prep.reserve
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; reserveIdentities

; A0=state. End one source without discarding shared definitions/imports.
; D0=nonzero requires explicit modules for nonempty files. D0/CCR=status;
; other registers preserved. Reject unfinished lexical/module scopes.
endFile	.block
	tst.l d0
	beq.w scopes
	tst.w layout.State.FileContent(a0)
	beq.w scopes
	tst.w MODULE_STATE+modules.State.Explicit(a0)
	beq.w bad
scopes
	move.l a1, -(sp)
	movea.l a0, a1
	adda.l #STRUCT_STATE, a1
	tst.w structs.State.Active(a1)
	movea.l (sp)+, a1
	bne.w bad
	tst.w layout.State.Current(a0)
	bne.w bad
	move.l a1, -(sp)
	movea.l a0, a1
	adda.l #SECTION_STATE, a1
	tst.w sections.State.Active(a1)
	movea.l (sp)+, a1
	bne.w bad
	clr.w layout.State.Ended(a0)
	clr.w layout.State.FileContent(a0)
	clr.w MODULE_STATE+modules.State.Explicit(a0)
	clr.w MODULE_STATE+modules.State.Outside(a0)
	clr.w MODULE_STATE+modules.State.Visibility(a0)
	clr.w MODULE_STATE+modules.State.FileDerived(a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; endFile

; A0=scope state,A1=basename,D0=name bytes. Open its file-derived module
; through the normal numeric module binder. D1=module index+1 on success;
; D0/CCR=status; other registers preserved.
beginFileDerived	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	tst.w layout.State.Current(a6)
	bne.w fileDerivedBad
	movea.l a5, a0
	movea.l a6, a1
	jsr bind
	bne.w fileDerivedBad
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	lea layout.LEXICAL_STATE(a6), a1
	suba.l a2, a2
	movea.l a6, a3
	lea bind, a4
	lea MODULE_STATE(a6), a0
	jsr modules.open
	bne.w fileDerivedBad
	move.w modules.State.Active(a0), layout.State.Current(a6)
	move.w #1, modules.State.FileDerived(a0)
	moveq #0, d1
	move.w modules.State.Active(a0), d1
	moveq #0, d0
	bra.w fileDerivedDone
fileDerivedBad
	moveq #1, d0
fileDerivedDone
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; beginFileDerived

; A0=scope state. Close a file-derived module still active at physical EOF.
; D0/CCR=status; other registers preserved.
endFileDerived	.block
	movem.l d1/a0-a1, -(sp)
	movea.l a0, a1
	tst.w MODULE_STATE+modules.State.FileDerived(a1)
	beq.w fileDerivedClosed
	moveq #0, d0
	move.w layout.State.Current(a1), d0
	lea MODULE_STATE(a1), a0
	jsr modules.close
	bne.w fileDerivedEnd
	clr.w layout.State.Current(a1)
	clr.w MODULE_STATE+modules.State.FileDerived(a1)
fileDerivedClosed
	moveq #0, d0
fileDerivedEnd
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; endFileDerived

; A0=state. Returns D0=next unused source ID, other registers preserved.
count	.block
	move.l d1, -(sp)
	moveq #0, d0
	move.w layout.State.Base(a0), d0
	moveq #0, d1
	move.w layout.State.Count(a0), d1
	add.l d1, d0
	move.l (sp)+, d1
	rts
	.bend  ; count

; A0=state. Reset source-name metadata for the next writer record; no clobbers.
startLine	.block
	clr.w layout.State.FirstBound(a0)
	clr.w layout.State.FirstExplicit(a0)
	rts
	.bend  ; startLine

; Writer callback: A0/D0=lexical bytes, A1=state; D0/CCR=status,
; D1=numeric ID, D2=preparation-only explicit-name marker. Preserves D3-D7/A2-A6.
; A0=interned query path, zero for an unindexed origin. A remapped target
; can have a different path. Global import binding uses the query identity.
; Package lookup precedes this callback; only source names arrive here.
bind	.block
	moveq #0, d2
	bra.w bindName
	.bend  ; bind

; Same lexical inputs as bind; return the original source ID, not Entry.Target.
; Deferred operand roles retain this identity until register/value selection.
bindOrigin	.block
	moveq #1, d2
	bra.w bindName
	.bend  ; bindOrigin

; Internal canonical spellings are lookup keys, not source qualification.
; Same inputs/results as bind/bindOrigin (D2 scratch). Preserve the writer's
; first-name metadata and existing EXPLICIT flags, including on provider misses.
BIND_ORIGIN_BIT = 0
BIND_CANONICAL_BIT = 1
BIND_UNINDEXED_BIT = 2; internal allocation mode for an overlong lookup candidate
BIND_CANONICAL = 1<<BIND_CANONICAL_BIT
BIND_CANONICAL_ORIGIN = BIND_CANONICAL|(1<<BIND_ORIGIN_BIT)
; The saved binding mode is a big-endian long below the lexical view frame.
BIND_MODE_BYTE = VIEW_SAVED_LONG+3
bindCanonical	.block
	moveq #BIND_CANONICAL, d2
	bra.w bindName
	.bend  ; bindCanonical
bindCanonicalOrigin	.block
	moveq #BIND_CANONICAL_ORIGIN, d2
	bra.w bindName
	.bend  ; bindCanonicalOrigin
; A0/D0=literal section spelling,A1=scope. D0/CCR=status,D1=origin ID,
; D2/A0 scratch; preserve other registers and the writer's lexical environment.
; Complete literal spellings share ordinary identity storage but never mutate
; existing lexical metadata or select value proxies.
bindSectionName	.block
	movem.l a1-a2, -(sp)
	movea.l a1, a2
	move.w layout.State.Current(a2), -(sp)
	move.w layout.State.FirstBound(a2), -(sp)
	move.w layout.State.FirstExplicit(a2), -(sp)
	clr.w layout.State.Current(a2)
	bsr.w bindCanonicalOrigin
	move.w (sp)+, layout.State.FirstExplicit(a2)
	move.w (sp)+, layout.State.FirstBound(a2)
	move.w (sp)+, layout.State.Current(a2)
	movem.l (sp)+, a1-a2
	tst.l d0
	rts
	.bend  ; bindSectionName
; A0/D0=normalized encoding bytes,A1=scope. Allocate a stable global identity
; in a separate non-value namespace; preserve lexical owner and line metadata.
; D0=status,D1=id,D2=zero; D3-D7/A2-A6 preserved, CCR reflects D0.
bindEncodingName	.block
	movem.l d3-d7/a2-a6, -(sp)
	movea.l a1, a6
	move.w layout.State.Current(a6), -(sp)
	move.w layout.State.BindingNamespace(a6), -(sp)
	move.w layout.State.FirstBound(a6), -(sp)
	move.w layout.State.FirstExplicit(a6), -(sp)
	clr.w layout.State.Current(a6)
	move.w #1, layout.State.BindingNamespace(a6)
	bsr.w bindOrigin
	move.w (sp)+, layout.State.FirstExplicit(a6)
	move.w (sp)+, layout.State.FirstBound(a6)
	move.w (sp)+, layout.State.BindingNamespace(a6)
	move.w (sp)+, layout.State.Current(a6)
	clr.l d2
	movem.l (sp)+, d3-d7/a2-a6
	tst.l d0
	rts
	.bend  ; bindEncodingName
; Preparation-only field key for a declared numeric identity.
; A0=scope state,D0=declaration ID. D0/CCR=status,D1=global bare member ID.
; Other registers preserved; lexical/line binding metadata survives lookup.
memberIdentity	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d7
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d2
	move.w records.Entry.Leaf(a3), d2
	moveq #0, d0
	move.w records.Entry.Length(a3), d0
	sub.w d2, d0
	bls.w bad
	move.l d0, -(sp)
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, bad
	move.l (sp)+, d0
	adda.l d2, a0
	; Explicitly qualified declarations may have Leaf=0. Select their last
	; lexical component here, while spelling is still preparation-owned.
	movea.l a0, a2
	move.l d0, d3
component
	cmpi.b #'.', (a2)+
	bne.w nextByte
	movea.l a2, a0
	move.l d3, d0
	subq.l #1, d0
nextByte
	subq.l #1, d3
	bne.w component
	tst.l d0
	beq.w bad
	move.w layout.State.Current(a6), -(sp)
	move.w layout.State.FirstBound(a6), -(sp)
	move.w layout.State.FirstExplicit(a6), -(sp)
	clr.w layout.State.Current(a6)
	movea.l a6, a1
	bsr.w bindOrigin
	move.w (sp)+, layout.State.FirstExplicit(a6)
	move.w (sp)+, layout.State.FirstBound(a6)
	move.w (sp)+, layout.State.Current(a6)
	tst.l d0
	bne.w done
	.VIEW_READ a6, d7, a3, ViewFrame.Entry3, a6, bad
	move.w d1, records.Entry.MemberId(a3)
	.VIEW_WRITE a6, a3, bad
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; memberIdentity
	.priv
bindName	.block
	.HOTSPOT_ENTER #HOTSPOT_SCOPE_BIND
	movem.l d3-d7/a2-a6, -(sp)
	movea.l a1, a6
	move.l d2, -(sp)
	.VIEW_ENTER a6
	moveq #0, d5
	moveq #0, d3
	move.w layout.State.Current(a6), d3
	bsr.w prepareName
	cmpi.l #COMPOSE_OVERFLOW, d0
	beq.w lookupOrigin
	tst.l d0
	bne.w bad
	bra.w metadata
lookupOrigin
	; Keep the occurrence owner and bare leaf for normal ancestor resolution.
	; Internal canonical keys and actual declarations must remain bounded.
	btst #BIND_CANONICAL_BIT, BIND_MODE_BYTE(sp)
	bne.w bad
	bset #BIND_UNINDEXED_BIT, BIND_MODE_BYTE(sp)
metadata
	btst #BIND_CANONICAL_BIT, BIND_MODE_BYTE(sp)
	bne.w find
	tst.w layout.State.FirstBound(a6)
	bne.w find
	move.w #1, layout.State.FirstBound(a6)
	move.w d5, layout.State.FirstExplicit(a6)
find
	btst #BIND_UNINDEXED_BIT, BIND_MODE_BYTE(sp)
	bne.w allocate
	bsr.w resolveName
	beq.w found
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.check
	bne.w bad
allocate
	tst.l d7
	beq.w reserveEntry
	bsr.w composeOwner
	bne.w bad
reserveEntry
	moveq #0, d0
	move.w layout.State.Count(a6), d0
	addq.l #1, d0
	movea.l a6, a0
	bsr.w reserveIdentities
	bne.w bad
	; Lookup bytes can alias a moving first page. Copy before appending.
	movem.l a0-a1, -(sp)
	movea.l a2, a0
	lea BUFFER(a6), a1
	move.l d6, d1
stableName
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w stableName
	lea BUFFER(a6), a2
	movea.l a2, a1
	lea layout.LEXICAL_STATE(a6), a0
	move.l d6, d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	move.l d4, d2
	jsr lexical.appendBoundName
	movem.l (sp)+, a0-a1
	bne.w bad
	move.l d1, d0  ; immutable spelling handle, published with its entry below
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	move.l d1, d2
	movea.l VIEWS(a6), a3
	lea ViewFrame.Entry3+View.Entry(a3), a3
	move.l d2, View.Index-View.Entry(a3)
	move.l d0, records.Entry.Name(a3)
	move.w d6, records.Entry.Length(a3)
	move.w d3, records.Entry.Owner(a3)
	move.w d7, records.Entry.Leaf(a3)
	clr.w records.Entry.Flags(a3)
	tst.w layout.State.BindingNamespace(a6)
	beq.w ordinaryIdentity
	move.w #records.ENCODING_NAME, records.Entry.Flags(a3)
ordinaryIdentity
	clr.w records.Entry.ScopeKind(a3)
	btst #BIND_UNINDEXED_BIT, BIND_MODE_BYTE(sp)
	beq.w kindReady
	move.w #KIND_LOOKUP_ORIGIN, records.Entry.ScopeKind(a3)
kindReady
	clr.w records.Entry.ProxyOriginScope(a3)
	clr.w records.Entry.MemberBase(a3)
	clr.w records.Entry.TemplateModule(a3)
	clr.w records.Entry.TemplateFlags(a3)
	clr.w records.Entry.StatementModule(a3)
	clr.l records.Entry.RegisterName(a3)
	move.w #$ffff, records.Entry.MemberId(a3)
	clr.w records.Entry.OriginalId(a3)
	move.w layout.State.Base(a6), d2
	add.w d1, d2
	move.w d2, records.Entry.Target(a3)
	clr.w records.Entry.Next(a3)
	movem.l d0-d1/a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	movea.l a3, a1
	move.l View.Index-View.Entry(a3), d0
	move.l d4, d1
	jsr lexical.appendBinding
	movem.l (sp)+, d0-d1/a0-a1
	bne.w bad
	addq.w #1, layout.State.Count(a6)
	add.l d6, layout.State.ArenaUsed(a6)
found
	tst.w d5
	beq.w bound
	btst #BIND_CANONICAL_BIT, BIND_MODE_BYTE(sp)
	bne.w bound
	btst #records.EXPLICIT_BIT, records.Entry.Flags+1(a3)
	bne.w bound
	ori.w #EXPLICIT, records.Entry.Flags(a3)
	.VIEW_WRITE a6, a3, bad
bound
	moveq #0, d1
	btst #BIND_ORIGIN_BIT, BIND_MODE_BYTE(sp)
	beq.w canonicalIdentity
	move.l View.Index-View.Entry(a3), d1
	add.w layout.State.Base(a6), d1
	bra.w identityReady
canonicalIdentity
	move.w records.Entry.Target(a3), d1
identityReady
	movea.l d4, a0
	move.l d5, d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	addq.w #4, sp
	movem.l (sp)+, d3-d7/a2-a6
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_SCOPE_BIND
	rts
	.bend  ; bindName

; A3=checked Entry. CCR Z only for an unindexed bounded lookup origin;
; proxy ScopeKind holds an origin index instead. All registers preserved.
lookupOriginEntry	.block
	move.l d0, -(sp)
	move.w records.Entry.Flags(a3), d0
	andi.w #records.IMPORT_PROXY+records.BINDING_PROXY, d0
	bne.w done
	cmpi.w #KIND_LOOKUP_ORIGIN, records.Entry.ScopeKind(a3)
done
	movem.l (sp)+, d0
	rts
	.bend  ; lookupOriginEntry
