; Part of opforge.assembler.symbols.scopes; not an independent module.
; Directive classification and declaration-context template rebinding/visibility.
; Template origins remain distinct from value/declaration facets in the same owner.

	.pub
; A retained body keeps lexical IDs and iterator overlays from its original
; caller. This context belongs to the same live scope session; it owns no arena
; pointers and remains valid when lexical/value storage grows.
CapturedScope	.struct
Base	.word ?
Current	.word ?
Module	.word ?
Visibility	.word ?
Loops	.res layout.State.PendingRepeat+2-layout.State.LoopDepth
MaterializedLoops	.word ?
	.endstruct
CAPTURE_SCOPE_BYTES = CapturedScope.MaterializedLoops+2

; A0=live scope,A1=caller-owned CAPTURE_SCOPE_BYTES. Copy the lexical caller
; context without changing scope, values or output metadata. D0/CCR=status;
; other registers preserved. Forwarding retains this snapshot unchanged.
captureScope	.block
	movem.l d1/a0-a2, -(sp)
	tst.w layout.State.Active(a0)
	beq.w bad
	move.w layout.State.Base(a0), CapturedScope.Base(a1)
	move.w layout.State.Current(a0), CapturedScope.Current(a1)
	move.w MODULE_STATE+modules.State.Active(a0), CapturedScope.Module(a1)
	move.w MODULE_STATE+modules.State.Visibility(a0), CapturedScope.Visibility(a1)
	move.w layout.State.MaterializedLoops(a0), CapturedScope.MaterializedLoops(a1)
	lea CapturedScope.Loops(a1), a2
	lea layout.State.LoopDepth(a0), a0
	move.w #(layout.State.PendingRepeat+2-layout.State.LoopDepth)/2-1, d1
copy
	move.w (a0)+, (a2)+
	dbra d1, copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; captureScope

; A0=live scope,A1=immutable captured context from that session. Apply lexical
; caller ownership and loop overlays while keeping declarations, preparation
; values, import tables and output metadata live. D0/CCR=status; other registers
; preserved. Save the current context separately before nested replay and restore
; it afterward. Invalid session/range metadata leaves scope unchanged.
restoreScope	.block
	movem.l d1/a0-a2, -(sp)
	tst.w layout.State.Active(a0)
	beq.w bad
	move.w CapturedScope.Base(a1), d1
	cmp.w layout.State.Base(a0), d1
	bne.w bad
	move.w CapturedScope.Current(a1), d1
	cmp.w layout.State.Count(a0), d1
	bhi.w bad
	move.w CapturedScope.Module(a1), d1
	cmp.w layout.State.Count(a0), d1
	bhi.w bad
	cmpi.w #modules.PUBLIC, CapturedScope.Visibility(a1)
	bhi.w bad
	cmpi.w #iterators.LIMIT, CapturedScope.Loops(a1)
	bhi.w bad
	move.w CapturedScope.Loops+layout.State.PendingRepeat-layout.State.LoopDepth(a1), d1
	cmp.w layout.State.Count(a0), d1
	bhi.w bad
	move.w CapturedScope.Current(a1), layout.State.Current(a0)
	move.w CapturedScope.Module(a1), MODULE_STATE+modules.State.Active(a0)
	move.w CapturedScope.Visibility(a1), MODULE_STATE+modules.State.Visibility(a0)
	move.w CapturedScope.MaterializedLoops(a1), layout.State.MaterializedLoops(a0)
	lea CapturedScope.Loops(a1), a2
	lea layout.State.LoopDepth(a0), a0
	move.w #(layout.State.PendingRepeat+2-layout.State.LoopDepth)/2-1, d1
copy
	move.w (a2)+, (a0)+
	dbra d1, copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; restoreScope

; A0=owned directive leaf,D0=bytes. Classify using the same table as numeric
; preparation, without allocating an identity. D0/CCR=KEY_* or zero; other
; registers preserved. Input must be a bounded TKVM identifier spelling.
classifySpelling	.block
	movem.l d1-d4/a0-a3, -(sp)
	move.l d0, d4
	bsr.w matchKeyword
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; classifySpelling

; A0=scope state,D0=numeric directive ID. D0=KEY_* or zero; other
; registers preserved. Classification reads only the bound numeric name.
classifyDirective	.block
	move.l a6, -(sp)
	movea.l a0, a6
	bsr.w keyword
	movea.l (sp)+, a6
	tst.l d0
	rts
	.bend  ; classifyDirective
	.include "scope_template_origin.i"

; A0=scope state,D0=definition-time source ID,D1=original qualifier.
; D0/CCR=status,D1=call-scope ID. Qualified names retain their identity;
; unqualified source names bind from their lexical leaf in the active scope.
; Other registers preserved. Package and encoding IDs are returned unchanged.
rebindLocal	.block
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w rebindSource
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; rebindLocal

; Same ABI as rebindLocal, for value-bearing argument tokens only. Active
; iterator overlays precede ordinary argument hygiene; declaration heads keep
; the existing rebindLocal policy. Both paths share one leaf/binding owner.
rebindArgument	.block
	move.l d2, -(sp)
	moveq #1, d2
	bsr.w rebindSource
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; rebindArgument
	.priv
rebindSource	.block
	movem.l d2-d5/a0-a3/a6, -(sp)
	movea.l a0, a6
	move.l d2, -(sp)
	.VIEW_ENTER a6
	move.l d0, d5
	sub.w layout.State.Base(a6), d5
	bcs.w unchanged
	cmp.w layout.State.Count(a6), d5
	bhs.w badRebind
	.VIEW_READ a6, d5, a3, ViewFrame.Entry3, a6, badRebind
	tst.w d1
	beq.w bareOrigin
	movea.l a3, a0
	bsr.w templateOriginEntry
	bne.w unchanged
	; Explicitly qualified body names select the original spelling identity.
	; Declarations must never claim the unindexed hygiene metadata alias.
	moveq #0, d0
	move.w records.Entry.OriginalId(a3), d0
	move.l d0, d2
	sub.w layout.State.Base(a6), d2
	bcs.w badRebind
	cmp.w layout.State.Count(a6), d2
	bhs.w badRebind
	bra.w unchanged
bareOrigin
	; Encoding identities are global non-value names. Macro hygiene must
	; preserve their facet and ID instead of creating a call-local symbol.
	btst #records.ENCODING_NAME_HIGH_BIT, records.Entry.Flags(a3)
	bne.w unchanged
	move.l records.Entry.RegisterName(a3), d4
	moveq #0, d2
	move.w records.Entry.Leaf(a3), d2
	moveq #0, d0
	move.w records.Entry.Length(a3), d0
	sub.w d2, d0
	beq.w badRebind
	move.l d0, -(sp)
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, badRebind
	adda.l d2, a0
	move.l (sp)+, d0
	movea.l a6, a1
	tst.l d4
	bne.w candidateBinding
	tst.b VIEW_SAVED_LONG+3(sp)  ; this routine's saved argument policy
	beq.w ordinaryBinding
	move.l d0, d5
	bsr.w probeIterator
	beq.w rebindDone
	move.l d5, d0
ordinaryBinding
	bsr.w bind
	bra.w rebindDone
candidateBinding
	; Preserve the established candidate provenance and iterator priority.
	move.l d0, d5
	bsr.w probeIterator
	beq.w attachCandidate
	move.l d5, d0
	bsr.w bindOrigin
	bne.w badRebind
attachCandidate
	move.l d1, -(sp)
	move.l d1, d0
	move.l d4, d1
	swap d1
	andi.l #$ffff, d1
	subq.w #1, d1
	move.l d4, d2
	lsr.w #8, d2
	andi.l #$ff, d2
	movea.l a6, a0
	bsr.w attachRegister
	move.l (sp)+, d1
	tst.l d0
	bne.w badRebind
	bra.w rebindDone
unchanged
	move.l d0, d1
	moveq #0, d0
	bra.w rebindDone
badRebind
	moveq #1, d0
rebindDone
	.VIEW_LEAVE a6
	addq.l #4, sp
	movem.l (sp)+, d2-d5/a0-a3/a6
	tst.l d0
	rts
	.bend  ; rebindSource
	.pub

; A0=scope state,D0=bound name ID. D0/CCR=status,D1=folded final-component
; bucket (0..255). This is a candidate key, never a visibility decision.
; Entry.Leaf denotes binding context, so explicit qualification is scanned here.
templateKey	.block
	movem.l d2-d4/a0-a2/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	andi.l #$ffff, d0
	.VIEW_READ a6, d0, a1, ViewFrame.Entry3, a6, bad
	moveq #0, d2
	move.w records.Entry.Length(a1), d2
	beq.w bad
	.VIEW_NAME a6, a1, a2, ViewFrame.Name0, a6, bad
	movea.l a2, a0
	move.l d2, d0
	bsr.w templateSpellingKey
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d4/a0-a2/a6
	tst.l d0
	rts
	.bend  ; templateKey

; A0/D0=nonempty bounded spelling/bytes. D1=folded final-component bucket.
; Scratch D0/D2/D4/A0. Bound names and unbound calls must use the same key.
templateSpellingKey	.block
	moveq #0, d2
scan
	moveq #0, d1
	move.b (a0)+, d1
	cmpi.b #'.', d1
	beq.w component
	bsr.w fold
	move.l d2, d4
	lsl.l #5, d2
	add.l d4, d2
	eor.l d1, d2
	bra.w next
component
	moveq #0, d2
next
	subq.l #1, d0
	bne.w scan
	move.l d2, d1
	andi.l #255, d1
	rts
	.bend  ; templateSpellingKey

; Read-only selected-name hint. The import resolver remains authoritative.
; A0=scope state,D0=call ID. D0/CCR=status,D1=selected definition ID.
templateAliasTarget	.block
	move.l d2, -(sp)
	move.l d0, d2
	bsr.w templateOriginTarget
	beq.w done
	move.l d2, d0
	jsr imports.templateAliasTarget
done
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; templateAliasTarget

; A0=scope state,D0=call ID,D1=definition ID. A read-only candidate check
; prevents ordinary dot directives from allocating import proxies. Selected
; per-item aliases may have a different leaf than their definition.
; D0/CCR=zero on a matching leaf or selected alias; other registers preserved.
templateCandidate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.w d0, d4
	move.w d1, d5
	bsr.w templateLeafEqual
	beq.w candidateFound
	moveq #0, d0
	move.w d4, d0
	moveq #0, d1
	move.w d5, d1
	movea.l a6, a0
	jsr imports.templateAliasCandidate
	beq.w candidateFound
	bra.w candidateMissing
candidateFound
	moveq #0, d0
	bra.w candidateDone
candidateMissing
	moveq #1, d0
candidateDone
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; templateCandidate

; A0=scope state,D0/D1=numeric name IDs. Compare folded leaf bytes.
; D0/CCR=zero on equal leaves; other registers preserved.
templateLeafEqual	.block
	movem.l d1-d5/a0-a3/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	sub.w layout.State.Base(a6), d0
	bcs.w leafMissing
	cmp.w layout.State.Count(a6), d0
	bhs.w leafMissing
	sub.w layout.State.Base(a6), d1
	bcs.w leafMissing
	cmp.w layout.State.Count(a6), d1
	bhs.w leafMissing
	andi.l #$ffff, d0
	andi.l #$ffff, d1
	.VIEW_READ a6, d0, a2, ViewFrame.Entry3, a6, leafMissing
	.VIEW_READ a6, d1, a3, ViewFrame.Entry4, a6, leafMissing
	moveq #0, d2
	move.w records.Entry.Length(a2), d2
	moveq #0, d3
	move.w records.Entry.Length(a3), d3
	.VIEW_NAME a6, a2, a0, ViewFrame.Name0, a6, leafMissing
	.VIEW_NAME a6, a3, a1, ViewFrame.Name1, a6, leafMissing
	; Entry.Leaf is the first binding context, not necessarily the final
	; component of an explicitly qualified import alias.
	moveq #0, d4
	moveq #0, d5
scanCallLeaf
	cmp.l d2, d4
	bhs.w callLeafReady
	cmpi.b #'.', 0(a0, d4.w)
	bne.w nextCallLeaf
	move.l d4, d5
	addq.l #1, d5
nextCallLeaf
	addq.l #1, d4
	bra.w scanCallLeaf
callLeafReady
	adda.l d5, a0
	sub.l d5, d2
	moveq #0, d4
	moveq #0, d5
scanDefinitionLeaf
	cmp.l d3, d4
	bhs.w definitionLeafReady
	cmpi.b #'.', 0(a1, d4.w)
	bne.w nextDefinitionLeaf
	move.l d4, d5
	addq.l #1, d5
nextDefinitionLeaf
	addq.l #1, d4
	bra.w scanDefinitionLeaf
definitionLeafReady
	adda.l d5, a1
	sub.l d5, d3
	cmp.l d3, d2
	bne.w leafMissing
	tst.l d2
	beq.w leafMissing
leafCompare
	moveq #0, d1
	move.b (a0)+, d1
	bsr.w fold
	move.w d1, d4
	moveq #0, d1
	move.b (a1)+, d1
	bsr.w fold
	cmp.b d1, d4
	bne.w leafMissing
	subq.w #1, d2
	bne.w leafCompare
	moveq #0, d0
	bra.w leafDone
leafMissing
	moveq #1, d0
leafDone
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d5/a0-a3/a6
	tst.l d0
	rts
	.bend  ; templateLeafEqual

; A0=scope state,D0=call name ID,D1=definition name ID.
; D0/CCR=zero when visible, D1=ancestor distance (nearest is zero).
; Only an unqualified call may search lexical ancestors; exact IDs also match.
; Other registers preserved.
templateDistance	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	cmp.w d1, d0
	beq.w exact
	moveq #0, d6
	move.w d0, d6
	sub.w layout.State.Base(a6), d6
	bcs.w missing
	cmp.w layout.State.Count(a6), d6
	bhs.w missing
	moveq #0, d7
	move.w d1, d7
	sub.w layout.State.Base(a6), d7
	bcs.w missing
	cmp.w layout.State.Count(a6), d7
	bhs.w missing
	.VIEW_READ a6, d6, a4, ViewFrame.Entry3, a6, missing
	.VIEW_READ a6, d7, a5, ViewFrame.Entry4, a6, missing
	tst.w records.Entry.Leaf(a4)
	beq.w missing  ; an explicitly qualified call needs an exact ID
	moveq #0, d2
	move.w records.Entry.Length(a4), d2
	sub.w records.Entry.Leaf(a4), d2
	moveq #0, d3
	move.w records.Entry.Length(a5), d3
	sub.w records.Entry.Leaf(a5), d3
	cmp.w d3, d2
	bne.w missing
	.VIEW_NAME a6, a4, a2, ViewFrame.Name0, a6, missing
	moveq #0, d1
	move.w records.Entry.Leaf(a4), d1
	adda.l d1, a2
	.VIEW_NAME a6, a5, a3, ViewFrame.Name1, a6, missing
	moveq #0, d1
	move.w records.Entry.Leaf(a5), d1
	adda.l d1, a3
compareTemplateLeaf
	moveq #0, d1
	move.b (a2)+, d1
	bsr.w fold
	move.w d1, d6
	moveq #0, d1
	move.b (a3)+, d1
	bsr.w fold
	cmp.b d1, d6
	bne.w missing
	subq.w #1, d2
	bne.w compareTemplateLeaf
	moveq #0, d4
	move.w records.Entry.Owner(a4), d4
	moveq #0, d5
	move.w records.Entry.Owner(a5), d5
	moveq #0, d1
templateAncestor
	cmp.w d5, d4
	beq.w foundTemplate
	tst.w d4
	beq.w missing
	moveq #0, d0
	move.w d4, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a0, ViewFrame.Entry5, a6, missing
	move.w records.Entry.Owner(a0), d4
	addq.w #1, d1
	bra.w templateAncestor
exact
	move.w d1, d0
	moveq #0, d1
	sub.w layout.State.Base(a6), d0
	bcs.w missing
	cmp.w layout.State.Count(a6), d0
	bhs.w missing
	andi.l #$ffff, d0
	.VIEW_READ a6, d0, a0, ViewFrame.Entry5, a6, missing
	move.w records.Entry.TemplateModule(a0), d0
	beq.w foundTemplate  ; global template
	cmp.w MODULE_STATE+modules.State.Active(a6), d0
	bne.w missing
foundTemplate
	moveq #0, d0
	bra.w templateDone
missing
	moveq #1, d0
	moveq #-1, d1
templateDone
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; templateDistance

; A0=imports.TemplateExposureFrame. Independent module-flat statement exposure;
; ordinary macro/segment lexical distance remains owned above.
templateExposure	.block
	jmp imports.templateExposure
	.bend  ; templateExposure

; A0=template name token,A1=scope state. Declare the independent template
; facet of a lexical identity; the body remains in binary_templates.
; D0/CCR=status; other registers preserved.
declareTemplate	.block
	movem.l d1/a0-a1/a3/a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	cmpi.b #1, 3(a0)
	bhi.w templateBad
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w templateBad
	cmp.w layout.State.Count(a6), d0
	bhs.w templateBad
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, templateBad
	bsr.w lookupOriginEntry
	beq.w templateBad
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a3)
	bne.w templateBad
	ori.w #records.TEMPLATE_DECLARED, records.Entry.TemplateFlags(a3)
	movea.l a3, a1
	lea MODULE_STATE(a6), a0
	jsr modules.claimTemplate
	.VIEW_WRITE a6, a3, templateBad
	moveq #0, d0
	bra.w templateDeclared
templateBad
	moveq #1, d0
templateDeclared
	.VIEW_LEAVE a6
	movem.l (sp)+, d1/a0-a1/a3/a6
	tst.l d0
	rts
	.bend  ; declareTemplate

; A0=four-byte call-name token,A1=scope state. Resolve an imported template
; without changing the caller's record. D0/CCR=status,D1=definition ID.
; Other registers preserved.
resolveTemplate	.block
	moveq #0, d0
	bra.w routeTemplate
	.bend  ; resolveTemplate

; Probe existing definitions only, with the same origin and import policy.
probeTemplate	.block
	moveq #1, d0
	bra.w routeTemplate
	.bend  ; probeTemplate

	.priv
routeTemplate	.block
	movem.l d2/a0-a2, -(sp)
	move.l d0, -(sp)
	subq.l #4, sp
	move.l (a0), (sp)
	moveq #0, d0
	move.w source.NameToken.Id(sp), d0
	movea.l a1, a0
	bsr.w templateOriginTarget
	bne.w ordinaryOrigin
	move.w d1, source.NameToken.Id(sp)
ordinaryOrigin
	movea.l sp, a0
	lea bindCanonical, a2
	move.l 4(sp), d0
	beq.w route
	lea lookupTemplate, a2
route
	jsr imports.resolveTemplate
	tst.b source.NameToken.Qualifier(sp)
	beq.w done
	tst.l d0
	bne.w local
	cmp.w source.NameToken.Id(sp), d1
	bne.w done  ; a selected alias or hygiene origin already resolved
	movea.l a1, a0
	bsr.w exactCurrentTemplate
	bne.w otherModule
local
	movea.l sp, a0
	bsr.w lookupModuleTemplate
	bra.w done
otherModule
	moveq #0, d0  ; keep an authorized full import spelling
done
	addq.l #8, sp
	movem.l (sp)+, d2/a0-a2
	tst.l d0
	rts
	.bend  ; routeTemplate

; A0=scope,D1=canonical target from import routing. D0/CCR=0 iff
; the target belongs to the active module. Preserve the returned ID.
exactCurrentTemplate	.block
	movem.l a0-a2/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	moveq #0, d0
	move.w d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w absent
	cmp.w layout.State.Count(a6), d0
	bhs.w absent
	.VIEW_READ a6, d0, a2, ViewFrame.Entry3, a6, absent
	move.w MODULE_STATE+modules.State.Active(a6), d0
	beq.w absent
	cmp.w records.Entry.TemplateModule(a2), d0
	bne.w absent
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, a0-a2/a6
	tst.l d0
	rts
	.bend  ; exactCurrentTemplate

; A0=explicit name token,A1=scope state. Probe the same numeric name index
; at the active module root. An explicitly dotted suffix never searches
; lexical ancestors. No name, value, or provider facet is published.
; D0/CCR=status,D1=canonical local template ID; other registers kept.
lookupModuleTemplate	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a1, a6
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	.VIEW_ENTER a6
	sub.w layout.State.Base(a6), d0
	bcs.w missing
	cmp.w layout.State.Count(a6), d0
	bhs.w missing
	.VIEW_READ a6, d0, a4, ViewFrame.Entry4, a6, missing
	moveq #0, d6
	move.w records.Entry.Length(a4), d6
	beq.w missing
	moveq #0, d3
	move.w MODULE_STATE+modules.State.Active(a6), d3
	beq.w missing
	subq.w #1, d3
	.VIEW_READ a6, d3, a3, ViewFrame.Entry3, a6, missing
	; Append the existing qualified suffix below the active module path.
	lea layout.LEXICAL_STATE(a6), a0
	move.l records.Entry.Name(a4), d0
	jsr lexical.namePath
	bne.w missing
	move.l d1, d7
	move.l records.Entry.Name(a3), d0
	jsr lexical.namePath
	bne.w missing
	move.l d1, d2
	move.l d7, d0
	moveq #0, d1
	jsr lexical.rebase
	bne.w missing
	tst.l d1
	beq.w missing
	move.l d1, d0
	moveq #0, d1
	move.w layout.State.BindingNamespace(a6), d1
	jsr lexical.lookupPath
	bne.w missing
	tst.l d1
	beq.w missing
	subq.l #1, d1
	.VIEW_READ a6, d1, a3, ViewFrame.Entry3, a6, missing
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a3)
	beq.w missing
	move.w MODULE_STATE+modules.State.Active(a6), d0
	cmp.w records.Entry.TemplateModule(a3), d0
	bne.w missing
	move.l View.Index-View.Entry(a3), d1
	add.w layout.State.Base(a6), d1
	moveq #0, d0
	bra.w done
missing
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; lookupModuleTemplate

; Lookup-only canonical binder. Import routing checks the declaration facet.
; Missing keys return ID zero so a wildcard scan can continue.
lookupTemplate	.block
	movem.l d3-d7/a2-a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	movea.l a0, a2
	move.l d0, d6
	bsr.w lookup
	bne.w missing
	move.l View.Index-View.Entry(a3), d1
	add.w layout.State.Base(a6), d1
	bra.w done
missing
	moveq #0, d1
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d3-d7/a2-a6
	moveq #imports.RESOLVED_LOOKUP, d0
	rts
	.bend  ; lookupTemplate
