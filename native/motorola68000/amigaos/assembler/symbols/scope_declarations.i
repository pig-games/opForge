; Part of opforge.assembler.symbols.scopes; not an independent module.
; Module authorization, labels/repetition and lexical scope declarations.
; Declarations use the same lexical owner and visibility rules as ordinary binding.

; Classify the whole statement before declaring an optional label. Module
; boundary directives and .end may carry labels without becoming outside content.
; A0=normalized record,A6=state. D0/CCR=status; other registers preserved.
authorizeLine	.block
	movem.l d1-d2/a0-a1, -(sp)
	moveq #0, d1
	move.b (a0), d1
	addq.w #1, d1
	cmpi.w #4, d1
	beq.w ok
	move.w #1, layout.State.FileContent(a6)
	movea.l a0, a1
	adda.w d1, a1
	addq.l #4, a0
	cmpi.w #9, d1
	blo.w content
	cmpi.b #1, (a0)
	bhi.w directive
	cmpi.b #5, 4(a0)
	bne.w content
	addq.l #5, a0
directive
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #5, d0
	blo.w content
	cmpi.b #7, (a0)
	bne.w content
	tst.b 4(a0)
	bne.w content
	moveq #0, d0
	move.w 2(a0), d0
	bsr.w keyword
	cmpi.l #KEY_MODULE, d0
	beq.w ok
	cmpi.l #KEY_ENDMODULE, d0
	beq.w ok
	cmpi.l #KEY_END, d0
	beq.w ok
content
	lea MODULE_STATE(a6), a0
	jsr modules.content
	bra.w done
ok
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; authorizeLine

; A0=directive,A4=end,A6=scope state. Validate the single dotted module name,
; then delegate identity, prefix construction and ownership to modules.
; D0/CCR=status; other registers preserved.
openModule	.block
	movem.l d1-d3/a0-a4, -(sp)
	tst.w layout.State.Current(a6)
	bne.w bad
	addq.l #5, a0
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w bad
	cmpi.b #1, (a0)
	bhi.w bad
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	lea layout.LEXICAL_STATE(a6), a1
	suba.l a2, a2
	movea.l a6, a3
	lea bind, a4
	lea MODULE_STATE(a6), a0
	jsr modules.open
	bne.w bad
	move.w modules.State.Active(a0), layout.State.Current(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a4
	tst.l d0
	rts
	.bend  ; openModule

; Canonical column-one Identifier/Register prefixes are labels regardless of
; instruction spelling. A0=record,D0=capacity,A6=state. D0/CCR=status;
; D1-D3/A1-A2 scratch. Normalize in place only after proving one spare byte.
; Assignment syntax keeps its existing indentation-independent behavior.
normalizeLabel	.block
	moveq #0, d1
	move.b (a0), d1
	addq.w #1, d1
	cmpi.w #4, d1
	blo.w bad
	cmp.l d0, d1
	bhi.w bad
	cmpi.w #4, d1
	beq.w ok
	cmpi.b #1, 4(a0)
	bhi.w ok
	cmpi.w #8, d1
	blo.w bad
	cmpi.w #9, d1
	blo.w indentation
	cmpi.b #34, 8(a0)
	beq.w ok
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 8(a0)
	beq.w ok
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 8(a0)
	beq.w ok
	cmpi.b #source.TOKEN_IGNORED_DECLARATION, 8(a0)
	beq.w ok
	cmpi.b #source.TOKEN_UPDATE_FIRST, 8(a0)
	blo.w prefixLabel
	cmpi.b #source.TOKEN_UPDATE_LAST, 8(a0)
	bls.w ok
prefixLabel
	cmpi.b #5, 8(a0)
	bne.w indentation
	tst.b 1(a0)
	bne.w bad
	bra.w ok
indentation
	tst.b 1(a0)
	bne.w ok  ; operands, including dotted calls, belong to preparation/selection
	moveq #0, d2
	move.w 5(a0), d2
	cmp.w layout.State.Base(a6), d2
	blo.w bad  ; package-reserved label names remain outside the native subset
	cmpi.w #256, d1
	bhs.w bad
	cmp.l d0, d1
	bhs.w bad
	movea.l a0, a1
	adda.l d1, a1
	movea.l a1, a2
	addq.l #1, a2
	move.l d1, d2
	subq.l #8, d2
	beq.w colon
shift
	move.b -(a1), -(a2)
	subq.l #1, d2
	bne.w shift
colon
	move.b #5, 8(a0)
	addq.b #1, (a0)
	bra.w ok
ok
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; normalizeLabel

; A6=scope state. Create a preparation-only anonymous lexical identity.
; The spelling cannot occur in TKVM source; only its numeric identity survives.
; D0/CCR=status; other registers preserved. No reachability marker is emitted.
anonymousRepeat	.block
	movem.l d1-d7/a0-a5, -(sp)
	.VIEW_ENTER a6
	subq.l #6, sp
	movea.l sp, a0
	move.b #'#', (a0)+
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	moveq #3, d2
hexDigit
	rol.w #4, d1
	move.w d1, d3
	andi.w #15, d3
	addi.b #'0', d3
	cmpi.b #'9', d3
	bls.w digitReady
	addq.b #7, d3
digitReady
	move.b d3, (a0)+
	dbra d2, hexDigit
	movea.l sp, a0
	moveq #5, d0
	movea.l a6, a1
	bsr.w bind
	bne.w done
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	bsr.w lookupOriginEntry
	beq.w bad
	move.w #KIND_NAMESPACE, records.Entry.ScopeKind(a3)
	.VIEW_WRITE a6, a3, bad
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	addq.w #1, d0
	move.w d0, layout.State.Current(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #6, sp
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; anonymousRepeat

; Shared scope-open boundary. A0=directive,A4=end,A5=record,A6=state,
; D7=optional parent-scope label ID (-1 absent), D2=kind. D0/CCR=status;
; D1/D3/A0/A3 scratch. Namespace identity is independent of DECLARED: an
; operand opener creates no value, and can reopen a path or share a symbol name.
openScope	.block
	move.l d7, d3
	bra.w operand
; A suppressed label can name the scope without being declared as a value.
lexicalName
	move.l d7, d3
	moveq #-1, d7
operand
	addq.l #5, a0
	cmpa.l a4, a0
	beq.w labelScope
	cmpi.w #KIND_NAMESPACE, d2
	bne.w bad
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	bne.w bad
	cmpi.b #source.TOKEN_NAME_MAX, source.NameToken.Kind(a0)
	bhi.w bad
	moveq #0, d3
	move.w source.NameToken.Id(a0), d3
	moveq #0, d1
	move.b source.NameToken.Qualifier(a0), d1
	cmpi.b #1, d1
	bhi.w bad
	bra.w label
labelScope
	move.w layout.State.FirstExplicit(a6), d1
	tst.l d3
	bpl.w label
	cmpi.w #KIND_BLOCK, d2
	bne.w bad
	; Reuse the bounded anonymous identity allocator. Re-enter through the
	; common scope metadata path so parent/kind/visibility match named blocks.
	moveq #0, d3
	move.w layout.State.Current(a6), d3
	bsr.w anonymousRepeat
	bne.w bad
	moveq #0, d0
	move.w layout.State.Current(a6), d0
	beq.w bad
	subq.w #1, d0
	move.w d3, layout.State.Current(a6)
	move.l d0, d3
	add.w layout.State.Base(a6), d3
	bra.w enter
label
	; D1.W describes the scope spelling, independent of any address label.
	tst.l d7
	bmi.w noLabel
	lea source.RECORD_HEADER_BYTES(a5), a0
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.NAME_TOKEN_BYTES(a0)
	beq.w labelReady
	move.l d1, -(sp)
	bsr.w declare
	movem.l (sp)+, d1
	bne.w bad
labelReady
	move.b #8, (a5)
	move.b #5, 8(a5)
	bra.w named
noLabel
	move.b #3, (a5)
named
	tst.w d1
	beq.w enter
	cmpi.w #KIND_NAMESPACE, d2
	bne.w bad
	bra.w openNamespacePath
enter
	bsr.w scopeEntry
	bne.w bad
	; Only opening a path owns its parent metadata. A later qualified value
	; declaration must not change an existing namespace's lexical parent.
	move.w layout.State.Current(a6), records.Entry.Owner(a3)
	lea MODULE_STATE(a6), a0
	move.w modules.State.Visibility(a0), d1
	lsl.w #8, d1
	or.w d2, d1
	cmpi.w #KIND_BLOCK, d2
	bne.w kindReady
	btst #LEXICAL_BLOCK_BIT, d5
	beq.w kindReady
	ori.w #records.HYGIENE_SCOPE, d1
kindReady
	move.w d1, records.Entry.ScopeKind(a3)
	.VIEW_WRITE a6, a3, bad
	move.l View.Index-View.Entry(a3), d0
	addq.w #1, d0
	move.w d0, layout.State.Current(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; openScope

; D3=absolute scope ID, A6=state. D0/CCR=status, A3=checked entry.
scopeEntry	.block
	move.l d3, d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	bsr.w lookupOriginEntry
	beq.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; scopeEntry

; D3=qualified source ID, A6=state. Same outputs as openScope.
; Each component is relative to the preceding scope. Keep the original
; spelling in this view while the ordinary binder grows the lexical store.
openNamespacePath	.block
	movem.l d2/d4/a1-a2/a4, -(sp)
	bsr.w scopeEntry
	bne.w bad
	.VIEW_NAME a6, a3, a2, ViewFrame.Name1, a6, bad
	movea.l a2, a4
	adda.w records.Entry.Length(a3), a4
	moveq #KIND_NAMESPACE, d4
component
	movea.l a2, a0
scan
	cmpa.l a4, a2
	beq.w bindPart
	cmpi.b #'.', (a2)
	beq.w bindPart
	addq.l #1, a2
	bra.w scan
bindPart
	move.l a2, d0
	sub.l a0, d0
	beq.w bad
	movea.l a6, a1
	bsr.w bindCanonicalOrigin
	bne.w bad
	move.l d1, d3
	move.l d4, d2
	bsr.w openScope.enter
	bne.w bad
	cmpa.l a4, a2
	beq.w done
	moveq #KIND_NAMESPACE_PART, d4
	addq.l #1, a2
	bra.w component
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/d4/a1-a2/a4
	tst.l d0
	rts
	.bend  ; openNamespacePath

; Same line/state inputs as openScope, D2=expected kind. D0/CCR=status;
; A0/A3 scratch. Kind lives in the otherwise unused entry word; no extra table.
closeScope	.block
	tst.l d7
	bpl.w bad
	addq.l #5, a0
	cmpa.l a4, a0
	bne.w bad
	moveq #0, d0
	move.w layout.State.Current(a6), d0
checkKind
	tst.w d0
	beq.w bad
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w records.Entry.ScopeKind(a3), d0
	andi.w #records.SCOPE_KIND_MASK, d0
	cmp.w d0, d2
	beq.w close
	; A dotted opener adds lexical parents, but only one visibility frame.
	cmpi.w #KIND_NAMESPACE, d2
	bne.w bad
	cmpi.w #KIND_NAMESPACE_PART, d0
	bne.w bad
	move.w records.Entry.Owner(a3), d0
	bra.w checkKind
close
	move.w records.Entry.ScopeKind(a3), d0
	lsr.w #8, d0
	move.l a0, -(sp)
	lea MODULE_STATE(a6), a0
	move.w d0, modules.State.Visibility(a0)
	movea.l (sp)+, a0
	move.w records.Entry.Owner(a3), layout.State.Current(a6)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; closeScope

; A0=normalized address label,A5=record,A6=scope. Retain a conditional
; first address candidate or share the name with an existing readonly value.
; D0/CCR=status. The final label-only record retains that role for layout.
declareDeferredNamespaceLabel	.block
	movem.l d2/a3, -(sp)
	cmpi.b #1, source.NameToken.Qualifier(a0)
	bhi.w bad
	moveq #0, d2
	move.w 1(a0), d2
	sub.w layout.State.Base(a6), d2
	bcs.w bad
	cmp.w layout.State.Count(a6), d2
	bhs.w bad
	.VIEW_READ a6, d2, a3, ViewFrame.Entry3, a6, bad
	bsr.w lookupOriginEntry
	beq.w bad
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	bne.w existing
	bsr.w declare
	bne.w done
	.VIEW_READ a6, d2, a3, ViewFrame.Entry3, a6, bad
	ori.w #records.CONDITIONAL_VALUE, records.Entry.Flags(a3)
	.VIEW_WRITE a6, a3, bad
	bra.w good
existing
	move.w records.Entry.Flags(a3), d0
	andi.w #records.MUTABLE+records.STRUCT_TYPE+records.LABEL_VALUE+records.CONDITIONAL_VALUE+records.COMPOUND_LABEL, d0
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a3
	tst.l d0
	rts
	.bend  ; declareDeferredNamespaceLabel

	.pub
; A0=scope,D1=private capture-slot identity. Mark its lexical value owner
; without publishing a preparation-time scalar. D0/CCR=status; others kept.
declareLocalSlot	.block
	movem.l d1/a0/a3/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	subq.l #6, sp
	movea.l sp, a0
	clr.b source.NameToken.Kind(a0)
	move.w d1, source.NameToken.Id(a0)
	clr.b source.NameToken.Qualifier(a0)
	move.b #source.TOKEN_MUTABLE_DECLARATION, source.NAME_TOKEN_BYTES(a0)
	bsr.w declare
	addq.l #6, sp
	.VIEW_LEAVE a6
	movem.l (sp)+, d1/a0/a3/a6
	tst.l d0
	rts
	.bend  ; declareLocalSlot
	.priv

; A0=name token, A6=state. D0/status, D1/A3 scratch; other registers kept.
declare	.block
	cmpi.b #1, 3(a0)
	bhi.w bad
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d1
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	bsr.w lookupOriginEntry
	beq.w bad
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	beq.w firstDeclaration
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w ignored
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, 4(a0)
	beq.w conditionalCandidate
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	bne.w bad
	; Retained branches validate replacement ownership only when selected.
	; Keep readonly metadata intact; runtime mutable execution rejects it.
	tst.w layout.State.Deferred(a6)
	bne.w deferredReplacement
	btst #records.MUTABLE_BIT-8, records.Entry.Flags(a3)
	beq.w bad
deferredReplacement
	clr.b 3(a0)
	moveq #0, d0
	rts
conditionalCandidate
	; Branches and unmaterialized loops may contain alternative definitions.
	; Keep their shared lexical ID; replay rejects duplicate actual executions.
	tst.w layout.State.Deferred(a6)
	bne.w conditionalOwnership
	move.w layout.State.LoopDepth(a6), d0
	cmp.w layout.State.MaterializedLoops(a6), d0
	bne.w conditionalOwnership
	move.l a0, -(sp)
	lea layout.ITERATOR_STATE(a6), a0
	jsr iterators.scoped
	movea.l (sp)+, a0
	beq.w conditionalOwnership
	tst.w layout.State.LoopDepth(a6)
	bne.w bad
conditionalOwnership
	btst #records.MUTABLE_BIT-8, records.Entry.Flags(a3)
	bne.w bad
	tst.w layout.State.Deferred(a6)
	bne.w candidate
	move.w layout.State.LoopDepth(a6), d0
	cmp.w layout.State.MaterializedLoops(a6), d0
	bne.w candidate
	move.w records.Entry.Flags(a3), d0
	andi.w #records.CONDITIONAL_VALUE, d0
	beq.w bad
candidate
	ori.w #records.CONDITIONAL_VALUE, records.Entry.Flags(a3)
	clr.b 3(a0)
	.VIEW_WRITE a6, a3, bad
	moveq #0, d0
	rts
ignored
	move.b #source.TOKEN_IGNORED_DECLARATION, 4(a0)
	clr.b 3(a0)
	moveq #0, d0
	rts
firstDeclaration
	clr.b 3(a0)
	move.w layout.State.DeclarationFlags+2(a6), d0
	ori.w #DECLARED, d0
	or.w d0, records.Entry.Flags(a3)
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, 4(a0)
	bne.w declarationKind
	tst.w layout.State.Deferred(a6)
	bne.w firstControlled
	move.w layout.State.LoopDepth(a6), d0
	cmp.w layout.State.MaterializedLoops(a6), d0
	beq.w declarationKind
firstControlled
	ori.w #records.CONDITIONAL_VALUE, records.Entry.Flags(a3)
declarationKind
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w mutableOwnership
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	bne.w ownershipReady
mutableOwnership
	ori.w #records.MUTABLE, records.Entry.Flags(a3)
ownershipReady
	.VIEW_WRITE a6, a3, bad
	; Only declarations collectible by scoped replay need global field keys.
	; Ordinary files retain their existing identity count and binding cost.
	move.l a0, -(sp)
	lea layout.ITERATOR_STATE(a6), a0
	jsr iterators.scoped
	movea.l (sp)+, a0
	bne.w declarationOwnership
	movem.l d1-d2/a0-a3, -(sp)
	moveq #0, d0
	move.w 1(a0), d0
	movea.l a6, a0
	bsr.w memberIdentity
	movem.l (sp)+, d1-d2/a0-a3
	tst.l d0
	bne.w bad
	move.l View.Index-View.Entry(a3), d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
declarationOwnership
	move.l d1, d0
	move.l a0, -(sp)
	lea MODULE_STATE(a6), a0
	jsr modules.claim
	movea.l (sp)+, a0
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; declare

