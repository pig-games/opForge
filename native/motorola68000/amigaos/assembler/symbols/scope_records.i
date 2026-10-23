; Part of opforge.assembler.symbols.scopes; not an independent module.
; Ordinary record lowering, earlier references and update visibility.
; Record IDs share the session identity space; VIEW copies never survive their frame.

	.pub

; A0=writer record, A1=state, D0=record buffer capacity. Normalize labels,
; mark declarations/references and consume scope
; directives before expression preparation. Named blocks lower to entry labels;
; close directives lower to empty records. D0/CCR=status, other registers kept.
line	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	clr.w layout.State.PendingRepeat(a6)
	movea.l a0, a5
	move.l d0, d4
	moveq #0, d5
	move.b 1(a5), d5
	andi.w #LEXICAL_BLOCK, d5
	andi.b #255-LEXICAL_BLOCK, 1(a5)
	tst.w layout.State.Ended(a6)
	bne.w empty
	bsr.w normalizeLabel
	bne.w bad
	bsr.w authorizeLine
	bne.w bad
	movea.l a5, a0
	movea.l a6, a1
	movea.l a6, a2
	adda.l #STRUCT_STATE, a2
	lea keyword, a3
	move.l d4, d0
	jsr structs.line
	bne.w bad
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	movea.l a5, a1
	adda.l d0, a1
	lea 4(a5), a0
	lea memberIdentity, a2
	jsr expr.bindFields
	bne.w bad
	moveq #0, d6
	move.b (a5), d6
	addq.w #1, d6
	movea.l a5, a4
	adda.w d6, a4
	lea 4(a5), a0
	moveq #-1, d7
	cmpi.w #9, d6
	blo.w ok
	cmpi.b #1, (a0)
	bhi.w statement
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, 4(a0)
	beq.w declaration
	cmpi.b #34, 4(a0)
	beq.w declaration
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	beq.w declaration
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w declaration
	cmpi.b #source.TOKEN_IGNORED_DECLARATION, 4(a0)
	beq.w declaration
	cmpi.b #source.TOKEN_UPDATE_FIRST, 4(a0)
	blo.w prefixLabel
	cmpi.b #source.TOKEN_UPDATE_LAST, 4(a0)
	bls.w updateReference
prefixLabel
	cmpi.b #5, 4(a0)
	beq.w declaration
	bra.w statement
declaration
	bsr.w declare
	bne.w bad
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, 4(a0)
	beq.w ok
	moveq #0, d7
	move.w 1(a0), d7
	cmpi.b #34, 4(a0)
	beq.w assignment
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	beq.w assignment
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w assignment
	cmpi.b #source.TOKEN_IGNORED_DECLARATION, 4(a0)
	beq.w assignment
	movem.l a0/d0, -(sp)
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a0, ViewFrame.Entry0, a6, bad
	ori.w #records.LABEL_VALUE, records.Entry.Flags(a0)
	.VIEW_WRITE a6, a0, bad
	movem.l (sp)+, a0/d0
	addq.l #5, a0
	bra.w statement
updateReference
	bsr.w bindUpdate
	bne.w bad
	bra.w references
assignment
	addq.l #5, a0
	bra.w references
statement
	cmpa.l a4, a0
	beq.w ok
	cmpi.b #7, (a0)
	beq.w directive
	; The instruction name is package-owned, not a source-symbol reference.
	cmpi.b #1, (a0)
	bhi.w bad
	addq.l #4, a0
	bra.w references
directive
	move.l a4, d0
	sub.l a0, d0
	cmpi.l #5, d0
	blo.w bad
	cmpi.b #7, (a0)
	bne.w bad
	cmpi.b #1, 1(a0)
	bhi.w bad
	tst.b 4(a0)
	bne.w bad
	moveq #0, d0
	move.w 2(a0), d0
	movea.l layout.State.Package(a6), a1
	move.l a1, d1
	beq.w ordinaryDirective
loopPolicy
	movea.l layout.State.Package(a6), a1
	movem.l d0/a0, -(sp)
	movea.l a5, a0
	move.l d6, d0
	move.l pkg.Header.LoopPlanBytes(a1), d1
	adda.l pkg.Header.LoopPlan(a1), a1
	jsr loop_parser.classify
	move.l d0, d3
	movem.l (sp)+, d0/a0
	cmpi.l #loop_abi.PRVM_LOOP_MALFORMED, d3
	beq.w bad
	cmpi.l #loop_abi.PRVM_LOOP_MATCHED, d3
	beq.w loopHeader
	cmpi.l #loop_abi.PRVM_LOOP_WHILE, d3
	beq.w loopHeader
	cmpi.l #loop_abi.PRVM_LOOP_BFOR, d3
	beq.w scopedLoopHeader
	cmpi.l #loop_abi.PRVM_LOOP_BWHILE, d3
	beq.w scopedLoopHeader
	cmpi.l #loop_abi.PRVM_LOOP_ENDFOR, d3
	beq.w closeFor
	cmpi.l #loop_abi.PRVM_LOOP_ENDWHILE, d3
	bne.w ordinaryDirective
	moveq #iterators.WHILE, d1
	bra.w closeLoop
closeFor
	moveq #iterators.FOR, d1
closeLoop
	moveq #0, d2
	move.w layout.State.LoopDepth(a6), d2
	beq.w bad
	subq.w #1, d2
	add.w d2, d2
	move.w layout.State.LoopParents(a6, d2.w), d2
	move.w d2, -(sp)
	movem.l d0/a0, -(sp)
	lea layout.ITERATOR_STATE(a6), a0
	jsr iterators.close
	movem.l (sp)+, d0/a0
	bne.w failedCloseLoop
	move.w (sp)+, layout.State.Current(a6)
	bra.w ordinaryDirective
failedCloseLoop
	addq.l #2, sp
	bra.w bad
ordinaryDirective
	bsr.w keyword
	cmpi.l #KEY_USE, d0
	beq.w importing
	cmpi.l #KEY_MODULE, d0
	beq.w module
	cmpi.l #KEY_ENDMODULE, d0
	beq.w endModule
	cmpi.l #KEY_PUB, d0
	beq.w public
	cmpi.l #KEY_PRIV, d0
	beq.w private
	cmpi.l #KEY_BLOCK, d0
	beq.w block
	cmpi.l #KEY_ENDBLOCK, d0
	beq.w endBlock
	cmpi.l #KEY_NAMESPACE, d0
	beq.w namespace
	cmpi.l #KEY_ENDNAMESPACE, d0
	beq.w endNamespace
	cmpi.l #KEY_END, d0
	beq.w end
	cmpi.l #KEY_SECTION, d0
	beq.w sectionControl
	cmpi.l #KEY_ENDSECTION, d0
	beq.w sectionControl
	cmpi.l #KEY_REGION, d0
	beq.w sectionControl
	cmpi.l #KEY_PLACE, d0
	beq.w sectionControl
	cmpi.l #KEY_OUTPUT, d0
	beq.w outputControl
	; Other directives retain their existing generic preparation/assembly route.
	addq.l #5, a0
	bra.w references
scopedLoopHeader
	tst.l d7
	bmi.w loopHeader
	movem.l d0-d2/a0-a1, -(sp)
	move.l d7, d0
	sub.w layout.State.Base(a6), d0
	.VIEW_READ a6, d0, a1, ViewFrame.Entry1, a6, bad
	andi.w #$ffff-records.LABEL_VALUE, records.Entry.Flags(a1)
	ori.w #records.COMPOUND_LABEL, records.Entry.Flags(a1)
	.VIEW_WRITE a6, a1, bad
	movem.l (sp)+, d0-d2/a0-a1
loopHeader
	move.l d3, -(sp)
	moveq #0, d0
	move.w layout.State.LoopDepth(a6), d0
	cmpi.w #iterators.LIMIT, d0
	bhs.w failedLoopHeader
	add.w d0, d0
	move.w layout.State.Current(a6), layout.State.LoopParents(a6, d0.w)
	cmpi.l #loop_abi.PRVM_LOOP_BFOR, d3
	beq.w scopedIdentity
	cmpi.l #loop_abi.PRVM_LOOP_BWHILE, d3
	bne.w loopIdentity
scopedIdentity
	bsr.w anonymousRepeat
	bne.w failedLoopHeader
	move.w layout.State.Current(a6), layout.State.PendingRepeat(a6)
	moveq #0, d0
	move.w layout.State.LoopDepth(a6), d0
	add.w d0, d0
	move.w layout.State.LoopParents(a6, d0.w), layout.State.Current(a6)
loopIdentity
	tst.l d1
	bmi.w countedLoop
	move.l d1, d0
	movea.l a6, a0
	bsr.w createIterator
	bne.w failedLoopHeader
	; Iterator occupies the bare name immediately before the `in` token.
	movea.l a5, a0
	adda.l d2, a0
	suba.w #loop_abi.LOOP_EXPRESSION_OFFSET-loop_abi.LoopRecord.VariableKind, a0
	clr.b source.NameToken.Kind(a0)
	move.w d1, source.NameToken.Id(a0)
	clr.b source.NameToken.Qualifier(a0)
	move.l d1, d0
	bra.w openLoop
countedLoop
	move.l #iterators.COUNTED, d0
openLoop
	move.l (sp)+, d1
	cmpi.l #loop_abi.PRVM_LOOP_BFOR, d1
	beq.w openScopedFor
	cmpi.l #loop_abi.PRVM_LOOP_BWHILE, d1
	bne.w openKind
	moveq #iterators.SCOPED_WHILE, d1
	bra.w openKind
openScopedFor
	moveq #iterators.SCOPED_FOR, d1
openKind
	lea layout.ITERATOR_STATE(a6), a0
	jsr iterators.open
	bne.w bad
loopOperand
	movea.l a5, a0
	adda.l d2, a0
	bra.w references
failedLoopHeader
	addq.l #4, sp
	bra.w bad
sectionControl
	movea.l a5, a0
	movea.l a6, a1
	movea.l a6, a2
	adda.l #SECTION_STATE, a2
	subi.l #KEY_SECTION-1, d0
	jsr sections.line
	bne.w bad
	bra.w ok
outputControl
	movea.l a5, a0
	movea.l a6, a1
	movea.l a6, a2
	adda.l #SECTION_STATE, a2
	jsr sections.output
	bne.w bad
	bra.w ok
importing
	tst.l d7
	bpl.w bad
	movea.l a6, a1
	lea bind, a2
	movea.l a6, a3
	adda.l #SECTION_STATE, a3
	jsr imports.line
	bne.w bad
	bra.w empty
module
	bsr.w openModule
	bne.w bad
	bra.w retainedLabel
endModule
	addq.l #5, a0
	cmpa.l a4, a0
	bne.w bad
	lea MODULE_STATE(a6), a0
	moveq #0, d0
	move.w layout.State.Current(a6), d0
	jsr modules.close
	bne.w bad
	clr.w layout.State.Current(a6)
	bra.w retainedLabel
public
	moveq #1, d1
	bra.w visibility
private
	moveq #0, d1
visibility
	addq.l #5, a0
	cmpa.l a4, a0
	bne.w bad
	lea MODULE_STATE(a6), a0
	move.w d1, modules.State.Visibility(a0)
retainedLabel
	tst.l d7
	bmi.w empty
	move.b #8, (a5)
	move.b #5, 8(a5)
	bra.w ok

block
	moveq #KIND_BLOCK, d2
	bsr.w openScope
	bne.w done
	tst.w d5
	beq.w addressBlock
	; Macro hygiene changes lexical binding only; its generated scope name
	; is not an address label to define or publish. Keep its scope/parent and
	; saved visibility, while removing the provisional label's value facets.
	moveq #0, d0
	move.w layout.State.Current(a6), d0
	beq.w bad
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	andi.w #$ffff-DECLARED-records.LABEL_VALUE, records.Entry.Flags(a3)
	.VIEW_WRITE a6, a3, bad
	bra.w empty
addressBlock
	ori.b #source.FLAG_BLOCK_OPEN, 1(a5)
	bra.w done
namespace
	moveq #KIND_NAMESPACE, d2
opening
	bsr.w openScope
	bra.w done
endBlock
	tst.w d5
	bne.w lexicalClose
	ori.b #source.FLAG_BLOCK_CLOSE, 1(a5)
lexicalClose
	moveq #KIND_BLOCK, d2
	bra.w closing
endNamespace
	moveq #KIND_NAMESPACE, d2
closing
	bsr.w closeScope
	bne.w bad
	bra.w empty
end
	addq.l #5, a0
	cmpa.l a4, a0
	bne.w bad
	tst.w layout.State.Current(a6)
	beq.w endSyntax
	lea MODULE_STATE(a6), a0
	tst.w modules.State.FileDerived(a0)
	beq.w bad
	moveq #0, d0
	move.w layout.State.Current(a6), d0
	jsr modules.close
	bne.w bad
	clr.w layout.State.Current(a6)
	clr.w modules.State.FileDerived(a0)
endSyntax
	move.w #1, layout.State.Ended(a6)
	bra.w retainedLabel  ; EOF continues with the next explicit source
references
	cmpa.l a4, a0
	beq.w ok
	bhi.w bad
	moveq #0, d0
	move.b (a0), d0
	cmpi.b #1, d0
	bls.w reference
	cmpi.b #2, d0
	beq.w literal
	cmpi.b #source.TOKEN_WIDE_NUMBER, d0
	beq.w wideLiteral
	cmpi.b #source.TOKEN_BINARY_BYTES, d0
	beq.w binary
	cmpi.b #3, d0
	beq.w string
	cmpi.b #7, d0
	beq.w callHead
	bra.w punctuation
literal
	moveq #source.NUMBER_BYTES, d0
	bra.w literalPayload
wideLiteral
	moveq #source.WIDE_NUMBER_BYTES, d0
literalPayload
	move.l a4, d1
	sub.l a0, d1
	cmp.l d0, d1
	blo.w bad
	adda.l d0, a0
	bra.w references
binary
	move.l a1, -(sp)
	movea.l a4, a1
	jsr payloads.binary
	movea.l (sp)+, a1
	bne.w bad
	adda.l d2, a0
	bra.w references

string
	move.l a4, d1
	sub.l a0, d1
	cmpi.l #2, d1
	blo.w bad
	moveq #0, d0
	move.b 1(a0), d0
	addq.l #2, a0
	subq.l #2, d1
	cmp.l d0, d1
	blo.w bad
	adda.l d0, a0
	bra.w references
; Dotted calls and postfix members carry keys, not address dependencies.
; Keep numeric identities opaque; argument names retain normal binding.
callHead
	move.l a4, d1
	sub.l a0, d1
	cmpi.l #5, d1
	blo.w punctuation
	cmpi.b #1, 1(a0)
	bhi.w punctuation
	addq.l #5, a0
	bra.w references
punctuation
	addq.l #1, a0
	bra.w references
reference
	cmpi.b #source.FIELD_KEY_QUALIFIER, 3(a0)
	beq.w packageName
	; A numeric fallback proxy already owns its occurrence and full-name
	; resolution. Import wrapping would discard that plan identity.
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w importReference
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	btst #records.ENCODING_NAME_HIGH_BIT, records.Entry.Flags(a3)
	bne.w packageName
	move.w records.Entry.Flags(a3), d0
	andi.w #records.BINDING_PROXY, d0
	bne.w sourceReference
importReference
	movea.l a6, a1
	jsr imports.reference
	bne.w bad
sourceReference
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w packageName
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d1
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w layout.State.LoopDepth(a6), d0
	cmp.w layout.State.MaterializedLoops(a6), d0
	bne.w optionalReference
	; Retained branches validate availability only for selected numeric records.
	; A later ordinary use still upgrades this identity to a required reference.
	tst.w layout.State.Deferred(a6)
	bne.w optionalReference
	cmpi.b #source.TOKEN_IGNORED_DECLARATION, 8(a5)
	beq.w optionalReference
	ori.w #REFERENCED, records.Entry.Flags(a3)
	bra.w referenceReady
optionalReference
	ori.w #OPTIONAL_REFERENCED, records.Entry.Flags(a3)
referenceReady
	.VIEW_WRITE a6, a3, bad
	clr.b 3(a0)
	btst #records.ITERATOR_HIGH_BIT, records.Entry.Flags(a3)
	bne.w packageName  ; temporary values create no module reachability edge
	move.l d1, d0
	move.l a0, -(sp)
	lea MODULE_STATE(a6), a0
	jsr modules.reference
	movea.l (sp)+, a0
packageName
	addq.l #4, a0
	bra.w references
empty
	move.b #3, (a5)
ok
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.check
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	bne.w lineReturn
	tst.w layout.State.PendingRepeat(a6)
	beq.w lineReturn
	move.w layout.State.PendingRepeat(a6), layout.State.Current(a6)
lineReturn
	clr.w layout.State.PendingRepeat(a6)
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; line

; A0=owned name-token copy,A1=scope. Resolve an earlier lexical binding
; for a preparation snapshot, including shared dotted-member occurrence plans.
; D0/CCR=status; all other registers preserved. Missing earlier declarations
; retain the token identity and return success. New plans are installed before VM use.
earlierReference	.block
	movem.l d1-d3/a0-a3/a6, -(sp)
	movea.l a1, a6
	.VIEW_ENTER a6
	suba.w #layout.NAME_BYTES, sp
	movea.l a0, a2
	bsr.w bindEarlier
	bne.w done
	moveq #0, d1
	move.w source.NameToken.Id(a2), d1
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w good
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w records.Entry.Flags(a3), d0
	andi.w #records.BINDING_PROXY, d0
	bne.w publishBinding
	move.l d1, d3
	.VIEW_NAME a6, a3, a0, ViewFrame.Name1, a6, bad
	moveq #0, d0
	move.w records.Entry.Length(a3), d0
	beq.w bad
	cmpi.l #layout.NAME_BYTES-1, d0
	bhi.w bad
	move.l d0, d2
	movea.l sp, a1
copySpelling
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w copySpelling
	movea.l sp, a0
	movea.l a6, a1
	bsr.w captureBinding
	bne.w done
	cmp.l d3, d1
	beq.w good
	move.w d1, source.NameToken.Id(a2)
	clr.b source.NameToken.Qualifier(a2)
publishBinding
	; Ordinary binding may have created this proxy since the last owner export.
	; Publish its numeric plan before configuration/replay evaluation consumes it.
	movea.l a6, a0
	movea.l a6, a1
	adda.l #IMPORT_STATE+imports.KNOWN_OWNER, a1
	bsr.w exportBindings
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #layout.NAME_BYTES, sp
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d3/a0-a3/a6
	tst.l d0
	rts
	.bend  ; earlierReference

; A0=update target token,A6=scope. Prefer an earlier declared lexical
; ancestor now, before preparation-time snapshots and later local declarations.
; An unknown target remains a reference and is rejected only if executed.
; D0/CCR=status; all other registers kept. No new declaration is manufactured.
bindUpdate	.block
	movem.l d1-d3/a0-a3, -(sp)
	.VIEW_ENTER a6
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w resolve
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a2, ViewFrame.Entry2, a6, bad
	btst #2, records.Entry.Flags+1(a2)
	bne.w resolve
	moveq #0, d3
	move.w records.Entry.Owner(a2), d3
owner
	tst.w d3
	beq.w resolve
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	move.w records.Entry.ScopeKind(a3), d0
	andi.w #$ff, d0
	cmpi.w #KIND_BLOCK, d0
	beq.w local
	move.w records.Entry.Owner(a3), d3
	bra.w owner
local
	; Rust's first-pass update lookup excludes module/global values whenever
	; a block is active. Enclosing namespaces and scoped loops remain visible.
	ori.w #records.UPDATE_LOCAL, records.Entry.Flags(a2)
	.VIEW_WRITE a6, a2, bad
resolve
	bsr.w bindEarlier
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; bindUpdate

; Earlier value lookup shares the ancestor search, but only update targets
; carry the first-pass block restriction. Ordinary RHS names keep late binding.
bindEarlier	.block
	movem.l d1-d7/a0-a5, -(sp)
	.VIEW_ENTER a6
	movea.l a0, a5
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w good
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.VIEW_READ a6, d0, a4, ViewFrame.Entry4, a6, bad
	btst #0, records.Entry.Flags+1(a4)
	bne.w good
	btst #2, records.Entry.Flags+1(a4)
	bne.w good
	moveq #0, d3
	move.w records.Entry.Owner(a4), d3
parent
	tst.w d3
	beq.w good
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d3
	move.w records.Entry.Owner(a3), d3
	btst #records.UPDATE_LOCAL_HIGH_BIT, records.Entry.Flags(a4)
	beq.w parentVisible
	bsr.w updateParentVisible
	bne.w good
parentVisible
	.VIEW_NAME a6, a4, a0, ViewFrame.Name1, a6, bad
	moveq #0, d0
	move.w records.Entry.Leaf(a4), d0
	adda.l d0, a0
	moveq #0, d0
	move.w records.Entry.Length(a4), d0
	sub.w records.Entry.Leaf(a4), d0
	bsr.w compose
	bne.w bad
	bsr.w lookup
	bne.w parent
	btst #0, records.Entry.Flags+1(a3)
	beq.w parent
	move.w records.Entry.Target(a3), source.NameToken.Id(a5)
	clr.b source.NameToken.Qualifier(a5)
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
	.bend  ; bindEarlier

; A4=target entry,D3=next ancestor scope,A6=state. D0/CCR=visible.
; Other registers preserved; scope metadata is preparation-only.
updateParentVisible	.block
	movem.l d1/a2, -(sp)
	tst.w d3
	beq.w hidden
	move.l d3, d0
	subq.w #1, d0
	.VIEW_READ a6, d0, a2, ViewFrame.Entry2, a6, hidden
	move.w records.Entry.ScopeKind(a2), d1
	andi.w #$ff, d1
	cmpi.w #modules.KIND_MODULE, d1
	beq.w hidden
visible
	moveq #0, d0
	bra.w done
hidden
	moveq #1, d0
done
	movem.l (sp)+, d1/a2
	tst.l d0
	rts
	.bend  ; updateParentVisible

