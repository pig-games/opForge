; @opforge-owner: opforge.assembler.language.templates
; Structured locals store capture identities in the active invocation.
	.priv
Local	.struct
Name	.word ?
Depth	.word ?
Handle	.long ?  ; zero is unset
Writable	.word ?
LoopDepth	.word ?
Slot	.word ?  ; private layout value identity, zero for a static alias
Dynamic	.word ?  ; the slot, rather than Handle, owns the live value
Choices	.long ?  ; one-based offset of immutable candidate list
	.endstruct
LOCAL_BYTES = Local.Choices+4
LOCAL_PENDING_BIT = 15

; A0=scope,A1=invocation,A6=session,D0=leaf ID. A3=nearest local
; or zero. CCR reflects presence; all other registers preserved.
lookupLocal	.block
	movem.l d1-d2/a2/a4, -(sp)
	lea State.Locals(a6), a2
	move.l memory.Block.Used(a2), d2
	movea.l memory.Block.Pointer(a2), a4
next
	cmp.l CallFrame.LocalBase(a1), d2
	bls.w absent
	subi.l #LOCAL_BYTES, d2
	lea 0(a4, d2.l), a3
	btst #LOCAL_PENDING_BIT-8, Local.Writable(a3)
	bne.w next
	move.w Local.Name(a3), d1
	bsr.w parameterEqual
	bne.w next
	bra.w done
absent
	suba.l a3, a3
done
	move.l a3, d1
	movem.l (sp)+, d1-d2/a2/a4
	rts
	.bend  ; lookupLocal

; A0=scope,A1=invocation,A6=session,D0=leaf ID. D1=existing formal boolean.
; Other registers preserved; CCR reflects D1. A local may shadow another
; local in a branch but may not take a scalar or captured formal's name.
hasFormal	.block
	movem.l d0/d2-d3/a0/a2-a3, -(sp)
	movea.l a0, a3
	movea.l a6, a0
	bsr.w frameDefinition
	movea.l a3, a0
	lea Def.Parameter(a2), a3
	moveq #0, d2
	move.w Def.ParamCount(a2), d2
	moveq #0, d1
next
	tst.w d2
	beq.w absent
	move.w (a3)+, d1
	bsr.w parameterEqual
	beq.w found
	subq.w #1, d2
	bra.w next
found
	moveq #1, d1
	bra.w done
absent
	moveq #0, d1
done
	movem.l (sp)+, d0/d2-d3/a0/a2-a3
	tst.l d1
	rts
	.bend  ; hasFormal

	.pub
LOCAL_SELECTED_BIT = 0
LOCAL_DEFERRED_BIT = 1
LOCAL_REPEATED_BIT = 2
LAYOUT_LOCAL_BIT = 31
LAYOUT_GUARD = 1
LAYOUT_IF = 2
LAYOUT_CHECK_UNSET = 1
LAYOUT_CHECK_SLOT = 2
OPTIONAL_FALSE = 1
OPTIONAL_TRUE = 2
PRUNE_ARM = 0
PRUNE_CLOSE = 1
PRUNE_ENDGUARD = 2

; A0=session,D1=condition depth,D2=0 arm turnover,1 close,2 endguard.
; D0/CCR=status,D1=static diagnostic or zero. Other registers preserved.
; Pending guard aliases survive turnover and become visible only at endguard.
pruneLocals	.block
	movem.l d2-d4/a0-a3, -(sp)
	tst.w d1
	beq.w success
	bsr.w activeBodyFrame
	beq.w success
	lea State.Locals(a0), a2
	move.l memory.Block.Used(a2), d3
	movea.l memory.Block.Pointer(a2), a3
next
	cmp.l CallFrame.LocalBase(a1), d3
	bls.w kept
	subi.l #LOCAL_BYTES, d3
	cmp.w Local.Depth(a3, d3.l), d1
	bhi.w retain
	tst.w Local.Writable(a3, d3.l)
	bpl.w next  ; pending is the sign bit of Writable
	cmp.w Local.Depth(a3, d3.l), d1
	bne.w missing
	tst.w d2
	beq.w retain
	cmpi.w #PRUNE_ENDGUARD, d2
	bne.w missing
	subq.w #1, Local.Depth(a3, d3.l)
	clr.w Local.Writable(a3, d3.l)
retain
	addi.l #LOCAL_BYTES, d3
kept
	move.l d3, memory.Block.Used(a2)
success
	moveq #0, d1
	moveq #0, d0
	bra.w done
missing
	lea LocalMissingEndguard, a1
	move.l a1, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a0-a3
	tst.l d0
	rts
	.bend  ; pruneLocals

; A0=writer record,A1=scope,A2=session,D1=condition depth,D2=LOCAL_* flags.
; D0/CCR=status,D1=static failure diagnostic or zero,D2=consumed on success.
; Other registers preserved. Validate bindings in every arm; only a selected
; arm copies capture handles or mutates a declared value.
localLine	.block
	movem.l d3-d7/a0-a6, -(sp)
	move.w d2, -(sp)
	move.l d1, d6
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a6
	clr.l State.LayoutSlot(a6)
	clr.w State.LayoutCheck(a6)
	bsr.w localHead
	beq.w ordinary
	move.l d0, d5
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w allocation
	movea.l a1, a2
	btst #LOCAL_REPEATED_BIT, 1(sp)
	bne.w deferred
	bsr.w readBindingName
	bne.w invalidName
	moveq #0, d7  ; no initializer
	cmpa.l a5, a3
	beq.w bare
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_EQ, (a3)+
	bne.w invalidSyntax
	moveq #1, d7
	bra.w findDestination
bare
	cmpi.l #scopes.KEY_LOCAL_VAR, d5
	beq.w findDestination
	cmpi.l #scopes.KEY_LOCAL_LET, d5
	beq.w missingInitializer
	bra.w invalidSyntax
findDestination
	move.l a3, -(sp)
	move.l d4, d0
	movea.l a4, a0
	movea.l a2, a1
	bsr.w lookupLocal
	move.l a3, d3
	movea.l (sp)+, a3
	cmpi.l #scopes.KEY_LOCAL_ASSIGN, d5
	beq.w existing
	tst.l d3
	beq.w formal
	movea.l d3, a0
	cmp.w Local.Depth(a0), d6
	bne.w formal
	move.w layout.State.LoopDepth(a4), d0
	cmp.w Local.LoopDepth(a0), d0
	beq.w duplicate
formal
	move.l d4, d0
	movea.l a4, a0
	bsr.w hasFormal
	bne.w duplicate
	moveq #0, d3
	bra.w initializer
existing
	tst.l d3
	beq.w undeclared
	movea.l d3, a0
	tst.w Local.Writable(a0)
	beq.w immutable
initializer
	moveq #0, d1
	moveq #0, d2
	tst.l d7
	beq.w store
	bsr.w readBindingValue
	bne.w invalidValue
	tst.l d1
	bne.w store
	btst #LOCAL_SELECTED_BIT, 1(sp)
	beq.w store
	btst #LOCAL_DEFERRED_BIT, 1(sp)
	bne.w store
	lea LocalUnset, a0
	bra.w localError
store
	btst #LOCAL_SELECTED_BIT, 1(sp)
	bne.w selectedValue
	tst.l d3
	bne.w consumed
	moveq #0, d1
selectedValue
	tst.l d3
	bne.w writeValue
	bsr.w appendLocal
	bne.w allocation
writeValue
	movea.l d3, a3
	btst #LOCAL_SELECTED_BIT, 1(sp)
	beq.w consumed
	tst.w Local.Dynamic(a3)
	bne.w writeDynamic
	tst.l d1
	bmi.w promote
	cmpi.l #scopes.KEY_LOCAL_ASSIGN, d5
	bne.w writeStatic
	btst #LOCAL_DEFERRED_BIT, 1(sp)
	bne.w promote
writeStatic
	move.l d1, Local.Handle(a3)
	tst.l d7
	beq.w testWritable
	tst.l d1
	beq.w publishValue
testWritable
	tst.w Local.Writable(a3)
	beq.w consumed
	bra.w publishValue
promote
	bsr.w promoteLocal
	bne.w allocation
writeDynamic
	bsr.w rememberValue
	bne.w allocation
publishValue
	bsr.w publishLocal
	bne.w allocation
	tst.l d7
	beq.w consumed
	tst.l d1
	bpl.w testUnset
	move.w #LAYOUT_CHECK_SLOT, State.LayoutCheck(a6)
	bra.w consumed
testUnset
	bne.w consumed
	move.w #LAYOUT_CHECK_UNSET, State.LayoutCheck(a6)
consumed
	moveq #1, d2
	bra.w success
ordinary
	moveq #0, d2
success
	moveq #0, d1
	moveq #0, d0
	bra.w done
invalidName
	lea LocalNameExpected, a0
	bra.w localError
missingInitializer
	lea LocalInitializerExpected, a0
	bra.w localError
invalidSyntax
	lea LocalSyntax, a0
	bra.w localError
invalidValue
	lea LocalValueExpected, a0
	bra.w localError
duplicate
	lea LocalDuplicate, a0
	bra.w localError
undeclared
	lea LocalUndeclared, a0
	bra.w localError
immutable
	lea LocalImmutable, a0
	bra.w localError
deferred
	lea LocalDeferred, a0
localError
	move.l a0, d1
	bra.w bad
allocation
	moveq #0, d1
bad
	moveq #0, d2
	moveq #1, d0
done
	addq.l #2, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; localLine

; Source-known structured condition: same inputs as localLine. D2 is zero
; for an ordinary line or the truth of the selected branch. Optional aliases
; capture identity immediately. A presence guard only reads the binding.
optionalLine	.block
	movem.l d3-d7/a0-a6, -(sp)
	move.w d2, -(sp)
	move.l d1, d6
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a6
	clr.l State.LayoutSlot(a6)
	clr.w State.LayoutCheck(a6)
	clr.w State.LayoutBranch(a6)
	bsr.w optionalHead
	beq.w ordinary
	cmpi.l #scopes.KEY_GUARD, d0
	beq.w presenceGuard
	move.l d0, d5
	cmpi.l #scopes.KEY_IFLET, d5
	bne.w destinationDepth
	addq.w #1, d6
destinationDepth
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w allocation
	movea.l a1, a2
	btst #LOCAL_REPEATED_BIT, 1(sp)
	bne.w deferred
	bsr.w readBindingName
	bne.w invalidName
	cmpa.l a5, a3
	beq.w invalidSyntax
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_EQ, (a3)+
	bne.w invalidSyntax
findDestination
	move.l a3, -(sp)
	move.l d4, d0
	movea.l a4, a0
	movea.l a2, a1
	bsr.w lookupLocal
	move.l a3, d3
	movea.l (sp)+, a3
	tst.l d3
	beq.w formal
	movea.l d3, a0
	cmp.w Local.Depth(a0), d6
	bne.w formal
	move.w layout.State.LoopDepth(a4), d0
	cmp.w Local.LoopDepth(a0), d0
	beq.w duplicate
formal
	move.l d4, d0
	movea.l a4, a0
	bsr.w hasFormal
	bne.w duplicate
	bsr.w readBindingValue
	bne.w invalidValue
	btst #LOCAL_SELECTED_BIT, 1(sp)
	beq.w inactiveBinding
	tst.l d1
	bmi.w runtimeBinding
	btst #LOCAL_DEFERRED_BIT, 1(sp)
	bne.w runtimeBinding
	bra.w staticBinding
inactiveBinding
	moveq #0, d1
staticBinding
	bsr.w appendLocal
	bne.w allocation
	movea.l d3, a3
	move.l d1, Local.Handle(a3)
	bsr.w markGuardBinding
	moveq #OPTIONAL_FALSE, d2
	tst.l d1
	beq.w staticTruth
	moveq #OPTIONAL_TRUE, d2
staticTruth
	cmpi.l #scopes.KEY_GUARDLET, d5
	bne.w success
	moveq #OPTIONAL_FALSE+OPTIONAL_TRUE, d0
	sub.w d2, d0
	move.w d0, d2
	bra.w success
runtimeBinding
	bsr.w appendLocal
	bne.w allocation
	movea.l d3, a3
	bsr.w markGuardBinding
	move.w #1, Local.Dynamic(a3)
	bsr.w rememberValue
	bne.w allocation
	bsr.w publishLocal
	bne.w allocation
	move.w Local.Slot(a3), State.LayoutTest(a6)
	moveq #LAYOUT_IF, d0
	cmpi.l #scopes.KEY_GUARDLET, d5
	bne.w layoutTest
	moveq #LAYOUT_GUARD, d0
layoutTest
	move.w d0, State.LayoutBranch(a6)
	moveq #0, d2
	bra.w success
presenceGuard
	; Leave scalar guards to the expression path unless the operand starts
	; with the unqualified structured predicate.
	moveq #0, d0
	move.b source.RecordHeader.Length(a5), d0
	addq.l #1, d0
	lea source.RECORD_HEADER_BYTES+abi.PRVM_PACKED_DOT_BYTES(a5), a3
	adda.l d0, a5
	move.l a5, d0
	sub.l a3, d0
	cmpi.l #abi.PRVM_PACKED_DOT_BYTES, d0
	blo.w ordinary
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, abi.PackedDot.Kind(a3)
	bne.w ordinary
	cmpi.b #source.TOKEN_NAME_MAX, abi.PackedDot.Name+source.NameToken.Kind(a3)
	bhi.w ordinary
	tst.b abi.PackedDot.Name+source.NameToken.Qualifier(a3)
	bne.w ordinary
	moveq #0, d0
	move.w abi.PackedDot.Name+source.NameToken.Id(a3), d0
	movea.l a4, a0
	jsr scopes.classifyDirective
	cmpi.l #scopes.KEY_ISSET, d0
	bne.w ordinary
	btst #LOCAL_REPEATED_BIT, 1(sp)
	bne.w deferred
	adda.w #abi.PRVM_PACKED_DOT_BYTES, a3
	move.l a5, d0
	sub.l a3, d0
	cmpi.l #2+source.NAME_TOKEN_BYTES, d0
	blo.w invalidPresence
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a3)+
	bne.w invalidPresence
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -(a5)
	bne.w invalidPresence
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a3)
	bne.w presenceName
	addq.l #1, a3
presenceName
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w allocation
	movea.l a1, a2
	bsr.w readBindingReference
	bne.w invalidValue
	btst #LOCAL_SELECTED_BIT, 1(sp)
	beq.w knownPresence
	tst.l d1
	bpl.w knownPresence
	move.w d1, State.LayoutTest(a6)
	moveq #LAYOUT_GUARD, d0
	bra.w layoutTest
knownPresence
	moveq #OPTIONAL_FALSE, d2
	tst.l d1
	bne.w success
	moveq #OPTIONAL_TRUE, d2
	bra.w success
invalidPresence
	lea LocalIssetSyntax, a0
	bra.w localError
ordinary
	moveq #0, d2
success
	moveq #0, d1
	moveq #0, d0
	bra.w done
invalidName
	lea LocalNameExpected, a0
	bra.w localError
invalidSyntax
	lea LocalSyntax, a0
	bra.w localError
invalidValue
	lea LocalValueExpected, a0
	bra.w localError
duplicate
	lea LocalDuplicate, a0
	bra.w localError
deferred
	lea LocalDeferred, a0
localError
	move.l a0, d1
	bra.w bad
allocation
	moveq #0, d1
bad
	moveq #0, d2
	moveq #1, d0
done
	addq.l #2, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; optionalLine

	.priv
; A0=writer record,A1=scope. Classify only an unqualified head-first
; binding directive. A label-first .var remains the scalar declaration form.
localHead	.block
	bsr.w bindingHead
	cmpi.l #scopes.KEY_LOCAL_LET, d0
	blo.w ordinary
	cmpi.l #scopes.KEY_LOCAL_ASSIGN, d0
	bhi.w ordinary
	tst.l d0
	rts
ordinary
	moveq #0, d0
	rts
	.bend  ; localHead

optionalHead	.block
	bsr.w bindingHead
	cmpi.l #scopes.KEY_IFLET, d0
	beq.w done
	cmpi.l #scopes.KEY_GUARDLET, d0
	beq.w done
	cmpi.l #scopes.KEY_GUARD, d0
	beq.w done
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; optionalHead

bindingHead	.block
	jsr scopes.directiveHead
	bne.w ordinary
	lea source.RECORD_HEADER_BYTES(a0), a3
	cmpa.l a3, a2
	bne.w ordinary
	tst.b 4(a2)
	bne.w ordinary
	move.l d1, d0
	movea.l a1, a0
	jmp scopes.classifyDirective
ordinary
	moveq #0, d0
	rts
	.bend  ; bindingHead

; A5=writer record. Return D4=leaf ID, A3=next token, A5=record end.
; D0/CCR=status, other registers preserved.
readBindingName	.block
	moveq #0, d0
	move.b source.RecordHeader.Length(a5), d0
	addq.l #1, d0
	lea source.RECORD_HEADER_BYTES+abi.PRVM_PACKED_DOT_BYTES(a5), a3
	adda.l d0, a5
	move.l a5, d0
	sub.l a3, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	blo.w invalidName
	cmpi.b #source.TOKEN_NAME_MAX, (a3)
	bhi.w invalidName
	tst.b source.NameToken.Qualifier(a3)
	bne.w invalidName
	moveq #0, d4
	move.w source.NameToken.Id(a3), d4
	adda.w #source.NAME_TOKEN_BYTES, a3
	moveq #0, d0
	rts
invalidName
	moveq #1, d0
	rts
	.bend  ; readBindingName

; A3..A5=initializer,A4=scope,A2=invocation,A6=session.
; D0/CCR=status,D1=encoded value,D2=its candidate list for a layout slot.
; A0/A1/A3 scratch.
readBindingValue	.block
	move.l a5, d0
	sub.l a3, d0
	cmpi.l #1+source.NAME_TOKEN_BYTES, d0
	bne.w invalidValue
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a3)+
	bne.w invalidValue
	bra.w readBindingReference
invalidValue
	moveq #1, d0
	rts
	.bend  ; readBindingValue

; As readBindingValue, starting at an unqualified name.
readBindingReference	.block
	move.l a5, d0
	sub.l a3, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	bne.w invalidValue
	cmpi.b #source.TOKEN_NAME_MAX, (a3)
	bhi.w invalidValue
	tst.b source.NameToken.Qualifier(a3)
	bne.w invalidValue
	moveq #0, d0
	move.w source.NameToken.Id(a3), d0
	moveq #0, d2
	movea.l a4, a0
	movea.l a2, a1
	bsr.w lookupLocal
	beq.w formal
	move.l Local.Handle(a3), d1
	tst.w Local.Dynamic(a3)
	beq.w ready
	moveq #0, d1
	move.w Local.Slot(a3), d1
	bset #LAYOUT_LOCAL_BIT, d1
	move.l Local.Choices(a3), d2
	bra.w ready
formal
	bsr.w bodyReference
	beq.w invalidValue
ready
	moveq #0, d0
	rts
invalidValue
	moveq #1, d0
	rts
	.bend  ; readBindingReference

	.pub
; A0=scope,A2=session,D0=bare leaf. D0/status,D1=static capture or
; bit31|slot with D2=layout choices. Other registers preserved.
bodyValue	.block
	movem.l d3-d4/a0-a4/a6, -(sp)
	move.l d0, d4
	movea.l a0, a4
	movea.l a2, a6
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w absent
	move.l d4, d0
	movea.l a4, a0
	bsr.w lookupLocal
	beq.w formal
	move.l Local.Handle(a3), d1
	moveq #0, d2
	tst.w Local.Dynamic(a3)
	beq.w test
	moveq #0, d1
	move.w Local.Slot(a3), d1
	bset #LAYOUT_LOCAL_BIT, d1
	move.l Local.Choices(a3), d2
	bra.w test
formal
	moveq #0, d2
	bsr.w bodyReference
test
	tst.l d1
	beq.w absent
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d3-d4/a0-a4/a6
	tst.l d0
	rts
	.bend  ; bodyValue

; A0=session. D1=invocation-local arena watermark; other registers preserved.
localMark	.block
	move.l State.Locals+memory.Block.Used(a0), d1
	rts
	.bend  ; localMark

; A0=session,D1=watermark. D0/status; other registers preserved.
rewindLocals	.block
	move.l a1, -(sp)
	bsr.w activeBodyFrame
	beq.w bad
	cmp.l CallFrame.LocalBase(a1), d1
	blo.w bad
	cmp.l State.Locals+memory.Block.Used(a0), d1
	bhi.w bad
	move.l d1, State.Locals+memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; rewindLocals

; A0=scope,A2=session,D0=iterator leaf,D1=child handle,D2=condition depth.
; Append an immutable iteration binding. D0/status; other registers preserved.
bindIterationLocal	.block
	movem.l d1-d4/a0-a4/a6, -(sp)
	movea.l a0, a4
	movea.l a2, a6
	move.l d0, d4
	move.l d1, d3
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w bad
	lea State.Locals(a6), a0
	move.l memory.Block.Used(a0), d1
	move.l d1, d0
	addi.l #LOCAL_BYTES, d0
	bcs.w bad
	move.l d1, -(sp)
	jsr memory.reserve
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	move.w d4, Local.Name(a1)
	move.w d2, Local.Depth(a1)
	move.l d3, Local.Handle(a1)
	clr.w Local.Writable(a1)
	move.w layout.State.LoopDepth(a4), Local.LoopDepth(a1)
	clr.l Local.Slot(a1)
	clr.l Local.Choices(a1)
	addi.l #LOCAL_BYTES, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a4/a6
	tst.l d0
	rts
	.bend  ; bindIterationLocal

	.include "templates_layout_locals.i"
