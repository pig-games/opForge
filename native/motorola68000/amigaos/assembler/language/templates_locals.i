; @opforge-owner: opforge.assembler.language.templates
; Structured locals store capture identities in the active invocation.
	.priv
Local	.struct
Name	.word ?
Depth	.word ?
Handle	.long ?  ; zero is unset
Writable	.word ?
LoopDepth	.word ?
	.endstruct
LOCAL_BYTES = Local.LoopDepth+2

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

; A0=session,D1=closing/switching condition depth or zero for no boundary.
; Remove locals declared in the outgoing arm, preserving mutations to
; earlier scopes. All registers preserved; CCR unspecified.
pruneLocals	.block
	movem.l d0/d2/a0-a3, -(sp)
	tst.w d1
	beq.w done
	bsr.w activeBodyFrame
	beq.w done
	lea State.Locals(a0), a2
	move.l memory.Block.Used(a2), d2
	movea.l memory.Block.Pointer(a2), a3
next
	cmp.l CallFrame.LocalBase(a1), d2
	bls.w kept
	subi.l #LOCAL_BYTES, d2
	cmp.w Local.Depth(a3, d2.l), d1
	bls.w next
	addi.l #LOCAL_BYTES, d2
kept
	move.l d2, memory.Block.Used(a2)
done
	movem.l (sp)+, d0/d2/a0-a3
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
	bsr.w localHead
	beq.w ordinary
	move.l d0, d5
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w allocation
	movea.l a1, a2
	btst #LOCAL_DEFERRED_BIT, 1(sp)
	bne.w deferred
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
	tst.l d7
	beq.w store
	move.l a5, d0
	sub.l a3, d0
	cmpi.l #1+source.NAME_TOKEN_BYTES, d0
	bne.w invalidValue
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a3)+
	bne.w invalidValue
	cmpi.b #source.TOKEN_NAME_MAX, (a3)
	bhi.w invalidValue
	tst.b source.NameToken.Qualifier(a3)
	bne.w invalidValue
	moveq #0, d0
	move.w source.NameToken.Id(a3), d0
	movea.l a4, a0
	bsr.w bodyReference
	bne.w store
	movea.l a2, a1
	bsr.w lookupLocal
	beq.w invalidValue
	btst #LOCAL_SELECTED_BIT, 1(sp)
	beq.w store
	lea LocalUnset, a0
	bra.w localError
store
	btst #LOCAL_SELECTED_BIT, 1(sp)
	bne.w selectedValue
	tst.l d3
	bne.w consumed  ; the inactive arm does not mutate an outer slot
	moveq #0, d1  ; retain the declaration's name and mutability only
selectedValue
	tst.l d3
	beq.w append
	movea.l d3, a0
	move.l d1, Local.Handle(a0)
	bra.w consumed
append
	move.l d1, d7
	lea State.Locals(a6), a0
	move.l memory.Block.Used(a0), d3
	move.l d3, d0
	addi.l #LOCAL_BYTES, d0
	bcs.w allocation
	jsr memory.reserve
	bne.w allocation
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	move.w d4, Local.Name(a1)
	move.w d6, Local.Depth(a1)
	move.l d7, Local.Handle(a1)
	cmpi.l #scopes.KEY_LOCAL_VAR, d5
	seq Local.Writable+1(a1)
	clr.b Local.Writable(a1)
	move.w layout.State.LoopDepth(a4), Local.LoopDepth(a1)
	addi.l #LOCAL_BYTES, memory.Block.Used(a0)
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

	.priv
; A0=writer record,A1=scope. Classify only an unqualified head-first local
; directive. A label-first .var remains the scalar declaration form.
localHead	.block
	jsr scopes.directiveHead
	bne.w ordinary
	lea source.RECORD_HEADER_BYTES(a0), a3
	cmpa.l a3, a2
	bne.w ordinary
	tst.b 4(a2)
	bne.w ordinary
	move.l d1, d0
	movea.l a1, a0
	jsr scopes.classifyDirective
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

	.pub
; A0=scope,A2=session,D0=bare leaf. D0/status,D1=captured value.
bodyValue	.block
	movem.l a1/a6, -(sp)
	movea.l a2, a6
	bsr.w bodyReference
	moveq #0, d0
	tst.l d1
	bne.w done
	moveq #1, d0
done
	movem.l (sp)+, a1/a6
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
