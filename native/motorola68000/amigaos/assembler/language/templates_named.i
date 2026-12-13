; @opforge-owner: opforge.assembler.language.templates
; Generic selected named segment invocation. Caller owns every input span until
; return; packed values and spelling are copied before invocation publication.
	.priv
NamedLocal	.struct
Scope	.long ?
Rows	.long ?
Count	.long ?
Line	.long ?
Origin	.long ?
Definition	.long ?
Bindings	.res PARAM_LIMIT*4
	.endstruct
NAMED_LOCAL_BYTES = NamedLocal.Bindings+PARAM_LIMIT*4
	.pub
; A0=State,A1=scope,A2=packed four-byte name token,A3=named.Argument table,
; D0=row count,D1=source line. D0/CCR=status; all other registers preserved.
; Keys use lexical identities, with the same leaf matching as substitution.
; Text is required for composite substitutions; empty actuals are invalid.
; Missing required, duplicate and unknown explicit arguments fail without queuing.
; Two unmatched implicit rows may accompany the maximum formal argument set.
invokeNamed	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #NAMED_LOCAL_BYTES, sp
	movea.l sp, a5
	movea.l a0, a6
	move.l a1, NamedLocal.Scope(a5)
	move.l a3, NamedLocal.Rows(a5)
	move.l d0, NamedLocal.Count(a5)
	move.l d1, NamedLocal.Line(a5)
	move.l State.Origin(a6), NamedLocal.Origin(a5)
	cmpi.l #PARAM_LIMIT+2, d0
	bhi.w bad
	cmpi.b #1, (a2)
	bhi.w bad
	tst.w State.Open(a6)
	bne.w bad
	tst.w State.Skipping(a6)
	bne.w bad
	moveq #0, d5
	move.w 1(a2), d5
	; The installer may append definitions, but cannot run suspended frames.
	move.w State.Depth(a6), d7
	clr.w State.Depth(a6)
	movea.l a2, a0
	jsr scopes.resolveTemplate
	move.w d7, State.Depth(a6)
	move.l NamedLocal.Origin(a5), State.Origin(a6)
	tst.l d0
	bne.w bad
	move.l d1, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	bsr.w findInternal
	tst.w d1
	beq.w bad
	move.w d1, d4
	subq.w #1, d4
	moveq #0, d0
	move.w d4, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a6), a3
	adda.l d0, a3
	cmpi.w #KIND_SEGMENT, Def.Kind(a3)
	bne.w bad
	tst.l Def.Flags(a3)
	bne.w bad
	cmpi.w #PARAM_LIMIT, Def.ParamCount(a3)
	bhi.w bad
	move.l a3, NamedLocal.Definition(a5)
	lea NamedLocal.Bindings(a5), a0
	moveq #PARAM_LIMIT-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	moveq #0, d7
row
	cmp.l NamedLocal.Count(a5), d7
	bhs.w matched
	move.l d7, d0
	mulu.w #named.ARGUMENT_BYTES, d0
	movea.l NamedLocal.Rows(a5), a2
	adda.l d0, a2
	moveq #0, d6
formal
	cmp.w Def.ParamCount(a3), d6
	bhs.w unmatched
	move.w d6, d0
	add.w d0, d0
	moveq #0, d1
	move.w Def.Parameter(a3, d0.w), d1
	moveq #0, d0
	move.w named.Argument.Key(a2), d0
	movea.l NamedLocal.Scope(a5), a0
	bsr.w parameterEqual
	beq.w found
	addq.w #1, d6
	bra.w formal
found
	move.w d6, d0
	lsl.w #2, d0
	lea NamedLocal.Bindings(a5), a0
	tst.l 0(a0, d0.w)
	bne.w bad
	move.l a2, 0(a0, d0.w)
	addq.l #1, d7
	bra.w row
unmatched
	btst #named.OPTIONAL_BIT, named.Argument.Reserved+1(a2)
	beq.w bad
	addq.l #1, d7
	bra.w row
matched
	clr.w State.CallLabelPresent(a6)
	clr.l State.CallNameBytes(a6)
	moveq #0, d2
	bsr.w startCall
	bne.w bad
	bsr.w bindNamedValues
	bne.w bad
	movea.l NamedLocal.Definition(a5), a0
	move.l NamedLocal.Line(a5), d1
	bsr.w queueCall
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #NAMED_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; invokeNamed

	.priv
; A5=NamedLocal with formal-indexed Bindings,A4=empty call frame,A6=state.
; Copy actual/default packed values and spelling in formal order. D0=status;
; all other registers preserved. No invocation is published here.
bindNamedValues	.block
	movem.l d1-d7/a0-a3, -(sp)
	moveq #0, d7
bind
	movea.l NamedLocal.Definition(a5), a3
	cmp.w Def.ParamCount(a3), d7
	bhs.w queue
	move.w d7, d0
	lsl.w #2, d0
	lea NamedLocal.Bindings(a5), a0
	move.l 0(a0, d0.w), d2
	move.l d7, d1
	addq.l #1, d1
	cmp.l Def.BodyParameter(a3), d1
	beq.w body
	tst.l d2
	beq.w default
	movea.l d2, a2
	movea.l named.Argument.Packed(a2), a1
	movea.l named.Argument.PackedEnd(a2), a0
	cmpa.l a1, a0
	bls.w bad
	move.l named.Argument.Text(a2), d2
	move.l named.Argument.TextBytes(a2), d3
	bra.w append
default
	move.l Def.DefaultStart0(a3, d0.w), d2
	move.l Def.DefaultEnd0(a3, d0.w), d3
	cmp.l d2, d3
	bls.w bad
	movea.l DEFAULTS+memory.Block.Pointer(a6), a1
	movea.l a1, a0
	adda.l d2, a1
	adda.l d3, a0
	move.l Def.TextStart0(a3, d0.w), d2
	lea Def.TextEnd0(a3), a2
	move.l 0(a2, d0.w), d3
	sub.l d2, d3
	movea.l DEFAULT_TEXT+memory.Block.Pointer(a6), a2
	adda.l d2, a2
	move.l a2, d2
append
	move.l d7, d1
	bsr.w appendArgument
	bne.w bad
	tst.l d3
	ble.w bad
	moveq #0, d0
	move.w TEXT_BYTES(a4), d0
	add.l d3, d0
	cmpi.l #TEXT_LIMIT, d0
	bhi.w bad
	movea.l d2, a0
	lea TEXT(a4), a1
	adda.w TEXT_BYTES(a4), a1
	move.w d0, TEXT_BYTES(a4)
copyText
	move.b (a0)+, (a1)+
	subq.l #1, d3
	bne.w copyText
	bra.w next
body
	movea.l d2, a2
	bsr.w bindBody
	bne.w bad
	bsr.w bodySpelling
	bne.w bad
	move.w d7, d0
	add.w d0, d0
	move.w CallFrame.ArgBytes(a4), CallFrame.ArgEnd0(a4, d0.w)
next
	move.w d7, d0
	add.w d0, d0
	lea TEXT_END0(a4), a1
	move.w TEXT_BYTES(a4), 0(a1, d0.w)
	addq.w #1, d7
	bra.w bind
queue
	move.w d7, CallFrame.ArgCount(a4)
	move.l Def.DataList(a3), d0
	beq.w fullList
	bsr.w normalizeList
	bne.w bad
fullList
	bsr.w buildFullList
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; bindNamedValues

; A4=frame. Clobbers D0/D3/D6/D7/A0/A2. At most 192 bytes + 8 separators.
buildFullList	.block
	; The full-list spelling uses formal order, including filled defaults.
	moveq #0, d7
	moveq #0, d6
	lea FULL_TEXT(a4), a2
full
	cmp.w CallFrame.ArgCount(a4), d7
	bhs.w publish
	tst.w d7
	beq.w first
	move.b #44, (a2)+
	move.b #32, (a2)+
first
	move.w d7, d0
	add.w d0, d0
	lea TEXT_END0(a4), a0
	moveq #0, d3
	move.w 0(a0, d0.w), d3
	sub.w d6, d3
	lea TEXT(a4), a0
	adda.w d6, a0
	add.w d3, d6
fullCopy
	tst.w d3
	beq.w fullNext
	move.b (a0)+, (a2)+
	subq.w #1, d3
	bra.w fullCopy
fullNext
	addq.w #1, d7
	bra.w full
publish
	lea FULL_TEXT(a4), a0
	move.l a2, d0
	sub.l a0, d0
	move.w d0, FULL_BYTES(a4)
	rts
	.bend  ; buildFullList
