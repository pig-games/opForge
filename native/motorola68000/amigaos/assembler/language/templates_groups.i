; @opforge-owner: opforge.assembler.language.templates
; Read-only recognition of a selected List<Instruction> grouped actual.
	.priv
GroupedLocal	.struct
Scope	.long ?
State	.long ?
BodyParameter	.long ?
Formal	.long ?
Segment	.long ?
	.endstruct
GROUPED_LOCAL_BYTES = GroupedLocal.Segment+4
	.pub
; A0=writer record,A1=scope,A2=template state. D0/CCR=nonzero only for a
; resolved typed invocation. No plan is allocated; other registers preserved.
typedCall	.block
	movem.l d1/a0-a3, -(sp)
	movea.l a2, a3
	jsr scopes.directiveHead
	bne.w ordinary
	lea 1(a2), a0
	movea.l a3, a2
	bsr.w groupedDefinition
	bne.w ordinary
	moveq #0, d0
	move.w d1, d0
	subq.w #1, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a3), a0
	adda.l d0, a0
	move.l Def.BodyParameter(a0), d0
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a3
	tst.l d0
	rts
	.bend  ; typedCall

; A0=numeric writer preview,A1=scope,A2=template state.
; D0/CCR=boolean: a resolved typed final actual is precisely .block.
; Other registers preserved. Does not install templates or bind source values.
; Ordinary argument validation remains with the selected invocation binder.
groupedCall	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #GROUPED_LOCAL_BYTES, sp
	movea.l sp, a6
	move.l a1, GroupedLocal.Scope(a6)
	move.l a2, GroupedLocal.State(a6)
	movea.l a0, a5
	moveq #0, d0
	move.b source.RecordHeader.Length(a5), d0
	addq.l #1, d0
	cmpi.l #source.RECORD_HEADER_BYTES+abi.PRVM_PACKED_DOT_BYTES, d0
	blo.w ordinary
	lea 0(a5, d0.l), a4
	jsr scopes.directiveHead
	bne.w ordinary
	lea 1(a2), a0
	lea abi.PRVM_PACKED_DOT_BYTES(a2), a3
	movea.l GroupedLocal.Scope(a6), a1
	movea.l GroupedLocal.State(a6), a2
	bsr.w groupedDefinition
	bne.w ordinary
	moveq #0, d0
	move.w d1, d0
	subq.l #1, d0
	mulu.w #DEF_BYTES, d0
	movea.l GroupedLocal.State(a6), a0
	movea.l DEFS+memory.Block.Pointer(a0), a0
	adda.l d0, a0
	move.l Def.BodyParameter(a0), d0
	beq.w ordinary
	moveq #0, d1
	move.w Def.ParamCount(a0), d1
	cmp.l d1, d0
	bne.w ordinary
	move.l d0, GroupedLocal.BodyParameter(a6)
	subq.l #1, d0
	add.l d0, d0
	moveq #0, d1
	move.w Def.Parameter(a0, d0.w), d1
	move.l d1, GroupedLocal.Formal(a6)
	move.l a3, GroupedLocal.Segment(a6)
	moveq #1, d7
	moveq #0, d6
scan
	cmpa.l a4, a3
	bhs.w scanned
	movea.l a3, a0
	movea.l a4, a1
	bsr.w groupedTokenEnd
	bne.w ordinary
	movea.l a0, a3
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, d1
	beq.w open
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_BRACE, d1
	beq.w open
	cmpi.l #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d1
	beq.w open
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_BRACKET, d1
	beq.w close
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, d1
	beq.w close
	cmpi.l #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d1
	beq.w close
	cmpi.l #abi.PRVM_TOKEN_KIND_COMMA, d1
	bne.w scan
	tst.l d6
	bne.w scan
	move.l a3, GroupedLocal.Segment(a6)
	addq.l #1, d7
	bra.w scan
open
	addq.l #1, d6
	bra.w scan
close
	tst.l d6
	beq.w ordinary
	subq.l #1, d6
	bra.w scan
scanned
	tst.l d6
	bne.w ordinary
	movea.l GroupedLocal.Segment(a6), a3
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #source.NAME_TOKEN_BYTES+1+abi.PRVM_PACKED_DOT_BYTES, d0
	beq.w namedBody
	cmpi.l #abi.PRVM_PACKED_DOT_BYTES, d0
	bne.w ordinary
	cmp.l GroupedLocal.BodyParameter(a6), d7
	bne.w ordinary
	bra.w marker
namedBody
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a3)
	bhi.w ordinary
	tst.b source.NameToken.Qualifier(a3)
	bne.w ordinary
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_EQ, source.NAME_TOKEN_BYTES(a3)
	bne.w ordinary
	moveq #0, d0
	move.w source.NameToken.Id(a3), d0
	move.l GroupedLocal.Formal(a6), d1
	movea.l GroupedLocal.Scope(a6), a0
	bsr.w parameterEqual
	bne.w ordinary
	adda.w #source.NAME_TOKEN_BYTES+1, a3
marker
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a3)+
	bne.w ordinary
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a3)
	bhi.w ordinary
	tst.b source.NameToken.Qualifier(a3)
	bne.w ordinary
	moveq #0, d0
	move.w source.NameToken.Id(a3), d0
	movea.l GroupedLocal.Scope(a6), a0
	jsr scopes.classifyDirective
	cmpi.l #scopes.KEY_BLOCK, d0
	bne.w ordinary
	moveq #1, d0
	bra.w done
ordinary
	moveq #0, d0
done
	adda.w #GROUPED_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; groupedCall

	.priv
; A0=call-name token,A1=scope,A2=session. D0/CCR=status,D1=one-based
; internal definition cursor. Other registers preserved. Match the ordinary
; invocation's nearest lexical candidate before its qualified import route.
groupedDefinition	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a6
	moveq #0, d5
	move.w source.NameToken.Id(a5), d5
	tst.b source.NameToken.Qualifier(a5)
	bne.w imported
	move.l d5, d0
	movea.l a4, a0
	jsr scopes.templateKey
	bne.w imported
	move.l d1, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.first
	move.w d1, d7
	moveq #0, d3
	move.w #$ffff, d6
candidate
	tst.w d7
	beq.w selected
	moveq #0, d0
	move.w d7, d0
	subq.w #1, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a6), a3
	adda.l d0, a3
	cmpi.w #KIND_EXTERNAL, Def.Kind(a3)
	beq.w next
	move.l d5, d0
	moveq #0, d1
	move.w Def.Name(a3), d1
	movea.l a4, a0
	jsr scopes.templateCandidate
	bne.w next
	move.l d5, d0
	moveq #0, d1
	move.w Def.Name(a3), d1
	jsr scopes.templateDistance
	bne.w next
	cmp.w d6, d1
	bhs.w next
	move.w d1, d6
	move.w d7, d3
	tst.w d6
	beq.w selected
next
	move.w d7, d1
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.next
	move.w d1, d7
	bra.w candidate
selected
	tst.w d3
	beq.w imported
	moveq #0, d1
	move.w d3, d1
	bra.w good
imported
	movea.l a5, a0
	movea.l a4, a1
	jsr scopes.probeTemplate
	bne.w bad
	move.l d1, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	bsr.w findInternal
	tst.w d1
	beq.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; groupedDefinition

; A0=raw token,A1=exact record end. D0/CCR=status,D1=kind.
; A0 advances to the next token on success. Other registers preserved.
; Opaque payloads are skipped by their own extents before testing punctuation.
groupedTokenEnd	.block
	move.l d2, -(sp)
	move.l a1, d0
	sub.l a0, d0
	bls.w bad
	moveq #0, d1
	move.b (a0), d1
	moveq #1, d2
	cmpi.l #abi.PRVM_TOKEN_KIND_REGISTER, d1
	bls.w name
	cmpi.l #abi.PRVM_TOKEN_KIND_NUMBER, d1
	beq.w number
	cmpi.l #abi.PRVM_TOKEN_KIND_STRING, d1
	beq.w string
	cmpi.l #abi.PRVM_TOKEN_KIND_WIDE_NUMBER, d1
	beq.w wide
	cmpi.l #abi.PRVM_TOKEN_KIND_COMPILED_EXPRESSION, d1
	beq.w capsule
	cmpi.l #abi.PRVM_TOKEN_KIND_TYPED_EXPRESSION, d1
	beq.w capsule
	cmpi.l #abi.PRVM_TOKEN_KIND_OPERATOR_LAST, d1
	bhi.w bad
	bra.w extent
name
	moveq #source.NAME_TOKEN_BYTES, d2
	bra.w extent
number
	moveq #abi.PRVM_NUMBER_BYTES, d2
	bra.w extent
wide
	moveq #abi.PRVM_WIDE_NUMBER_BYTES, d2
	bra.w extent
string
capsule
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d2
	move.b 1(a0), d2
	addq.l #2, d2
extent
	cmp.l d2, d0
	blo.w bad
	adda.l d2, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; groupedTokenEnd
	.pub
