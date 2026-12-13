; @opforge-owner: opforge.assembler.language.templates
; List<ident> loops are lexical. Only direct references to the final formal
; are consumed here. Numeric loops keep their ordinary stream and scope.
; A0=session,A3/D5=checked body row/bytes,A4=definition,A6=call with ident list.
; D0/CCR=0 emit normally,1 consume,-1 invalid. Other registers preserved.
	.priv
identIteration	.block
	movem.l d1-d7/a0-a5, -(sp)
	suba.w #source.MAX_LINE, sp
	btst #LINE_PLAN_BIT, 1(a3)
	beq.w ordinary
	movea.l a0, a5
	move.l d5, d0
	subq.l #source.PLAN_TOKEN_BYTES, d0
	cmpi.l #abi.LoopRecord.VariableKind, d0
	blo.w ordinary
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, abi.LoopRecord.HeadDot(a3)
	bne.w ordinary
	; Ask the package loop parser about the numeric record without its
	; private line recipe. Do not edit the shared definition.
	movea.l a3, a1
	movea.l sp, a0
	move.l d0, d2
prefix
	move.b (a1)+, (a0)+
	subq.w #1, d2
	bne.w prefix
	movea.l sp, a0
	subq.b #source.PLAN_TOKEN_BYTES, (a0)
	bclr #LINE_PLAN_BIT, 1(a0)
	movea.l State.Package(a5), a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	jsr loops.classify
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w closing
	cmpi.l #abi.PRVM_LOOP_BFOR, d0
	beq.w numeric
	cmpi.l #abi.PRVM_LOOP_MATCHED, d0
	bne.w ordinary
	tst.l d1
	bmi.w numeric
	cmpi.l #abi.LOOP_EXPRESSION_OFFSET+1+source.NAME_TOKEN_BYTES+source.PLAN_TOKEN_BYTES, d5
	bne.w numeric
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, abi.LOOP_EXPRESSION_OFFSET(a3)
	bne.w numeric
	movea.l State.Plans(a5), a0
	move.l source.PlanToken.Handle-source.PLAN_TOKEN_BYTES(a3, d5.w), d1
	jsr plans.resolve
	bne.w bad
	lea plans.HEADER_BYTES(a1), a2
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, plans.Row.Kind(a2)
	bne.w bad
	move.l plans.Row.SpellingStart(a2), d2
	move.l plans.Row.SpellingEnd(a2), d3
	cmp.l d2, d3
	bls.w bad
	cmp.l plans.Plan.Bytes(a1), d3
	bhi.w bad
	movea.l memory.Block.Pointer(a0), a2
	movea.l a2, a3
	adda.l d2, a2
	adda.l d3, a3
	; Recover the exact variable and final name spans from the retained
	; spelling of the already classified four-word loop envelope.
	bsr.w wordSpan
	bsr.w wordSpan
	move.l a1, d6
	sub.l memory.Block.Pointer(a0), d6
	move.l d0, d7
	beq.w bad
	bsr.w wordSpan
	bsr.w wordSpan
	subq.l #1, d0
	bls.w bad
	cmpi.b #'.', (a1)+
	bne.w bad
	move.l a0, fragments.Frame.Arena(sp)
	move.l Def.HeaderPlan(a4), fragments.Frame.Header(sp)
	moveq #0, d4
	move.w Def.ParamCount(a4), d4
	move.l d4, fragments.Frame.FormalCount(sp)
	movea.l sp, a0
	moveq #fragments.MODE_LAST_NAMED, d1
	jsr fragments.resolveName
	bne.w bad
	subq.l #1, d4
	cmp.l d1, d4
	bne.w numeric
	tst.w CallFrame.Ident+fragments.Iterator.NameBytes(a6)
	bne.w bad
	movea.l fragments.Frame.Arena(sp), a1
	movea.l memory.Block.Pointer(a1), a1
	adda.l d6, a1
	move.l d7, d0
	moveq #0, d1
	jsr fragments.resolveName
	bne.w bad
	tst.l d1
	bpl.w bad
	lea CallFrame.Ident(a6), a2
	move.l d6, fragments.Iterator.NameOffset(a2)
	move.w d7, fragments.Iterator.NameBytes(a2)
	move.l CallFrame.Cursor(a6), CallFrame.IdentBody(a6)
	clr.w CallFrame.IdentDepth(a6)
	move.w CallFrame.IdentList(a6), d0
	subq.w #1, d0
	bra.w nextItem
numeric
	tst.w CallFrame.Ident+fragments.Iterator.NameBytes(a6)
	beq.w ordinary
	addq.w #1, CallFrame.IdentDepth(a6)
	bcs.w bad
	bra.w ordinary
closing
	lea CallFrame.Ident(a6), a2
	tst.w fragments.Iterator.NameBytes(a2)
	beq.w ordinary
	tst.w CallFrame.IdentDepth(a6)
	beq.w advance
	subq.w #1, CallFrame.IdentDepth(a6)
	bra.w ordinary
advance
	move.w fragments.Iterator.TextOffset(a2), d0
	add.w fragments.Iterator.TextBytes(a2), d0
	lea TEXT(a6), a1
separator
	cmp.w TEXT_BYTES(a6), d0
	bhs.w finished
	cmpi.b #',', 0(a1, d0.w)
	beq.w rewind
	addq.w #1, d0
	bra.w separator
finished
	clr.w fragments.Iterator.NameBytes(a2)
	bra.w consumed
rewind
	addq.w #1, d0
	move.l CallFrame.IdentBody(a6), CallFrame.Cursor(a6)
nextItem
	lea TEXT(a6), a1
skip
	cmp.w TEXT_BYTES(a6), d0
	bhs.w bad
	cmpi.b #' ', 0(a1, d0.w)
	bhi.w item
	addq.w #1, d0
	bra.w skip
item
	move.w d0, fragments.Iterator.TextOffset(a2)
scan
	cmp.w TEXT_BYTES(a6), d0
	bhs.w ready
	cmpi.b #',', 0(a1, d0.w)
	beq.w ready
	cmpi.b #' ', 0(a1, d0.w)
	bls.w ready
	addq.w #1, d0
	bra.w scan
ready
	sub.w fragments.Iterator.TextOffset(a2), d0
	beq.w bad
	move.w d0, fragments.Iterator.TextBytes(a2)
consumed
	moveq #1, d0
	bra.w done
ordinary
	moveq #0, d0
	bra.w done
bad
	moveq #-1, d0
done
	adda.w #source.MAX_LINE, sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts

; A2/A3=cursor/end. Return A1/D0=word/bytes, advancing A2.
wordSpan
	cmpa.l a3, a2
	bhs.w start
	cmpi.b #' ', (a2)
	bhi.w start
	addq.l #1, a2
	bra.w wordSpan
start
	movea.l a2, a1
letters
	cmpa.l a3, a2
	bhs.w length
	cmpi.b #' ', (a2)
	bls.w length
	cmpi.b #';', (a2)
	beq.w length
	addq.l #1, a2
	bra.w letters
length
	move.l a2, d0
	sub.l a1, d0
	rts
	.bend  ; identIteration
