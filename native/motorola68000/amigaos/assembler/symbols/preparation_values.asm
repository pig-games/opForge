; Scope-owned preparation snapshots, durable parameters and evaluation workspace.
; @opforge-owner: opforge.assembler.symbols.preparation_values
	.module opforge.assembler.symbols.preparation_values
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.values.values as values
	.use opforge.assembler.values.structs as structs
	.use opforge.assembler.prepare.expression as expression
	.use opforge.packages.format as pkg
	.use opforge.vm.exprvm.runtime as runtime
	.priv
State	.struct
ParameterCount	.word ?
Parameters	.res pkg.PARAMETER_LIMIT*pkg.PARAMETER_BYTES
Cells	.res memory.Block.Used+4
Defined	.res memory.Block.Used+4
Known	.res values.OWNER_BYTES
ParametersOwner	.res values.OWNER_BYTES
Expression	.res 256
	.endstruct
	.pub
STATE_BYTES = State.Expression+256
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=fresh/released State. D0/CCR=status; others preserved.
begin	.block
	movem.l d1/a0, -(sp)
	tst.l State.Cells+memory.Block.Pointer(a0)
	bne.w bad
	tst.l State.Defined+memory.Block.Pointer(a0)
	bne.w bad
	.for owner in {State.Known, State.ParametersOwner}
	.for field in {values.Owner.Arena, values.Owner.Kinds, values.Owner.Work, values.Owner.Bindings, values.Owner.Seeds, values.Owner.SchemaReplay}
	tst.l owner+field+memory.Block.Pointer(a0)
	bne.w bad
	.endfor
	.endfor
	move.w #STATE_BYTES/2-1, d1
clear
	clr.w (a0)+
	dbra d1, clear
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; begin
; A0=State,D0=minimum local slots,D1=absolute base. D0/CCR=status; others kept.
; Reserve precedes publication. Failure preserves all existing cells and bounds.
reserve	.block
	movem.l d1-d3/a0-a1, -(sp)
	movea.l a0, a1
	move.l d0, d2
	move.l d1, d3
	cmpi.l #65535, d1
	bhi.w bad
	cmpi.l #65535, d0
	bhi.w bad
	add.l d0, d3
	bcs.w bad
	cmpi.l #65536, d3
	bhi.w bad
	lsl.l #3, d0
	move.l d0, d1
	lea State.Cells(a1), a0
	jsr memory.reserve
	bne.w done
	cmp.l memory.Block.Used(a0), d1
	bls.w cellsReady
	move.l d1, memory.Block.Used(a0)
cellsReady
	lea State.Defined(a1), a0
	move.l d2, d0
	jsr memory.reserve
	bne.w done
	cmp.l memory.Block.Used(a0), d2
	bls.w definedReady
	move.l d2, memory.Block.Used(a0)
definedReady
	lea State.Known(a1), a0
	move.l d3, d0
	jsr values.growSymbols
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; reserve
; A0=State. Release both lifetimes; all registers kept, CCR unspecified.
release	.block
	movem.l d0/a0-a1, -(sp)
	movea.l a0, a1
	lea State.Cells(a1), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Defined(a1), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Known(a1), a0
	jsr values.release
	lea State.ParametersOwner(a1), a0
	jsr values.release
	clr.w State.ParameterCount(a1)
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; release
; A0=State. Reset snapshots, retaining durable parameters. D0/CCR=status;
; others kept. Identity views and compound offsets expire on this reset.
clearSnapshots	.block
	movem.l d1/a0-a1, -(sp)
	movea.l a0, a1
	lea State.Known(a1), a0
	jsr values.reset
	bne.w done
	move.l State.Defined+memory.Block.Used(a1), d1
	movea.l State.Defined+memory.Block.Pointer(a1), a0
	tst.l d1
	beq.w done
clear
	clr.b (a0)+
	subq.l #1, d1
	bne.w clear
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; clearSnapshots
; A0=State -> borrowed values.Owner. No status; CCR unspecified. Specialized
; bindings/schemas/compound operations only. Array views expire on growth/reset;
; offsets survive append/scalar writes but expire on rewind/reset/release.
knownOwner	.block
	lea State.Known(a0), a0
	rts
	.bend  ; knownOwner
; A0=State -> durable parameter Owner; same borrowing rules.
parameterOwner	.block
	lea State.ParametersOwner(a0), a0
	rts
	.bend  ; parameterOwner
; A0=State,D0=base,D1=published count,D7=identity. D0/CCR=status;
; D1=low,D2=high,D3=kind,D4=defined. Unknown payload must not be consumed.
known	.block
	movem.l d5-d6/a0-a1, -(sp)
	move.l d1, d6
	move.l d7, d5
	bsr.w localIndex
	bne.w done
	movea.l State.Defined+memory.Block.Pointer(a0), a1
	moveq #0, d4
	move.b 0(a1, d5.l), d4
	lsl.l #3, d5
	movea.l State.Cells+memory.Block.Pointer(a0), a1
	move.l runtime.Value.Low(a1, d5.l), d1
	move.l runtime.Value.High(a1, d5.l), d2
	move.l d2, d5
	lea State.Known(a0), a0
	move.l d1, -(sp)
	move.l d7, d1
	jsr values.getKind
	move.l d2, d3
	move.l (sp)+, d1
	move.l d5, d2
done
	movem.l (sp)+, d5-d6/a0-a1
	tst.l d0
	rts
	.bend  ; known
; Same bounds as known. D2=low,D3=high,D4=kind,D5=defined. D0/CCR=status;
; others kept. Kind is installed before payload and the final defined byte.
setKnown	.block
	movem.l d1-d6/a0-a2, -(sp)
	movea.l a0, a2
	move.l d1, d6
	move.l d5, -(sp)
	move.l d7, d5
	bsr.w localIndex
	bne.w popDone
	move.l d2, -(sp)
	move.l d3, -(sp)
	move.l d7, d1
	move.l d4, d2
	lea State.Known(a2), a0
	jsr values.setKind
	move.l (sp)+, d3
	move.l (sp)+, d2
	tst.l d0
	bne.w popDone
	move.l d5, d1
	lsl.l #3, d1
	movea.l State.Cells+memory.Block.Pointer(a2), a1
	move.l d2, runtime.Value.Low(a1, d1.l)
	move.l d3, runtime.Value.High(a1, d1.l)
	movea.l State.Defined+memory.Block.Pointer(a2), a1
	move.l (sp), d1
	move.b d1, 0(a1, d5.l)
	moveq #0, d0
popDone
	addq.l #4, sp
	movem.l (sp)+, d1-d6/a0-a2
	tst.l d0
	rts
	.bend  ; setKnown
	.priv
; D0=base,D5=identity,D6=live count,A0=State -> D5=index,D0/CCR=status.
localIndex	.block
	cmpi.l #65535, d5
	bhi.w bad
	move.l d0, d1
	add.l d6, d1
	bcs.w bad
	cmpi.l #65536, d1
	bhi.w bad
	cmpi.l #65535, d0
	bhi.w bad
	sub.l d0, d5
	bcs.w bad
	cmp.l d6, d5
	bhs.w bad
	cmp.l State.Defined+memory.Block.Used(a0), d6
	bhi.w bad
	move.l d6, d0
	lsl.l #3, d0
	cmp.l State.Cells+memory.Block.Used(a0), d0
	bhi.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; localIndex
	.pub
; A0=State -> D0/CCR=status,A1=rows,D1=count,A2=arena,D2=arena bytes.
; Separate fields retain the cache-key framing. Views expire on mutation/release.
parameterView	.block
	move.l d3, -(sp)
	cmpi.w #pkg.PARAMETER_LIMIT, State.ParameterCount(a0)
	bhi.w bad
	lea State.ParametersOwner+values.Owner.Arena(a0), a1
	jsr values.block
	bne.w done
	moveq #0, d1
	move.w State.ParameterCount(a0), d1
	lea State.Parameters(a0), a1
	movea.l State.ParametersOwner+values.Owner.Arena+memory.Block.Pointer(a0), a2
	move.l State.ParametersOwner+values.Owner.Arena+memory.Block.Used(a0), d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; parameterView
; A0=State,D1=descriptor offset -> D0/CCR=status,A1=bounded borrowed record.
parameterRecord	.block
	movem.l d3/a0, -(sp)
	lea State.ParametersOwner(a0), a0
	jsr values.view
	movem.l (sp)+, d3/a0
	tst.l d0
	rts
	.bend  ; parameterRecord

; A0..A1=normalized, validated numeric tokens,A2=State,D0=base,D1=live count,
; D6=scalar consumer,D7=typed lowering required. D0/CCR=status,D1=low,D2=high,
; D3=kind; other registers kept. No lexical resolution or publication occurs here.
evaluate	.block
	movem.l d4-d7/a0-a6, -(sp)
	move.l d0, d4
	move.l d1, d5
	movea.l a2, a6
	movem.l a0-a3, -(sp)
	movea.l a6, a0
	jsr knownView
	movem.l (sp)+, a0-a3
	bne.w bad
	lea State.Expression(a6), a5
	movea.l a5, a3
	lea 256(a5), a4
	tst.l d7
	beq.w scalarCompile
	jsr expression.compileValue
	bra.w expressionCompiled
scalarCompile
	jsr expression.compile
expressionCompiled
	tst.l d0
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	suba.w #expression.FRAME_BYTES, sp
	movea.l sp, a2
	movea.l State.Cells+memory.Block.Pointer(a6), a0
	move.l d4, d0
	move.l d0, d3
	lsl.l #3, d3
	suba.l d3, a0
	move.l a0, expression.Frame.Values(a2)
	movea.l State.Defined+memory.Block.Pointer(a6), a0
	suba.l d0, a0
	move.l a0, expression.Frame.Defined(a2)
	add.l d5, d0
	move.l d0, expression.Frame.Count(a2)
	clr.l expression.Frame.Pc(a2)
	; The expression VM owns all transient compound records in this scope.
	lea State.Known(a6), a0
	move.l a0, expression.Frame.Owner(a2)
	clr.l expression.Frame.Kind(a2)
	clr.l expression.Frame.SectionIds(a2)
	clr.w expression.Frame.CurrentSection(a2)
	clr.w expression.Frame.Reserved(a2)
	clr.l expression.Frame.Provenance(a2)
	movea.l a5, a0
	movea.l a3, a1
	tst.l d6
	beq.w evaluateCompound
	jsr expression.evaluate
	bra.w expressionEvaluated
evaluateCompound
	jsr expression.evaluateValue
expressionEvaluated
	tst.l d0
	bne.w evaluatedBad
	tst.l d2
	bne.w evaluatedBad
	cmpa.l a1, a0
	bne.w evaluatedBad
	move.l expression.Frame.High(a2), d2
	move.l expression.Frame.Kind(a2), d3
	cmpi.l #values.STRUCT_LITERAL, d3
	bne.w capturedValue
	movem.l d1-d3/a0, -(sp)
	move.l d1, d0
	lea State.Known(a6), a0
	jsr structs.assemblerLiteral
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	bne.w evaluatedBad
capturedValue
	adda.w #expression.FRAME_BYTES, sp
	moveq #0, d0
	bra.w done
evaluatedBad
	adda.w #expression.FRAME_BYTES, sp
bad
	moveq #1, d0
done
	movem.l (sp)+, d4-d7/a0-a6
	tst.l d0
	rts
	.bend  ; evaluate

; A0=State,D0=base,D1=live count,D5=canonical ID,D6=known low,
; D2=high,D3=already declared,D4=kind.
; Snapshot parameters in their independent arena; compare immutable contents.
; Failed transfers may retain temporary arena bytes; the caller aborts/releases
; this attempt before reuse. D0/CCR=status; other registers preserved.
storeParameter	.block
	movem.l d1-d7/a0-a2, -(sp)
	move.l d0, -(sp)
	move.l d1, -(sp)
	movea.l a0, a2
	move.l State.ParametersOwner+values.Owner.Arena+memory.Block.Used(a2), -(sp)
	movem.l d5-d6, -(sp)
	move.l d1, d6
	bsr.w localIndex
	movem.l (sp)+, d5-d6
	tst.l d0
	bne.w done
	move.l d6, d7
	tst.l d4
	beq.w scalarParameter
	move.l d2, -(sp)
	move.l d3, -(sp)
	lea State.ParametersOwner(a2), a0
	movea.l State.Known+values.Owner.Arena+memory.Block.Pointer(a2), a1
	move.l State.Known+values.Owner.Arena+memory.Block.Used(a2), d0
	move.l d6, d1
	move.l d4, d3
	jsr values.copyRecord
	move.l d2, d7
	move.l (sp)+, d3
	move.l (sp)+, d2
	tst.l d0
	bne.w done
scalarParameter
	moveq #0, d0
	move.w State.ParameterCount(a2), d0
	tst.w d3
	beq.w appendParameter
	lea State.Parameters(a2), a1
	move.l d0, d1
existingParameter
	tst.l d1
	beq.w bad
	cmp.w pkg.Parameter.Id(a1), d5
	bne.w nextParameter
	cmp.w pkg.Parameter.Kind(a1), d4
	bne.w bad
	tst.l d4
	beq.w compareScalar
	move.l d1, -(sp)
	move.l pkg.Parameter.Low(a1), d1
	move.l d7, d2
	lea State.ParametersOwner(a2), a0
	jsr values.equalValues
	move.l (sp)+, d1
	tst.l d0
	bne.w done
	; Equality needs the temporary copy only until comparison completes.
	move.l (sp), d0
	jsr values.rewind
	bne.w done
	bra.w parameterStored
compareScalar
	cmp.l pkg.Parameter.Low(a1), d6
	bne.w bad
	cmp.l pkg.Parameter.High(a1), d2
	bne.w bad
	bra.w parameterStored
nextParameter
	adda.w #pkg.PARAMETER_BYTES, a1
	subq.l #1, d1
	bra.w existingParameter
appendParameter
	cmpi.w #pkg.PARAMETER_LIMIT, d0
	bhs.w bad
	mulu.w #pkg.PARAMETER_BYTES, d0
	lea State.Parameters(a2), a1
	adda.l d0, a1
	move.w d5, pkg.Parameter.Id(a1)
	move.w d4, pkg.Parameter.Kind(a1)
	move.l d7, pkg.Parameter.Low(a1)
	move.l d2, pkg.Parameter.High(a1)
	addq.w #1, State.ParameterCount(a2)
parameterStored
	movea.l a2, a0
	move.l 8(sp), d0
	move.l 4(sp), d1
	move.l d5, d7
	move.l d2, d3
	move.l d6, d2
	tst.l d4
	beq.w highReady
	moveq #0, d3
highReady
	moveq #1, d5
	jsr setKnown
	bra.w done
bad
	moveq #1, d0
done
	adda.w #12, sp
	movem.l (sp)+, d1-d7/a0-a2
	tst.l d0
	rts
	.bend  ; storeParameter

; A0=State -> D0=serialized bytes,D1=count; others preserved, CCR unspecified.
parameterBytes	.block
	move.l a0, -(sp)
	moveq #0, d1
	move.w State.ParameterCount(a0), d1
	move.l d1, d0
	mulu.w #pkg.PARAMETER_BYTES, d0
	add.l State.ParametersOwner+values.Owner.Arena+memory.Block.Used(a0), d0
	movea.l (sp)+, a0
	rts
	.bend  ; parameterBytes
; A0=State,A1=destination,D0=exact serialized bytes. Copy numeric table and
; immutable payload before scratch release. Compound offsets are payload-relative.
; D0/CCR=status; other registers preserved. No runtime pointers are serialized.
copyParameters	.block
	movem.l d1-d2/a0-a2, -(sp)
	moveq #0, d1
	move.w State.ParameterCount(a0), d1
	mulu.w #pkg.PARAMETER_BYTES, d1
	move.l State.ParametersOwner+values.Owner.Arena+memory.Block.Used(a0), d2
	add.l d1, d2
	cmp.l d0, d2
	bne.w parametersBad
	movea.l State.ParametersOwner+values.Owner.Arena+memory.Block.Pointer(a0), a2
	move.l State.ParametersOwner+values.Owner.Arena+memory.Block.Used(a0), d2
	tst.l d1
	beq.w payload
	lea State.Parameters(a0), a0
parametersCopy
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w parametersCopy
payload
	tst.l d2
	beq.w parametersDone
payloadCopy
	move.l (a2)+, (a1)+
	subq.l #4, d2
	bne.w payloadCopy
parametersDone
	moveq #0, d0
	bra.w parametersExit
parametersBad
	moveq #1, d0
parametersExit
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; copyParameters

; A0=State,A1=destination Owner. D0/CCR=status; others preserved.
exportSeeds	.block
	movem.l d1/a0-a2, -(sp)
	movea.l a1, a2
	lea State.Known+values.Owner.Seeds(a0), a0
	move.l memory.Block.Used(a0), d0
	movea.l memory.Block.Pointer(a0), a1
	movea.l a2, a0
	jsr structs.installSeeds
	bne.w done
	movea.l 4(sp), a0  ; saved preparation State
	lea State.Known+values.Owner.SchemaReplay(a0), a0
	move.l memory.Block.Used(a0), d0
	movea.l memory.Block.Pointer(a0), a1
	movea.l a2, a0
	jsr structs.installReplaySeeds
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; exportSeeds

; A0=State,A1=bounded source arena,D0=bytes,D1=offset,D3=kind.
; D0/CCR=status,D2=copied snapshot offset; others preserved.
copyKnownRecord	.block
	move.l a0, -(sp)
	lea State.Known(a0), a0
	jsr values.copyRecord
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; copyKnownRecord
; A0=State,D0=base,D1=published count. D0/CCR=status; A1=borrowed Owner,
; A2=local cells,A3=local defined bytes; other registers kept. Identity-array
; views expire on growth/reset/release. Specialized plan indexing uses Owner.
knownView	.block
	movem.l d2-d3, -(sp)
	cmpi.l #65535, d0
	bhi.w bad
	move.l d0, d2
	add.l d1, d2
	bcs.w bad
	cmpi.l #65536, d2
	bhi.w bad
	cmp.l State.Defined+memory.Block.Used(a0), d1
	bhi.w bad
	move.l d1, d3
	lsl.l #3, d3
	cmp.l State.Cells+memory.Block.Used(a0), d3
	bhi.w bad
	lea State.Known(a0), a1
	movea.l State.Cells+memory.Block.Pointer(a0), a2
	movea.l State.Defined+memory.Block.Pointer(a0), a3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3
	tst.l d0
	rts
	.bend  ; knownView
	.endsection
	.endmodule
