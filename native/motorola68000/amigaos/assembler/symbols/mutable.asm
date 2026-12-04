; Statement-time signed scalar storage for read-write declarations.
; Values persist between assembly passes, matching forward/self initializers.
; @opforge-owner: opforge.assembler.symbols.mutable
	.module opforge.assembler.symbols.mutable
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.assembler.prepare.expression as expression
	.use opforge.vm.exprvm.runtime as runtime
	.use opforge.vm.exprvm.assignment as assignment
	.use opforge.assembler.values.values as values
	.use opforge.assembler.values.structs as structs
	.use opforge.assembler.source.records as source
	.pub
DEFINED = 3
; Readonly statement-time scalar proof; unlike dependency ABSOLUTE, recompute.
SNAPSHOT_ABSOLUTE = 4
INVALID_RECORDS = 1
UpdateFrame	.struct
LeftLow	.long ?
LeftHigh	.long ?
Action	.long ?
Identity	.long ?
	.endstruct
UPDATE_BYTES = UpdateFrame.Identity+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=name+mutable marker+compiled scalar,A1=end,A2=Context.
; D0/CCR=status; other registers preserved. Stores both signed64 words only
; after full expression/ownership validation. Pass1 may retain unresolved
; placeholders; pass2 requires a resolved value. No immutable graph mutation.
execute	.block
	movem.l d1-d7/a0-a6, -(sp)
	tst.b 3(a0)
	bne.w bad
	moveq #0, d4
	move.w 1(a0), d4
	movea.l package.Context.Package(a2), a3
	cmp.w package.Header.NameCount(a3), d4
	blo.w bad
	cmp.l package.Context.Count(a2), d4
	bhs.w bad
	movea.l package.Context.Defined(a2), a3
	tst.b 0(a3, d4.l)
	beq.w evaluate
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w good
	moveq #0, d0
	move.b 0(a3, d4.l), d0
	andi.b #$7f, d0
	cmpi.b #DEFINED, d0
	bne.w bad
evaluate
	addq.l #5, a0
	movea.l a2, a6
	jsr expression.evaluateValue
	movea.l a6, a2
	tst.l d0
	bne.w bad
	tst.l d2
	beq.w resolved
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bad
resolved
	cmpa.l a1, a0
	bne.w bad
	cmpi.l #values.STRUCT_LITERAL, package.Context.Kind(a2)
	bne.w captureReady
	movem.l d1-d2/a0, -(sp)
	move.l d1, d0
	movea.l package.Context.Owner(a2), a0
	jsr structs.assemblerLiteral
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	bne.w bad
captureReady
	; ExprVM validates descriptors: flat lists/ranges are absolute, while
	; typed compounds retain address proof in their immutable cells.
	movem.l d1-d2/a0, -(sp)
	movea.l package.Context.Owner(a2), a0
	move.l a0, d0
	beq.w noOwner
	move.l d4, d1
	move.l package.Context.Kind(a2), d2
	jsr values.setKind
	bra.w kindReady
noOwner
	tst.l package.Context.Kind(a2)
	beq.w kindReady
	moveq #1, d0
kindReady
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	bne.w bad
	movea.l package.Context.Values(a2), a3
	move.l d4, d5
	lsl.l #3, d5
	move.l d1, runtime.Value.Low(a3, d5.l)
	move.l package.Context.High(a2), runtime.Value.High(a3, d5.l)
	movea.l package.Context.Defined(a2), a3
	move.b #DEFINED, 0(a3, d4.l)
	tst.l package.Context.Kind(a2)
	beq.w scalarStored
	tst.l d2
	beq.w compoundStored
	clr.b 0(a3, d4.l)
	bra.w scalarStored
compoundStored
	move.b #DEFINED+(1<<expression.COMPOUND_BIT), 0(a3, d4.l)
scalarStored
	movea.l package.Context.SectionIds(a2), a3
	clr.b 0(a3, d4.l)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; execute
; A0=name+update marker+compiled RHS,A1=end,A2=Context.
; Resolve only an already initialized mutable scalar. The shared ExprVM owner
; computes the update; neither a new local declaration nor a typed value is made.
; D0/CCR=status; all other registers preserved. Commit the cell after validation.
update	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #UPDATE_BYTES, sp
	movea.l sp, a5
	tst.b source.NameToken.Qualifier(a0)
	bne.w bad
	moveq #0, d4
	move.w source.NameToken.Id(a0), d4
	move.l d4, UpdateFrame.Identity(a5)
	movea.l package.Context.Package(a2), a3
	cmp.w package.Header.NameCount(a3), d4
	blo.w bad
	cmp.l package.Context.Count(a2), d4
	bhs.w bad
	movea.l package.Context.Defined(a2), a3
	cmpi.b #DEFINED, 0(a3, d4.l)
	bne.w bad
	movea.l package.Context.Values(a2), a3
	lsl.l #3, d4
	move.l runtime.Value.Low(a3, d4.l), UpdateFrame.LeftLow(a5)
	move.l runtime.Value.High(a3, d4.l), UpdateFrame.LeftHigh(a5)
	moveq #0, d0
	move.b source.DECLARATION_MARKER(a0), d0
	subi.w #source.TOKEN_UPDATE_FIRST, d0
	cmpi.w #source.TOKEN_UPDATE_LAST-source.TOKEN_UPDATE_FIRST, d0
	bhi.w bad
	move.l d0, UpdateFrame.Action(a5)
	addq.l #source.DECLARATION_VALUE, a0
	movea.l a2, a6
	jsr expression.evaluateValue
	movea.l a6, a2
	tst.l d0
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	tst.l package.Context.Kind(a2)
	bne.w bad
	tst.l d2
	beq.w resolved
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bad
resolved
	move.l d1, d3
	move.l package.Context.High(a2), d4
	move.l UpdateFrame.LeftLow(a5), d1
	move.l UpdateFrame.LeftHigh(a5), d2
	move.l UpdateFrame.Action(a5), d0
	jsr assignment.apply
	bne.w bad
	move.l UpdateFrame.Identity(a5), d4
	lsl.l #3, d4
	movea.l package.Context.Values(a2), a3
	move.l d1, runtime.Value.Low(a3, d4.l)
	move.l d2, runtime.Value.High(a3, d4.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #UPDATE_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; update
	.endsection
	.endmodule
