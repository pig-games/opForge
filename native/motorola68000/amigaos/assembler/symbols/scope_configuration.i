; Part of opforge.assembler.symbols.scopes; not an independent module.
; Configuration statement binding and typed snapshot transfer/remapping.
; Use the common binder and declaration paths; publish entries before rereading them.

	.pub

; A0=writer copy,A1=scope state,D0=buffer capacity. Normalize a canonical label
; prefix through the ordinary shared path, without declaring its value.
; D0/CCR=status,D1=statement offset (4 or9); other registers preserved.
configurationStatement	.block
	movem.l d2-d3/a0-a2/a6, -(sp)
	movea.l a1, a6
	bsr.w normalizeLabel
	bne.w done
	move.l a0, -(sp)
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	movea.l a0, a1
	adda.l d0, a1
	addq.l #4, a0
	lea memberIdentity, a2
	jsr expr.bindFields
	movea.l (sp)+, a0
	bne.w done
	moveq #4, d1
	cmpi.b #8, (a0)
	blo.w good
	cmpi.b #1, 4(a0)
	bhi.w good
	cmpi.b #5, 8(a0)
	bne.w good
	moveq #9, d1
good
	moveq #0, d0
done
	movem.l (sp)+, d2-d3/a0-a2/a6
	tst.l d0
	rts
	.bend  ; configurationStatement

; A0=bound writer record,A1=scope,D0=capacity. Capture an available schema
; through shared struct lowering without declaring ordinary assembly symbols.
; D0/CCR=status; other registers preserved. Unknown geometry is unavailable.
configurationStruct	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	movea.l a0, a5
	move.l d0, d4
	bsr.w normalizeLabel
	bne.w done
	movea.l a5, a0
	movea.l a6, a1
	movea.l a6, a2
	adda.l #STRUCT_STATE, a2
	lea keyword, a3
	move.l d4, d0
	jsr structs.line
	bne.w done
	movea.l a5, a0
	movea.l a6, a1
	jsr imports.captureValue
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; configurationStruct

; A0=scope. Abandon unavailable configuration geometry, restoring its parent.
; D0/CCR=0; other registers preserved. Ordinary preparation validates it later.
abandonConfigurationStruct	.block
	move.l a1, -(sp)
	movea.l a0, a1
	adda.l #STRUCT_STATE, a1
	tst.w structs.State.Active(a1)
	beq.w done
	move.w structs.State.Parent(a1), layout.State.Current(a0)
	clr.w structs.State.Active(a1)
	clr.l structs.State.Fields+memory.Block.Used(a1)
done
	movea.l (sp)+, a1
	moveq #0, d0
	rts
	.bend  ; abandonConfigurationStruct

; A0=writer record,A1=scope. Reject preparation effects inside deferred
; branch envelopes. Mutable assignment/update records replay in source order;
; immutable scalar ownership is selected by the packed declaration inventory.
; Scope directive identities use the existing shared scope policy.
; D0/CCR=status; other registers preserved. Does not mutate source or scope.
deferredLine	.block
	movem.l d1-d3/a0-a2/a6, -(sp)
	movea.l a1, a6
	btst #LEXICAL_BLOCK_BIT, 1(a0)
	bne.w good
	; Shared control labels publish under their enclosing activity; they are
	; not branch-body declarations. PRVM alone identifies that bounded prefix.
	movea.l layout.State.Package(a6), a1
	move.l a1, d0
	beq.w ordinaryDeferred
	adda.l pkg.Header.BranchPlan(a1), a1
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	jsr branch_parser.classifyDetailed
	bne.w bad
	tst.l d1
	beq.w ordinaryDeferred
	tst.l d3
	beq.w good
	tst.w layout.State.LoopDepth(a6)
	beq.w good
	lea layout.ITERATOR_STATE(a6), a0
	jsr iterators.scoped
	beq.w good
	bra.w bad  ; ordinary repetition cannot redeclare a control label
ordinaryDeferred
	; A retained namespace owns lexical scope separately from its address.
	tst.w layout.State.LoopDepth(a6)
	bne.w ordinaryPolicy
	bsr.w directiveHead
	bne.w ordinaryPolicy
	tst.b 1+source.NameToken.Qualifier(a2)
	bne.w ordinaryPolicy
	move.l d1, d0
	bsr.w keyword
	cmpi.l #KEY_NAMESPACE, d0
	beq.w good
ordinaryPolicy
	moveq #0, d1
	move.b (a0), d1
	addq.w #1, d1
	cmpi.w #branch_parser.Record.Operand, d1
	blo.w good
	cmpi.b #loop_abi.PRVM_TOKEN_KIND_REGISTER, branch_parser.Record.Dot(a0)
	bhi.w directive
	move.l a0, -(sp)
	lea layout.ITERATOR_STATE(a6), a0
	jsr iterators.scoped
	movea.l (sp)+, a0
	beq.w good
	; Retain readonly candidates inside deferred branches. Ordinary-loop
	; execution rejects declarations only after its branch has selected them.
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, branch_parser.Record.Qualifier(a0)
	beq.w good
	; Other ordinary-loop declaration/update restrictions remain unchanged.
	tst.w layout.State.LoopDepth(a6)
	bne.w declarationPolicy
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, branch_parser.Record.Qualifier(a0)
	beq.w good
	cmpi.b #source.TOKEN_UPDATE_FIRST, branch_parser.Record.Qualifier(a0)
	blo.w declarationPolicy
	cmpi.b #source.TOKEN_UPDATE_LAST, branch_parser.Record.Qualifier(a0)
	bls.w good
declarationPolicy
	btst #INDENT_FLAG_BIT, branch_parser.Record.Flags(a0)
	beq.w bad
	cmpi.b #loop_abi.PRVM_TOKEN_KIND_COLON, branch_parser.Record.Qualifier(a0)
	beq.w bad
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, branch_parser.Record.Qualifier(a0)
	beq.w bad
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, branch_parser.Record.Qualifier(a0)
	blo.w good
	cmpi.b #source.TOKEN_UPDATE_LAST, branch_parser.Record.Qualifier(a0)
	bls.w bad
	bra.w good
directive
	cmpi.b #loop_abi.PRVM_TOKEN_KIND_DOT, branch_parser.Record.Dot(a0)
	bne.w good
	moveq #0, d0
	move.w branch_parser.Record.Head(a0), d0
	bsr.w keyword
	tst.l d0
	beq.w good
	; Operand-named namespaces bind lexical source even in retained arms.
	cmpi.w #KEY_NAMESPACE, d0
	beq.w good
	cmpi.w #KEY_ENDNAMESPACE, d0
	beq.w good
	; The template owner retains splice choices under runtime branch controls.
	cmpi.w #KEY_SPLICE, d0
	beq.w good
	cmpi.w #KEY_IF, d0
	blo.w bad
	cmpi.w #KEY_ENDMATCH, d0
	bhi.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2/a6
	tst.l d0
	rts
	.bend  ; deferredLine

; A0=bound configuration record,A1=scope state,D0=buffer capacity.
; Process only module boundaries,
; imports and preceding known assignments. The caller selects active top-level
; records; bodies, templates, structs and sections never enter this API.
; Uses the same module/import parsers and expression VM as normal preparation.
; D0/CCR=status; other registers preserved. Consumes directives in the copy.
configurationLine	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	movea.l a0, a5
	bsr.w configurationStatement
	bne.w bad
	move.l d1, d4
	moveq #0, d6
	move.b (a5), d6
	addq.w #1, d6
	cmpi.w #9, d6
	blo.w bad
	movea.l a5, a4
	adda.w d6, a4
	movea.l a5, a0
	adda.l d4, a0
	cmpi.b #1, (a0)
	bhi.w directive
	cmpi.b #34, 4(a0)
	beq.w scalarDeclaration
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w scalarDeclaration
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	beq.w scalarDeclaration
	cmpi.b #source.TOKEN_UPDATE_FIRST, 4(a0)
	blo.w bad
	cmpi.b #source.TOKEN_UPDATE_LAST, 4(a0)
	bhi.w bad
	bsr.w bindUpdate
	bne.w bad
	bra.w captureAssignment
scalarDeclaration
	bsr.w declare
	bne.w bad
captureAssignment
	movea.l a5, a0
	movea.l a6, a1
	jsr imports.captureValue
	bra.w done
directive
	cmpi.b #7, (a0)
	bne.w bad
	cmpi.b #1, 1(a0)
	bhi.w bad
	tst.b 4(a0)
	bne.w bad
	moveq #0, d0
	move.w 2(a0), d0
	bsr.w keyword
	cmpi.l #KEY_MODULE, d0
	beq.w module
	cmpi.l #KEY_ENDMODULE, d0
	beq.w endModule
	cmpi.l #KEY_USE, d0
	beq.w importing
	cmpi.l #KEY_END, d0
	beq.w end
	bra.w bad
module
	bsr.w openModule
	bne.w bad
	bra.w consumed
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
	bra.w consumed
importing
	movea.l a6, a1
	lea bind, a2
	movea.l a6, a3
	adda.l #SECTION_STATE, a3
	jsr imports.line
	bne.w bad
	bra.w consumed
end
	addq.l #5, a0
	cmpa.l a4, a0
	bne.w bad
	tst.w layout.State.Current(a6)
	beq.w ended
	lea MODULE_STATE(a6), a0
	tst.w modules.State.FileDerived(a0)
	beq.w bad
	moveq #0, d0
	move.w layout.State.Current(a6), d0
	jsr modules.close
	bne.w bad
	clr.w layout.State.Current(a6)
	clr.w modules.State.FileDerived(a0)
ended
	move.w #1, layout.State.Ended(a6)
consumed
	move.b #3, (a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; configurationLine

; A0=completed configuration scope,A1=fresh semantic scope. Transfer incoming
; typed parameters and mapped-section metadata by canonical name, remapping
; identities through the ordinary binder before dependency bodies run.
; D0/CCR=status; other registers preserved. No configuration IDs or pointers
; survive in destination preparation records. Destination Current must be zero.
seedConfiguration	.block
	movem.l d1-d2, -(sp)
	moveq #0, d0
	moveq #0, d1
	bsr.w seedConfigurationRange
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; seedConfiguration

; A0=configuration scope,A1=semantic scope,D0=first parameter,D1=first map.
; Seed only appended incoming configuration. Existing semantic values and map
; consumption flags survive. D0/CCR=status; D1/D2=current parameter/map counts
; on success, zero on failure. Other registers preserved; Current must be zero.
seedConfigurationRange	.block
	moveq #0, d2
	bra.w seedSelectedConfiguration
	.bend  ; seedConfigurationRange

; A0=source scope,A1=destination scope,D2=one-based source provider binding.
; Copy only this provider's typed parameters with the same canonical name
; and descriptor mapping. D1=destination provider or zero for an empty set.
; D0/CCR=status, D2 scratch; other registers preserved.
seedModuleParameters	.block
	moveq #0, d0
	moveq #0, d1
	bra.w seedSelectedConfiguration
	.bend  ; seedModuleParameters

	.priv
seedSelectedConfiguration	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a1, a6
	move.l d1, -(sp)
	move.l d2, -(sp)
	clr.l -(sp)
	.VIEW_ENTER a6
	movea.l a0, a5
	tst.w layout.State.Current(a6)
	bne.w bad
	moveq #0, d7
	movem.l d0-d2/a0-a2, -(sp)
	lea layout.VALUE_STATE(a5), a0
	jsr prep.parameterView
	move.l d1, d7
	movea.l a1, a4
	tst.l d0
	movem.l (sp)+, d0-d2/a0-a2
	bne.w bad
	cmp.l d7, d0
	bhi.w bad
	sub.l d0, d7
	mulu.w #pkg.PARAMETER_BYTES, d0
	adda.l d0, a4
next
	tst.w d7
	beq.w good
	moveq #0, d0
	move.w pkg.Parameter.Id(a4), d0
	sub.w layout.State.Base(a5), d0
	bcs.w bad
	cmp.w layout.State.Count(a5), d0
	bhs.w bad
	.VIEW_READ a5, d0, a3, ViewFrame.Entry3, a6, bad
	moveq #0, d6
	move.w records.Entry.Owner(a3), d6
	beq.w bad
	cmp.w layout.State.Count(a5), d6
	bhi.w bad
	move.l VIEW_SAVED_LONG+4(sp), d2
	beq.w copyParameter
	cmp.l d2, d6
	bne.w advance
copyParameter
	bsr.w bindConfigurationName
	bne.w bad
	move.l d1, d5
	move.l d6, d0
	subq.w #1, d0
	.VIEW_READ a5, d0, a3, ViewFrame.Entry3, a6, bad
	bsr.w bindConfigurationName
	bne.w bad
	sub.w layout.State.Base(a6), d1
	bcs.w bad
	andi.l #$ffff, d1
	addq.l #1, d1
	move.l d1, VIEW_SAVED_LONG(sp)
	movea.l a6, a0
	move.l d5, d0
	move.l pkg.Parameter.Low(a4), d2
	move.l pkg.Parameter.High(a4), d3
	moveq #0, d4
	move.w pkg.Parameter.Kind(a4), d4
	movem.l d0-d2/a0/a2, -(sp)
	lea layout.VALUE_STATE(a5), a0
	jsr prep.parameterView
	move.l d2, d6
	movea.l a2, a1
	tst.l d0
	movem.l (sp)+, d0-d2/a0/a2
	bne.w bad
	lea remapConfigurationRecord, a2
	jsr imports.seedParameter
	bne.w bad
advance
	adda.w #pkg.PARAMETER_BYTES, a4
	subq.w #1, d7
	bra.w next
good
	tst.l VIEW_SAVED_LONG+4(sp)
	bne.w selected
	move.l VIEW_SAVED_LONG+8(sp), d1
	bsr.w seedConfigurationMaps
	bne.w bad
	moveq #0, d1
	movem.l d0/d2/a0-a2, -(sp)
	lea layout.VALUE_STATE(a5), a0
	jsr prep.parameterView
	tst.l d0
	movem.l (sp)+, d0/d2/a0-a2
	bne.w bad
	moveq #0, d2
	move.w SECTION_STATE+sections.State.MapCount(a5), d2
	bra.w done
selected
	move.l VIEW_SAVED_LONG(sp), d1
	moveq #0, d2
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #0, d2
	moveq #1, d0
done
	.VIEW_LEAVE a6
	adda.w #12, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; seedSelectedConfiguration
	.priv
; A0=destination Owner,D2=copied offset,A5=configuration scope,A6=semantic
; scope. Bind every nominal and member key before publishing the snapshot.
; D0/CCR=status; other registers preserved. Geometry and scalar cells are retained.
remapConfigurationRecord	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l d2, d1
	jsr values.view
	bne.w done
	move.l values.Record.Kind(a1), d4
	cmpi.l #values.STRING, d4
	bhs.w good
	cmpi.l #values.STRUCT_TYPE, d4
	blo.w good
	cmpi.l #values.STRUCT_LITERAL, d4
	bhi.w bad
	movea.l a1, a2
	move.l values.StructRecord.Nominal(a2), d0
	bsr.w bindConfigurationId
	bne.w done
	move.l d1, values.StructRecord.Nominal(a2)
	move.l values.Record.Count(a2), d7
	lea values.STRUCT_BASE_BYTES(a2), a2
	moveq #values.STRUCT_FIELD_BYTES, d6
	cmpi.l #values.STRUCT_TYPE, d4
	beq.w field
	moveq #values.FIELD_BYTES, d6
field
	tst.l d7
	beq.w good
	move.l (a2), d0
	bsr.w bindConfigurationId
	bne.w done
	move.l d1, (a2)
	adda.l d6, a2
	subq.l #1, d7
	bra.w field
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; remapConfigurationRecord

; D0=configuration identity,A5=source,A6=destination. D0/CCR=status,
; D1=rebound identity; A0/A1/A3 scratch, other registers preserved.
bindConfigurationId	.block
	sub.w layout.State.Base(a5), d0
	bcs.w bad
	cmp.w layout.State.Count(a5), d0
	bhs.w bad
	.VIEW_READ a5, d0, a3, ViewFrame.Entry3, a6, bad
	bra.w bindConfigurationName
bad
	moveq #1, d0
	rts
	.bend  ; bindConfigurationId

; A5=configuration scope,A6=semantic scope,D1=first source map. Rebind new fields
; before any dependency section is lowered. Owner/module are entry indices+1;
; logical is a folded origin ID; concrete is an exact geometry slot.
; No configuration identity survives.
; D0/CCR=status; other registers preserved.
seedConfigurationMaps	.block
	movem.l d1-d7/a0-a4, -(sp)
	.VIEW_ENTER a6
	suba.w #sections.MAP_BYTES, sp
	moveq #0, d7
	move.w SECTION_STATE+sections.State.MapCount(a5), d7
	cmpi.w #sections.MAP_CAPACITY, d7
	bhi.w bad
	cmp.l d7, d1
	bhi.w bad
	move.l d1, d4
	mulu.w #sections.MAP_BYTES, d1
	lea SECTION_STATE+sections.MAPS(a5), a4
	adda.l d1, a4
	movea.l sp, a2
nextMap
	cmp.w d7, d4
	bhs.w good
	moveq #0, d5
field
	moveq #0, d0
	move.w 0(a4, d5.w), d0
	cmpi.w #sections.Map.Concrete, d5
	beq.w concreteKey
	cmpi.w #sections.Map.Logical, d5
	bhs.w sourceId
	subq.w #1, d0
	bra.w entry
sourceId
	sub.w layout.State.Base(a5), d0
entry
	bcs.w bad
	cmp.w layout.State.Count(a5), d0
	bhs.w bad
	.VIEW_READ a5, d0, a3, ViewFrame.Entry3, a6, bad
	cmpi.w #sections.Map.Logical, d5
	blo.w bindMapModule
	; Section identities already carry complete literal source spellings.
	.VIEW_NAME a5, a3, a0, ViewFrame.Name1, a6, bad
	moveq #0, d0
	move.w records.Entry.Length(a3), d0
	movea.l a6, a1
	bsr.w bindSectionName
	bne.w bad
	bra.w store
bindMapModule
	bsr.w bindConfigurationName
	bne.w bad
	sub.w layout.State.Base(a6), d1
	bcs.w bad
	addq.w #1, d1
	bra.w store
concreteKey
	lea SECTION_STATE(a5), a0
	movea.l VIEWS(a6), a1
	adda.w #ViewFrame.Name0, a1
	move.l #layout.NAME_BYTES-1, d1
	jsr sections.copySlotName
	bne.w bad
	move.l d1, d3
	movea.l a1, a0
	move.l d3, d0
	movea.l a6, a1
	bsr.w bindSectionName
	bne.w bad
	movea.l VIEWS(a6), a1
	adda.w #ViewFrame.Name0, a1
	lea SECTION_STATE(a6), a0
	move.l d3, d0
	jsr sections.bindReference
	bne.w bad
store
	move.w d1, 0(a2, d5.w)
	addq.w #2, d5
	cmpi.w #sections.MAP_BYTES, d5
	blo.w field
	; Merge by the complete rebound identity tuple. A semantic map may
	; already exist, including one whose ordinary import consumed Seeded.
	moveq #0, d6
	lea SECTION_STATE+sections.MAPS(a6), a0
findMap
	cmp.w SECTION_STATE+sections.State.MapCount(a6), d6
	bhs.w appendMap
	move.l (a2), d0
	cmp.l (a0), d0
	bne.w nextExisting
	move.l 4(a2), d0
	cmp.l 4(a0), d0
	beq.w mapReady
nextExisting
	addq.w #1, d6
	adda.w #sections.MAP_BYTES, a0
	bra.w findMap
appendMap
	cmpi.w #sections.MAP_CAPACITY, d6
	bhs.w bad
	move.l (a2), (a0)
	move.l 4(a2), 4(a0)
	addq.w #1, SECTION_STATE+sections.State.MapCount(a6)
	move.w SECTION_STATE+sections.State.Seeded(a6), d0
	bset d6, d0
	move.w d0, SECTION_STATE+sections.State.Seeded(a6)
mapReady
	addq.w #1, d4
	adda.w #sections.MAP_BYTES, a4
	bra.w nextMap
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #sections.MAP_BYTES, sp
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; seedConfigurationMaps

; A3=configuration entry,A5=configuration scope,A6=semantic scope.
; Bind its owned canonical spelling globally. A new identity retains the
; source leaf boundary: the canonical prefix is lexical ownership, while an
; explicitly dotted source name has Leaf0. Existing destination origins stay.
; D0/CCR=status,D1=new ID,D2=flags; A0/A1 scratch, other registers preserved.
bindConfigurationName	.block
	movem.l d3-d4/a3, -(sp)
	.VIEW_NAME a5, a3, a0, ViewFrame.Name1, a6, bad
	moveq #0, d4
	move.w records.Entry.Leaf(a3), d4
	moveq #0, d3
	move.w layout.State.Count(a6), d3
	moveq #0, d0
	move.w records.Entry.Length(a3), d0
	movea.l a6, a1
	bsr.w bind
	bne.w done
	cmp.w layout.State.Count(a6), d3
	beq.w done
	; Only the newly allocated lexical identity receives source metadata.
	move.l d3, d0
	add.w layout.State.Base(a6), d0
	cmp.w d1, d0
	bne.w bad
	.VIEW_READ a6, d3, a3, ViewFrame.Entry4, a6, bad
	move.w d4, records.Entry.Leaf(a3)
	.VIEW_WRITE a6, a3, bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d4/a3
	tst.l d0
	rts
	.bend  ; bindConfigurationName
