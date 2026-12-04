; Session-owned macro descriptors. The VM owns all selected boundaries.
; Stored rows contain arena and packed-record offsets, never source pointers.
; @opforge-owner: opforge.assembler.language.macro_plans
	.module opforge.assembler.language.macro_plans
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as source
	.include "../../debug/telemetry_macros.i"
	.pub
ROW_BYTES = 32
HEADER_BYTES = 12
MAX_ROWS = 64
DISPLAY_NAME = $100; preparation-only declaration or scope-name span
DISPLAY_NAME_LIMIT = 255
DISPLAY_DETACHED = 1; exact spelling lies outside the root recipe source
; Plan extents and offset+1 handles are unsigned longs. Align to two bytes;
; grow only as needed, rather than imposing the shared scratch-block budget.
ARENA_LIMIT = $fffffffe
RECIPE_READY = 0
RECIPE_ABSENT = 1
RECIPE_INVALID = 2
STATE_BYTES = memory.Block.Used+4
Frame	.struct
Arena	.long ?
Events	.long ?
Count	.long ?
Source	.long ?
SourceBytes	.long ?
SpellingStart	.long ?  ; numeric source offset represented by Source[0]
PackedMap	.long ?
TokenCount	.long ?
RecipeEvents	.long ?
RecipeCount	.long ?
	.endstruct
Plan	.struct
Count	.long ?
Bytes	.long ?
Recipes	.long ?  ; optional arena offset to count + VM fragment rows
	.endstruct
RecipeSet	.struct
Count	.long ?
Rows	.byte ?
	.endstruct
Row	.struct
Kind	.word ?
Flags	.word ?
PackedStart	.long ?
PackedEnd	.long ?
SpellingStart	.long ?
SpellingEnd	.long ?
Aux0	.long ?
Aux1	.long ?
Aux2	.long ?
	.endstruct
FRAME_BYTES = Frame.RecipeCount+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	; A0=zero-initialized arena or prior session. Release storage and reset usage.
; D0/CCR=zero; preserves other registers.
begin	.block
	jsr memory.release
	clr.l memory.Block.Used(a0)
	moveq #0, d0
	rts
	.bend  ; begin

; A0=arena. Release all owned descriptors; D0/CCR=zero, others preserved.
finish	.block
	bra.w begin
	.bend  ; finish

; A0=Frame. D0/CCR=status; D1=arena offset plus one, or zero on failure.
; Preserves other registers. Publication is atomic; a failed prefix is unused.
create	.block
	bsr.w validateCreate
	bne.w invalidCreate
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l Frame.Arena(a6), a4
	movea.l Frame.Events(a6), a2
	move.l Frame.Count(a6), d7
	move.l Row.SpellingStart(a2), d4
	move.l Row.SpellingEnd(a2), d5
	sub.l d4, d5
	bsr.w detachedRow
	move.l a1, d0
	beq.w measureSpelling
	move.l Row.SpellingEnd(a1), d0
	sub.l Row.SpellingStart(a1), d0
measureSpelling
	move.l d0, -(sp)
	add.l d0, d5
	moveq #0, d1
	tst.l Frame.RecipeEvents(a6)
	beq.w reserve
	move.l Frame.RecipeCount(a6), d1
	lsl.l #5, d1
	addq.l #4, d1
reserve
	bsr.w reservePlan
	bne.w reserveFailed
	sub.l (sp)+, d5
	movea.l Frame.Source(a6), a0
	move.l d4, d0
	sub.l Frame.SpellingStart(a6), d0
	adda.l d0, a0
	move.l d5, d0
	bsr.w copySpelling
	bsr.w copyDetachedSpelling
rows
	moveq #7, d0
copyRow
	move.l (a2)+, (a3)+
	dbra d0, copyRow
	lea -ROW_BYTES(a3), a1
	move.l Row.PackedStart(a1), d0
	move.l Row.PackedEnd(a1), d1
	add.l d0, d0
	add.l d1, d1
	movea.l Frame.PackedMap(a6), a0
	moveq #0, d5
	move.w 0(a0, d0.l), d5
	move.l d5, Row.PackedStart(a1)
	moveq #0, d5
	move.w 0(a0, d1.l), d5
	move.l d5, Row.PackedEnd(a1)
	move.l Row.SpellingStart(a1), d0
	move.l Row.SpellingEnd(a1), d1
	cmpi.w #DISPLAY_NAME, Row.Kind(a1)
	bne.w rebaseSpelling
	tst.w Row.Flags(a1)
	beq.w rebaseSpelling
	sub.l d0, d1
	movea.l memory.Block.Pointer(a4), a0
	adda.l d3, a0
	move.l HEADER_BYTES+Row.SpellingEnd(a0), d0
	add.l d0, d1
	bra.w spellingReady
rebaseSpelling
	sub.l d4, d0
	sub.l d4, d1
	add.l d2, d0
	add.l d2, d1
spellingReady
	move.l d0, Row.SpellingStart(a1)
	move.l d1, Row.SpellingEnd(a1)
	cmpi.w #abi.PRVM_RESULT_MACRO_FORMAL, Row.Kind(a1)
	beq.w formalType
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, Row.Kind(a1)
	bne.w rowReady
	move.l Row.Aux2(a1), d0
	bra.w auxiliary
formalType
	move.l Row.Aux0(a1), d0
auxiliary
	cmpi.l #-1, d0
	beq.w rowReady
	add.l d0, d0
	moveq #0, d1
	move.w 0(a0, d0.l), d1
	cmpi.w #abi.PRVM_RESULT_MACRO_FORMAL, Row.Kind(a1)
	bne.w callAuxiliary
	move.l d1, Row.Aux0(a1)
	bra.w rowReady
callAuxiliary
	move.l d1, Row.Aux2(a1)
rowReady
	subq.l #1, d7
	bne.w rows
	bsr.w storeRecipes
	bne.w bad
	move.l d6, memory.Block.Used(a4)
	.TELEMETRY_COMPACT runtime_profile.compactProgramRows, Frame.Count(a6)
	.TELEMETRY_COMPACT runtime_profile.compactProgramRows, Frame.RecipeCount(a6)
	move.l d6, d0
	sub.l d3, d0
	.TELEMETRY_COMPACT runtime_profile.compactMetadataBytes, d0
	move.l d3, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w done
reserveFailed
	addq.l #4, sp
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
invalidCreate
	moveq #0, d1
	tst.l d0
	rts
	.bend  ; create

	.priv
; A2=first plan event,D7=row count. A1=detached final row or zero; D0 clobbered.
detachedRow	.block
	move.l d7, d0
	subq.l #1, d0
	lsl.l #5, d0
	lea 0(a2, d0.l), a1
	cmpi.w #DISPLAY_NAME, Row.Kind(a1)
	bne.w absent
	cmpi.w #DISPLAY_DETACHED, Row.Flags(a1)
	beq.w done
absent
	suba.l a1, a1
done
	rts
	.bend  ; detachedRow

; Copy the exact bounded detached spelling immediately after the root spelling.
; A5=destination cursor, A6=create frame. D0/A0-A1 clobbered.
copyDetachedSpelling	.block
	bsr.w detachedRow
	move.l a1, d0
	beq.w done
	movea.l Frame.Source(a6), a0
	move.l Row.SpellingStart(a1), d0
	sub.l Frame.SpellingStart(a6), d0
	adda.l d0, a0
	move.l Row.SpellingEnd(a1), d0
	sub.l Row.SpellingStart(a1), d0
	bra.w copySpelling
done
	rts
	.bend  ; copyDetachedSpelling

; A0=source,A5=destination,D0=bytes. Advance both cursors.
copySpelling	.block
	tst.l d0
	beq.w done
copy
	move.b (a0)+, (a5)+
	subq.l #1, d0
	bne.w copy
done
	rts
	.bend  ; copySpelling
	.pub

; A0=Frame. Validate exactly the create boundary without allocating a candidate.
; D0/CCR=status; all other registers preserved. No output is published.
validate	.block
	bra.w validateCreate
	.bend  ; validate

; A0=unbound PRVM fragment rows,D0=count,D1=whole source bytes.
; D0/CCR=status; all other registers preserved. Validate before capture
; publication as well as final plan creation; no token map or arena is needed.
validateRecipeRows	.block
	movem.l d5/d7/a2, -(sp)
	cmpi.l #MAX_ROWS, d0
	bhi.w bad
	movea.l a0, a2
	move.l d0, d7
	move.l d1, d5
	bsr.w validateRecipes
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d5/d7/a2
	tst.l d0
	rts
	.bend  ; validateRecipeRows
	.priv

; A0=Frame. Shared create preflight without output storage. The VM owns kinds
; and spans; recipe rows remain relative to the selected spelling view.
validateCreate	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a0, a4
	movea.l Frame.Events(a4), a2
	move.l Frame.Count(a4), d7
	beq.w bad
	cmpi.l #MAX_ROWS, d7
	bhi.w bad
	move.l Row.SpellingStart(a2), d4
	move.l Row.SpellingEnd(a2), d5
	cmp.l d4, d5
	blo.w bad
	cmp.l Frame.SpellingStart(a4), d4
	blo.w bad
	move.l d5, d0
	sub.l Frame.SpellingStart(a4), d0
	cmp.l Frame.SourceBytes(a4), d0
	bhi.w bad
row
	move.l Row.PackedStart(a2), d0
	cmp.l Frame.TokenCount(a4), d0
	bhi.w bad
	move.l Row.PackedEnd(a2), d1
	cmp.l d0, d1
	blo.w bad
	cmp.l Frame.TokenCount(a4), d1
	bhi.w bad
	add.l d0, d0
	add.l d1, d1
	movea.l Frame.PackedMap(a4), a0
	moveq #0, d2
	move.w 0(a0, d0.l), d2
	cmpi.l #256, d2
	bhi.w bad
	moveq #0, d3
	move.w 0(a0, d1.l), d3
	cmpi.l #256, d3
	bhi.w bad
	cmp.l d2, d3
	blo.w bad
	move.l Row.SpellingStart(a2), d0
	move.l Row.SpellingEnd(a2), d1
	cmp.l d0, d1
	blo.w bad
	cmpi.w #DISPLAY_NAME, Row.Kind(a2)
	beq.w display
	cmp.l d4, d0
	blo.w bad
	cmp.l d5, d1
	bhi.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_FORMAL, Row.Kind(a2)
	beq.w formal
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, Row.Kind(a2)
	bne.w next
	move.l Row.Aux2(a2), d0
	bra.w auxiliary
display
	cmpi.l #1, d7
	bne.w bad
	tst.w Row.Flags(a2)
	bne.w detached
	cmp.l d4, d0
	blo.w bad
	cmp.l d5, d1
	bhi.w bad
	bra.w displayGeometry
detached
	cmpi.w #DISPLAY_DETACHED, Row.Flags(a2)
	bne.w bad
	cmp.l Frame.SpellingStart(a4), d0
	blo.w bad
	move.l d1, -(sp)
	sub.l Frame.SpellingStart(a4), d1
	cmp.l Frame.SourceBytes(a4), d1
	movem.l (sp)+, d1
	bhi.w bad
displayGeometry
	cmpi.l #source.RECORD_HEADER_BYTES, d2
	blo.w bad
	sub.l d2, d3
	cmpi.l #source.NAME_TOKEN_BYTES, d3
	bne.w bad
	move.l Row.Aux0(a2), d2
	cmp.l Frame.TokenCount(a4), d2
	bhs.w bad
	sub.l d0, d1
	beq.w bad
	cmpi.l #DISPLAY_NAME_LIMIT, d1
	bhi.w bad
	bra.w next
formal
	move.l Row.Aux0(a2), d0
auxiliary
	cmpi.l #-1, d0
	beq.w next
	cmp.l Frame.TokenCount(a4), d0
	bhs.w bad
	add.l d0, d0
	moveq #0, d1
	move.w 0(a0, d0.l), d1
	cmpi.w #abi.PRVM_RESULT_MACRO_FORMAL, Row.Kind(a2)
	bne.w next
	cmpi.l #256, d1
	bhi.w bad
next
	adda.w #ROW_BYTES, a2
	subq.l #1, d7
	bne.w row
	tst.l Frame.RecipeEvents(a4)
	beq.w good
	move.l Frame.RecipeCount(a4), d7
	cmpi.l #MAX_ROWS, d7
	bhi.w bad
	movea.l Frame.RecipeEvents(a4), a2
	sub.l d4, d5
	bsr.w validateRecipes
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; validateCreate

; A2=normalized fragment rows,D7=count,D5=whole spelling bytes.
; D0/CCR=status; other registers preserved. Shared by preflight and storage.
validateRecipes	.block
	movem.l d1-d3/d7/a2, -(sp)
	moveq #0, d3
recipe
	tst.l d7
	beq.w complete
	cmp.l Row.SpellingStart(a2), d3
	bne.w bad
	move.l Row.SpellingEnd(a2), d3
	cmp.l Row.SpellingStart(a2), d3
	bls.w bad
	cmp.l d5, d3
	bhi.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_LITERAL, Row.Kind(a2)
	blo.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_SUPPLIED_LIST, Row.Kind(a2)
	bhi.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_NAMED, Row.Kind(a2)
	bne.w nextRecipe
	move.l Row.Aux0(a2), d0
	cmp.l Row.SpellingStart(a2), d0
	blo.w bad
	move.l Row.Aux1(a2), d1
	cmp.l d0, d1
	bls.w bad
	cmp.l d3, d1
	bhi.w bad
nextRecipe
	adda.w #ROW_BYTES, a2
	subq.l #1, d7
	bra.w recipe
complete
	cmp.l d5, d3
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/d7/a2
	tst.l d0
	rts
	.bend  ; validateRecipes
	.pub

; A0=arena,D1=nonzero handle. D0/CCR=status,A1=plan on success.
; Preserves other registers. The bounded plan must remain in the live arena.
resolve	.block
	movem.l d1-d3, -(sp)
	tst.l d1
	beq.w bad
	subq.l #1, d1
	move.l memory.Block.Used(a0), d2
	sub.l d1, d2
	bcs.w bad
	cmpi.l #HEADER_BYTES, d2
	blo.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	move.l Plan.Count(a1), d3
	beq.w bad
	cmpi.l #MAX_ROWS, d3
	bhi.w bad
	lsl.l #5, d3
	add.l #HEADER_BYTES, d3
	cmp.l d2, d3
	bhi.w bad
	move.l Plan.Bytes(a1), d2
	cmp.l memory.Block.Used(a0), d2
	bhi.w bad
	sub.l d1, d2
	bcs.w bad
	cmp.l d3, d2
	blo.w bad
	.TELEMETRY_COMPACT runtime_profile.compactLookup, #1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3
	tst.l d0
	rts
	.bend  ; resolve
; A0=arena,D1=handle. D0/CCR=status,A1=owned prospective name spelling,
; D1=bytes (zero for absent),D2=source token ordinal. Other registers preserved.
displayView	.block
	movem.l d3-d4/a2, -(sp)
	bsr.w resolve
	bne.w bad
	move.l Plan.Count(a1), d2
	subq.l #1, d2
	lsl.l #5, d2
	lea HEADER_BYTES(a1, d2.l), a2
	cmpi.w #DISPLAY_NAME, Row.Kind(a2)
	bne.w absent
	move.l d2, d4
	addi.l #HEADER_BYTES+ROW_BYTES-1, d4
	add.l d1, d4
	bcs.w bad
	cmp.l HEADER_BYTES+Row.SpellingStart(a1), d4
	bhi.w bad
	move.l Row.SpellingStart(a2), d3
	cmp.l HEADER_BYTES+Row.SpellingStart(a1), d3
	blo.w bad
	move.l Row.SpellingEnd(a2), d4
	tst.w Row.Flags(a2)
	bne.w detached
	cmp.l HEADER_BYTES+Row.SpellingEnd(a1), d4
	bhi.w bad
	bra.w spellingBounds
detached
	cmpi.w #DISPLAY_DETACHED, Row.Flags(a2)
	bne.w bad
	cmp.l HEADER_BYTES+Row.SpellingEnd(a1), d3
	bne.w bad
spellingBounds
	cmp.l Plan.Bytes(a1), d4
	bhi.w bad
	sub.l d3, d4
	bls.w bad
	cmpi.l #DISPLAY_NAME_LIMIT, d4
	bhi.w bad
	move.l d4, d1
	move.l Row.Aux0(a2), d2
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	bra.w ready
absent
	moveq #0, d1
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d3-d4/a2
	tst.l d0
	rts
	.bend  ; displayView

; A0=arena,D1=handle. D0/CCR=RECIPE_READY/ABSENT/INVALID.
; On success A1=bounded recipe rows,D1=count,D2=owned spelling base.
; Other registers preserved; no pointer survives the arena's next mutation.
recipeView	.block
	movem.l d3-d5/a2-a3, -(sp)
	bsr.w resolve
	bne.w invalid
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, HEADER_BYTES+Row.Kind(a1)
	bne.w invalid
	move.l Plan.Recipes(a1), d0
	beq.w absent
	move.l Plan.Count(a1), d3
	lsl.l #5, d3
	addi.l #HEADER_BYTES, d3
	add.l d1, d3
	subq.l #1, d3
	cmp.l d3, d0
	blo.w invalid
	move.l d0, d4
	addi.l #RecipeSet.Rows, d4
	bcs.w invalid
	cmp.l Plan.Bytes(a1), d4
	bhi.w invalid
	movea.l memory.Block.Pointer(a0), a2
	adda.l d0, a2
	move.l RecipeSet.Count(a2), d1
	cmpi.l #MAX_ROWS, d1
	bhi.w invalid
	move.l d1, d5
	lsl.l #5, d5
	add.l d4, d5
	bcs.w invalid
	cmp.l Plan.Bytes(a1), d5
	bhi.w invalid
	move.l HEADER_BYTES+Row.SpellingStart(a1), d2
	cmp.l d5, d2
	blo.w invalid
	move.l HEADER_BYTES+Row.SpellingEnd(a1), d3
	cmp.l d2, d3
	blo.w invalid
	cmp.l Plan.Bytes(a1), d3
	bhi.w invalid
	lea RecipeSet.Rows(a2), a1
	movea.l a1, a3
	move.l d1, d4
row
	tst.l d4
	beq.w ready
	move.l Row.SpellingStart(a3), d5
	cmp.l d2, d5
	blo.w invalid
	move.l Row.SpellingEnd(a3), d0
	cmp.l d5, d0
	bls.w invalid
	cmp.l d3, d0
	bhi.w invalid
	adda.w #ROW_BYTES, a3
	subq.l #1, d4
	bra.w row
ready
	moveq #RECIPE_READY, d0
	bra.w done
absent
	moveq #RECIPE_ABSENT, d0
	bra.w done
invalid
	moveq #RECIPE_INVALID, d0
done
	movem.l (sp)+, d3-d5/a2-a3
	tst.l d0
	rts
	.bend  ; recipeView
	.priv
; Normalize VM-selected fragment spans into the same owned spelling region.
; A4=arena,A6=initial frame,D2=spelling offset,D3=plan offset. D0=status;
; preserves others. The caller publishes Used only after this succeeds.
storeRecipes	.block
	movem.l d1-d7/a0-a3, -(sp)
	tst.l Frame.RecipeEvents(a6)
	beq.w good
	movea.l memory.Block.Pointer(a4), a0
	adda.l d3, a0
	move.l Plan.Recipes(a0), d0
	beq.w bad
	movea.l memory.Block.Pointer(a4), a1
	adda.l d0, a1
	move.l Frame.RecipeCount(a6), d7
	move.l d7, (a1)+
	movea.l Frame.Events(a6), a0
	move.l Row.SpellingEnd(a0), d4
	sub.l Row.SpellingStart(a0), d4
	movea.l Frame.RecipeEvents(a6), a2
	move.l d4, d5
	bsr.w validateRecipes
	bne.w bad
	moveq #0, d5
next
	tst.l d7
	beq.w complete
	move.l Row.SpellingEnd(a2), d5
	movea.l a1, a3
	moveq #7, d0
copy
	move.l (a2)+, (a1)+
	dbra d0, copy
	add.l d2, Row.SpellingStart(a3)
	add.l d2, Row.SpellingEnd(a3)
	cmpi.w #abi.PRVM_RESULT_MACRO_NAMED, Row.Kind(a3)
	bne.w advance
	add.l d2, Row.Aux0(a3)
	add.l d2, Row.Aux1(a3)
advance
	subq.l #1, d7
	bra.w next
complete
	cmp.l d4, d5
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; storeRecipes

; A4=arena,D7=count,D4=source start,D5=spelling bytes,D1=recipe region bytes.
; D0/CCR=status. D2=spelling offset,D3=prior Used,D6=reserved end;
; A3=rows,A5=spelling destination. Clobbers A0; Used remains unpublished.
reservePlan	.block
	move.l d7, d6
	lsl.l #5, d6
	add.l #HEADER_BYTES, d6
	bcs.w bad
	add.l d5, d6
	bcs.w bad
	add.l d1, d6
	bcs.w bad
	addq.l #1, d6
	bcs.w bad
	andi.l #$fffffffe, d6
	move.l memory.Block.Used(a4), d3
	add.l d3, d6
	bcs.w bad
	move.l d6, d0
	movea.l a4, a0
	; D1 remains the recipe-region byte count after reserving the whole arena.
	move.l d1, -(sp)
	move.l #ARENA_LIMIT, d1
	jsr memory.reserveBounded
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	movea.l memory.Block.Pointer(a4), a3
	adda.l d3, a3
	move.l d7, (a3)+
	move.l d6, (a3)+
	move.l d7, d2
	lsl.l #5, d2
	add.l d3, d2
	add.l #HEADER_BYTES, d2
	clr.l (a3)
	tst.l d1
	beq.w noRecipes
	move.l d2, (a3)
	add.l d1, d2
noRecipes
	addq.l #4, a3
	movea.l memory.Block.Pointer(a4), a5
	adda.l d2, a5
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; reservePlan

	.include "macro_plan_clone.i"

	.endsection
	.endmodule
