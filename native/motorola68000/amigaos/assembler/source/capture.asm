; Owned unbound TKVM lines, opaque spelling and whole-line recipes. Offsets only.
; @opforge-owner: opforge.assembler.source.capture
	.module opforge.assembler.source.capture
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as writer
	.use opforge.assembler.language.macro_plans as macro_plans
	.use opforge.vm.prvm.abi as abi
	.include "../../debug/capture_telemetry.i"
	.include "../../debug/hotspot_telemetry.i"
	.pub
Region	.struct
Base	.long ?
End	.long ?
File	.long ?
Derived	.long ?
Flags	.long ?  ; acquisition properties, never persisted in BCP images
OriginStart	.long ?  ; first dynamic physical origin of this acquisition
OriginEnd	.long ?  ; exclusive dynamic origin end; root uses explicit File ID
Arena	.res memory.Block.Used+4
	.endstruct
REGION_BYTES = Region.Arena+memory.Block.Used+4
BODY_COMPLETE = 1; span can replay without rereading its selected physical root
CFG_SAFE = 2; static source includes used literal definition-directory winners
MAGIC = $42435033; BCP3, compact PRVM fragments
ROOT_FILE = 1
LISTING_NO_COUNT_BIT = 1
LISTING_HIDDEN_INCLUDE_BIT = 2
LISTING_INCLUDE_CREDIT_BIT = 3
LISTING_NO_COUNT = 1<<LISTING_NO_COUNT_BIT
CAPTURE_FLAGS = ROOT_FILE+LISTING_NO_COUNT+(1<<LISTING_HIDDEN_INCLUDE_BIT)+(1<<LISTING_INCLUDE_CREDIT_BIT)
TOKEN_LIMIT = 64
TOKEN_BYTES = writer.TOKEN_BYTES
; Unbound PRVM spans partition the spelling. The preceding end supplies
; each start. The live VM and the final macro plan keep their full row ABI.
Fragment	.struct
Kind	.byte ?
PackedEnd	.byte ?
SpellingEnd	.word ?
Aux0	.word ?
Aux1	.word ?
	.endstruct
RECIPE_BYTES = Fragment.Aux1+2
LINE_READY = 0
PLAN_ABSENT = 1
LINE_ABSENT = PLAN_ABSENT
LINE_INVALID = 2
Frame	.struct
Arena	.long ?
Tokens	.long ?
Count	.long ?
Lexemes	.long ?
LexemeBytes	.long ?
SourceBytes	.long ?
Origin	.long ?
Line	.long ?
RootFile	.word ?
Reserved	.word ?
Recipes	.long ?  ; raw PRVM rows, copied synchronously
RecipeCount	.long ?
Spelling	.long ?
CopyStart	.long ?
CopyBytes	.long ?
CodeEnd	.long ?
LineStatus	.long ?
Head	.long ?  ; borrowed original authored head, never normalized lexemes
HeadBytes	.long ?
.endstruct
FRAME_BYTES = Frame.HeadBytes+4
; Owned header: eleven raw longs, then Line.word/Count.byte/SourceFlags.byte.
; Tokens begin at byte 48; Frame keeps full-width inputs.
Record	.struct
Magic	.long ?
Bytes	.long ?
LexemeBytes	.long ?
SourceBytes	.long ?
Origin	.long ?
RecipeCount	.long ?
CopyStart	.long ?
CopyBytes	.long ?
CodeEnd	.long ?
LineStatus	.long ?
HeadBytes	.long ?  ; original authored head appended after opaque spelling
Line	.word ?
Count	.byte ?
SourceFlags	.byte ?
Tokens	.byte ?
.endstruct
HEADER_BYTES = Record.Tokens
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=Frame. Append a variable-size record to Arena. Caller owns input views;
; they must not overlap destination storage. D0/CCR=status,D1=offset+1 handle.
; Other registers preserved. A failed record is never published in Arena.Used.
create	.block
	.HOTSPOT_ENTER #HOTSPOT_CAPTURE_CONSTRUCTION
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l Frame.Arena(a6), a4
	move.l Frame.Count(a6), d6
	cmpi.l #TOKEN_LIMIT, d6
	bhi.w bad
	cmpi.l #65535, Frame.Line(a6)
	bhi.w bad
	cmpi.w #1, Frame.RootFile(a6)
	bhi.w bad
	move.l Frame.HeadBytes(a6), d0
	cmpi.l #writer.MAX_LINE-1, d0
	bhi.w bad
	cmp.l Frame.CodeEnd(a6), d0
	bhi.w bad
	mulu.w #TOKEN_BYTES, d6
	addi.l #HEADER_BYTES, d6
	add.l Frame.LexemeBytes(a6), d6
	bcs.w bad
	addq.l #3, d6
	bcs.w bad
	andi.l #$fffffffc, d6
	move.l d6, d5
	move.l Frame.RecipeCount(a6), d0
	cmpi.l #macro_plans.MAX_ROWS, d0
	bhi.w bad
	lsl.l #3, d0
	add.l d0, d6
	bcs.w bad
	add.l Frame.CopyBytes(a6), d6
	bcs.w bad
	add.l Frame.HeadBytes(a6), d6
	bcs.w bad
	addq.l #3, d6
	bcs.w bad
	andi.l #$fffffffc, d6
	move.l memory.Block.Used(a4), d3
	addq.l #3, d3
	bcs.w bad
	andi.l #$fffffffc, d3
	move.l d3, d0
	add.l d6, d0
	bcs.w bad
	move.l d0, d7
	movea.l a4, a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a4), a3
	adda.l d3, a3
	; Every field and payload is overwritten; only alignment padding needs zeroes.
	.CAPTURE_CONSTRUCTION_CLEAR_BEGIN d4
	move.l #MAGIC, Record.Magic(a3)
	move.l d6, Record.Bytes(a3)
	move.l Frame.Count(a6), d0
	move.b d0, Record.Count(a3)
	move.l Frame.LexemeBytes(a6), Record.LexemeBytes(a3)
	move.l Frame.SourceBytes(a6), Record.SourceBytes(a3)
	move.l Frame.Origin(a6), Record.Origin(a3)
	move.l Frame.Line(a6), d0
	move.w d0, Record.Line(a3)
	move.w Frame.RootFile(a6), d0
	move.b d0, Record.SourceFlags(a3)
	move.l Frame.RecipeCount(a6), Record.RecipeCount(a3)
	move.l Frame.HeadBytes(a6), Record.HeadBytes(a3)
	lea Frame.CopyStart(a6), a0
	lea Record.CopyStart(a3), a1
	moveq #3, d0
outcomes
	move.l (a0)+, (a1)+
	dbra d0, outcomes
	lea HEADER_BYTES(a3), a1
	movea.l Frame.Tokens(a6), a0
	move.l Frame.Count(a6), d0
	mulu.w #TOKEN_BYTES, d0
	bsr.w copyBytes
	movea.l Frame.Lexemes(a6), a0
	move.l Frame.LexemeBytes(a6), d0
	bsr.w copyBytes
	; A1 ends the lexemes; D5 is the aligned recipe offset.
	move.l a3, d0
	add.l d5, d0
	sub.l a1, d0
	bsr.w clearPadding
	movea.l a3, a1
	adda.l d5, a1
	movea.l Frame.Recipes(a6), a0
	move.l Frame.RecipeCount(a6), d0
	bsr.w packRecipes
	bne.w bad
	movea.l Frame.Spelling(a6), a0
	move.l Frame.CopyBytes(a6), d0
	bsr.w copyBytes
	movea.l Frame.Head(a6), a0
	move.l Frame.HeadBytes(a6), d0
	bsr.w copyBytes
	; A1 ends the authored head; D6 is the aligned record extent.
	move.l a3, d0
	add.l d6, d0
	sub.l a1, d0
	bsr.w clearPadding
	move.l Frame.RecipeCount(a6), d5
	lsl.l #3, d5
	add.l Frame.CopyBytes(a6), d5
	add.l Frame.HeadBytes(a6), d5
	.CAPTURE_CONSTRUCTION d4, Frame.Count(a6), Frame.LexemeBytes(a6), d5
	movea.l a3, a1
	move.l d6, d0
	bsr.w validate
	bne.w bad
	move.l d7, memory.Block.Used(a4)
	move.l d3, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_CAPTURE_CONSTRUCTION
	rts
	.bend  ; create

; A0=memory.Block,D1=handle. D0/CCR=status,A1=immutable bounded record.
; Other registers preserved. A failed handle has A1=0.
resolve	.block
	movem.l d1-d3/a0, -(sp)
	tst.l d1
	beq.w bad
	subq.l #1, d1
	move.l d1, d0
	andi.l #3, d0
	bne.w bad
	move.l memory.Block.Used(a0), d2
	sub.l d1, d2
	bcs.w bad
	cmpi.l #HEADER_BYTES, d2
	blo.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	move.l Record.Bytes(a1), d0
	cmp.l d2, d0
	bhi.w bad
	bsr.w validate
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	suba.l a1, a1
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; resolve

; A1=validated record,A2=disjoint scratch for MAX_ROWS PRVM rows.
; A0=scratch,D0=count. Other registers preserved. Never inspect spelling.
expandRecipes	.block
	movem.l d1-d3/a2-a3, -(sp)
	bsr.w recipeView
	movea.l a0, a3
	movea.l a2, a0
	move.l d0, d3
	beq.w done
	moveq #0, d1
	moveq #0, d2
next
	move.b (a3)+, d1
	move.w d1, (a2)+
	clr.w (a2)+
	clr.l (a2)+
	move.b (a3)+, d1
	move.l d1, (a2)+
	move.l d2, (a2)+
	move.w (a3)+, d2
	move.l d2, (a2)+
	move.w (a3)+, d1
	move.l d1, (a2)+
	move.w (a3)+, d1
	move.l d1, (a2)+
	clr.l (a2)+
	moveq #0, d1
	subq.l #1, d3
	bne.w next
done
	movem.l (sp)+, d1-d3/a2-a3
	rts
	.bend  ; expandRecipes

	.priv
; A0=raw rows,A1=private destination,D0=count. Advance both cursors.
; Reject unrepresentable fields before publication. The normal record
; validator checks all remaining kind, coverage and named-span constraints.
packRecipes	.block
	movem.l d1-d2, -(sp)
	moveq #0, d2
	tst.l d0
	beq.w done
next
	cmp.l macro_plans.Row.SpellingStart(a0), d2
	bne.w bad
	move.l macro_plans.Row.SpellingEnd(a0), d2
	move.l macro_plans.Row.Kind(a0), d1
	andi.l #$ff00ffff, d1
	or.l macro_plans.Row.PackedStart(a0), d1
	or.l macro_plans.Row.Aux2(a0), d1
	bne.w bad
	cmpi.l #255, macro_plans.Row.PackedEnd(a0)
	bhi.w bad
	move.w macro_plans.Row.SpellingEnd(a0), d1
	or.w macro_plans.Row.Aux0(a0), d1
	or.w macro_plans.Row.Aux1(a0), d1
	bne.w bad
	move.b macro_plans.Row.Kind+1(a0), (a1)+
	move.b macro_plans.Row.PackedEnd+3(a0), (a1)+
	move.w d2, (a1)+
	move.w macro_plans.Row.Aux0+2(a0), (a1)+
	move.w macro_plans.Row.Aux1+2(a0), (a1)+
	adda.w #macro_plans.ROW_BYTES, a0
	subq.l #1, d0
	bne.w next
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; packRecipes

; A1=bounded record. A0=compact rows,D0=count. Other registers kept.
recipeView	.block
	moveq #0, d0
	move.b Record.Count(a1), d0
	mulu.w #TOKEN_BYTES, d0
	addi.l #HEADER_BYTES, d0
	add.l Record.LexemeBytes(a1), d0
	addq.l #3, d0
	andi.l #$fffffffc, d0
	movea.l a1, a0
	adda.l d0, a0
	move.l Record.RecipeCount(a1), d0
	rts
	.bend  ; recipeView
	.pub
; A1=validated record. A0=owned spelling, D0=bytes, D1=source start.
; Other registers preserved; CCR unspecified.
spellingView	.block
	bsr.w recipeView
	lsl.l #3, d0
	adda.l d0, a0
	move.l Record.CopyBytes(a1), d0
	move.l Record.CopyStart(a1), d1
	rts
	.bend  ; spellingView
; A1=validated record. A0=owned original authored head,D0=bytes.
; Other registers preserved; CCR unspecified. The view expires on arena growth.
headView	.block
	move.l d1, -(sp)
	bsr.w spellingView
	adda.l d0, a0
	move.l Record.HeadBytes(a1), d0
	move.l (sp)+, d1
	rts
	.bend  ; headView
	.priv
; A1=record,D0=readable record bytes. Validate every token's owned spans.
validate	.block
	movem.l d1-d5/a0-a2, -(sp)
	cmpi.l #HEADER_BYTES, d0
	blo.w bad
	cmpi.l #MAGIC, Record.Magic(a1)
	bne.w bad
	cmp.l Record.Bytes(a1), d0
	bne.w bad
	move.l d0, d5
	moveq #0, d4
	move.b Record.Count(a1), d4
	cmpi.l #TOKEN_LIMIT, d4
	bhi.w bad
	move.l d4, d0
	mulu.w #TOKEN_BYTES, d0
	addi.l #HEADER_BYTES, d0
	add.l Record.LexemeBytes(a1), d0
	bcs.w bad
	addq.l #3, d0
	bcs.w bad
	andi.l #$fffffffc, d0
	move.l Record.RecipeCount(a1), d1
	cmpi.l #macro_plans.MAX_ROWS, d1
	bhi.w bad
	lsl.l #3, d1
	add.l d1, d0
	bcs.w bad
	add.l Record.CopyBytes(a1), d0
	bcs.w bad
	add.l Record.HeadBytes(a1), d0
	bcs.w bad
	addq.l #3, d0
	bcs.w bad
	andi.l #$fffffffc, d0
	cmp.l d5, d0
	bne.w bad
	cmpi.b #CAPTURE_FLAGS, Record.SourceFlags(a1)
	bhi.w bad
	move.l Record.HeadBytes(a1), d0
	cmpi.l #writer.MAX_LINE-1, d0
	bhi.w bad
	cmp.l Record.CodeEnd(a1), d0
	bhi.w bad
	move.l Record.CodeEnd(a1), d0
	cmp.l Record.SourceBytes(a1), d0
	bhi.w bad
	move.l Record.CopyStart(a1), d0
	add.l Record.CopyBytes(a1), d0
	bcs.w bad
	cmp.l Record.SourceBytes(a1), d0
	bhi.w bad
	move.l Record.LineStatus(a1), d1
	cmpi.l #LINE_INVALID, d1
	bhi.w bad
	tst.l d1
	bne.w suffix
	tst.l Record.CopyStart(a1)
	bne.w bad
	cmp.l Record.SourceBytes(a1), d0
	bne.w bad
	bra.w rows
suffix
	tst.l Record.RecipeCount(a1)
	bne.w bad
	; A listing may own the complete line without a usable grammar recipe.
	tst.l Record.CopyStart(a1)
	bne.w checkSuffix
	cmp.l Record.SourceBytes(a1), d0
	beq.w sourceBounds
checkSuffix
	tst.l Record.CopyBytes(a1)
	beq.w emptySuffix
	cmp.l Record.CodeEnd(a1), d0
	bne.w bad
	bra.w sourceBounds
emptySuffix
	cmp.l Record.CodeEnd(a1), d0
	bhi.w bad
	bra.w sourceBounds
rows
	bsr.w recipeView
	moveq #0, d2
	tst.l d0
	beq.w complete
fragment
	cmpi.b #abi.PRVM_RESULT_MACRO_LITERAL, Fragment.Kind(a0)
	blo.w bad
	cmpi.b #abi.PRVM_RESULT_MACRO_SUPPLIED_LIST, Fragment.Kind(a0)
	bhi.w bad
	cmpi.b #abi.PRVM_RESULT_MACRO_NAMED, Fragment.Kind(a0)
	bne.w extent
	move.w Fragment.Aux0(a0), d1
	cmp.w d2, d1
	blo.w bad
	cmp.w Fragment.Aux1(a0), d1
	bhs.w bad
	move.w Fragment.Aux1(a0), d1
	cmp.w Fragment.SpellingEnd(a0), d1
	bhi.w bad
extent
	cmp.w Fragment.SpellingEnd(a0), d2
	bhs.w bad
	move.w Fragment.SpellingEnd(a0), d2
	addq.l #RECIPE_BYTES, a0
	subq.l #1, d0
	bne.w fragment
complete
	cmp.l Record.SourceBytes(a1), d2
	bne.w bad
sourceBounds
	move.l Record.SourceBytes(a1), d3
	addq.l #1, d3
	bcs.w bad
	lea HEADER_BYTES(a1), a2
token
	tst.l d4
	beq.w good
	cmpi.w #40, writer.Token.Kind(a2)
	bhi.w bad
	move.l writer.Token.Start(a2), d0
	beq.w bad
	move.l writer.Token.End(a2), d1
	cmp.l d0, d1
	blo.w bad
	cmp.l d3, d1
	bhi.w bad
	move.l Record.LexemeBytes(a1), d0
	sub.l writer.Token.Offset(a2), d0
	bcs.w bad
	cmp.l writer.Token.Length(a2), d0
	blo.w bad
	adda.w #20, a2
	subq.l #1, d4
	bra.w token
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0-a2
	tst.l d0
	rts
	.bend  ; validate

; A1=payload end,D0=align4 gap (0..3). Clear only the caller-proven gap.
; Advance A1, return D0=0; telemetry adds the gap to constructor-local D4.
; Other registers preserved; CCR unspecified. Never receives a record extent.
clearPadding	.block
	.CAPTURE_CONSTRUCTION_CLEAR_GAP d4, d0
	tst.l d0
	beq.w done
next
	clr.b (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; clearPadding

	.pub
; A0=readable bytes,A1=disjoint destination,D0=bounded byte count.
; Both cursors advance exactly D0 bytes. D0=0, others kept, CCR unspecified.
; The 68020 supports unaligned lexeme and spelling views.
copyBytes	.block
	cmpi.l #16, d0
	blo.w small
group
	move.l (a0)+, (a1)+
	move.l (a0)+, (a1)+
	move.l (a0)+, (a1)+
	move.l (a0)+, (a1)+
	subi.l #16, d0
	cmpi.l #16, d0
	bhs.w group
small
	cmpi.l #4, d0
	blo.w tail
longs
	move.l (a0)+, (a1)+
	subq.l #4, d0
	cmpi.l #4, d0
	bhs.w longs
tail
	cmpi.l #2, d0
	blo.w byteTail
	move.w (a0)+, (a1)+
	subq.l #2, d0
byteTail
	tst.l d0
	beq.w done
	move.b (a0)+, (a1)+
	subq.l #1, d0
done
	rts
	.bend  ; copyBytes
	.endsection
	.endmodule
