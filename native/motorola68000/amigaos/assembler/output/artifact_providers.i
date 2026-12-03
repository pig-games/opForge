; @opforge-owner: opforge.assembler.output.artifacts
; Format adapters receive the same borrowed assembly and path in State. A
; source request also supplies D2=slot count, A1=slots and Cursor.Options.
; Plan validates the request and places any retained selection in State.
; Emit consumes the plan synchronously through the shared output transport.
; Both return D0/CCR=status. Registry entries are pairs of code offsets.
writeProvider	.block
	move.w d1, State.SelectedOutputKind(a6)
	move.w d1, d0
	subq.w #output_plan.BIN, d0
	cmpi.w #output_plan.PRG-output_plan.BIN, d0
	bhi.w bad
	lsl.w #2, d0
	lea ProviderTable(pc), a0
	move.w 2(a0, d0.w), -(sp)
	move.w 0(a0, d0.w), d0
	jsr 0(a0, d0.w)
	beq.w planned
	addq.l #2, sp
	tst.l d0
	rts
planned
	lea ProviderTable(pc), a0
	move.w (sp)+, d0
	jmp 0(a0, d0.w)
bad
	moveq #1, d0
	rts
	.bend  ; writeProvider

ProviderTable
	.word planFlatProvider-ProviderTable, emitFlatProvider-ProviderTable  ; BIN
	.word planHunkProvider-ProviderTable, writeHunk-ProviderTable         ; Hunk
	.word planFlatProvider-ProviderTable, emitFlatProvider-ProviderTable  ; PRG

planFlatProvider	.block
	tst.l State.OutputCursor+output_plan.Cursor.Options(a6)
	bne.w planSourceFlat
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Sections(a0), a0
	tst.w sections.State.OutputSeen(a0)
	bne.w bad
	clr.w State.SelectedRangeSet(a6)
	bra.w requireNoLibraries
bad
	moveq #1, d0
	rts
	.bend  ; planFlatProvider

emitFlatProvider	.block
	tst.l State.OutputCursor+output_plan.Cursor.Options(a6)
	beq.w writeFlat
	lea streamFlat(pc), a4
	bra.w writeFlatArtifact
	.bend  ; emitFlatProvider

planHunkProvider	.block
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Sections(a0), a0
	tst.w sections.State.OutputSeen(a0)
	beq.w bad
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a0)
	bne.w bad
	clr.w State.SelectedHunkMode(a6)
	move.l State.OutputCursor+output_plan.Cursor.Options(a6), d0
	beq.w parts
	movea.l d0, a0
	move.b (a0), State.SelectedHunkMode+1(a6)
parts
	bra.w planHunkParts
bad
	moveq #1, d0
	rts
	.bend  ; planHunkProvider

; The harness's auto capture can choose a representation without a format ID.
writeAuto	.block
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Sections(a0), a1
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a1)
	bne.w flat
	bsr.w planHunkParts
	bne.w done
	bra.w writeHunk
flat
	bsr.w requireNoLibraries
	bne.w done
	clr.w State.SelectedRangeSet(a6)
	tst.w sections.State.ScalarFlat(a1)
	bne.w writeFlat
	move.l assembly.Frame.Used(a0), State.WriteBytes(a6)
	movea.l State.Options+Request.Data(a6), a0
	move.l memory.Block.Pointer(a0), State.WritePointer(a6)
	bra.w writeFixed
done
	rts
	.bend  ; writeAuto

; Flat explicit and harness outputs cannot consume linked input records.
requireNoLibraries	.block
	move.l State.Options+Request.Libraries(a6), d0
	beq.w good
	move.l a0, -(sp)
	movea.l d0, a0
	move.l linklib.State.Records+memory.Block.Used(a0), d0
	movea.l (sp)+, a0
	beq.w good
	moveq #1, d0
	rts
good
	moveq #0, d0
	rts
	.bend  ; requireNoLibraries
