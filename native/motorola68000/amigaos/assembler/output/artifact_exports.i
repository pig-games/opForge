; @opforge-owner: opforge.assembler.output.artifacts

; A6=artifact State,D3=directory path bytes. The directory comes from the
; ordinary source-output cursor. No placement is required for an export.
writeExportedSections	.block
	suba.w #metadata_output.PATH_BYTES, sp
	lea State.OutputPath(a6), a0
	movea.l State.Options+Request.DosBase(a6), a2
	jsr files.ensureDirectory
	bne.w done
	lea State.GeometryNames(a6), a5
	moveq #0, d6
	move.w geometryNames.Snapshot.SlotCount(a5), d6
	cmpi.w #sections.SLOT_COUNT, d6
	bhi.w bad
	tst.w d6
	beq.w good
	movea.l State.OutputCursor+output_plan.Cursor.Options(a6), a1
	moveq #0, d5
	move.b (a1), d5
	movea.l State.Options+Request.Assembly(a6), a4
	movea.l assembly.Frame.Sections(a4), a4
	movea.l sp, a3
	move.l d3, d4
copyDirectory
	move.b (a0)+, (a3)+
	subq.w #1, d3
	bne.w copyDirectory
	cmpi.b #':', -1(a3)
	beq.w prefixReady
	cmpi.b #'/', -1(a3)
	beq.w prefixReady
	cmpi.w #metadata_output.PATH_BYTES-1, d4
	bhs.w bad
	move.b #'/', (a3)+
	addq.w #1, d4
prefixReady
	move.l #metadata_output.PATH_BYTES-5, d0
	sub.l d4, d0
	bcs.w bad
	move.l d0, d4
	moveq #0, d7
slot
	move.l d7, d0
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a4), a1
	adda.l d0, a1
	tst.w sections.SectionSlot.Seen(a1)
	beq.w advance
	cmpi.w #sections.KIND_BSS, sections.SectionSlot.Kind(a1)
	bne.w data
	cmpi.b #source.EXPORT_SECTIONS_BSS, d5
	bne.w advance
data
	movea.l a4, a0
	move.l d7, d0
	movea.l State.Options+Request.Assembly(a6), a1
	move.l assembly.Frame.Used(a1), d1
	jsr output_plan.sectionData
	bne.w done
	movea.l State.Options+Request.Data(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	adda.l d1, a0
	move.l a0, State.WritePointer(a6)
	move.l d2, State.WriteBytes(a6)
	lea geometryNames.Snapshot.Bank(a5), a0
	lea geometryNames.Snapshot.Rows(a5), a1
	move.l d7, d0
	mulu.w #geometryNames.ROW_BYTES, d0
	adda.l d0, a1
	movea.l a3, a2
	move.l d4, d0
	jsr geometryNames.copy
	bne.w done
	adda.l d1, a2
	move.b #'.', (a2)+
	move.b #'b', (a2)+
	move.b #'i', (a2)+
	move.b #'n', (a2)+
	clr.b (a2)
	move.l sp, State.SelectedOutputPath(a6)
	bsr.w writeFixed
	bne.w done
advance
	addq.w #1, d7
	cmp.w d6, d7
	blo.w slot
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	lea State.OutputPath(a6), a0
	move.l a0, State.SelectedOutputPath(a6)
	adda.w #metadata_output.PATH_BYTES, sp
	tst.l d0
	rts
	.bend  ; writeExportedSections
