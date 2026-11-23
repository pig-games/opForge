; @opforge-owner: opforge.assembler.output.artifacts
MapView	.struct
Geometry	.res mapGeometry.FRAME_BYTES
Symbols	.long ?
	.endstruct
MAP_VIEW_BYTES = MapView.Symbols+4

; The synchronous map writer borrows disjoint views of the shared stream buffer.
; Only the formatter's sort order owns a separate allocation during transport.
writeMap	.block
	bsr.w reserveStream
	bne.w bad
	movea.l memory.Block.Pointer(a0), a4
	movea.l State.Options+Request.Assembly(a6), a1
	movea.l assembly.Frame.Sections(a1), a1
	lea State.GeometryNames(a6), a2
	movea.l a4, a0
	jsr mapGeometry.begin
	bne.w bad
	lea MAP_VIEW_BYTES(a4), a5
	move.l a4, mapText.Frame.Context(a5)
	move.l #mapGeometry.read, mapText.Frame.Read(a5)
	move.l mapGeometry.Frame.RegionCount(a4), mapText.Frame.RegionCount(a5)
	move.l mapGeometry.Frame.SectionCount(a4), mapText.Frame.SectionCount(a5)
	clr.l mapText.Frame.SymbolCount(a5)
	movea.l State.OutputCursor+output_plan.Cursor.Options(a6), a0
	moveq #0, d0
	move.b (a0), d0
	move.l d0, mapText.Frame.Mode(a5)
	beq.w ready
	movea.l State.Options+Request.SymbolRows(a6), a0
	cmpa.w #0, a0
	beq.w bad
	tst.l symbolRows.State.Published(a0)
	beq.w bad
	move.l a0, MapView.Symbols(a4)
	jsr symbolRows.count
	move.l d0, mapText.Frame.SymbolCount(a5)
	move.l #readMapRow, mapText.Frame.Read(a5)
ready
	lea mapText.FRAME_BYTES(a5), a0
	move.l a0, mapText.Frame.Buffer(a5)
	move.l #STREAM_BYTES-MAP_VIEW_BYTES-mapText.FRAME_BYTES, mapText.Frame.Capacity(a5)
	lea mapText.Frame.Order(a5), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	movea.l a5, a0
	jsr mapText.begin
	bne.w finish
	lea State.OutputWrite(a6), a0
	move.l State.SelectedOutputPath(a6), output_io.Frame.Path(a0)
	clr.l output_io.Frame.PrefixBytes(a0)
	move.l #mapText.next, output_io.Frame.Generator(a0)
	move.l a5, output_io.Frame.Context(a0)
	bsr.w transport
finish
	movea.l a5, a0
	jsr mapText.release
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; writeMap

; map_text's copied-row callback. Geometry stays with the placement adapter.
readMapRow	.block
	cmpi.l #mapText.SYMBOL, d0
	bne.w geometry
	movem.l d1/a0-a4, -(sp)
	movea.l a1, a3
	movea.l a2, a4
	movea.l MapView.Symbols(a0), a0
	jsr symbolRows.raw
	bne.w done
	move.l symbolRows.Row.NameBytes(a1), d1
	beq.w bad
	cmp.l d2, d1
	bhi.w bad
	move.l d1, mapText.Row.NameBytes(a3)
	move.l symbolRows.Row.Value(a1), mapText.Row.Value(a3)
	move.l symbolRows.Row.Flags(a1), d0
	andi.l #1<<symbolRows.PUBLIC_BIT, d0
	move.l d0, mapText.Row.Visibility(a3)
name
	move.b (a2)+, (a4)+
	subq.l #1, d1
	bne.w name
	moveq #mapText.ITEM, d0
	bra.w done
bad
	moveq #mapText.INVALID, d0
done
	movem.l (sp)+, d1/a0-a4
	tst.l d0
	rts
geometry
	jmp mapGeometry.read
	.bend  ; readMapRow
