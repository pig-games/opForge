; @opforge-owner: opforge.assembler.output.artifacts
; A standalone unit has no executable load table. Finish every section's
; metadata and validate its borrowed spans before opening the destination.
writeObject	.block
	tst.w State.MetadataOutput+metadata_output.Frame.HexSet(a6)
	bne.w bad
	lea State.MetadataOutput(a6), a0
	jsr metadata_output.resolveBin
	cmpi.l #metadata_output.BIN_END, d0
	bne.w bad
	cmpi.w #api.OUTPUT_SOURCE, State.Options+Request.Kind(a6)
	beq.w declared
	tst.l State.ResolvedOutputs+memory.Block.Used(a6)
	bne.w bad
	move.l State.Options+Request.Path(a6), State.SelectedOutputPath(a6)
	bra.w selected
declared
	bsr.w beginOutputs
	lea State.OutputCursor(a6), a0
	jsr output_plan.next
	bne.w bad
	cmpi.w #output_plan.HUNK, d1
	bne.w bad
	move.l output_plan.Cursor.Options(a0), d0
	beq.w bad
	movea.l d0, a1
	cmpi.b #source.HUNK_OBJECT_FORMAT, (a1)
	bne.w bad
	bsr.w copyOutputPath
	lea State.OutputCursor(a6), a0
	jsr output_plan.next
	cmpi.l #output_plan.END, d0
	bne.w bad
selected
	movea.l State.Options+Request.Libraries(a6), a0
	cmpa.w #0, a0
	beq.w plan
	tst.l linklib.State.Records+memory.Block.Used(a0)
	bne.w bad
plan
	move.w #source.HUNK_OBJECT_FORMAT, State.SelectedHunkMode(a6)
	bsr.w planHunkParts
	bne.w bad
	bsr.w unitParts
	bne.w bad
	bsr.w reserveStream
	bne.w bad
	lea State.HunkStream(a6), a1
	lea State.HunkFrame(a6), a2
	move.l a2, hunk_stream.Frame.Source(a1)
	move.l memory.Block.Pointer(a0), hunk_stream.Frame.Buffer(a1)
	move.l #STREAM_BYTES, hunk_stream.Frame.Capacity(a1)
	movea.l a1, a0
	lea State.PartNames(a6), a1
	jsr hunk_stream.beginUnit
	bne.w bad
	lea State.OutputWrite(a6), a0
	move.l #hunk_stream.next, output_io.Frame.Generator(a0)
	lea State.HunkStream(a6), a2
	move.l a2, output_io.Frame.Context(a0)
	movea.l State.SelectedOutputPath(a6), a1
	move.l a1, output_io.Frame.Path(a0)
	movea.l a1, a2
	move.w #output_io.PATH_BYTES-1, d0
scan
	move.b (a1)+, d1
	beq.w unit
	cmpi.b #':', d1
	beq.w separator
	cmpi.b #'/', d1
	bne.w advance
separator
	movea.l a1, a2
advance
	dbra d0, scan
	bra.w bad
unit
	move.l a1, d1
	sub.l a2, d1
	subq.l #1, d1
	ble.w bad
	lea State.UnitPrefix(a6), a3
	move.l a3, output_io.Frame.Prefix(a0)
	move.l #999, (a3)+  ; HUNK_UNIT
	moveq #0, d0
	bsr.w objectName
	move.l a3, d0
	sub.l output_io.Frame.Prefix(a0), d0
	move.l d0, output_io.Frame.PrefixBytes(a0)
	bra.w transport
bad
	moveq #1, d0
	rts
	.bend  ; writeObject

; A2/D1=name/positive length, D0=type in high byte, A3=reserved destination.
objectName	.block
	move.l d1, d2
	addq.l #3, d2
	lsr.l #2, d2
	or.l d2, d0
	move.l d0, (a3)+
	lsl.l #2, d2
	clr.l -4(a3, d2.l)
copy
	move.b (a2)+, (a3)+
	subq.l #1, d2
	subq.l #1, d1
	bne.w copy
	adda.l d2, a3
	rts
	.bend  ; objectName

; Plan selected names and EXT blocks in the same order as the relocations.
; Keep offsets until the shared arena can no longer move.
unitParts	.block
	clr.l State.HunkDebugBytes+memory.Block.Used(a6)
	move.l State.HunkFrame+hunk.Frame.Count(a6), d7
	beq.w bad
	lea State.HunkParts(a6), a4
	lea State.PartNames(a6), a5
	lea State.PartSlots(a6), a3
part
	move.l a4, State.UnitPart(a6)
	moveq #0, d0
	move.b (a3)+, d0
	move.l d0, State.UnitSlot(a6)
	cmpi.w #api.OUTPUT_SOURCE, State.Options+Request.Kind(a6)
	beq.w named
	lea ImplicitName(pc), a0
	moveq #4, d1
	bra.w store
named
	move.l State.ChipSlots(a6), d1
	btst d0, d1
	beq.w fast
	move.w #$4000, hunk.Part.Reserved(a4)
fast
	move.l State.FastSlots(a6), d1
	btst d0, d1
	beq.w view
	move.w #$8000, hunk.Part.Reserved(a4)
view
	cmp.w State.GeometryNames+geometryNames.Snapshot.SlotCount(a6), d0
	bhs.w bad
	mulu.w #geometryNames.ROW_BYTES, d0
	lea State.GeometryNames+geometryNames.Snapshot.Rows(a6), a1
	adda.l d0, a1
	lea State.GeometryNames+geometryNames.Snapshot.Bank(a6), a0
	jsr geometryNames.view
	bne.w bad
store
	move.l a0, (a5)+
	move.l d1, (a5)+
	movem.l d7/a3-a5, -(sp)
	bsr.w unitExternals
	movem.l (sp)+, d7/a3-a5
	bne.w bad
	adda.w #hunk.SEGMENT_BYTES, a4
	subq.l #1, d7
	bne.w part
	move.l State.HunkDebugBytes+memory.Block.Pointer(a6), d0
	move.l State.HunkFrame+hunk.Frame.Count(a6), d7
	lea State.HunkParts(a6), a4
resolve
	tst.l hunk.Part.DebugBytes(a4)
	beq.w advance
	add.l d0, hunk.Part.DebugData(a4)
	bcs.w bad
advance
	adda.w #hunk.SEGMENT_BYTES, a4
	subq.l #1, d7
	bne.w resolve
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
ImplicitName	.byte "CODE"
	.bend  ; unitParts

; Each nonempty group owns a tag and a trailing zero. The append routines
; reserve the trailing word together with each record.
unitExternals	.block
	lea State.HunkDebugBytes(a6), a0
	move.l memory.Block.Used(a0), d0
	move.l d0, hunk.Part.DebugData(a4)
	addq.l #4, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l #1007, (a1)
	addq.l #4, memory.Block.Used(a0)
	move.l hunk.Part.FixupCount(a4), d0
	mulu.w #assembly.OUTPUT_RELOC_BYTES, d0
	bsr.w objectReferences
	bne.w bad
	moveq #source.UNIT_ABSOLUTE, d0
	bsr.w objectDefinitions
	bne.w bad
	moveq #source.UNIT_EXPORT, d0
	bsr.w objectDefinitions
	bne.w bad
	lea State.HunkDebugBytes(a6), a0
	movea.l State.UnitPart(a6), a4
	move.l memory.Block.Used(a0), d0
	move.l d0, d1
	sub.l hunk.Part.DebugData(a4), d1
	cmpi.l #4, d1
	bne.w terminate
	subq.l #4, memory.Block.Used(a0)
	bra.w good
terminate
	movea.l memory.Block.Pointer(a0), a1
	clr.l 0(a1, d0.l)
	addq.l #4, memory.Block.Used(a0)
	addq.l #4, d1
	move.l d1, hunk.Part.DebugBytes(a4)
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; unitExternals

	.include "artifact_references.i"

; D0=definition class. Resolve exact names against final occurrences.
objectDefinitions	.block
	move.w d0, -(sp)
	move.l State.UnitNames+memory.Block.Used(a6), d7
	beq.w good
	movea.l State.UnitNames+memory.Block.Pointer(a6), a4
	movea.l State.Options+Request.SymbolRows(a6), a5
	cmpa.w #0, a5
	beq.w bad
	movea.l a5, a0
	jsr symbolRows.count
	move.l d0, d6
next
	tst.l d7
	beq.w good
	moveq #0, d5
	cmpi.l #source.UnitName.Text, d7
	blo.w bad
	move.w source.UnitName.Id(a4), d5
	moveq #0, d2
	move.w source.UnitName.Length(a4), d2
	addi.l #source.UnitName.Text+1, d2
	bclr #0, d2
	sub.l d2, d7
	bcs.w bad
	clr.b source.UnitName.Target(a4)  ; reset reference grouping for the next part
	move.w (sp), d0
	cmp.w source.UnitName.Mode(a4), d0
	beq.w selected
skipDefinition
	adda.l d2, a4
	bra.w next
selected
	moveq #0, d4
find
	cmp.l d6, d4
	bhs.w bad
	move.l d4, d1
	movea.l a5, a0
	jsr symbolRows.raw
	bne.w bad
	addq.l #1, d4
	cmp.l symbolRows.Row.Id(a1), d5
	bne.w find
	move.l symbolRows.Row.Value(a1), d3
	tst.w (sp)
	beq.w label
	cmpi.w #api.OUTPUT_SOURCE, State.Options+Request.Kind(a6)
	bne.w absolute
	moveq #0, d0
	move.w source.UnitName.Target(a4), d0
	bra.w owner
label
	cmp.l symbolRows.Row.AnchorId(a1), d5
	bne.w bad
	move.l symbolRows.Row.Fragment(a1), d0
owner
	; Every definition must belong to a selected section. Emit it once.
	subq.l #1, d0
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	lea State.SlotToPart(a6), a0
	cmpi.b #$ff, 0(a0, d0.w)
	beq.w bad
	cmp.l State.UnitSlot(a6), d0
	bne.w skipDefinition
	tst.w (sp)
	beq.w relative
absolute
	tst.l symbolRows.Row.Fragment(a1)
	bne.w bad
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Context(a0), a0
	move.l d5, d1
	jsr linklib.absoluteValue
	bne.w bad
	bra.w spelling
relative
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Sections(a0), a0
	mulu.w #sections.SLOT_BYTES, d0
	adda.l d0, a0
	sub.l sections.SLOTS+sections.SectionSlot.Origin(a0), d3
	bcs.w bad
	movea.l State.UnitPart(a6), a0
	cmp.l hunk.Part.Size(a0), d3
	bhi.w bad
spelling
	move.l symbolRows.Row.NameBytes(a1), d1
	beq.w bad
	movea.l a2, a3
	move.l d1, d2
leaf
	cmpi.b #'.', (a3)+
	bne.w step
	movea.l a3, a2
	move.l d2, d1
	subq.l #1, d1
	beq.w bad
step
	subq.l #1, d2
	bne.w leaf
	; Do not let folded lookup change the external ABI.
	cmp.w source.UnitName.Length(a4), d1
	bne.w bad
	lea source.UnitName.Text(a4), a4
	movea.l a2, a1
	move.l d1, d2
exact
	cmpm.b (a1)+, (a4)+
	bne.w bad
	subq.l #1, d2
	bne.w exact
	btst #0, d1
	beq.w aligned
	addq.l #1, a4
aligned
	lea State.HunkDebugBytes(a6), a0
	move.l memory.Block.Used(a0), d0
	add.l d1, d0
	addi.l #15, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	adda.l memory.Block.Used(a0), a3
	move.l #$01000000, d0  ; EXT_DEF
	tst.w (sp)
	beq.w emit
	move.l #$02000000, d0  ; EXT_ABS
emit
	bsr.w objectName
	move.l d3, (a3)+
	move.l a3, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #2, sp
	tst.l d0
	rts
	.bend  ; objectDefinitions
