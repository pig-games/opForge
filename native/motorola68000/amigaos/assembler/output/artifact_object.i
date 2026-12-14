; @opforge-owner: opforge.assembler.output.artifacts
; A standalone unit has no executable load table. The first supported
; form owns one implicit CODE section. Validate local relocations and
; prepare every external record before opening the destination file.
writeObject	.block
	tst.w State.MetadataOutput+metadata_output.Frame.HexSet(a6)
	bne.w bad
	lea State.MetadataOutput(a6), a0
	jsr metadata_output.resolveBin
	cmpi.l #metadata_output.BIN_END, d0
	bne.w bad
	tst.l State.ResolvedOutputs+memory.Block.Used(a6)
	bne.w bad
	movea.l State.Options+Request.Libraries(a6), a0
	cmpa.w #0, a0
	beq.w plan
	tst.l linklib.State.Records+memory.Block.Used(a0)
	bne.w bad
plan
	bsr.w planHunkParts
	bne.w bad
	cmpi.l #1, State.HunkFrame+hunk.Frame.Count(a6)
	bne.w bad
	lea State.HunkParts(a6), a4
	cmpi.w #1, hunk.Part.Kind(a4)
	bne.w bad
	move.l hunk.Part.Size(a4), d0
	cmp.l hunk.Part.Used(a4), d0
	bne.w bad
	move.l hunk.Part.FixupCount(a4), d0
	mulu.w #assembly.OUTPUT_RELOC_BYTES, d0
	move.l d0, d4
	lea State.HunkDebugBytes(a6), a0
	moveq #4, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.l #1007, (a1)  ; HUNK_EXT
	move.l #4, memory.Block.Used(a0)
	move.l d4, d0
	bsr.w objectReferences
	bne.w bad
	moveq #source.UNIT_ABSOLUTE, d0
	bsr.w objectDefinitions
	bne.w bad
	moveq #source.UNIT_EXPORT, d0
	bsr.w objectDefinitions
	bne.w bad
	lea State.HunkDebugBytes(a6), a0
	move.l memory.Block.Used(a0), d0
	cmpi.l #4, d0
	beq.w stream
	movea.l memory.Block.Pointer(a0), a1
	clr.l 0(a1, d0.l)
	addq.l #4, d0
	move.l d0, State.HunkParts+hunk.Part.DebugBytes(a6)
	move.l a1, State.HunkParts+hunk.Part.DebugData(a6)
stream
	bsr.w reserveStream
	bne.w bad
	lea State.HunkStream(a6), a1
	lea State.HunkFrame(a6), a2
	move.l a2, hunk_stream.Frame.Source(a1)
	move.l memory.Block.Pointer(a0), hunk_stream.Frame.Buffer(a1)
	move.l #STREAM_BYTES, hunk_stream.Frame.Capacity(a1)
	movea.l a1, a0
	jsr hunk_stream.beginUnit
	bne.w bad
	lea State.OutputWrite(a6), a0
	move.l #hunk_stream.next, output_io.Frame.Generator(a0)
	lea State.HunkStream(a6), a2
	move.l a2, output_io.Frame.Context(a0)
	movea.l State.Options+Request.Path(a6), a1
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
	move.l #1000, (a3)+  ; HUNK_NAME
	move.l #1, (a3)+
	move.l #$434f4445, (a3)+  ; CODE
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
	move.w (sp), d0
	cmp.w source.UnitName.Mode(a4), d0
	beq.w selected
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
	tst.l symbolRows.Row.Fragment(a1)
	bne.w bad
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Context(a0), a0
	move.l d5, d1
	jsr linklib.absoluteValue
	bne.w bad
	bra.w spelling
label
	cmp.l symbolRows.Row.AnchorId(a1), d5
	bne.w bad
	cmpi.l #1, symbolRows.Row.Fragment(a1)
	bne.w bad
	cmp.l State.HunkParts+hunk.Part.Used(a6), d3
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
