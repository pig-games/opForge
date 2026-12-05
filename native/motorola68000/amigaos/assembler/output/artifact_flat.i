; @opforge-owner: opforge.assembler.output.artifacts
; A4=flat artifact writer, A6=artifact State. The writer borrows the initialized payload for
; one synchronous write. Validate every field before temporarily rebasing
; the buffer, then restore the addends even if that write fails.
writeFlatArtifact	.block
	movea.l State.Options+Request.Relocs(a6), a0
	tst.l memory.Block.Used(a0)
	beq.w direct
	moveq #0, d0
	bsr.w projectFlatRelocs
	bne.w done
	moveq #1, d0
	bsr.w projectFlatRelocs
	bne.w done
	jsr (a4)
	move.l d0, -(sp)
	moveq #-1, d0
	bsr.w projectFlatRelocs
	or.l (sp)+, d0
done
	tst.l d0
	rts
direct
	jmp (a4)
	.bend  ; writeFlatArtifact

; D0=zero to validate, positive to add the target base, negative to subtract
; it. The validated relocation/placement views stay fixed across all passes.
; D0/CCR=status; preserve the artifact writer's remaining arguments.
projectFlatRelocs	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d6
	movea.l State.Options+Request.Relocs(a6), a0
	move.l memory.Block.Used(a0), d5
	movea.l memory.Block.Pointer(a0), a5
	movea.l State.Options+Request.Data(a6), a0
	movea.l memory.Block.Pointer(a0), a4
	movea.l State.Options+Request.Assembly(a6), a3
	movea.l assembly.Frame.Sections(a3), a6
record
	tst.l d5
	beq.w good
	cmpi.l #assembly.OUTPUT_RELOC_BYTES, d5
	blo.w bad
	moveq #0, d0
	move.b assembly.OutputReloc.Source(a5), d0
	movea.l a6, a0
	move.l assembly.Frame.Used(a3), d1
	jsr output_plan.sectionData
	bne.w bad
	subq.l #4, d2
	bcs.w bad
	move.l assembly.OutputReloc.Offset(a5), d7
	cmp.l d2, d7
	bhi.w bad
	add.l d1, d7
	moveq #0, d0
	move.b assembly.OutputReloc.Target(a5), d0
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a6), a0
	move.l sections.SectionSlot.Origin(a0, d0.l), d4
	beq.w advance
	tst.l d6
	beq.w advance
	move.l 0(a4, d7.l), d3
	btst #assembly.OUTPUT_RELOC_LITTLE_BIT, assembly.OutputReloc.Flags+1(a5)
	beq.w adjust
	bsr.w reverseRelocBytes
adjust
	tst.l d6
	bmi.w relative
	add.l d4, d3
	bra.w encode
relative
	sub.l d4, d3
encode
	btst #assembly.OUTPUT_RELOC_LITTLE_BIT, assembly.OutputReloc.Flags+1(a5)
	beq.w store
	bsr.w reverseRelocBytes
store
	move.l d3, 0(a4, d7.l)
advance
	adda.w #assembly.OUTPUT_RELOC_BYTES, a5
	subi.l #assembly.OUTPUT_RELOC_BYTES, d5
	bra.w record
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; projectFlatRelocs

; Reverse the encoded longword in D3.
reverseRelocBytes	.block
	ror.w #8, d3
	swap d3
	ror.w #8, d3
	rts
	.bend  ; reverseRelocBytes

; Shared sparse/selected flat transport. Geometry is borrowed; only the bounded
; selection adapter and the existing 4KiB buffer belong to this output owner.
writeFlat	.block
	clr.l State.PrefixBytes(a6)
	bsr.w configureFlat
	bne.w bad
	lea State.FlatFrame(a6), a1
	move.w State.SelectedRangeSet(a6), flat_output.Frame.RangeSet(a1)
	move.l State.SelectedRangeStart(a6), flat_output.Frame.RangeStart(a1)
	move.l State.SelectedRangeEnd(a6), flat_output.Frame.RangeEnd(a1)
	movea.l State.Options+Request.Config(a6), a2
	move.w metadata.Config.Effective+metadata.Config.Fill+2(a2), flat_output.Frame.Fill(a1)
	movea.l State.Options+Request.Spans(a6), a0
	move.l memory.Block.Pointer(a0), flat_output.Frame.Spans(a1)
	move.l memory.Block.Used(a0), flat_output.Frame.SpanBytes(a1)
	bra.w streamFlat
bad
	moveq #1, d0
	rts
	.bend  ; writeFlat

; D2=count,A1=slot words from output.plan.next; Cursor.Options is immutable.
; Validate selection and complete image bounds before creating any file.
planSourceFlat	.block
	move.l d2, -(sp)
	move.l a1, -(sp)
	bsr.w configureFlat
	movea.l (sp)+, a1
	move.l (sp)+, d2
	tst.l d0
	bne.w bad
	move.l d2, d0
	movea.l State.Options+Request.Assembly(a6), a5
	move.l assembly.Frame.Used(a5), d1
	movea.l assembly.Frame.Sections(a5), a0
	lea State.FlatSpans(a6), a2
	movea.l State.OutputCursor+output_plan.Cursor.Options(a6), a3
	jsr output_plan.spans
	bne.w bad
	lea State.FlatFrame(a6), a0
	move.l a2, flat_output.Frame.Spans(a0)
	mulu.w #record_output.SPAN_BYTES, d1
	move.l d1, flat_output.Frame.SpanBytes(a0)
	clr.w flat_output.Frame.RangeSet(a0)
	btst #1, source.FlatOutputOptions.Flags+1(a3)
	beq.w rangeReady
	move.w #1, flat_output.Frame.RangeSet(a0)
rangeReady
	move.w source.FlatOutputOptions.Fill(a3), flat_output.Frame.Fill(a0)
	move.l source.FlatOutputOptions.Start(a3), flat_output.Frame.RangeStart(a0)
	move.l source.FlatOutputOptions.End(a3), flat_output.Frame.RangeEnd(a0)
	clr.l State.PrefixBytes(a6)
	cmpi.w #output_plan.PRG, State.SelectedOutputKind(a6)
	bne.w ready
	btst #3, source.FlatOutputOptions.Flags+1(a3)
	beq.w loadReady
	move.l source.FlatOutputOptions.Load(a3), d2
loadReady
	cmpi.l #$ffff, d2
	bhi.w bad
	move.b d2, State.Prefix(a6)
	lsr.w #8, d2
	move.b d2, State.Prefix+1(a6)
	move.l #2, State.PrefixBytes(a6)
ready
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; planSourceFlat

; Install only common transport inputs. Caller configures selection/range/fill.
configureFlat	.block
	bsr.w reserveStream
	bne.w done
	lea State.FlatFrame(a6), a1
	move.l memory.Block.Pointer(a0), flat_output.Frame.Buffer(a1)
	move.l #STREAM_BYTES, flat_output.Frame.Capacity(a1)
	movea.l State.Options+Request.Data(a6), a0
	move.l memory.Block.Pointer(a0), flat_output.Frame.Data(a1)
	movea.l State.Options+Request.Assembly(a6), a0
	move.l assembly.Frame.Used(a0), flat_output.Frame.DataBytes(a1)
	moveq #0, d0
done
	rts
	.bend  ; configureFlat

streamFlat	.block
	lea State.FlatFrame(a6), a0
	jsr flat_output.begin
	bne.w bad
	lea State.OutputWrite(a6), a0
	move.l State.SelectedOutputPath(a6), output_io.Frame.Path(a0)
	lea State.Prefix(a6), a2
	move.l a2, output_io.Frame.Prefix(a0)
	move.l State.PrefixBytes(a6), output_io.Frame.PrefixBytes(a0)
	move.l #flat_output.next, output_io.Frame.Generator(a0)
	lea State.FlatFrame(a6), a2
	move.l a2, output_io.Frame.Context(a0)
	bsr.w transport
	rts
bad
	moveq #1, d0
	rts
	.bend  ; streamFlat
