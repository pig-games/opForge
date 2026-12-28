; @opforge-owner: opforge.assembler.output.artifacts
; A6=State. The CLI and source providers share the completed Hunk selection.
; Reserve the destinations, including the listing, before any provider opens a
; file. The stream buffer is idle until all shared locks have been released.
checkUnitOutputs	.block
	clr.l State.TextBuffer+memory.Block.Used(a6)
	tst.w State.MetadataOutput+metadata_output.Frame.HexSet(a6)
	bne.w bad
	lea State.MetadataOutput(a6), a0
	jsr metadata_output.resolveBin
	cmpi.l #metadata_output.BIN_END, d0
	bne.w bad
	movea.l State.Options+Request.Libraries(a6), a0
	cmpa.w #0, a0
	beq.w listing
	tst.l linklib.State.Records+memory.Block.Used(a0)
	bne.w bad
listing
	lea State.MetadataOutput+metadata_output.Frame.ResolvedList(a6), a0
	tst.b (a0)
	beq.w cli
	bsr.w claimPath
	bne.w bad
cli
	cmpi.w #api.OUTPUT_SOURCE, State.Options+Request.Kind(a6)
	beq.w declared
	cmpi.w #api.OUTPUT_HUNK, State.Options+Request.Kind(a6)
	bne.w cliPath
	bsr.w requireNoImports
	bne.w bad
cliPath
	movea.l State.Options+Request.Path(a6), a0
	bsr.w claimPath
	bne.w bad
declared
	bsr.w beginOutputs
next
	lea State.OutputCursor(a6), a0
	jsr output_plan.next
	cmpi.l #output_plan.END, d0
	beq.w ready
	tst.l d0
	bne.w bad
	bsr.w copyOutputPath
	cmpi.w #output_plan.MAP, d1
	beq.w claim
	cmpi.w #output_plan.HUNK, d1
	bne.w bad
	bsr.w isUnit
	beq.w claim
	bsr.w requireNoImports
	bne.w bad
claim
	lea State.OutputPath(a6), a0
	bsr.w claimPath
	bne.w bad
	bra.w next
ready
	moveq #0, d0
	bra.w finish
bad
	moveq #1, d0
finish
	lea State.TextBuffer(a6), a0
	move.l a6, -(sp)
	movea.l State.Options+Request.DosBase(a6), a6
	jsr destinations.release
	movea.l (sp)+, a6
	tst.l d0
	rts
	.bend  ; checkUnitOutputs

; A0=NUL path, A6=State. D0/CCR=status, A1/A2 scratch.
claimPath	.block
	lea State.TextBuffer(a6), a1
	movea.l State.Options+Request.Origins(a6), a2
	movem.l a3/a6, -(sp)
	movea.l State.Options+Request.AssetPaths(a6), a3
	movea.l State.Options+Request.DosBase(a6), a6
	jsr destinations.claimPath
	movem.l (sp)+, a3/a6
	rts
	.bend  ; claimPath

; D1=format. Return EQ for a standalone unit, clobber D0/A0.
isUnit	.block
	cmpi.w #output_plan.HUNK, d1
	bne.w done
	move.l State.OutputCursor+output_plan.Cursor.Options(a6), d0
	beq.w executable
	movea.l d0, a0
	cmpi.b #source.HUNK_OBJECT_FORMAT, (a0)
	rts
executable
	moveq #1, d0
done
	rts
	.bend  ; isUnit

; Executables cannot represent .extern, even with an absolute override.
requireNoImports	.block
	move.l State.UnitNames+memory.Block.Used(a6), d0
	movea.l State.UnitNames+memory.Block.Pointer(a6), a0
next
	tst.l d0
	beq.w done
	cmpi.l #source.UnitName.Text, d0
	blo.w bad
	tst.w source.UnitName.Mode(a0)
	bne.w bad
	moveq #0, d1
	move.w source.UnitName.Length(a0), d1
	addi.l #source.UnitName.Text+1, d1
	bclr #0, d1
	adda.l d1, a0
	sub.l d1, d0
	bcc.w next
bad
	moveq #1, d0
done
	rts
	.bend  ; requireNoImports
