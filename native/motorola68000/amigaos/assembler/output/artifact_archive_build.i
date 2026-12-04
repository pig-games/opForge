; @opforge-owner: opforge.assembler.output.artifacts
; Select one matching Hunk library before opening an output file. Other
; producer outputs are left to ordinary explicit assemblies of that module.
writeLibraryOutput	.block
	bsr.w beginOutputs
	moveq #-1, d6
next
	move.l State.OutputCursor+output_plan.Cursor.Offset(a6), d7
	lea State.OutputCursor(a6), a0
	jsr output_plan.next
	cmpi.l #output_plan.END, d0
	beq.w selected
	tst.l d0
	bne.w bad
	cmpi.w #output_plan.HUNK, d1
	bne.w next
	move.l State.OutputCursor+output_plan.Cursor.Options(a6), d0
	beq.w next
	movea.l d0, a0
	cmpi.b #source.HUNK_LIBRARY_FORMAT, (a0)
	blo.w next
	bsr.w copyOutputPath
	lea State.OutputPath(a6), a0
	movea.l State.Options+Request.ArchiveBuild(a6), a1
	movea.l State.Options+Request.DosBase(a6), a2
	jsr archiveBuild.matchesOutput
	bne.w next
	tst.l d6
	bpl.w bad
	move.l d7, d6
	bra.w next
selected
	tst.l d6
	bmi.w bad
	move.l d6, State.OutputCursor+output_plan.Cursor.Offset(a6)
	lea State.OutputCursor(a6), a0
	jsr output_plan.next
	bne.w bad
	bsr.w copyOutputPath
	bra.w writeProvider
bad
	moveq #1, d0
	rts
	.bend  ; writeLibraryOutput
