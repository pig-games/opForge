; @opforge-owner: opforge.assembler.source.acquisition
	.priv
Install	.struct
Spec	.long ?
Front	.long ?
Program	.long ?
Sources	.long ?
SourceCount	.long ?
Origins	.long ?
OriginCount	.long ?
Cursor	.long ?
End	.long ?
RootOrigin	.long ?
OriginStart	.long ?
	.endstruct
INSTALL_BYTES = Install.OriginStart+4
	.pub
; A0=quiescent State,A1=FileSpec,A2=actual configuration Front,A3=cfg.View.
; Install validated unbound configuration records into a real incomplete capture
; region. All paths/records are checked before origins or indexing change.
; D0/CCR=status,D1=start,D2=end; other registers kept. Partial installation is
; fatal to this program, matching readSelected; no semantic rollback is attempted.
installConfiguration	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a6
	suba.w #INSTALL_BYTES, sp
	movea.l sp, a5
	move.l a1, Install.Spec(a5)
	move.l a2, Install.Front(a5)
	move.l cfg.View.Program(a3), Install.Program(a5)
	move.l cfg.View.Sources(a3), Install.Sources(a5)
	move.l cfg.View.SourceCount(a3), Install.SourceCount(a5)
	move.l State.Captures+captures.State.Bytes(a6), State.Result+Result.Start(a6)
	tst.l State.Configured(a6)
	beq.w invalidInput
	tst.l State.Depth(a6)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a6)
	bne.w invalidInput
	tst.l State.OpenHandle(a6)
	bne.w invalidInput
	bsr.w validateConfiguration
	bne.w invalidInput
	clr.l State.LineOrigin(a6)
	clr.l State.LineNumber(a6)
	clr.l State.LineUsed(a6)
	movea.l Install.Spec(a5), a4
	move.l a5, -(sp)
	movea.l Install.Front(a5), a5
	bsr.w constructReader
	movea.l (sp)+, a5
	bne.w failed
	move.l State.Current+Reader.Origin(a6), Install.RootOrigin(a5)
	movea.l Install.Front(a5), a0
	jsr frontend.activate
	bne.w failed
	bsr.w retainOrigin
	bne.w failed
	lea State.Captures(a6), a0
	move.l State.Current+Reader.Owner(a6), d1
	move.l State.Current+Reader.Derived(a6), d2
	jsr captures.newRegion
	.CAPTURE_LIFE_REGION State.Captures+captures.State.Current(a6), State.Current+Reader.Owner(a6)
	bne.w failed
	bsr.w startConfigurationRegion
	move.l State.NextOrigin(a6), d0
	addq.l #1, d0
	move.l d0, Install.OriginStart(a5)
	moveq #1, d7
origins
	cmp.l Install.OriginCount(a5), d7
	bhs.w root
	movea.l Install.Origins(a5), a0
	move.l d7, d0
	lsl.l #2, d0
	move.l 0(a0, d0.l), d0
	mulu.l #cfg.SOURCE_BYTES, d0
	movea.l Install.Sources(a5), a0
	lea cfg.Source.Path(a0, d0.l), a0
	lea State.Current+Reader.Path(a6), a1
	bsr.w copyPath
	bne.w failed
	bsr.w nextOrigin
	move.l d0, State.Current+Reader.Origin(a6)
	beq.w invalidInput
	bsr.w retainOrigin
	bne.w failed
	addq.l #1, d7
	bra.w origins
root
	move.l Install.RootOrigin(a5), State.Current+Reader.Origin(a6)
	movea.l Install.Spec(a5), a0
	movea.l FileSpec.Path(a0), a0
	lea State.Current+Reader.Path(a6), a1
	bsr.w copyPath
	bne.w failed
records
	movea.l Install.Cursor(a5), a4
	cmpa.l Install.End(a5), a4
	beq.w seal
	move.l capture.Record.Bytes(a4), d7
	lea State.Captures+captures.State.Line(a6), a0
	move.l d7, d0
	jsr memory.reserve
	bne.w failed
	move.l d7, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l a4, a0
copy
	move.b (a0)+, (a1)+
	subq.l #1, d7
	bne.w copy
	move.l a0, Install.Cursor(a5)
	.CAPTURE_RESTORE State.Captures+captures.State.Line(a6)
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a1
	move.l capture.Record.Origin(a1), d0
	subq.l #1, d0
	beq.w rootRecord
	subq.l #1, d0
	add.l Install.OriginStart(a5), d0
	bra.w remap
rootRecord
	move.l Install.RootOrigin(a5), d0
remap
	move.l d0, capture.Record.Origin(a1)
	move.l d0, State.Current+Reader.Origin(a6)
	move.l d0, d1
	moveq #0, d0
	move.w capture.Record.Line(a1), d0
	move.l d0, State.Current+Reader.Line(a6)
	move.w State.Current+Reader.RootFile(a6), d0
	or.b d0, capture.Record.SourceFlags(a1)  ; validated image retains only source syntax
	movea.l a6, a0
	bsr.w origin
	bne.w failed
	movea.l a1, a0
	lea State.Current+Reader.Path(a6), a1
	bsr.w copyPath
	bne.w failed
	; Restored records have no live acquisition classification.
	bsr.w capturedRole
	bne.w failed
	move.l d1, d7
	bsr.w appendCaptured
	bne.w failed
	bra.w records
seal
	lea State.Captures(a6), a0
	jsr captures.seal
	bne.w failed
	bsr.w finishConfigurationRegion
	moveq #OK, d0
	bra.w result
invalidInput
	moveq #INVALID, d0
failed
	bsr.w closeReaders
result
	bsr.w publishResult
	move.l State.Result+Result.Start(a6), d1
	move.l State.Result+Result.End(a6), d2
	adda.w #INSTALL_BYTES, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; installConfiguration
	.priv
; A5=Install,A6=State. Validate the whole wire image and source paths before
; acquisition effects. The transport independently guards source stamps/lookup.
; D0/CCR=status; scratch D1-D7/A0-A4. Persistent views stay in Install.
validateConfiguration	.block
	movea.l Install.Spec(a5), a4
	tst.w FileSpec.Policy(a4)
	bne.w bad
	tst.l FileSpec.Origin(a4)
	beq.w bad
	movea.l Install.Program(a5), a0
	move.l a0, d0
	beq.w bad
	move.l cfg.Header.Bytes(a0), d0
	move.l Install.SourceCount(a5), d1
	beq.w bad
	cmpi.l #memory.LIMIT/cfg.SOURCE_BYTES, d1
	bhi.w bad
	moveq #1, d2
	jsr cfg.validate
	bne.w bad
	tst.l cfg.Header.RecordBytes(a0)
	beq.w bad
	move.l cfg.Header.OriginCount(a0), Install.OriginCount(a5)
	move.l cfg.Header.OriginCount(a0), d0
	subq.l #1, d0
	add.l State.NextOrigin(a6), d0
	bcs.w bad
	cmpi.l #ORIGIN_LIMIT, d0
	bhi.w bad
	movea.l Install.Program(a5), a0
	jsr cfg.positions
	move.l a3, Install.Origins(a5)
	move.l a4, Install.Cursor(a5)
	movea.l Install.Program(a5), a0
	adda.l cfg.Header.RecordBytes(a0), a4
	move.l a4, Install.End(a5)
	move.l Install.Sources(a5), d0
	beq.w bad
	move.l d0, d2
	andi.l #3, d2
	bne.w bad
	move.l Install.SourceCount(a5), d1
	mulu.l #cfg.SOURCE_BYTES, d1
	add.l d1, d0
	bcs.w bad
	movea.l Install.Sources(a5), a4
	move.l Install.SourceCount(a5), d7
sourcePaths
	tst.b cfg.Source.Path(a4)
	beq.w bad
	lea cfg.Source.Path(a4), a0
	lea State.Selected(a6), a1
	bsr.w copyPath
	bne.w bad
	adda.l #cfg.SOURCE_BYTES, a4
	subq.l #1, d7
	bne.w sourcePaths
	movea.l Install.Spec(a5), a0
	movea.l FileSpec.Path(a0), a0
	lea State.Name(a6), a1
	bsr.w copyPath
	bne.w bad
	lea State.Name(a6), a0
	jsr paths.normalize
	bne.w bad
	movea.l Install.Origins(a5), a0
	move.l (a0), d0
	mulu.l #cfg.SOURCE_BYTES, d0
	movea.l Install.Sources(a5), a2
	lea cfg.Source.Path(a2, d0.l), a2
	lea State.Name(a6), a1
	lea State.Resolver(a6), a0
	jsr paths.sameNormalized
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; validateConfiguration

; A6=State after newRegion. No body claim: only static lookup certification and
; the contiguous dynamic occurrence range belong to this RAM-only descriptor.
startConfigurationRegion	.block
	movem.l d0/a0, -(sp)
	bsr.w currentConfigurationRegion
	ori.l #capture.CFG_SAFE, capture.Region.Flags(a0)
	move.l State.NextOrigin(a6), d0
	addq.l #1, d0
	move.l d0, capture.Region.OriginStart(a0)
	movem.l (sp)+, d0/a0
	rts
	.bend  ; startConfigurationRegion

; A6=State after successful complete acquisition/indexing. Others/CCR kept.
finishConfigurationRegion	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	move.l State.Captures+captures.State.Count(a6), d0
	beq.w done
	bsr.w currentConfigurationRegion
	tst.l capture.Region.OriginStart(a0)
	beq.w done
	move.l State.NextOrigin(a6), d0
	addq.l #1, d0
	move.l d0, capture.Region.OriginEnd(a0)
done
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; finishConfigurationRegion

; A6=State inside active CONFIGURE_RECORDS acquisition. All regs/CCR kept.
; Closed readers and BODY callbacks cannot change a prior unit's certificate.
unsafeConfiguration	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	cmpi.w #CONFIGURE_RECORDS, State.Current+Reader.Policy(a6)
	bne.w done
	tst.l State.Current+Reader.Stream+lines.State.Handle(a6)
	beq.w done
	move.l State.Captures+captures.State.Current(a6), d0
	cmp.l State.Captures+captures.State.Count(a6), d0
	bhs.w done
	bsr.w currentConfigurationRegion
	andi.l #$ffffffff-capture.CFG_SAFE, capture.Region.Flags(a0)
done
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; unsafeConfiguration

; A6=State with a current logical region. A0=descriptor; D0 scratch.
currentConfigurationRegion	.block
	move.l State.Captures+captures.State.Current(a6), d0
	mulu.l #capture.REGION_BYTES, d0
	movea.l State.Captures+captures.State.Regions+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	rts
	.bend  ; currentConfigurationRegion
