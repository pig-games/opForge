; Prepared-record transport and optional source provenance over borrowed owners.
; @opforge-owner: opforge.assembler.source.record_sink
	.module opforge.assembler.source.record_sink
	.cpu 68020
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.platform.paged_store as store
	.use opforge.assembler.source.records as records
	.use opforge.assembler.source.occurrences as occurrences
	.use opforge.platform.memory as memory
	.use opforge.packages.format as package
	.pub
Span	.struct
Start	.long ?
End	.long ?
File	.long ?
	.endstruct
SPAN_BYTES = Span.File+4
DiagnosticSpelling	.struct
Offset	.long ?
Origin	.long ?
Line	.word ?
Template	.word ?
Length	.word ?
Cpu	.word ?
Token	.res frontend.DIAGNOSTIC_SPELLING_BYTES
	.endstruct
DIAGNOSTIC_SPELLING_BYTES = (DiagnosticSpelling.Token+frontend.DIAGNOSTIC_SPELLING_BYTES+3)&$fffffffc
State	.struct
Records	.long ?  ; borrowed output Block; Used is logical for a paged store
Prepared	.long ?  ; optional borrowed store.State; zero is resident
Origins	.long ?  ; optional borrowed Block of Span provenance runs
OriginCount	.long ?
Offset	.long ?
Origin	.long ?
Occurrences	.long ?  ; optional borrowed Block of Occurrence rows
Spellings	.long ?  ; paired Block of exact source spelling bytes
DiagnosticSpellings	.long ?  ; optional Block of diagnostic-only spelling rows
	.endstruct
STATE_BYTES = State.DiagnosticSpellings+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=State with borrowed destinations configured. Begin a new provenance epoch;
; record bytes remain caller-owned. D0/CCR=0; other registers preserved.
begin	.block
	movem.l a0-a1, -(sp)
	clr.l State.OriginCount(a0)
	clr.l State.Offset(a0)
	clr.l State.Origin(a0)
	move.l State.DiagnosticSpellings(a0), d0
	beq.w occurrenceRows
	movea.l d0, a1
	clr.l memory.Block.Used(a1)
occurrenceRows
	move.l State.Occurrences(a0), d0
	beq.w origins
	movea.l d0, a1
	clr.l memory.Block.Used(a1)
	movea.l State.Spellings(a0), a1
	clr.l memory.Block.Used(a1)
origins
	move.l State.Origins(a0), d0
	beq.w done
	movea.l d0, a1
	clr.l memory.Block.Used(a1)
done
	moveq #0, d0
	movem.l (sp)+, a0-a1
	rts
	.bend  ; begin

; A0=State,A1=actual Frontend,D1=semantic origin. D0/CCR=status;
; other registers preserved. Append all published bytes, then record provenance.
append	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	move.l d1, State.Origin(a6)
	movea.l State.Records(a6), a0
	move.l memory.Block.Used(a0), State.Offset(a6)
	move.l frontend.Frame.Used(a5), d0
	beq.w done
	bsr.w reserveOccurrences
	bne.w bad
	movea.l frontend.Frame.Output(a5), a1
	move.l frontend.Frame.Used(a5), d3
	bsr.w appendBytes
	bne.w bad
	bsr.w originRun
	bne.w done
	bsr.w publishDiagnosticSpelling
	clr.w frontend.Frame.DiagnosticTemplate(a5)
	bsr.w publishOccurrences
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; append

; A0=State,A1=checked synthetic record,D0=bytes,D1=physical origin.
; Copy the packed record and provenance without publishing lexical occurrences.
; D0/CCR=status, other registers preserved.
appendRecord	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d1, State.Origin(a6)
	move.l d0, d3
	movea.l State.Records(a6), a0
	move.l memory.Block.Used(a0), State.Offset(a6)
	bsr.w appendBytes
	bne.w done
	bsr.w originRun
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; appendRecord

	.priv
; A6=State,A1=record view,D3=bytes. No pointer into the sink survives growth.
; D0/CCR=status, A0-A2/D1 scratch. A5 and D3 remain unchanged.
appendBytes	.block
	move.l State.Prepared(a6), d0
	bne.w paged
	movea.l State.Records(a6), a0
	move.l memory.Block.Used(a0), d0
	add.l d3, d0
	bcs.w bad
	move.l #records.RECORD_LIMIT, d1
	jsr memory.reserveBounded
	bne.w bad
	movea.l memory.Block.Pointer(a0), a2
	adda.l memory.Block.Used(a0), a2
	move.l d3, d0
	add.l d0, memory.Block.Used(a0)
copy
	tst.l d0
	beq.w done
	move.b (a1)+, (a2)+
	subq.l #1, d0
	bra.w copy
paged
	movea.l d0, a0
	move.l d3, d0
	jsr store.append
	bne.w bad
	movea.l State.Records(a6), a1
	move.l store.State.LogicalUsed(a0), memory.Block.Used(a1)
	moveq #0, d0
done
	rts
bad
	moveq #1, d0
	rts
	.bend  ; appendBytes

	.pub
; A0=State,D1=origin,D2=start of already-appended carrier bytes.
; D0/CCR=status; other registers preserved. No record bytes are copied.
recordOrigin	.block
	movem.l d1-d3/a0-a2/a6, -(sp)
	movea.l a0, a6
	move.l d1, State.Origin(a6)
	move.l d2, State.Offset(a6)
	bsr.w originRun
	movem.l (sp)+, d1-d3/a0-a2/a6
	tst.l d0
	rts
	.bend  ; recordOrigin

; A0=sink,D0=logical prepared record offset. D0/CCR=0 found,1 absent.
; A1=borrowed row on success, zero otherwise. Other registers preserved.
findDiagnosticSpelling	.block
	movem.l d1-d2/a0, -(sp)
	move.l State.DiagnosticSpellings(a0), d1
	beq.w absent
	movea.l d1, a0
	move.l memory.Block.Used(a0), d1
	cmp.l memory.Block.Capacity(a0), d1
	bhi.w absent
	move.l memory.Block.Pointer(a0), d2
	beq.w absent
	movea.l d2, a1
next
	cmpi.l #DIAGNOSTIC_SPELLING_BYTES, d1
	blo.w absent
	cmp.l DiagnosticSpelling.Offset(a1), d0
	beq.w found
	blo.w absent
	adda.w #DIAGNOSTIC_SPELLING_BYTES, a1
	subi.l #DIAGNOSTIC_SPELLING_BYTES, d1
	bra.w next
found
	moveq #0, d0
	bra.w done
absent
	suba.l a1, a1
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; findDiagnosticSpelling

	.priv
; Publish an optional witness for the first record in this append. Allocation
; failure leaves the prepared stream and its ordinary diagnostics usable.
publishDiagnosticSpelling	.block
	move.l State.DiagnosticSpellings(a6), d0
	beq.w done
	tst.w frontend.Frame.DiagnosticTemplate(a5)
	beq.w done
	moveq #0, d7
	move.w frontend.Frame.DiagnosticLength(a5), d7
	beq.w done
	cmpi.w #frontend.DIAGNOSTIC_SPELLING_BYTES, d7
	bhi.w done
	cmpi.l #records.RECORD_HEADER_BYTES, frontend.Frame.Used(a5)
	blo.w done
	movea.l d0, a0
	move.l memory.Block.Used(a0), d0
	addi.l #DIAGNOSTIC_SPELLING_BYTES, d0
	bcs.w done
	move.l #memory.LIMIT, d1
	jsr memory.reserveBounded
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	movea.l frontend.Frame.Output(a5), a2
	move.l State.Offset(a6), DiagnosticSpelling.Offset(a1)
	move.l State.Origin(a6), DiagnosticSpelling.Origin(a1)
	move.w records.RecordHeader.Line(a2), DiagnosticSpelling.Line(a1)
	move.w frontend.Frame.DiagnosticTemplate(a5), DiagnosticSpelling.Template(a1)
	move.w d7, DiagnosticSpelling.Length(a1)
	movea.l frontend.Frame.Package(a5), a2
	move.w package.Header.CpuName(a2), DiagnosticSpelling.Cpu(a1)
	lea frontend.Frame.DiagnosticSpelling(a5), a2
	lea DiagnosticSpelling.Token(a1), a1
	subq.w #1, d7
copy
	move.b (a2)+, (a1)+
	dbra d7, copy
	addi.l #DIAGNOSTIC_SPELLING_BYTES, memory.Block.Used(a0)
done
	rts
	.bend  ; publishDiagnosticSpelling

; A5=frontend,A6=sink. Reserve both destinations while the record offset is
; still provisional. Growth can move either block, but cannot change Used.
reserveOccurrences	.block
	moveq #0, d0
	move.l State.Occurrences(a6), d1
	beq.w done
	moveq #0, d7
	move.w frontend.Frame.OccurrenceCount(a5), d7
	beq.w done
	movea.l d1, a0
	move.l d7, d0
	mulu.w #occurrences.OCCURRENCE_BYTES, d0
	add.l memory.Block.Used(a0), d0
	jsr memory.reserve
	bne.w done
	lea frontend.Frame.Occurrences(a5), a4
	movea.l State.Spellings(a6), a0
	move.l memory.Block.Used(a0), d0
	subq.w #1, d7
next
	moveq #0, d1
	move.w frontend.Projection.Length(a4), d1
	add.l d1, d0
	adda.w #frontend.PROJECTION_BYTES, a4
	dbra d7, next
	jsr memory.reserve
done
	tst.l d0
	rts
	.bend  ; reserveOccurrences

; A5=frontend,A6=sink. The underlying append succeeded and all space is
; available. Copy borrowed source spans and publish their final record offset.
publishOccurrences	.block
	moveq #0, d0
	move.l State.Occurrences(a6), d1
	beq.w done
	moveq #0, d7
	move.w frontend.Frame.OccurrenceCount(a5), d7
	beq.w done
	movea.l d1, a0
	movea.l State.Spellings(a6), a1
	movea.l memory.Block.Pointer(a0), a2
	adda.l memory.Block.Used(a0), a2
	movea.l memory.Block.Pointer(a1), a3
	adda.l memory.Block.Used(a1), a3
	lea frontend.Frame.Occurrences(a5), a4
	subq.w #1, d7
next
	move.l State.Offset(a6), occurrences.Occurrence.Offset(a2)
	move.l memory.Block.Used(a1), occurrences.Occurrence.Spelling(a2)
	move.w frontend.Projection.Id(a4), occurrences.Occurrence.Id(a2)
	move.w frontend.Projection.Length(a4), occurrences.Occurrence.Length(a2)
	move.b frontend.Projection.Role(a4), occurrences.Occurrence.Role(a2)
	move.b frontend.Projection.Visibility(a4), occurrences.Occurrence.Visibility(a2)
	move.w frontend.Projection.Flags(a4), occurrences.Occurrence.Reserved(a2)
	moveq #0, d1
	move.w frontend.Projection.Length(a4), d1
	beq.w advance
	add.l d1, memory.Block.Used(a1)
	movea.l frontend.Projection.Source(a4), a5
	subq.w #1, d1
copy
	move.b (a5)+, (a3)+
	dbra d1, copy
advance
	adda.w #occurrences.OCCURRENCE_BYTES, a2
	addi.l #occurrences.OCCURRENCE_BYTES, memory.Block.Used(a0)
	adda.w #frontend.PROJECTION_BYTES, a4
	dbra d7, next
done
	rts
	.bend  ; publishOccurrences

; A6=State. D0/CCR=status. Optional compact equal-origin run accounting.
originRun	.block
	move.l State.Origins(a6), d0
	beq.w good
	movea.l State.Records(a6), a0
	move.l memory.Block.Used(a0), d3
	move.l State.Offset(a6), d2
	cmp.l d2, d3
	beq.w good
	movea.l State.Origins(a6), a0
	move.l State.OriginCount(a6), d1
	beq.w new
	subq.l #1, d1
	mulu.w #SPAN_BYTES, d1
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	cmp.l Span.End(a1), d2
	bne.w new
	move.l State.Origin(a6), d0
	cmp.l Span.File(a1), d0
	bne.w new
	move.l d3, Span.End(a1)
	bra.w good
new
	cmpi.l #65534, State.OriginCount(a6)
	bhi.w bad
	move.l State.OriginCount(a6), d0
	addq.l #1, d0
	mulu.w #SPAN_BYTES, d0
	jsr memory.reserve
	bne.w bad
	move.l State.OriginCount(a6), d1
	mulu.w #SPAN_BYTES, d1
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	move.l d2, Span.Start(a1)
	move.l d3, Span.End(a1)
	move.l State.Origin(a6), Span.File(a1)
	addi.l #SPAN_BYTES, memory.Block.Used(a0)
	addq.l #1, State.OriginCount(a6)
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; originRun
	.endsection
	.endmodule
