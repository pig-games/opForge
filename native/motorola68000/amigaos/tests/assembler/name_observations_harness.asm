; Pure syntax-name observation over owned component tapes and spelling views.
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent
	.module main
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.prepare.name_observations as observations
	.use opforge.tests.support.result_io as resultIo
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.packages.format as package
	.use opforge.assembler.prepare.operand_surface as surface
	.use opforge.assembler.prepare.name_source as nameSource
	.use opforge.assembler.prepare.expression as expression
DEMAND_DETAIL = package.HEADER_BYTES+2*package.ROW_BYTES
DEMAND_PROJECTIONS = DEMAND_DETAIL+package.DETAIL_BYTES
DEMAND_LINKS = DEMAND_PROJECTIONS+2*package.PROJECTION_BYTES
DEMAND_BYTES = DEMAND_LINKS+2*package.LINK_BYTES
Visit	.struct
Mode	.word ?
Count	.word ?
.endstruct
	.section entry, kind=code
	.pub
start	.block
	move.l #20, ReturnCode
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	tst.l d0
	beq.w done
	move.l d0, DosBase
	bsr.w appendChecks
	bne.w close
	bsr.w demandChecks
	bne.w close
	bsr.w compositionChecks
	bne.w close
	bsr.w visitorChecks
	bne.w close
	bsr.w cases
	bne.w close
	move.l #OutputPath, d1
	move.l #ResultBuffer, d2
	move.l OutputBytes, d3
	movea.l DosBase, a6
	jsr resultIo.writeExact
	bne.w close
	clr.l ReturnCode
close
	movea.l DosBase, a1
	.exec.closeLibrary
done
	move.l ReturnCode, d0
	rts
	.bend  ; start

visitorChecks	.block
	lea DemandPackage, a1
	move.l #DEMAND_PROJECTIONS, package.Header.OperandSourcePlan(a1)
	move.l #6, package.Header.OperandSourceBytes(a1)
	lea DEMAND_PROJECTIONS(a1), a0
	move.l #$aa000000, (a0)
	move.w #$8300, 4(a0)
	lea VisitState, a3
	clr.l (a3)
	lea visitor, a2
	lea InvalidRecord, a0
	moveq #16, d0
	jsr surface.lineWithVisitor
	bne.w bad
	cmpi.w #1, Visit.Count(a3)
	bne.w bad
	cmpi.b #11, InvalidRecord
	bne.w bad
	; The same traversal reports a separator before publishing its call rewrite.
	move.l #14, package.Header.OperandSourceBytes(a1)
	lea DEMAND_PROJECTIONS(a1), a0
	move.l #$aa000001, (a0)
	move.l #$00070000, 4(a0)
	move.l #$00060503, 8(a0)
	move.w #$8300, 12(a0)
	move.w #1, Visit.Mode(a3)
	clr.w Visit.Count(a3)
	lea VisitorRecord, a0
	moveq #24, d0
	jsr surface.lineWithVisitor
	bne.w bad
	cmpi.w #1, Visit.Count(a3)
	bne.w bad
	cmpi.b #23, VisitorRecord
	bne.w bad
	cmpi.b #7, VisitorRecord+8
	bne.w bad
	move.w #2, Visit.Mode(a3)
	lea VisitorFailure, a0
	moveq #24, d0
	jsr surface.lineWithVisitor
	tst.l d0
	beq.w bad
	cmpi.b #16, VisitorFailure
	bne.w bad
	cmpi.b #5, VisitorFailure+12
	bne.w bad
	cmpi.b #0, VisitorFailure+8
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; visitorChecks

visitor	.block
	addq.w #1, Visit.Count(a3)
	cmpi.w #2, Visit.Mode(a3)
	beq.w bad
	tst.l d0
	bne.w bad
	tst.b (a0)
	bne.w bad
	tst.w Visit.Mode(a3)
	bne.w envelope
	cmpa.w #0, a2
	bne.w bad
	cmpi.l #-1, d1
	bne.w bad
	bra.w good
envelope
	cmpa.w #0, a2
	beq.w bad
	cmpi.l #12, d1
	bne.w bad
	cmpi.w #23, surface.Descriptor.Kind(a2)
	bne.w bad
	cmpi.l #8, surface.Descriptor.SourceStart(a2)
	bne.w bad
	cmpi.l #17, surface.Descriptor.SourceEnd(a2)
	bne.w bad
	cmpi.l #6, surface.Descriptor.Callee(a2)
	bne.w bad
	cmpi.l #1, surface.Descriptor.Separator(a2)
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; visitor

compositionChecks	.block
	lea Frame, a0
	move.l #12, observations.Frame.SourceBytes(a0)
	move.l #lookup, observations.Frame.Lookup(a0)
	move.l #Names, observations.Frame.Context(a0)
	move.l #Scratch, observations.Frame.Scratch(a0)
	move.l #observations.SCRATCH_BYTES, observations.Frame.ScratchBytes(a0)
	clr.w observations.Frame.Reserved(a0)
	move.l #CompositionNames, Names
	move.l #CompositionNamesEnd, NamesEnd
	move.l #Leaf, observations.Frame.Tape(a0)
	move.l #12, observations.Frame.TapeBytes(a0)
	jsr observations.begin
	bne.w bad
	moveq #1, d1
	moveq #0, d2
	jsr observations.add
	bne.w bad
	moveq #4, d2
	jsr observations.add
	bne.w bad
	jsr observations.finish
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	jsr observations.begin
	bne.w bad
	moveq #1, d1
	moveq #0, d2
	jsr observations.add
	bne.w bad
	moveq #0, d1
	moveq #4, d2
	jsr observations.add
	bne.w bad
	moveq #1, d1
	moveq #8, d2
	jsr observations.add
	bne.w bad
	jsr observations.finish
	bne.w bad
	tst.l d1
	bne.w bad
	jsr observations.begin
	bne.w bad
	moveq #1, d1
	moveq #0, d2
	jsr observations.add
	bne.w bad
	move.l #BadLeaf, observations.Frame.Tape(a0)
	move.l #24, observations.Frame.TapeBytes(a0)
	moveq #4, d2
	jsr observations.add
	tst.l d0
	beq.w bad
	move.l #Leaf, observations.Frame.Tape(a0)
	move.l #12, observations.Frame.TapeBytes(a0)
	moveq #8, d2
	jsr observations.add
	bne.w bad
	jsr observations.finish
	bne.w bad
	tst.l d1
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; compositionChecks

demandChecks	.block
	lea DemandPackage, a2
	move.l #DEMAND_BYTES, package.Header.Bytes(a2)
	move.l #package.HEADER_BYTES, package.Header.Rows(a2)
	move.l #2, package.Header.RowCount(a2)
	lea package.HEADER_BYTES(a2), a3
	move.w #7, package.Row.Name(a3)
	move.l #DEMAND_DETAIL, package.Header.Details(a2)
	move.l #1, package.Header.DetailCount(a2)
	move.w #1, DEMAND_DETAIL+package.Detail.RoleCount(a2)
	move.l #DEMAND_PROJECTIONS, package.Header.Projections(a2)
	move.l #2, package.Header.ProjectionCount(a2)
	move.l #DEMAND_LINKS, package.Header.ProjectionLinks(a2)
	move.l #DEMAND_BYTES, package.Header.Exclusions(a2)
	move.l #DEMAND_LINKS, package.Row.RoleInputs(a3)
	move.w #1, DEMAND_LINKS+package.LINK_BYTES(a2)
	lea package.ROW_BYTES(a3), a4
	move.w #7, package.Row.Name(a4)
	move.l #DEMAND_LINKS+package.LINK_BYTES, package.Row.RoleInputs(a4)
	lea DEMAND_PROJECTIONS(a2), a3
	move.b #package.PROJECTION_NAME_UNIQUENESS, package.Projection.Kind(a3)
	move.w #$ffff, package.Projection.ValueProgram(a3)
	lea 12(a3), a4
	move.b #package.PROJECTION_NAME_UNIQUENESS, package.Projection.Kind(a4)
	move.b #2, package.Projection.Operand(a4)
	move.l #1, package.Projection.Literal(a4)
	move.w #$ffff, package.Projection.ValueProgram(a4)
	lea InvalidRecord, a0
	movea.l a2, a1
	jsr observations.demand
	bne.w bad
	cmpi.l #5, d1
	bne.w bad
	; The same instruction key can demand different operands in another package.
	lea DemandOther, a5
	movea.l a2, a0
	movea.l a5, a1
	move.w #DEMAND_BYTES/2-1, d0
copyPackage
	move.w (a0)+, (a1)+
	dbra d0, copyPackage
	move.b #1, DEMAND_PROJECTIONS+package.PROJECTION_BYTES+package.Projection.Operand(a5)
	movea.l a2, a0
	jsr observations.prepareDemand
	movea.l a5, a0
	jsr observations.prepareDemand
	lea InvalidRecord, a0
	movea.l a5, a1
	jsr observations.demand
	bne.w bad
	cmpi.l #3, d1
	bne.w bad
	movea.l a2, a1
	jsr observations.demand
	bne.w bad
	cmpi.l #5, d1
	bne.w bad
	; Reacquiring storage after retirement must see the new package bytes.
	jsr observations.clearDemand
	move.b #3, package.Projection.Operand(a4)
	movea.l a2, a0
	jsr observations.prepareDemand
	lea InvalidRecord, a0
	jsr observations.demand
	tst.l d0
	beq.w bad
	tst.l d1
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; demandChecks

appendChecks	.block
	lea AppendRecord, a0
	lea Facts, a1
	moveq #16, d0
	jsr observations.append
	bne.w bad
	cmpi.l #16, d1
	bne.w bad
	lea AppendRecord+12, a0
	lea AppendRecord+16, a1
	jsr payloads.nameFacts
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	tst.l d2
	bne.w bad
	lea Overflow, a0
	move.b #255, (a0)
	move.b #1, 1(a0)
	move.b #0, 4(a0)
	lea Facts, a1
	move.l #256, d0
	jsr observations.append
	tst.l d0
	beq.w bad
	cmpi.b #255, Overflow
	bne.w bad
	lea InvalidRecord, a0
	lea InvalidFacts, a1
	moveq #16, d0
	jsr observations.append
	tst.l d0
	beq.w bad
	cmpi.b #11, InvalidRecord
	bne.w bad
	; A capsule whose payload ends with the tail signature stays opaque.
	lea Capsule, a0
	lea Capsule+6, a1
	jsr nested.rawTokenBytes
	bne.w bad
	cmpi.l #6, d1
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; appendChecks

; BE count.u32; cases: tape/source/name-table/scratch bytes.u16, tape, names.
; Name rows: start/end/bytes.u16, bytes, zero pad to even. No external inputs.
cases	.block
	lea InputBuffer, a3
	lea InputEnd, a4
	lea ResultBuffer, a5
	addq.l #4, a3  ; Total output case count belongs to the host protocol.
	move.l (a3)+, d0
	cmpi.l #65535, d0
	bhi.w bad
	movea.l a3, a0
	adda.l d0, a3
	cmpa.l a4, a3
	bhi.w bad
	lea ExprWorkspace, a1
	move.l #expression.WORKSPACE_BYTES, d1
	jsr expression.configure
	move.l a3, d0
	btst #0, d0
	beq.w programAligned
	addq.l #1, a3
programAligned
	move.l (a3)+, d7
	cmpi.l #128, d7
	bhi.w bad
next
	tst.l d7
	beq.w complete
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #8, d0
	blo.w bad
	lea Frame, a0
	moveq #0, d1
	move.w (a3)+, d1
	move.l d1, observations.Frame.TapeBytes(a0)
	moveq #0, d2
	move.w (a3)+, d2
	move.l d2, observations.Frame.SourceBytes(a0)
	moveq #0, d3
	move.w (a3)+, d3
	moveq #0, d4
	move.w (a3)+, d4
	move.l d4, observations.Frame.ScratchBytes(a0)
	move.l a3, observations.Frame.Tape(a0)
	adda.l d1, a3
	move.l a3, Names
	adda.l d3, a3
	move.l a3, NamesEnd
	cmpa.l a4, a3
	bhi.w bad
	move.l a3, d0
	btst #0, d0
	beq.w aligned
	addq.l #1, a3
aligned
	move.l #lookup, observations.Frame.Lookup(a0)
	move.l #Names, observations.Frame.Context(a0)
	move.l #Scratch, observations.Frame.Scratch(a0)
	clr.w observations.Frame.Reserved(a0)
	jsr observations.observe
	move.l d0, (a5)+
	move.l Frame+observations.Frame.SourceBytes, (a5)+
	tst.l d0
	bne.w rejected
	move.l #2, (a5)+
	clr.l (a5)+
	move.b d1, (a5)+
	clr.b (a5)+
	bra.w published
rejected
	clr.l (a5)+
	clr.l (a5)+
published
	subq.l #1, d7
	bra.w next
complete
	bsr.w collectors
	bne.w bad
	cmpa.l a4, a3
	bne.w bad
	move.l a5, d0
	lea ResultBuffer, a0
	sub.l a0, d0
	move.l d0, OutputBytes
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; cases

collectors	.block
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #4, d0
	blo.w bad
	move.l (a3)+, d7
	cmpi.l #128, d7
	bhi.w bad
next
	tst.l d7
	beq.w done
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #8, d0
	blo.w bad
	lea SourceFrame, a0
	moveq #0, d1
	move.w (a3)+, d1
	move.l d1, nameSource.Frame.Count(a0)
	move.l d1, nameSource.Frame.Rows+nameSource.Row.Last(a0)
	moveq #0, d2
	move.w (a3)+, d2
	move.l d2, nameSource.Frame.LexemeBytes(a0)
	move.w (a3)+, d3
	ext.l d3
	move.l d3, nameSource.Frame.Rows+nameSource.Row.Separator(a0)
	tst.w (a3)+
	bne.w bad
	move.l a3, nameSource.Frame.Tokens(a0)
	mulu.w #20, d1
	adda.l d1, a3
	move.l a3, nameSource.Frame.Lexemes(a0)
	adda.l d2, a3
	cmpa.l a4, a3
	bhi.w bad
	move.l a3, d0
	btst #0, d0
	beq.w aligned
	addq.l #1, a3
aligned
	clr.l nameSource.Frame.PackedMap(a0)
	clr.l nameSource.Frame.PackedBias(a0)
	clr.l nameSource.Frame.Record(a0)
	move.l #SourceFacts, nameSource.Frame.Facts(a0)
	move.l #1, nameSource.Frame.Demand(a0)
	move.l #1, nameSource.Frame.Captured(a0)
	clr.l nameSource.Frame.Rows+nameSource.Row.First(a0)
	jsr nameSource.collect
	move.l d0, (a5)+
	move.l SourceFrame+nameSource.Frame.Count, (a5)+
	move.l #2, (a5)+
	clr.l (a5)+
	move.w SourceFacts, (a5)+
	subq.l #1, d7
	bra.w next
done
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; collectors

; Lookup borrows exact original spelling and has no symbols/value context.
lookup	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	move.l d0, d6
	move.l d1, d7
	movea.l (a0), a2
	movea.l 4(a0), a3
next
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #6, d0
	blo.w bad
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
	move.w (a2)+, d2
	move.w (a2)+, d3
	move.w (a2)+, d4
	movea.l a2, a1
	adda.l d4, a2
	cmpa.l a3, a2
	bhi.w bad
	cmp.l d6, d2
	bne.w skip
	cmp.l d7, d3
	bne.w skip
	move.l d4, d1
	moveq #0, d0
	bra.w done
skip
	move.l a2, d0
	btst #0, d0
	beq.w next
	addq.l #1, a2
	bra.w next
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; lookup
	.endsection
	.section data, kind=data
DosName
	.dos.libraryName
OutputPath	.byte "Work:binary-exvm-nodes.bin", 0
	.align 2
Leaf	.byte 1, 0, 0, 0, 0, 0, 0, 4, 0, 0, 0, 0
BadLeaf	.byte 1, 0, 0, 0, 0, 0, 0, 4, 0, 0, 0, 0, 255, 0, 0, 0, 0, 0, 0, 4, 0, 0, 0, 0
CompositionNames
	.word 0, 4, 2
	.byte "D0"
	.word 4, 8, 2
	.byte "d0"
	.word 8, 12, 2
	.byte "D1"
CompositionNamesEnd
VisitorRecord	.byte 16, 1, 0, 1, 0, 0, 7, 0, 0, 0, 8, 0, 5, 0, 0, 9, 0, 0, 0, 0, 0, 0, 0, 0
VisitorFailure	.byte 16, 1, 0, 1, 0, 0, 7, 0, 0, 0, 8, 0, 5, 0, 0, 9, 0, 0, 0, 0, 0, 0, 0, 0
Facts	.byte 1, 0
InvalidFacts	.byte 0, 1
Capsule	.byte 129, 4, 136, 1, 0, 4
InvalidRecord	.byte 11, 1, 0, 1, 0, 0, 7, 0, 0, 0, 8, 0, 0, 0, 0, 0
AppendRecord	.byte 11, 1, 0, 1, 0, 0, 7, 0, 0, 0, 8, 0, 0, 0, 0, 0
InputBuffer
	.incbin "binary-exvm-cases.bin"
InputEnd
	.endsection
	.section bss, kind=bss
	.align 4
DosBase	.res long, 1
ReturnCode	.res long, 1
OutputBytes	.res long, 1
Names	.res long, 1
NamesEnd	.res long, 1
VisitState	.res byte, 4
SourceFrame	.res byte, nameSource.FRAME_BYTES
SourceFacts	.res byte, 2
	.align 4
ExprWorkspace	.res byte, expression.WORKSPACE_BYTES
Frame	.res byte, observations.FRAME_BYTES
Scratch	.res byte, observations.SCRATCH_BYTES
DemandPackage	.res byte, DEMAND_BYTES
DemandOther	.res byte, DEMAND_BYTES
Overflow	.res byte, 256
ResultBuffer	.res byte, 4096
	.endsection
	.output "binary-exvm.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
