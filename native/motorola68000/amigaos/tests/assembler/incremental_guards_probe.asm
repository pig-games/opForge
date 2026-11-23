; Private origin-guard behavior over caller-validated carrier shapes.
; Container validation is independently exercised by the full CLI origin case.
; @opforge-owner: opforge.tests.assembler.incremental_guards_probe
	.module opforge.tests.assembler.incremental_guards_probe
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.platform.library_vectors as vectors
	.use opforge.assembler.source.paths as paths
	.use opforge.assembler.modules.image as moduleImage
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.assembler.language.templates as templateRecords
	.use opforge.assembler.modules.statement_image as statementImage
	.use opforge.assembler.language.statements as statementRecords
	.use opforge.tests.support.result_io as resultIo
PATH_BYTES = paths.CAPACITY
; Only the helper's borrowed origin descriptor is modeled, with its actual API.
Request	.struct
Origins	.res memory.Block.Used+4
	.endstruct
Session	.struct
Current	.res Request.Origins+memory.Block.Used+4
	.endstruct
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea Context, a6
	move.l #Sources, Session.Current+Request.Origins+memory.Block.Pointer(a6)
	move.l #3*PATH_BYTES, Session.Current+Request.Origins+memory.Block.Capacity(a6)
	move.l #3*PATH_BYTES, Session.Current+Request.Origins+memory.Block.Used(a6)
	move.b #97, Sources+PATH_BYTES  ; a, first record has an odd byte extent
	move.b #98, Sources+2*PATH_BYTES
	move.b #98, Sources+2*PATH_BYTES+1
	move.b #98, Sources+2*PATH_BYTES+2
	move.l #Interface-Fixture, Fixture+moduleImage.Header.Semantics
	move.l #FixtureEnd-Interface, Fixture+moduleImage.Header.SemanticsBytes
	move.l #1, Interface+assemblyInterface.Header.TemplateCount
	move.l #Template-Interface, Interface+assemblyInterface.Header.Templates
	move.l #Closed-Interface, Interface+assemblyInterface.Header.Data
	move.l #Statement-Closed, Template+assemblyInterface.Template.Statement
	move.l #FixtureEnd-Statement, Template+assemblyInterface.Template.StatementBytes
	move.l #Definition-Closed, Closed+templateRecords.ClosedHeader.Definition
	move.l #StatementRow-Statement, Statement+statementImage.Header.Row
	move.l #1, Definition+templateRecords.Def.Origin
	move.l #2, StatementRow+statementRecords.Row.Origin
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
	move.l #$11223344, d2
	bsr.w _measureOriginGuards
	bne.w bad
	cmpi.l #20, d1
	bne.w bad
	cmpi.l #$11223344, d2
	bne.w bad
	lea Buffer, a1
	moveq #20, d1
	bsr.w writeGuards
	bne.w bad
	cmpi.l #20, d1
	bne.w bad
	lea Expected, a2
	moveq #19, d3
exact
	move.b (a2)+, d0
	cmp.b (a1)+, d0
	bne.w bad
	dbra d3, exact
	moveq #20, d1
	bsr.w checkGuards
	bne.w bad
	; Every short prefix, including a wholly missing statement guard, fails.
	moveq #0, d7
truncated
	move.l d7, d1
	bsr.w checkGuards
	beq.w bad
	tst.l d1
	bne.w bad
	addq.l #1, d7
	cmpi.l #20, d7
	blo.w truncated
	; Omitting the definition while keeping the complete statement also fails.
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
	lea Buffer+9, a1
	moveq #11, d1
	bsr.w _checkOriginGuards
	beq.w bad
	moveq #21, d1  ; complete guards followed by an extra byte
	bsr.w checkGuards
	beq.w bad
	lea Buffer, a1
	moveq #19, d1
	bsr.w writeGuards  ; bounded writes cannot publish a truncated tail
	beq.w bad
	tst.l d1
	bne.w bad
	moveq #20, d1
	bsr.w writeGuards
	bne.w bad
	; Alter either carrier's ID or exact path independently.
	move.l #2, Buffer
	bsr.w rejectExact
	bne.w bad
	move.l #1, Buffer
	move.b #120, Buffer+8
	bsr.w rejectExact
	bne.w bad
	move.b #97, Buffer+8
	move.l #1, Buffer+9
	bsr.w rejectExact
	bne.w bad
	move.l #2, Buffer+9
	move.b #120, Buffer+17
	bsr.w rejectExact
	bne.w bad
	move.b #98, Buffer+17
	move.b #122, Sources+PATH_BYTES
	bsr.w rejectExact  ; same saved slot, different current path
	bne.w bad
	move.b #97, Sources+PATH_BYTES
	; Unknown and empty source rows must not produce usable guards.
	move.l #2*PATH_BYTES, Session.Current+Request.Origins+memory.Block.Used(a6)
	bsr.w rejectMeasure
	bne.w bad
	move.l #3*PATH_BYTES, Session.Current+Request.Origins+memory.Block.Used(a6)
	clr.b Sources+2*PATH_BYTES
	bsr.w rejectMeasure
	bne.w bad
	lea Sources+2*PATH_BYTES, a1
	move.w #PATH_BYTES-1, d3
unterminated
	move.b #98, (a1)+
	dbra d3, unterminated
	bsr.w rejectMeasure
	bne.w bad
	lea Sources+2*PATH_BYTES+3, a1
	clr.b (a1)
	; Zero is the existing no-origin sentinel, independently for each carrier.
	clr.l Definition+templateRecords.Def.Origin
	moveq #11, d5
	bsr.w roundTrip
	bne.w bad
	cmpi.l #2, Buffer
	bne.w bad
	move.l #1, Definition+templateRecords.Def.Origin
	clr.l StatementRow+statementRecords.Row.Origin
	moveq #9, d5
	bsr.w roundTrip
	bne.w bad
	cmpi.l #1, Buffer
	bne.w bad
	clr.l Definition+templateRecords.Def.Origin
	moveq #0, d5
	bsr.w roundTrip
	bne.w bad
	moveq #1, d1
	bsr.w checkGuards
	beq.w bad
	; Repeated equal slots remain two carriers, with no deduplication.
	move.l #1, Definition+templateRecords.Def.Origin
	move.l #1, StatementRow+statementRecords.Row.Origin
	moveq #18, d5
	bsr.w roundTrip
	bne.w bad
	moveq #8, d3
	lea Buffer, a1
	lea Buffer+9, a2
same
	move.b (a1)+, d0
	cmp.b (a2)+, d0
	bne.w bad
	dbra d3, same
	moveq #0, d0
	bra.w finish
bad
	moveq #20, d0
finish
	move.l d0, Result+4
	movea.l 4.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	tst.l d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	movea.l a6, a1
	movea.l 4.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l Result+4, d0
	rts
	.bend
checkGuards	.block
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
	lea Buffer, a1
	bra.w _checkOriginGuards
	.bend
writeGuards	.block
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
	lea Buffer, a1
	bra.w _writeOriginGuards
	.bend
rejectExact	.block
	moveq #20, d1
	bsr.w checkGuards
	beq.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend
rejectMeasure	.block
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
	bsr.w _measureOriginGuards
	beq.w bad
	tst.l d1
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend
roundTrip	.block
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d0
	bsr.w _measureOriginGuards
	bne.w bad
	cmp.l d5, d1
	bne.w bad
	bsr.w writeGuards
	bne.w bad
	cmp.l d5, d1
	bne.w bad
	bsr.w checkGuards
	bne.w bad
	cmp.l d5, d1
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend
	.include "assembler/modules/incremental_origins.i"
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "output.bin", 0
	.align 4
Result	.long $4f475231, 0  ; OGR1 and checked status
Expected	.long 1, 1
	.byte "a"
	.long 2, 3
	.byte "bbb"
	.endsection
	.section bss, kind=bss
	.align 4
Context	.res byte, Session.Current+Request.Origins+memory.Block.Used+4
Fixture	.res byte, moduleImage.HEADER_BYTES
Interface	.res byte, assemblyInterface.HEADER_BYTES
Template	.res byte, assemblyInterface.TEMPLATE_BYTES
Closed	.res byte, templateRecords.CLOSED_HEADER_BYTES
Definition	.res byte, templateRecords.DEF_BYTES
Statement	.res byte, statementImage.HEADER_BYTES
StatementRow	.res byte, statementRecords.ROW_BYTES
FixtureEnd
Sources	.res byte, 3*PATH_BYTES
Buffer	.res byte, 32
	.endsection
	.output "incremental-guards-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
