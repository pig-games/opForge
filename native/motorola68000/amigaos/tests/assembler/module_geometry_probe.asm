; Actual compiler, retired source/image, and moved section-fragment replay.
	.module opforge.tests.assembler.module_geometry_probe
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.tests.support.result_io as resultIo
	.use opforge.assembler.modules.compiler as compiler
	.use opforge.packages.validation as validation
	.use opforge.assembler.modules.image as image
	.use opforge.assembler.modules.geometry as geometry
	.use opforge.assembler.modules.records as records
	.use opforge.assembler.modules.registry as registry
	.use opforge.assembler.source.records as source
	.use opforge.platform.memory as memory
	.use opforge.assembler.layout.encoding as encoding
	.use opforge.assembler.layout.dependencies as retainedDependencies
	.use opforge.assembler.layout.dependency_layout as retainedGraph
	.use opforge.packages.format as retainedPackage
	.use opforge.assembler.prepare.expression as retainedExpression
	.use opforge.vm.exprvm.runtime as retainedRuntime
	.include "module_geometry_fixture.i"
	.priv
FAIL_ARITHMETIC = 21
FAIL_RECORDS = 22
FAIL_MOVE = 24
FAIL_GEOMETRY = 25
FAIL_LINK = 26
FAIL_REGISTRY = 27
FAIL_COUNTER_ALIGNMENT = 28
FAIL_COUNTER_RELOCATIONS = 29
FAIL_RETAINED_ADDRESSES = 30
FAIL_COUNTER_RECIPE = 31
FAIL_COUNTER_RANGE = 32
CounterRangeCase	.struct
Target	.long ?
Accepted	.long ?
Instruction	.long ?
	.endstruct
COUNTER_RANGE_BYTES = CounterRangeCase.Instruction+4
Expectation	.struct
Owner	.long ?
Section	.long ?
Kind	.long ?
Alignment	.long ?
Extent	.long ?
	.endstruct
EXPECTATION_BYTES = Expectation.Extent+4
Endpoint	.struct
Code	.long ?
Data	.long ?
Bss	.long ?
	.endstruct
ENDPOINT_BYTES = Endpoint.Bss+4
ENDPOINTS = Result+CODE_BYTES+DATA_BYTES
	.section entry, kind=code
	.pub
; Entry preserves callee-saved registers; success requires the output to close.
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	lea Package, a0
	move.l #PackageEnd-Package, d0
	suba.l a1, a1
	jsr validation.validate
	bne.w cleanup
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	move.l d0, DosBase
	beq.w cleanup
	jsr cases
	bne.w closeLibrary
	movea.l DosBase, a6
	move.l #OutputName, d1
	move.l #Result, d2
	move.l #RESULT_BYTES, d3
	jsr resultIo.writeExact
	cmpi.l #resultIo.CLOSE_FAILED, d0
	beq.w outputFailed
	tst.l d0
	bne.w closeLibrary
	clr.l ReturnCode
	bra.w closeLibrary
outputFailed
	move.l #20, ReturnCode
closeLibrary
	jsr releaseOwners
	movea.l DosBase, a1
	.exec.closeLibrary
cleanup
	jsr releaseOwners
	move.l ReturnCode, d0
	movem.l (sp)+, d2-d7/a2-a6
	tst.l d0
	rts
	.bend  ; start
	.endsection
	.section code, kind=code
	.priv
cases	.block
	move.l #FAIL_ARITHMETIC, ReturnCode
	bsr.w arithmetic
	bne.w bad
	move.l #FAIL_RECORDS, ReturnCode
	bsr.w preparedRecords
	bne.w bad
	bsr.w branchWidthChecks
	bne.w bad
	bsr.w counterAlignmentRejected
	bne.w bad
	move.l #FAIL_RETAINED_ADDRESSES, ReturnCode
	bsr.w retainedAddressChecks
	bne.w bad
	lea CompileContext, a0
	lea Original, a1
	jsr compiler.compile
	beq.w compiled
	move.l d0, ReturnCode
	bra.w bad
compiled
	move.l #FAIL_MOVE, ReturnCode
	bsr.w moveImage
	bne.w bad
	movea.l Moved+memory.Block.Pointer, a0
	move.l Moved+memory.Block.Used, d0
	jsr image.validate
	bne.w bad
	cmpi.l #FRAGMENT_COUNT, image.Header.BlockCount(a0)
	bne.w bad
	move.l #EXPECTED_RELOCATIONS, d1
	bmi.w relocationsChecked
	move.l #FAIL_COUNTER_RELOCATIONS, ReturnCode
	cmp.l image.Header.RelocCount(a0), d1
	bne.w bad
relocationsChecked
	move.l a0, Link+image.LinkFrame.Image
	move.l Moved+memory.Block.Used, Link+image.LinkFrame.ImageBytes
	lea Result, a1
	move.l #RESULT_BYTES, d0
clear
	clr.b (a1)+
	subq.l #1, d0
	bne.w clear
	move.l #FAIL_GEOMETRY, ReturnCode
	bsr.w placeFragments
	bne.w bad
	.if COUNTER_RECIPE
	bsr.w counterRecipeChecks
	bne.w bad
	.endif
	move.l #FAIL_LINK, ReturnCode
	bsr.w linkFragments
	bne.w bad
	move.l Cursors+Endpoint.Code, ENDPOINTS+Endpoint.Code
	move.l Cursors+Endpoint.Data, ENDPOINTS+Endpoint.Data
	move.l Cursors+Endpoint.Bss, ENDPOINTS+Endpoint.Bss
	move.l #FAIL_REGISTRY, ReturnCode
	bsr.w registryLifecycle
	bne.w bad
	bsr.w releaseOwners
	tst.l Moved+memory.Block.Pointer
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; cases

; No source, assembly scratch, or original-image pointer survives this step.
moveImage	.block
	lea Moved, a0
	move.l Original+memory.Block.Used, d0
	jsr memory.reserveExact
	bne.w done
	move.l Original+memory.Block.Used, d1
	move.l d1, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l Original+memory.Block.Pointer, a0
copy
	move.b (a0), (a1)+
	move.b #$a5, (a0)+
	subq.l #1, d1
	bne.w copy
	lea Original, a0
	jsr memory.release
	lea Source, a0
	move.l #SourceEnd-Source, d1
poison
	move.b #$cc, (a0)+
	subq.l #1, d1
	bne.w poison
	clr.l CompileContext+compiler.Context.Source
	clr.l CompileContext+compiler.Context.Bytes
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; moveImage

; Compare source ownership and numeric geometry before placing every fragment.
; Root data is unconditional. Nested labels share their outer block owner.
placeFragments	.block
	movea.l Moved+memory.Block.Pointer, a4
	adda.l image.Header.Blocks(a4), a4
	lea Expectations, a5
	moveq #0, d7
next
	move.l d7, d0
	addq.l #1, d0
	cmp.l image.Block.Id(a4), d0
	bne.w bad
	move.l Expectation.Owner(a5), d0
	cmp.l image.Block.Owner(a4), d0
	bne.w bad
	move.l Expectation.Section(a5), d6
	cmp.b image.Block.Section(a4), d6
	bne.w bad
	move.l Expectation.Kind(a5), d0
	cmp.b image.Block.Kind(a4), d0
	bne.w bad
	move.l Expectation.Alignment(a5), d0
	cmp.l image.Block.Alignment(a4), d0
	bne.w bad
	move.l Expectation.Extent(a5), d3
	cmp.l image.Block.Extent(a4), d3
	bne.w bad
	cmpi.b #image.KIND_BSS, image.Block.Kind(a4)
	beq.w bss
	cmp.l image.Block.Bytes(a4), d3
	bne.w bad
	bra.w place
bss
	tst.l image.Block.Bytes(a4)
	bne.w bad
place
	move.l d6, d0
	lsl.l #2, d0
	lea Cursors, a0
	move.l 0(a0, d0.l), d1
	move.l image.Block.Alignment(a4), d2
	move.l image.Block.AlignmentOffset(a4), d4
	jsr geometry.place
	bne.w bad
	move.l d6, d0
	lsl.l #2, d0
	move.l d2, 0(a0, d0.l)
	move.l d7, d0
	lsl.l #2, d0
	lea Bases, a0
	move.l d1, 0(a0, d0.l)
	adda.w #image.BLOCK_BYTES, a4
	adda.w #EXPECTATION_BYTES, a5
	addq.l #1, d7
	cmpi.l #FRAGMENT_COUNT, d7
	blo.w next
	cmpi.l #CODE_BASE+CODE_BYTES, Cursors+Endpoint.Code
	bne.w bad
	cmpi.l #DATA_BASE+DATA_BYTES, Cursors+Endpoint.Data
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; placeFragments

; Link only initialized bytes; allocation-only BSS must publish Used=0.
linkFragments	.block
	movea.l Moved+memory.Block.Pointer, a4
	adda.l image.Header.Blocks(a4), a4
	moveq #0, d7
next
	lea Link, a0
	move.l image.Block.Id(a4), image.LinkFrame.BlockId(a0)
	move.l d7, d0
	lsl.l #2, d0
	lea Bases, a1
	move.l 0(a1, d0.l), d1
	move.l d1, image.LinkFrame.Base(a0)
	move.l image.Block.Bytes(a4), image.LinkFrame.Capacity(a0)
	clr.l image.LinkFrame.Output(a0)
	cmpi.b #image.KIND_BSS, image.Block.Kind(a4)
	beq.w replayFragment
	moveq #0, d0
	move.b image.Block.Section(a4), d0
	lsl.l #2, d0
	lea InitialCursors, a1
	sub.l 0(a1, d0.l), d1
	bcs.w bad
	lea OutputOffsets, a1
	add.l 0(a1, d0.l), d1
	bcs.w bad
	lea Result, a1
	adda.l d1, a1
	move.l a1, image.LinkFrame.Output(a0)
replayFragment
	jsr image.linkValidated
	bne.w bad
	move.l image.Block.Bytes(a4), d0
	cmp.l image.LinkFrame.Used(a0), d0
	bne.w bad
	adda.w #image.BLOCK_BYTES, a4
	addq.l #1, d7
	cmpi.l #FRAGMENT_COUNT, d7
	blo.w next
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; linkFragments

; Resolver maps opaque fragment IDs to independently recomputed placements.
resolve	.block
	cmpi.l #1, d1
	blo.w bad
	cmpi.l #FRAGMENT_COUNT, d1
	bhi.w bad
	move.l a1, -(sp)
	subq.l #1, d1
	lsl.l #2, d1
	lea Bases, a1
	move.l 0(a1, d1.l), d1
	movea.l (sp)+, a1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; resolve
patch	.block
	move.l a0, -(sp)
	movea.l compiler.Context.Package(a0), a0
	jsr encoding.patchPosition
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; patch

; Placement must reject invalid alignment and both alignment/allocation wrap.
arithmetic	.block
	moveq #3, d1
	moveq #4, d2
	moveq #1, d3
	moveq #2, d4
	jsr geometry.place
	bne.w bad
	cmpi.l #6, d1
	bne.w bad
	cmpi.l #7, d2
	bne.w bad
	moveq #4, d2
	moveq #4, d4
	jsr geometry.place
	beq.w bad
	moveq #0, d4
	move.l #$ffffffff, d1
	moveq #2, d2
	moveq #0, d3
	jsr geometry.place
	beq.w bad
	cmpi.l #$ffffffff, d1
	bne.w bad
	cmpi.l #2, d2
	bne.w bad
	move.l #$fffffffc, d1
	moveq #4, d2
	moveq #8, d3
	jsr geometry.place
	beq.w bad
	moveq #0, d1
	moveq #3, d2
	moveq #0, d3
	jsr geometry.place
	beq.w bad
	moveq #0, d2
	jsr geometry.place
	beq.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; arithmetic
; The direct occurrence carries one bounded numeric module identity.
preparedRecords .block
	lea ObjectRecord, a0
	moveq #records.OBJECT_BYTES, d0
	jsr records.objectView
	bne.w bad
	cmpi.l #65535, d1
	bne.w bad
	clr.w records.Object.Module(a0)
	moveq #records.OBJECT_BYTES, d0
	jsr records.objectView
	bne.w bad
	tst.l d1
	bne.w bad
	move.w #65535, records.Object.Module(a0)
	moveq #records.OBJECT_BYTES-1, d0
	jsr records.objectView
	beq.w bad
	moveq #records.OBJECT_BYTES+1, d0
	jsr records.objectView
	beq.w bad
	clr.b source.RecordHeader.Length(a0)
	moveq #records.OBJECT_BYTES, d0
	jsr records.objectView
	beq.w bad
	move.b #records.OBJECT_BYTES-1, source.RecordHeader.Length(a0)
	clr.b source.RecordHeader.Flags(a0)
	moveq #records.OBJECT_BYTES, d0
	jsr records.objectView
	beq.w bad
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a0)
	clr.b records.Object.Opcode(a0)
	moveq #records.OBJECT_BYTES, d0
	jsr records.objectView
	beq.w bad
	move.b #records.OP_OBJECT, records.Object.Opcode(a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; preparedRecords
; Publication consumes one owner only after allocation; release retires it.
registryLifecycle	.block
	lea RegistryState, a0
	lea Moved, a1
	jsr registry.add
	bne.w bad
	tst.l d1
	bne.w bad
	tst.l Moved+memory.Block.Pointer
	bne.w bad
	tst.l Moved+memory.Block.Capacity
	bne.w bad
	tst.l Moved+memory.Block.Used
	bne.w bad
	move.l #REGISTRY_FRAGMENT, d2
	jsr registry.locate
	bne.w bad
	cmpi.b #REGISTRY_KIND, image.Block.Kind(a2)
	bne.w bad
	cmpi.l #REGISTRY_EXTENT, image.Block.Extent(a2)
	bne.w bad
	tst.l registry.Placement.Known(a3)
	bne.w bad
	cmpi.l #registry.UNMAPPED, registry.Placement.Section(a3)
	bne.w bad
	move.l #REGISTRY_EXTENT, d3
	move.l #65535, d4
	jsr registry.bindAddress
	bne.w bad
	jsr registry.bindAddress
	bne.w bad
	cmpi.l #registry.ADDRESS_BYTES, RegistryState+registry.State.Addresses+memory.Block.Used
	bne.w bad
	move.l #REGISTRY_EXTENT+1, d3
	jsr registry.bindAddress
	beq.w bad
	cmpi.l #registry.ADDRESS_BYTES, RegistryState+registry.State.Addresses+memory.Block.Used
	bne.w bad
	jsr registry.release
	bne.w bad
	tst.l RegistryState+registry.State.Modules+memory.Block.Used
	bne.w bad
	tst.l RegistryState+registry.State.Placements+memory.Block.Used
	bne.w bad
	tst.l RegistryState+registry.State.Addresses+memory.Block.Used
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; registryLifecycle
releaseOwners	.block
	lea Original, a0
	jsr memory.release
	lea Moved, a0
	jsr memory.release
	lea RegistryState, a0
	jsr registry.release
	rts
	.bend  ; releaseOwners
; A later alignment has no bounded movement interval in the current producer.
; Ordinary Rust accepts the complete source; private failure must be atomic.
counterAlignmentRejected	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #FAIL_COUNTER_ALIGNMENT, ReturnCode
	lea WidthContext, a0
	move.l #Package, compiler.Context.Package(a0)
	move.l #CounterAlign, compiler.Context.Source(a0)
	move.l #CounterAlignEnd-CounterAlign, compiler.Context.Bytes(a0)
	lea WidthImage, a1
	jsr compiler.compile
	tst.l d0
	beq.w bad
	move.l WidthImage+memory.Block.Pointer, d0
	or.l WidthImage+memory.Block.Capacity, d0
	or.l WidthImage+memory.Block.Used, d0
	bne.w bad
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	lea WidthImage, a0
	jsr memory.release
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; counterAlignmentRejected

; Signed16 relative fields retain exact numeric recipes, even in one fragment.
; Boundary outputs come from live Rust; rejection must leave output/Used intact.
	.if COUNTER_RECIPE
counterRecipeChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	.if COUNTER_RANGE
	move.l Bases+4, d7
	.endif
	move.l #FAIL_COUNTER_RECIPE, ReturnCode
	movea.l Moved+memory.Block.Pointer, a0
	cmpi.l #EXPECTED_RELOCATIONS, image.Header.RelocCount(a0)
	bne.w bad
	adda.l image.Header.Relocs(a0), a0
	lea CounterExpectedRelocs, a5
	moveq #EXPECTED_RELOCATIONS-1, d6
recipe
	move.l image.Reloc.Block(a5), d0
	cmp.l image.Reloc.Block(a0), d0
	bne.w bad
	move.l image.Reloc.Offset(a5), d0
	cmp.l image.Reloc.Offset(a0), d0
	bne.w bad
	move.l image.Reloc.Target(a5), d0
	cmp.l image.Reloc.Target(a0), d0
	bne.w bad
	move.l image.Reloc.Addend(a5), d0
	cmp.l image.Reloc.Addend(a0), d0
	bne.w bad
	move.l image.Reloc.Span(a5), d0
	cmp.l image.Reloc.Span(a0), d0
	bne.w bad
	move.l image.Reloc.Program(a5), d0
	cmp.l image.Reloc.Program(a0), d0
	bne.w bad
	move.l image.Reloc.Arguments(a5), d0
	cmp.l image.Reloc.Arguments(a0), d0
	bne.w bad
	adda.w #image.RELOC_BYTES, a0
	adda.w #image.RELOC_BYTES, a5
	dbra d6, recipe
	.if COUNTER_RANGE
	move.l #FAIL_COUNTER_RANGE, ReturnCode
	move.l #1, Link+image.LinkFrame.BlockId
	move.l #$20000, Link+image.LinkFrame.Base
	move.l #CounterRangeOutput, Link+image.LinkFrame.Output
	move.l Expectations+Expectation.Extent, Link+image.LinkFrame.Capacity
	lea CounterRangeCases, a4
	moveq #(CounterRangeCasesEnd-CounterRangeCases)/COUNTER_RANGE_BYTES-1, d6
next
	move.l CounterRangeCase.Target(a4), Bases+4
	move.l #$feed, Link+image.LinkFrame.Used
	move.l #$a5a5a5a5, CounterRangeOutput
	move.l #$a5a5a5a5, CounterRangeOutput+4
	lea Link, a0
	jsr image.linkValidated
	tst.l CounterRangeCase.Accepted(a4)
	beq.w rejected
	tst.l d0
	bne.w bad
	move.l Expectations+Expectation.Extent, d0
	cmp.l Link+image.LinkFrame.Used, d0
	bne.w bad
	move.l CounterRangeCase.Instruction(a4), d0
	cmp.l CounterRangeOutput, d0
	bne.w bad
	bra.w advance
rejected
	tst.l d0
	beq.w bad
	cmpi.l #$feed, Link+image.LinkFrame.Used
	bne.w bad
	cmpi.l #$a5a5a5a5, CounterRangeOutput
	bne.w bad
	cmpi.l #$a5a5a5a5, CounterRangeOutput+4
	bne.w bad
advance
	adda.w #COUNTER_RANGE_BYTES, a4
	dbra d6, next
	move.l d7, Bases+4
	.endif
	moveq #0, d0
	bra.w done
bad
	.if COUNTER_RANGE
	move.l d7, Bases+4
	.endif
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; counterRecipeChecks
	.endif
	.endsection
	.section data, kind=data
	.priv
CounterAlign	.incbin "module_counter_cross_align.asm"
CounterAlignEnd
	.align 4
CounterExpectedRelocs
	.include "module_counter_recipes.i"
CounterRangeCases
	.include "module_counter_range_cases.i"
CounterRangeCasesEnd
	.endsection
	.section code, kind=code
	.priv
	.include "module_branch_width_checks.i"
	.include "retained_address_checks.i"
	.endsection
	.section data, kind=data
	.align 4
CompileContext
	.long Package, Source, SourceEnd-Source
	.fill byte, compiler.CONTEXT_BYTES-(compiler.Context.Bytes+4), 0
Link
	.long 0, 0, 1, 0, 0, 0, 0, resolve, CompileContext, patch
; Expectation rows use owner/section/kind/alignment/allocation, never payload
; offsets or CPU recipe IDs. Empty alignment anchors are real fragments.
Expectations
	.include "module_geometry_expectations.i"
ObjectRecord
	.byte records.OBJECT_BYTES-1, source.FLAG_LAYOUT
	.word 9
	.byte records.OP_OBJECT
	.word 65535
	.align 4
InitialCursors
	.long CODE_BASE, DATA_BASE, BSS_BASE
Cursors
	.long CODE_BASE, DATA_BASE, BSS_BASE
OutputOffsets
	.long 0, CODE_BYTES, 0
Package
	.incbin "module_geometry_package.bin"
PackageEnd
	.align 4
Source
	.incbin "module_geometry_source.txt"
SourceEnd
DosName
	.dos.libraryName
OutputName	.byte "output.bin", 0
	.endsection
	.section bss, kind=bss
	.align 4
Original	.res byte, memory.Block.Used+4
Moved	.res byte, memory.Block.Used+4
RegistryState	.res byte, registry.STATE_BYTES
Bases	.res long, FRAGMENT_COUNT
Result	.res byte, RESULT_BYTES
DosBase	.res long, 1
ReturnCode	.res long, 1
CounterRangeOutput	.res byte, 8
	.endsection
	.output "module-geometry-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
