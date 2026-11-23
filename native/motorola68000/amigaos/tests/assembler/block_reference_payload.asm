; Current prepared flags preserve named block topology and marker validation.
; @opforge-owner: opforge.tests.assembler.block_reference_payload
.module opforge.tests.assembler.block_reference_payload
.cpu 68020
.use opforge.assembler.layout.block_index as blocks
.use opforge.platform.memory as memory
.use opforge.assembler.source.record_view as views
.use opforge.assembler.source.records as source
.use opforge.assembler.symbols.scopes as scopes
.use opforge.assembler.symbols.lexical_store as lexical
.use opforge.assembler.symbols.scope_layout as layout
.use opforge.assembler.symbols.binding_records as records
.use opforge.assembler.modules.bindings as modules
.use opforge.assembler.symbols.preparation_values as preparation
.use opforge.assembler.modules.graph as graph
.use opforge.assembler.values.values as values
.use opforge.assembler.prepare.expression as expr
.use opforge.vm.exprvm.runtime as runtime
.use opforge.vm.exprvm.values_runtime as value_runtime
.priv
EXEC_BASE = 4
EXEC_OPEN_LIBRARY = -552
EXEC_CLOSE_LIBRARY = -414
DOS_OPEN = -30
DOS_CLOSE = -36
DOS_WRITE = -48
MODE_NEWFILE = 1006
.pub
.section entry, kind=code
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	jsr cases
	tst.l d0
	bne.w done
	lea DosName, a1
	moveq #36, d0
	movea.l EXEC_BASE.w, a6
	jsr EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #MODE_NEWFILE, d2
	jsr DOS_OPEN(a6)
	move.l d0, OutputHandle
	beq.w closeLibrary
	move.l d0, d1
	move.l #Result, d2
	moveq #1, d3
	jsr DOS_WRITE(a6)
	cmpi.l #1, d0
	bne.w closeFile
	clr.l ReturnCode
closeFile
	move.l OutputHandle, d1
	jsr DOS_CLOSE(a6)
	tst.l d0
	bne.w closeLibrary
	move.l #20, ReturnCode
closeLibrary
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr EXEC_CLOSE_LIBRARY(a6)
done
	move.l ReturnCode, d0
	tst.l d0
	movem.l (sp)+, d2-d7/a2-a6
	rts
.bend  ; start
.endsection
.priv
.section code, kind=code
cases	.block
	lea Scope, a2
	move.w #3, layout.State.Count(a2)
	; Preserve the original three empty lexical rows through their owning API.
	; Fixture identities remain 0..2; module ownership is supplied independently.
	moveq #0, d7
appendFixture
	lea layout.LEXICAL_STATE(a2), a0
	lea EntryFixture, a1
	move.l d7, d0
	jsr lexical.appendEntry
	bne.w bad
	addq.l #1, d7
	cmpi.l #3, d7
	blo.w appendFixture
	lea Owners, a0
	move.l a0, layout.MODULE_STATE+modules.OWNERS_POINTER(a2)
	move.l #6, layout.MODULE_STATE+modules.OWNERS+memory.Block.Used(a2)
	move.l #6, layout.MODULE_STATE+modules.OWNERS+memory.Block.Capacity(a2)
	lea layout.VALUE_STATE(a2), a0
	moveq #3, d0
	moveq #0, d1
	jsr preparation.reserve
	bne.w bad
	moveq #0, d7
knownFixture
	moveq #0, d0
	moveq #3, d1
	moveq #0, d2
	moveq #0, d3
	moveq #values.SCALAR, d4
	moveq #1, d5
	jsr preparation.setKnown
	bne.w bad
	addq.l #1, d7
	cmpi.l #3, d7
	blo.w knownFixture
	lea Graph, a3
	move.w #1, graph.GraphState.Count(a3)
	move.w #2, graph.NODES+graph.Node.Binding(a3)
	move.w #2, graph.NODES+graph.Node.File(a3)
	move.w #1, graph.HASH+4(a3)
	; Module owner2 is binding index+1, matching graph's hash key2.
	movea.l a3, a0
	moveq #2, d1
	jsr graph.nodeForBinding
	bne.w bad
	cmpi.w #2, graph.Node.File(a0)
	bne.w bad
	lea Input, a0
	move.l #InputEnd-Input, d0
	lea Scratch, a1
	jsr blocks.index
	bne.w bad
	cmpi.l #2, d1
	bne.w bad
	lea View, a0
	lea Input, a1
	move.l #InputEnd-Input, d0
	jsr views.initBuffer
	bne.w bad
	move.l #InputEnd-Input, d0
	movea.l Scratch+memory.Block.Pointer, a1
	lea Scope, a2
	lea Graph, a3
	suba.l a5, a5  ; source-only selection has no stored-object registry
	jsr blocks.selectView
	bne.w bad
	; Selection decisions survive independently while the prepared view stays
	; immutable. The later materialization applies only the retained omissions.
	btst #source.FLAG_OMIT_BIT, Opaque+source.RecordHeader.Flags
	bne.w bad
	lea View, a0
	jsr views.finish
	lea Input, a0
	move.l #InputEnd-Input-1, d0
	movea.l Scratch+memory.Block.Pointer, a1
	jsr blocks.applySelection
	beq.w bad
	btst #source.FLAG_OMIT_BIT, Opaque+source.RecordHeader.Flags
	bne.w bad
	move.l #InputEnd-Input, d0
	jsr blocks.applySelection
	bne.w bad
	btst #source.FLAG_OMIT_BIT, Real+source.RecordHeader.Flags
	bne.w bad
	btst #source.FLAG_OMIT_BIT, Opaque+source.RecordHeader.Flags
	beq.w bad
	movea.l Scratch+memory.Block.Pointer, a0
	tst.w blocks.HEADER_BYTES+blocks.Span.Live(a0)
	beq.w bad
	tst.w blocks.HEADER_BYTES+blocks.SPAN_BYTES+blocks.Span.Live(a0)
	bne.w bad
	moveq #0, d0
	bra.w finish
bad
	moveq #1, d0
finish
	move.l d0, -(sp)
	lea View, a0
	jsr views.finish
	lea Scratch, a0
	jsr memory.release
	lea Scope+layout.LEXICAL_STATE, a0
	jsr lexical.release
	lea Scope+layout.VALUE_STATE, a0
	jsr preparation.release
	move.l (sp)+, d0
	tst.l d0
	rts
.bend
.endsection
.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "Work:block-reference-payload.bin", 0
Result	.byte $5a
Owners	.word 2, 2, 2
Input
	.byte StringEnd-Input-1, 0
	.word 1
	.byte expr.VALUE_TAG, StringProgramEnd-StringProgram
StringProgram
	.byte runtime.EXPRVM_OPCODE_PUSH_STRING_LITERAL, 5, 0
	.byte runtime.EXPRVM_OPCODE_PUSH_SYMBOL, 2, 0, runtime.EXPRVM_OPCODE_END, runtime.EXPRVM_OPCODE_BUILD_STRUCT
	.byte runtime.EXPRVM_OPCODE_CALL_BUILTIN, value_runtime.LEN_ID, 0, 1
	.byte runtime.EXPRVM_OPCODE_PUSH_SYMBOL, 1, 0
	.byte runtime.EXPRVM_OPCODE_APPLY_BINARY, runtime.EXPRVM_BINARY_ADD, runtime.EXPRVM_OPCODE_END
StringProgramEnd
StringEnd
	; Layout payloads are opaque to emitted-code reachability even when their
	; numeric bytes resemble a reference to a collectible block.
	.byte 7, source.FLAG_LAYOUT
	.word 2
	.byte 0
	.word 2
	.byte 0
	.byte 9, source.FLAG_PLAN
	.word 2
	.byte source.MACRO_PLAN
	.long $00000200
	.byte source.PLAN_TOKEN_BYTES
	.byte 9, source.LINE_PLAN_FLAG
	.word 2
	.byte source.LINE_PLAN
	.long $00000200
	.byte source.PLAN_TOKEN_BYTES
	.byte 9, source.LINE_PLAN_FLAG
	.word 2
	.byte source.OPTIONAL_LINE_PLAN
	.long $00000200
	.byte source.PLAN_TOKEN_BYTES
Real
	.byte 8, source.FLAG_BLOCK_OPEN
	.word 5
	.byte 0, 0, 1, 0, source.TOKEN_LABEL_DECLARATION
	.byte 3, source.FLAG_BLOCK_CLOSE
	.word 6
Opaque
	.byte 8, source.FLAG_BLOCK_OPEN
	.word 7
	.byte 0, 0, 2, 0, source.TOKEN_LABEL_DECLARATION
	.byte 3, source.FLAG_BLOCK_CLOSE
	.word 8
InputEnd
.endsection
.section bss, kind=bss
.align 4
Scope	.res byte, scopes.SCRATCH_BYTES
Graph	.res byte, graph.SCRATCH_BYTES
EntryFixture	.res byte, records.ENTRY_BYTES
Scratch	.res byte, memory.Block.Used+4
View	.res byte, views.FRAME_BYTES
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
.endsection
.output "block-reference-payload.hunk", format=hunk, sections=entry, code, data, bss
.endmodule
