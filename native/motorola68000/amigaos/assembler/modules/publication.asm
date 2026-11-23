; Convert public source addresses to owned module-fragment references.
; @opforge-owner: opforge.assembler.modules.publication
	.module opforge.assembler.modules.publication
	.cpu 68020
	.use opforge.assembler.modules.semantic_exports as interface
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.assembler.output.symbol_rows as symbolRows
	.use opforge.assembler.modules.layout as layout
	.use opforge.platform.memory as memory
	.use opforge.assembler.values.values as values
	.pub
OK = 0
INVALID = 1
	.section code, kind=code
	.pub
; A0=prepared semantic Frame,A1=completed module layout.State.
; D0/CCR=status; other registers preserved. Mutates only the private semantic
; rows. Failure may leave partial changes; discard the unpublished State.
; Exact local label records anchor public scalars. Compound scalar cells lack
; an individual source identity, so section-bearing compound exports reject.
prepareRows	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a3
	movea.l a1, a5
	movea.l interface.Frame.Owner(a3), a6
	movea.l interface.Frame.Exports(a3), a4
	move.l interface.Frame.ExportCount(a3), d7
next
	tst.l d7
	beq.w complete
	move.l interface.Export.Kind(a4), d3
	beq.w scalar
	cmpi.l #interface.FRAGMENT_ADDRESS, d3
	beq.w bad
	movea.l values.Owner.Arena+memory.Block.Pointer(a6), a1
	adda.l interface.Export.Low(a4), a1
	bsr.w absoluteCells
	bne.w bad
	bra.w advance
scalar
	move.l interface.Export.Provenance(a4), d2
	beq.w advance
	tst.l interface.Export.High(a4)
	bne.w bad
	subq.l #1, d2
	move.l interface.Export.Id(a4), d1
	move.l interface.Export.Low(a4), d3
	movea.l a5, a0
	jsr layout.symbol
	bne.w bad
	tst.l d1
	ble.w bad
	move.l #interface.FRAGMENT_ADDRESS, interface.Export.Kind(a4)
	move.l d2, interface.Export.Low(a4)
	move.l d1, interface.Export.High(a4)
	clr.l interface.Export.Provenance(a4)
advance
	adda.w #interface.EXPORT_BYTES, a4
	subq.l #1, d7
	bra.w next
complete
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareRows
; A0=interface Frame,A1=module layout,A2=completed output rows,A3=empty Block.
; Translate selected source rows to OFMA before layout is retired. Spelling
; pointers borrow the collector until interface serialization completes.
; D0/CCR=status. Failure leaves the interface unpublished.
prepareSymbols	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l a1, d4
	movea.l a2, a4
	movea.l a4, a0
	jsr symbolRows.scopeCount
	beq.w stableScopes
	move.l #1, assemblyInterface.Frame.SourceSymbols(a6)
	bra.w empty
stableScopes
	jsr symbolRows.count
	move.l d0, d7
	beq.w empty
	cmpi.l #memory.LIMIT/interface.SYMBOL_BYTES, d7
	bhi.w bad
	mulu.l #interface.SYMBOL_BYTES, d0
	move.l d0, d6
	movea.l a3, a0
	jsr memory.reserveExact
	bne.w bad
	movea.l memory.Block.Pointer(a3), a0
	movea.l a0, a5
	moveq #0, d5
next
	movea.l a4, a0
	move.l d5, d1
	jsr symbolRows.raw
	bne.w bad
	move.l a2, interface.Symbol.Name(a5)
	move.l symbolRows.Row.NameBytes(a1), interface.Symbol.NameBytes(a5)
	move.l symbolRows.Row.Flags(a1), d0
	andi.l #1<<symbolRows.PUBLIC_BIT, d0
	move.l d0, interface.Symbol.Visibility(a5)
	move.l symbolRows.Row.Value(a1), interface.Symbol.Value(a5)
	move.l symbolRows.Row.RecordOffset(a1), d1
	movea.l d4, a0
	jsr layout.ownerAt
	bmi.w bad
	move.l d0, interface.Symbol.Owner(a5)
	clr.l interface.Symbol.Kind(a5)
	clr.l interface.Symbol.Fragment(a5)
	move.l symbolRows.Row.Fragment(a1), d2
	beq.w advance
	cmpi.l #symbolRows.UNPROVEN_FRAGMENT, d2
	beq.w bad
	subq.l #1, d2
	move.l symbolRows.Row.AnchorId(a1), d1
	cmp.l symbolRows.Row.Id(a1), d1
	bne.w bad  ; alias placement needs the authored anchor PC
	move.l symbolRows.Row.Value(a1), d3
	jsr layout.symbol
	bne.w bad
	move.l #interface.SYMBOL_FRAGMENT_RELATIVE, interface.Symbol.Kind(a5)
	move.l d2, interface.Symbol.Value(a5)
	move.l d1, interface.Symbol.Fragment(a5)
advance
	adda.w #interface.SYMBOL_BYTES, a5
	addq.l #1, d5
	cmp.l d7, d5
	blo.w next
	move.l d6, memory.Block.Used(a3)
	move.l memory.Block.Pointer(a3), assemblyInterface.Frame.Symbols(a6)
	move.l d7, assemblyInterface.Frame.SymbolCount(a6)
empty
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareSymbols

	.priv
; A1=validated compound,D3=kind. D0/CCR=status; other registers preserved.
; Existing integer lists/ranges and schema-only rows have no scalar provenance.
absoluteCells	.block
	movem.l d1/d3/a1, -(sp)
	cmpi.l #values.TYPED_LIST, d3
	beq.w typed
	cmpi.l #values.ADDRESS_RECORD, d3
	beq.w ownedAddress
	cmpi.l #values.STRUCT_LITERAL, d3
	bne.w good
	move.l values.Record.Count(a1), d1
	lea values.STRUCT_BASE_BYTES(a1), a1
	bra.w fields
ownedAddress
	move.l values.Record.Count(a1), d1
	lea values.HEADER_BYTES(a1), a1
	tst.l values.Cell.Provenance(a1)
	bne.w bad
	adda.w #values.CELL_BYTES, a1
fields
	tst.l d1
	beq.w good
	addq.l #4, a1
	tst.l values.Cell.Provenance(a1)
	bne.w bad
	adda.w #values.CELL_BYTES, a1
	subq.l #1, d1
	bra.w fields
typed
	move.l values.Record.Count(a1), d1
	lea values.HEADER_BYTES(a1), a1
next
	tst.l d1
	beq.w good
	tst.l values.Cell.Provenance(a1)
	bne.w bad
	adda.w #values.CELL_BYTES, a1
	subq.l #1, d1
	bra.w next
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1/d3/a1
	tst.l d0
	rts
	.bend  ; absoluteCells
	.endsection
	.endmodule
