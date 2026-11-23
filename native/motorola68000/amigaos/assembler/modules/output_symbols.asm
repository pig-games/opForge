; Append output symbol rows from completed, selected provider objects.
; @opforge-owner: opforge.assembler.modules.output_symbols
	.module opforge.assembler.modules.output_symbols
	.cpu 68020
	.use opforge.assembler.modules.interface_store as reader
	.use opforge.assembler.modules.semantic_exports as interface
	.use opforge.assembler.modules.registry as registry
	.use opforge.assembler.modules.image as image
	.use opforge.assembler.output.symbol_rows as symbols
	.use opforge.platform.memory as memory
	.priv
SELECTED = 0
SKIPPED = 1
INVALID_OWNER = 2
	.pub
	.section code, kind=code
; A0=published collector,A1=completed registry. D0/CCR=status; others preserved.
; Copies each spelling before advancing its interface reader. A failed import
; invalidates the assembly output, including any rows already appended here.
append	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #reader.STATE_BYTES, sp
	movea.l sp, a6
	movea.l a6, a2
	move.w #reader.STATE_BYTES/2-1, d0
clear
	clr.w (a2)+
	dbra d0, clear
	movea.l a0, a5
	movea.l a1, a4
	moveq #0, d6
module
	move.l d6, d0
	mulu.l #registry.MODULE_BYTES, d0
	cmp.l registry.State.Modules+memory.Block.Used(a4), d0
	beq.w good
	bhi.w bad
	movea.l a6, a0
	movea.l a4, a1
	move.l d6, d1
	jsr reader.select
	bne.w bad
	moveq #0, d7
row
	cmp.l reader.State.Directory+interface.Header.SymbolCount(a6), d7
	bhs.w nextModule
	movea.l a6, a0
	move.l d7, d1
	jsr reader.symbolRow
	bne.w bad
	move.l interface.Symbol.Visibility(a1), d5
	move.l interface.Symbol.Value(a1), d4
	move.l interface.Symbol.Fragment(a1), d2
	move.l interface.Symbol.Kind(a1), d1
	move.l interface.Symbol.Owner(a1), d3
	beq.w project
	; Preserve fixed fields independently of the reader's expiring row lease.
	movem.l d1-d2, -(sp)
	bsr.w selectedOwner
	movem.l (sp)+, d1-d2
	cmpi.l #INVALID_OWNER, d0
	beq.w bad
	tst.l d0
	bne.w advance
project
	cmpi.l #interface.SYMBOL_ABSOLUTE, d1
	beq.w spelling
	cmpi.l #interface.SYMBOL_FRAGMENT_RELATIVE, d1
	bne.w bad
	movea.l a4, a0
	move.l d6, d1
	jsr registry.locate
	bne.w bad
	tst.l registry.Placement.Known(a3)
	beq.w bad
	cmp.l image.Block.Extent(a2), d4
	bhi.w bad
	add.l registry.Placement.Base(a3), d4
	bcs.w bad
spelling
	movea.l a6, a0
	move.l d7, d1
	jsr reader.symbolName
	bne.w bad
	movea.l a5, a0
	move.l d5, d2
	move.l d4, d3
	jsr symbols.appendLinked
	bne.w bad
advance
	addq.l #1, d7
	bra.w row
nextModule
	addq.l #1, d6
	bra.w module
good
	moveq #0, d7
	bra.w done
bad
	moveq #1, d7
done
	movea.l a6, a0
	jsr reader.release
	move.l d7, d0
	adda.w #reader.STATE_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; append

	.priv
; A4=registry,D6=module,D3=declaration owner. D0=0 selected,1 absent,2 invalid.
; The object block index has already updated fragment placement liveness.
selectedOwner	.block
	movem.l d1-d4/a0-a3, -(sp)
	movea.l a4, a0
	move.l d6, d1
	jsr registry.directory
	bne.w bad
	move.l image.Header.BlockCount(a1), d4
	moveq #1, d2
fragment
	cmp.l d4, d2
	bhi.w absent
	jsr registry.locate
	bne.w bad
	cmp.l image.Block.Owner(a2), d3
	bne.w advance
	tst.l registry.Placement.Live(a3)
	bne.w found
advance
	addq.l #1, d2
	bra.w fragment
found
	moveq #SELECTED, d0
	bra.w done
absent
	moveq #SKIPPED, d0
	bra.w done
bad
	moveq #INVALID_OWNER, d0
done
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; selectedOwner
	.endsection
	.endmodule
