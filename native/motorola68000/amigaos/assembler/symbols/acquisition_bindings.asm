; Admit stable numeric bindings for growing source acquisition.
; @opforge-owner: opforge.assembler.symbols.acquisition_bindings
	.module opforge.assembler.symbols.acquisition_bindings
	.cpu 68020
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.symbols.binding_records as bindings
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.source.records as source
	.priv
ALLOWED_FLAGS = (1<<bindings.DECLARED_BIT)+bindings.LABEL_VALUE+bindings.REFERENCED+bindings.OPTIONAL_REFERENCED
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=frontend, A1=packed record range, D0=bytes, D1=pinned symbol count.
; D0/CCR=status; other registers preserved. Copy each record into bounded
; scratch so the shared remapper never writes to the published input.
check	.block
	movem.l d1-d5/a0-a4, -(sp)
	suba.w #source.MAX_LINE, sp
	cmpi.l #65536, d1
	bhi.w bad
	movea.l a1, a4
	move.l a1, d5
	tst.l d0
	beq.w rangeReady
	tst.l d5
	beq.w bad
rangeReady
	add.l d0, d5
	bcs.w bad
	jsr frontend.scopeState
	movea.l a1, a3
	moveq #0, d3
	move.w layout.State.Base(a3), d3
	sub.l d3, d1
	bcs.w bad
	move.l d1, d4
next
	cmpa.l d5, a4
	beq.w done
	moveq #0, d0
	move.b source.RecordHeader.Length(a4), d0
	addq.w #1, d0
	cmpi.w #source.RECORD_HEADER_BYTES, d0
	blo.w bad
	cmpi.w #source.MAX_LINE, d0
	bhi.w bad
	move.l d5, d1
	sub.l a4, d1
	cmp.l d1, d0
	bhi.w bad
	movea.l sp, a0
	move.l d0, d1
	subq.w #1, d1
copy
	move.b (a4)+, (a0)+
	dbra d1, copy
	movea.l sp, a0
	movea.l a3, a1
	lea readStableEntry, a2
	move.l d3, d1
	move.l d4, d2
	jsr bindings.remap
	bne.w finish
	bra.w next
done
	moveq #0, d0
	bra.w finish
bad
	moveq #1, d0
finish
	adda.w #source.MAX_LINE, sp
	movem.l (sp)+, d1-d5/a0-a4
	tst.l d0
	rts
	.bend  ; check

	.priv
; Shared remapper reader ABI. Check declared, self-targeting immutable entries
; owned by the active module or a published shared predecessor. Execution
; proves that each value is ready.
readStableEntry	.block
	movem.l d1/a0/a2, -(sp)
	moveq #0, d1
	move.w layout.State.Count(a0), d1
	cmp.l d1, d0
	bhs.w bad
	movea.l a0, a2
	lea layout.LEXICAL_STATE(a2), a0
	move.l d0, d1
	jsr lexical.readEntry
	bne.w done
	add.w layout.State.Base(a2), d1
	cmp.w bindings.Entry.Target(a1), d1
	bne.w bad
	moveq #0, d1
	move.w bindings.Entry.Owner(a1), d1
	cmp.w layout.MODULE_STATE+modules.State.Active(a2), d1
	beq.w ownerReady
	tst.w d1
	beq.w bad
	cmp.w layout.State.Count(a2), d1
	bhi.w bad
	subq.l #1, d1
	add.l d1, d1
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a2), a0
	move.w 0(a0, d1.l), d1
	andi.w #modules.MODULE_ID+modules.SELECTED, d1
	cmpi.w #modules.MODULE_ID+modules.SELECTED, d1
	bne.w bad
ownerReady
	tst.w bindings.Entry.ScopeKind(a1)
	bne.w bad
	tst.w bindings.Entry.TemplateFlags(a1)
	bne.w bad
	move.w bindings.Entry.Flags(a1), d1
	andi.w #$ffff-ALLOWED_FLAGS, d1
	bne.w bad
	btst #bindings.DECLARED_BIT, bindings.Entry.Flags+1(a1)
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0/a2
	tst.l d0
	rts
	.bend  ; readStableEntry
	.endsection
	.endmodule
