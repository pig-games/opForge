; Sparse immutable numeric dotted-member plans; independent of typed value arena.
; @opforge-owner: opforge.assembler.symbols.bindings
	.module opforge.assembler.symbols.bindings
	.cpu 68020
	.use opforge.assembler.values.values as values
	.use opforge.platform.memory as memory
	.use opforge.assembler.symbols.binding_layout as layout
	.use opforge.assembler.language.decl_activity as activity
	.pub
HEADER_BYTES = layout.HEADER_BYTES
CANDIDATE_BYTES = layout.CANDIDATE_HEADER_BYTES
ACTIVE = activity.ACTIVE
INACTIVE = activity.INACTIVE
UNKNOWN = activity.UNKNOWN
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=Owner,A1=owned immutable scope plans,D0=bytes. D0/CCR=status;
; other registers preserved. Only the scope exporter supplies this trusted input.
; Reuse an identical validated destination while symbol bounds remain sufficient.
; Changed, cleared or reinitialized owners take the strict validation path.
installOwned	.block
	move.w #1, -(sp)
	bra.w installChecked
	.bend  ; installOwned

; A0=Owner,A1=external concatenated BE plans,D0=bytes. D0/CCR=status.
; Other registers preserved. Always validate external plans before reserve/copy;
; source cannot alias Bindings. Empty input clears usage. Reset retains plans.
install	.block
	clr.w -(sp)
	bra.w installChecked
	.bend  ; install
	.priv
INSTALL_SAVED_BYTES = 12*4; D1-D7/A0-A4 above the wrapper's mode word

; Common input/block preflight; the stacked word enables trusted reuse only.
installChecked	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a0, a4
	movea.l a1, a3
	move.l d0, d7
	cmpi.l #layout.ARENA_LIMIT, d7
	bhi.w invalid
	lea values.Owner.Bindings(a0), a1
	bsr.w block
	bne.w done
	tst.l d7
	beq.w clear
	btst #0, d7
	bne.w invalid
	move.l a3, d5
	beq.w invalid
	btst #0, d5
	bne.w invalid
	move.l d5, d6
	add.l d7, d6
	bcs.w invalid
	move.l memory.Block.Pointer(a1), d0
	beq.w separate
	cmp.l d0, d6
	bls.w separate
	add.l memory.Block.Capacity(a1), d0
	bcs.w invalid
	cmp.l d0, d5
	blo.w invalid
separate
	; The flag belongs to the entry wrapper, below the preserved caller frame.
	tst.w INSTALL_SAVED_BYTES(sp)
	beq.w scanSetup
	move.l values.Owner.BindingsValidatedCount(a4), d0
	beq.w scanSetup
	cmp.l values.Owner.Count(a4), d0
	bhi.w scanSetup
	cmp.l memory.Block.Used(a1), d7
	bne.w scanSetup
	movea.l memory.Block.Pointer(a1), a1
	movea.l a3, a2
	move.l d7, d2
compare
	move.w (a2)+, d0
	cmp.w (a1)+, d0
	bne.w scanSetup
	subq.l #2, d2
	bne.w compare
	moveq #values.OK, d0
	bra.w done
scanSetup
	movea.l a3, a1
	move.l d7, d4
scan
	tst.l d4
	beq.w validated
	move.l d4, d2
	movea.l a4, a0
	bsr.w validatePlan
	bne.w done
	; Duplicate full IDs would make lookup depend on serialization order.
	movea.l a3, a2
	move.w layout.Plan.FullId(a1), d1
unique
	cmpa.l a1, a2
	beq.w next
	cmp.w layout.Plan.FullId(a2), d1
	beq.w invalid
	adda.l layout.Plan.Bytes(a2), a2
	bra.w unique
next
	adda.l d2, a1
	sub.l d2, d4
	bra.w scan
validated
	lea values.Owner.Bindings(a4), a0
	move.l d7, d0
	move.l #layout.ARENA_LIMIT, d1
	jsr memory.reserveBounded
	bne.w storage
	movea.l memory.Block.Pointer(a0), a1
	move.l d7, d1
copy
	move.b (a3)+, (a1)+
	subq.l #1, d1
	bne.w copy
	move.l d7, memory.Block.Used(a0)
	move.l values.Owner.Count(a4), values.Owner.BindingsValidatedCount(a4)
	moveq #values.OK, d0
	bra.w done
clear
	clr.l memory.Block.Used(a1)
	clr.l values.Owner.BindingsValidatedCount(a4)
	moveq #values.OK, d0
	bra.w done
invalid
	moveq #values.MALFORMED, d0
	bra.w done
storage
	moveq #values.STORAGE, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	addq.l #2, sp
	tst.l d0
	rts
	.bend  ; installChecked
	.pub
; A0=Owner,D1=full symbol ID. D0/CCR=OK found,BOUNDS absent,MALFORMED invalid.
; A1=ephemeral plan,D2=planbytes on success. Other registers preserved.
; No allocation; the returned pointer is invalidated only by install/release.
getBinding	.block
	movem.l d3-d4, -(sp)
	cmp.l values.Owner.Count(a0), d1
	bhs.w invalid
	lea values.Owner.Bindings(a0), a1
	tst.l memory.Block.Used(a1)
	beq.w absent
	bsr.w block
	bne.w done
	move.l memory.Block.Used(a1), d4
	movea.l memory.Block.Pointer(a1), a1
scan
	tst.l d4
	beq.w absent
	move.l d4, d2
	bsr.w validatePlan
	bne.w done
	moveq #0, d3
	move.w layout.Plan.FullId(a1), d3
	cmp.l d3, d1
	beq.w done
	adda.l d2, a1
	sub.l d2, d4
	bra.w scan
absent
	moveq #values.BOUNDS, d0
	bra.w done
invalid
	moveq #values.MALFORMED, d0
done
	movem.l (sp)+, d3-d4
	tst.l d0
	rts
	.bend  ; getBinding
; A0=Owner. D0/CCR=OK; other registers preserved. Clear runtime plans explicitly.
clear	.block
	clr.l values.Owner.Bindings+memory.Block.Used(a0)
	clr.l values.Owner.BindingsValidatedCount(a0)
	moveq #values.OK, d0
	rts
	.bend  ; clear

; A0=Owner,D1=canonical candidate ID. D0/CCR=status,D2=declaration activity.
; Completed execution, rather than Defined or Kind, decides candidate priority.
; Other registers preserved. This does not evaluate any candidate expression.
declaration	.block
	jmp activity.declaration
	.bend  ; declaration

; A0=Owner,D1=full ID,D0=maximum candidate inspections,D2=caller symbol bound.
; D0/CCR=OK selected,BOUNDS absent/unknown/all inactive,MALFORMED invalid/budget.
; OK: D1=canonical base,D2=member count,A1=borrowed BE16 member tail.
; D3=inspections on every return; other registers preserved. No allocation or
; candidate value evaluation. Tail survives until Bindings install/release.
; Full-occurrence activity remains the caller's responsibility. Only INACTIVE
; skips; UNKNOWN stops, and the first ACTIVE commits before availability/kind.
selectedCandidate	.block
	movem.l d4-d7/a0/a2-a6, -(sp)
	move.l d0, d4
	move.l d2, d5
	movea.l a0, a6
	moveq #0, d3
	bsr.w getBinding
	tst.l d0
	bne.w done
	movea.l a1, a2
	move.l a1, d0
	add.l d2, d0
	bcs.w bad
	movea.l d0, a4
	moveq #0, d6
	move.w layout.Plan.CandidateCount(a2), d6
	lea HEADER_BYTES(a2), a2
candidate
	addq.l #1, d3
	cmp.l d4, d3
	bhi.w bad
	move.l a4, d0
	sub.l a2, d0
	cmpi.l #CANDIDATE_BYTES, d0
	blo.w bad
	moveq #0, d1
	move.w (a2)+, d1
	cmp.l d5, d1
	bhs.w bad
	moveq #0, d7
	move.w (a2)+, d7
	move.l d7, d0
	add.l d0, d0
	add.l a2, d0
	bcs.w bad
	movea.l d0, a5
	cmpa.l a4, a5
	bhi.w bad
	movea.l a6, a0
	bsr.w declaration
	tst.l d0
	bne.w bad
	cmpi.l #INACTIVE, d2
	beq.w next
	cmpi.l #UNKNOWN, d2
	beq.w unavailable
	movea.l a2, a1
	move.l d7, d2
	moveq #values.OK, d0
	bra.w done
next
	movea.l a5, a2
	subq.l #1, d6
	bne.w candidate
	cmpa.l a4, a2
	bne.w bad
unavailable
	moveq #values.BOUNDS, d0
	bra.w done
bad
	moveq #values.MALFORMED, d0
done
	movem.l (sp)+, d4-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; selectedCandidate

; A0=Owner,D1=full ID. D0/CCR=OK,D1=exact whole scalar declaration;
; BOUNDS means unavailable, projected, compound, or another proxy. MALFORMED
; remains an error. Other registers preserved. Candidate priority is identical
; to the typed evaluator: only INACTIVE skips; the first ACTIVE commits.
scalarIdentity	.block
	movem.l d2-d7/a0-a3, -(sp)
	movea.l a0, a3
	bsr.w declaration
	bne.w done
	cmpi.l #ACTIVE, d2
	bne.w absent
	bsr.w getBinding
	cmpi.l #values.BOUNDS, d0
	beq.w scalar
	tst.l d0
	bne.w done
	move.l values.Owner.Count(a3), d2
	move.l #65535, d0  ; candidate count is a bounded unsigned word
	bsr.w selectedCandidate
	tst.l d0
	bne.w done
	tst.l d2
	bne.w absent
	; The selected base still must be a direct whole scalar declaration.
	bsr.w getBinding
	cmpi.l #values.BOUNDS, d0
	bne.w nested

scalar
	movea.l a3, a0
	jsr values.getKind
	bne.w done
	tst.l d2
	bne.w absent
	moveq #values.OK, d0
	bra.w done
nested
	tst.l d0
	bne.w done
	bra.w absent
absent
	moveq #values.BOUNDS, d0
done
	movem.l (sp)+, d2-d7/a0-a3
	tst.l d0
	rts
	.bend  ; scalarIdentity
	.priv
; A0=Owner,A1=bounded header,D2=remaining bytes. D0/CCR=status,D2=planbytes.
; Other registers preserved. Bounds every chain before reading its numeric IDs.
validatePlan	.block
	movem.l d1/d3-d7/a2, -(sp)
	cmpi.l #HEADER_BYTES, d2
	blo.w invalid
	move.l layout.Plan.Bytes(a1), d3
	cmpi.l #HEADER_BYTES+CANDIDATE_BYTES, d3
	blo.w invalid
	cmp.l d2, d3
	bhi.w invalid
	btst #0, d3
	bne.w invalid
	moveq #0, d0
	move.w layout.Plan.FullId(a1), d0
	cmp.l values.Owner.Count(a0), d0
	bhs.w invalid
	moveq #0, d4
	move.w layout.Plan.CandidateCount(a1), d4
	beq.w invalid
	move.l d3, d5
	subi.l #HEADER_BYTES, d5
	lea HEADER_BYTES(a1), a2
candidate
	cmpi.l #CANDIDATE_BYTES, d5
	blo.w invalid
	moveq #0, d0
	move.w layout.Candidate.Base(a2), d0
	cmp.l values.Owner.Count(a0), d0
	bhs.w invalid
	cmp.w layout.Plan.FullId(a1), d0
	beq.w invalid
	moveq #0, d6
	move.w layout.Candidate.MemberCount(a2), d6
	adda.l #CANDIDATE_BYTES, a2
	subi.l #CANDIDATE_BYTES, d5
	move.l d6, d7
	add.l d7, d7
	cmp.l d5, d7
	bhi.w invalid
	sub.l d7, d5
	tst.l d6
	beq.w membersReady
member
	moveq #0, d0
	move.w (a2)+, d0
	cmp.l values.Owner.Count(a0), d0
	bhs.w invalid
	subq.l #1, d6
	bne.w member
membersReady
	subq.l #1, d4
	bne.w candidate
	tst.l d5
	bne.w invalid
	move.l d3, d2
	moveq #values.OK, d0
	bra.w done
invalid
	moveq #values.MALFORMED, d0
done
	movem.l (sp)+, d1/d3-d7/a2
	tst.l d0
	rts
	.bend  ; validatePlan
; A1=Bindings Block. D0/CCR=status; clobbers D3 like values.block.
; Numeric plan storage has its own long-offset bound; retain integrity checks.
block	.block
	move.l memory.Block.Capacity(a1), d3
	cmpi.l #layout.ARENA_LIMIT, d3
	bhi.w bad
	cmp.l memory.Block.Used(a1), d3
	blo.w bad
	move.l memory.Block.Pointer(a1), d0
	beq.w empty
	btst #0, d0
	bne.w bad
	tst.l d3
	beq.w bad
	add.l d3, d0
	bcs.w bad
	moveq #values.OK, d0
	rts
empty
	tst.l d3
	bne.w bad
	moveq #values.OK, d0
	rts
bad
	moveq #values.MALFORMED, d0
	rts
	.bend  ; block
	.endsection
	.endmodule
