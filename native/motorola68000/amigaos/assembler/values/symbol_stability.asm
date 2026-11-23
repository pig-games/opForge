; Per-symbol execution facts; numeric availability and selector policy are separate.
; @opforge-owner: opforge.assembler.values.symbol_stability
	.module opforge.assembler.values.symbol_stability
	.cpu 68020
	.use opforge.platform.memory as memory
	.include "../../debug/memory_telemetry.i"
	.pub
State	.struct
Storage	.res memory.Block.Used+4
Count	.long ?
Epoch	.long ?
SourceReady	.res memory.Block.Used+4  ; allocated only for initial sizing with ordered effects
.endstruct
STATE_BYTES = State.SourceReady+memory.Block.Used+4
MAX_SYMBOLS = 65536
	.section code, kind=code

; A0=State,D0=count. Clear membership and end the old execution epoch.
; D0/CCR=status; others preserved. At most 16384 packed bytes are owned.
configure	.block
	movem.l d1-d3/a1, -(sp)
	cmpi.l #MAX_SYMBOLS, d0
	bhi.w bad
	move.l d0, d3
	addq.l #3, d0
	lsr.l #2, d0
	move.l d0, d1
	jsr memory.reserve
	bne.w done
	move.l d1, memory.Block.Used(a0)
	move.l d3, State.Count(a0)
	clr.l State.Epoch(a0)
	movea.l memory.Block.Pointer(a0), a1
	tst.l d1
	beq.w good
clear
	.MEMORY_WORK #1, #1
	clr.b (a1)+
	subq.l #1, d1
	bne.w clear
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a1
	tst.l d0
	rts
	.bend  ; configure

; A0=State,D0=new count. Preserve existing facts when symbols grow.
; An unconfigured owner remains allocation-free. D0/CCR=status; others preserved.
grow	.block
	movem.l d1-d5/a1, -(sp)
	move.l State.Count(a0), d5
	beq.w good
	cmpi.l #MAX_SYMBOLS, d0
	bhi.w bad
	cmp.l State.Count(a0), d0
	blo.w bad
	move.l d0, d4
	move.l memory.Block.Used(a0), d3
	addq.l #3, d0
	lsr.l #2, d0
	move.l d0, d1
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	move.l d1, memory.Block.Used(a0)
	move.l d4, State.Count(a0)
	sub.l d3, d1
	beq.w seed
clear
	.MEMORY_WORK #1, #1
	clr.b (a1)+
	subq.l #1, d1
	bne.w clear
seed
	tst.l State.Epoch(a0)
	beq.w good
next
	cmp.l State.Count(a0), d5
	bhs.w good
	move.l d5, d1
	bsr.w locate
	bne.w done
	addq.l #1, d2
	bset d2, (a1)
	addq.l #1, d5
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a1
	tst.l d0
	rts
	.bend  ; grow

; A0=State,D1=ID. Mark a declaration owned by this source traversal.
; D0/CCR=status; others preserved. Membership never proves execution.
markLocal	.block
	movem.l d1-d2/a1, -(sp)
	bsr.w locate
	bne.w done
	bset d2, (a1)
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	rts
	.bend  ; markLocal

; A0=State,A1=Defined bytes,D2=caller's already-finalized availability role.
; Start a sweep: locals require execution or this existing absolute proof;
; incoming nonlocals are finalized (including binding proxies with no own cell).
; The evaluator reports availability independently after resolving bindings.
; D0/CCR=status; others preserved. No allocation or name lookup occurs.
begin	.block
	movem.l d1-d5/a1-a2, -(sp)
	clr.l State.SourceReady+memory.Block.Used(a0)
	move.l d2, d5
	movea.l a1, a2
	moveq #0, d4
next
	cmp.l State.Count(a0), d4
	bhs.w good
	move.l d4, d1
	bsr.w locate
	bne.w done
	.MEMORY_WORK #1, #1
	btst d2, (a1)
	beq.w finalized
	cmp.b 0(a2, d4.l), d5
	bne.w unavailable
finalized
	addq.l #1, d2
	bset d2, (a1)
	bra.w advance
unavailable
	addq.l #1, d2
	bclr d2, (a1)
advance
	addq.l #1, d4
	bra.w next
good
	move.l #1, State.Epoch(a0)
	moveq #0, d0
done
	movem.l (sp)+, d1-d5/a1-a2
	tst.l d0
	rts
	.bend  ; begin

; A0=State. Allocate and clear one readiness bit per source ID for this sweep.
; Nonlocals use the incoming value; locals publish readiness in source order.
; D0/CCR=status. Other registers preserved.
beginSource	.block
	movem.l d1/a0-a1, -(sp)
	move.l State.Count(a0), d0
	addq.l #7, d0
	lsr.l #3, d0
	beq.w good
	move.l d0, d1
	lea State.SourceReady(a0), a0
	jsr memory.reserve
	bne.w done
	move.l d1, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
clear
	clr.b (a1)+
	subq.l #1, d1
	bne.w clear
good
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; beginSource

; A0=State,D1=ID. Same result ABI as get, but independent of eager seeds.
getSource	.block
	tst.l State.SourceReady+memory.Block.Used(a0)
	beq.w get
	movem.l d1/a1, -(sp)
	bsr.w locate
	bne.w done
	btst d2, (a1)
	beq.w ready
	move.l (sp), d2
	bsr.w sourceBit
	btst d2, (a1)
	beq.w unready
ready
	moveq #1, d2
	bra.w done
unready
	moveq #0, d2
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; getSource

; A0=State,D1=ID,D2=boolean. D0/CCR=status, other registers preserved.
setSource	.block
	tst.l State.SourceReady+memory.Block.Used(a0)
	beq.w noSource
	movem.l d1-d3/a1, -(sp)
	move.l d2, d3
	bsr.w locate
	bne.w done
	move.l (sp), d2
	bsr.w sourceBit
	tst.l d3
	beq.w clear
	bset d2, (a1)
	bra.w done
clear
	bclr d2, (a1)
done
	movem.l (sp)+, d1-d3/a1
	tst.l d0
	rts
noSource
	moveq #0, d0
	rts
	.bend  ; setSource

; A0=State,D1=ID. D2=finalized boolean,D0/CCR=status; others preserved.
; A standalone evaluator without an assembly epoch observes stable values.
get	.block
	movem.l d1/d3/a1, -(sp)
	moveq #1, d3
	tst.l State.Epoch(a0)
	beq.w good
	bsr.w locate
	bne.w done
	addq.l #1, d2
	btst d2, (a1)
	sne d3
	andi.l #1, d3
good
	move.l d3, d2
	moveq #0, d0
done
	movem.l (sp)+, d1/d3/a1
	tst.l d0
	rts
	.bend  ; get

; A0=State,D1=ID,D2=boolean. D0/CCR=status; others preserved.
; Before begin, publication is a no-op (preparation is not source execution).
set	.block
	movem.l d1-d3/a1, -(sp)
	tst.l State.Epoch(a0)
	beq.w good
	move.l d2, d3
	bsr.w locate
	bne.w done
	addq.l #1, d2
	tst.l d3
	beq.w clear
	bset d2, (a1)
	bra.w good
clear
	bclr d2, (a1)
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a1
	tst.l d0
	rts
	.bend  ; set

; A0=State. Registers preserved; CCR reflects incoming D0 after release.
release	.block
	jsr memory.release
	clr.l memory.Block.Used(a0)
	move.l a0, -(sp)
	lea State.SourceReady(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp)+, a0
	clr.l State.Count(a0)
	clr.l State.Epoch(a0)
	tst.l d0
	rts
	.bend  ; release

	.priv
; A0=State,D2=validated ID. A1=source-ready byte,D2=bit; D1 scratch.
sourceBit	.block
	move.l d2, d1
	lsr.l #3, d1
	andi.l #7, d2
	movea.l State.SourceReady+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	rts
	.bend  ; sourceBit

; A0=State,D1=ID. A1=packed byte,D2=local bit. D0/CCR=status.
locate	.block
	cmp.l State.Count(a0), d1
	bhs.w bad
	move.l d1, d2
	andi.l #3, d2
	add.l d2, d2
	lsr.l #2, d1
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; locate
	.endsection
	.endmodule
