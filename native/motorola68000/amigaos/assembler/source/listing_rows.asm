; Optional exact source text and display rows over the prepared record stream.
; @opforge-owner: opforge.assembler.source.listing_rows
	.module opforge.assembler.source.listing_rows
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.platform.paged_store as pages
	.use opforge.vm.prvm.abi as abi
	.pub
PLAIN = 0
EMIT = 1
EQU = 2
RESERVE = 3
Row	.struct
TextOffset	.long ?
TextBytes	.long ?
Number	.long ?  ; zero for an invisible prepared interval
Start	.long ?
End	.long ?
DataOffset	.long ?
DataBytes	.long ?
Address	.long ?
Aux	.long ?
Status	.long ?
SectionAfter	.long ?  ; -1 unchanged, 0 outside, otherwise one-based source slot
Context	.long ?  ; positive authored, negative acquired, zero unattributed
WarningStart	.long ?
WarningEnd	.long ?
	.endstruct
ROW_BYTES = Row.WarningEnd+4
Context	.struct
CaptureOffset	.long ?
TextOffset	.long ?
TextBytes	.long ?
RecordKey	.long ?  ; retained body offset or generated boundary key
	.endstruct
CONTEXT_BYTES = Context.RecordKey+4
CONTEXT_SHIFT = 4
PHYSICAL_CONTEXT_KEY = -4
AUTHORED_SLICE_BIT = 29
Skip	.struct
Close	.word ?
Depth	.word ?
	.endstruct
SKIP_BYTES = Skip.Depth+2
Anchor	.struct
Operand	.long ?
Column	.long ?
	.endstruct
ANCHOR_SHIFT = 3
ANCHOR_BYTES = Anchor.Column+4
Warning	.struct
Column	.long ?
Text	.long ?  ; one-based offset in owned WarningText, zero for byte truncation
TextBytes	.long ?
	.endstruct
WARNING_BYTES = Warning.TextBytes+4
Slice	.struct
Parent	.long ?
Site	.long ?
Origin	.long ?
First	.long ?  ; zero-based offset in Acquired, in source lines
Count	.long ?
	.endstruct
SLICE_BYTES = Slice.Count+4

State	.struct
Text	.res pages.STATE_BYTES
Rows	.res memory.Block.Used+4
Count	.long ?
SourceCount	.long ?  ; listing footer counts input lines before iteration
DisplayRows	.res memory.Block.Used+4
NextRow	.long ?  ; byte offset in Rows after the last loop transition
Inactive	.res SKIP_BYTES
InactiveStart	.long ?
Context	.res memory.Block.Used+4
Anchors	.res memory.Block.Used+4
Warnings	.res memory.Block.Used+4
WarningText	.res memory.Block.Used+4
UnknownExpansion	.long ?
Slices	.res memory.Block.Used+4
Acquired	.res memory.Block.Used+4
	.endstruct
STATE_BYTES = State.Acquired+memory.Block.Used+4

.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=State,A1=borrowed source,D0=bytes,D1=physical line,D2=start,D3=end.
; Append one display row, including blanks and empty ranges. Record intervals
; are half-open and nonoverlapping in display order. A failed append publishes
; neither a row nor text. D0/CCR=status; other registers preserved.
append	.block
	tst.l d1
	beq.w bad
	move.l d4, -(sp)
	moveq #0, d4
	bsr.w appendRange
	move.l (sp)+, d4
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; append

; A0=State,D2=start,D3=end. Own private prepared bytes for observations
; without storing source text, counting input, or printing a row.
; D0/CCR=status; other registers preserved.
appendInvisible	.block
	cmp.l d2, d3
	bls.w bad
	movem.l d1/d4, -(sp)
	moveq #0, d0
	moveq #0, d1
	moveq #0, d4
	bsr.w appendRange
	movem.l (sp)+, d1/d4
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; appendInvisible

; As append, with D4=nonzero signed context handle. Text already belongs to
; State.Text. D0 and A1 inputs are ignored, and all registers except D0 survive.
appendWithContext	.block
	tst.l d1
	beq.w bad
	tst.l d4
	beq.w bad
	bra.w appendRange
bad
	moveq #1, d0
	rts
	.bend  ; appendWithContext

; A0=State,A1=borrowed raw text,D0=bytes,D1=capture offset.
; Publish the raw line once in authored expanded order.
; D0/CCR=status; D4=one-based index on success. Others preserved.
appendContext	.block
	move.l a2, -(sp)
	lea State.Context(a0), a2
	bsr.w appendContextTo
	movea.l (sp)+, a2
	rts
	.bend  ; appendContext

; A0=State,D1=parent slice (zero authored),D2=stable site,D3=path origin.
; D0/CCR=status,D1=slice handle,D2=1 for a new slice, zero for a revisit.
; Other registers preserved.
openSlice	.block
	movem.l d3-d7/a0-a2, -(sp)
	movea.l a0, a2
	lea State.Slices(a0), a0
	move.l memory.Block.Used(a0), d4
	movea.l memory.Block.Pointer(a0), a1
	moveq #0, d5
next
	cmp.l d4, d5
	beq.w reserve
	cmp.l Slice.Parent(a1, d5.l), d1
	bne.w advance
	cmp.l Slice.Site(a1, d5.l), d2
	bne.w advance
	cmp.l Slice.Origin(a1, d5.l), d3
	beq.w found
advance
	addi.l #SLICE_BYTES, d5
	bra.w next
reserve
	move.l d4, d0
	addi.l #SLICE_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	move.l d1, Slice.Parent(a1, d4.l)
	move.l d2, Slice.Site(a1, d4.l)
	move.l d3, Slice.Origin(a1, d4.l)
	move.l State.Acquired+memory.Block.Used(a2), d0
	lsr.l #CONTEXT_SHIFT, d0
	move.l d0, Slice.First(a1, d4.l)
	clr.l Slice.Count(a1, d4.l)
	addi.l #SLICE_BYTES, memory.Block.Used(a0)
	moveq #1, d2
	bra.w handle
found
	moveq #0, d2
handle
	move.l d5, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a2
	tst.l d0
	rts
	.bend  ; openSlice

; A0=State,A1=raw selected child spelling,D0=bytes,D1=new slice handle.
; D0/CCR=status; other registers kept. Read order is slice order.
appendAcquired	.block
	movem.l d1/d4/a2-a3, -(sp)
	movea.l State.Slices+memory.Block.Pointer(a0), a3
	adda.l d1, a3
	subq.l #1, a3
	lea State.Acquired(a0), a2
	bsr.w appendContextTo
	bne.w done
	addq.l #1, Slice.Count(a3)
done
	movem.l (sp)+, d1/d4/a2-a3
	tst.l d0
	rts
	.bend  ; appendAcquired

; A0=State,D1=slice handle,D4=one-based local line. Return D4 as a signed
; context handle or zero if absent; all other registers kept.
sliceContext	.block
	move.l a1, -(sp)
	movea.l State.Slices+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	subq.l #1, a1
	cmp.l Slice.Count(a1), d4
	bhi.w absent
	add.l Slice.First(a1), d4
	neg.l d4
	bra.w done
absent
	moveq #0, d4
done
	movea.l (sp)+, a1
	rts
	.bend  ; sliceContext

; A0=State,A1=borrowed spelling,D0=bytes,D1=slice,D2=body key.
; Append one generated row to the most recent slice. D0/status; registers kept.
appendGenerated	.block
	move.l a2, -(sp)
	bsr.w appendAcquired
	bne.w done
	movea.l State.Acquired+memory.Block.Pointer(a0), a2
	adda.l State.Acquired+memory.Block.Used(a0), a2
	move.l d2, Context.RecordKey-CONTEXT_BYTES(a2)
done
	movea.l (sp)+, a2
	rts
	.bend  ; appendGenerated

; A0=State,D1=slice handle,D2=body key. D4=negative context handle,
; D3=one-based local ordinal, both zero if absent. Other registers kept.
generatedContext	.block
	movem.l d0/d2/d5/a1-a2, -(sp)
	moveq #0, d3
	moveq #0, d4
	tst.l d1
	beq.w done
	movea.l State.Slices+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	subq.l #1, a1
	move.l Slice.Count(a1), d5
	beq.w done
	move.l Slice.First(a1), d0
	mulu.l #CONTEXT_BYTES, d0
	movea.l State.Acquired+memory.Block.Pointer(a0), a2
	adda.l d0, a2
next
	addq.l #1, d3
	cmp.l Context.RecordKey(a2), d2
	beq.w found
	adda.w #CONTEXT_BYTES, a2
	subq.l #1, d5
	bne.w next
	moveq #0, d3
	bra.w done
found
	move.l d3, d4
	add.l Slice.First(a1), d4
	neg.l d4
done
	movem.l (sp)+, d0/d2/d5/a1-a2
	rts
	.bend  ; generatedContext

; A0=State,D1=existing handle or zero. D0/CCR=1 for an authored
; occurrence, 0 otherwise. Other registers kept.
authoredOccurrence	.block
	move.l a1, -(sp)
	moveq #0, d0
	tst.l d1
	beq.w done
	movea.l State.Slices+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	; Test the high byte of the big-endian identity.
	btst #AUTHORED_SLICE_BIT-24, Slice.Origin-1(a1)
	beq.w done
	moveq #1, d0
done
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; authoredOccurrence

; A0=State,D1=parent slice,D2=body key. Normalize D2 to the acquired
; ordinal, or keep the authored body's stable key. D0/CCR=status.
; Other registers kept; authored key zero is valid.
generatedSite	.block
	movem.l d3-d4, -(sp)
	bsr.w authoredOccurrence
	bne.w good
	bsr.w generatedContext
	tst.l d3
	beq.w bad
	move.l d3, d2
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d4
	tst.l d0
	rts
	.bend  ; generatedSite

; A0=State,A1=raw spelling,D0=bytes,D1=authored occurrence,D2=body key,
; D3=possible materialized revisit. D0/status,D4=positive context index.
; Authored context has no impact on runtime source offsets or input counts.
appendAuthoredGenerated	.block
	movem.l d5-d6/a2, -(sp)
	move.l State.Context+memory.Block.Used(a0), d5
	tst.l d3
	beq.w publish
	movea.l State.Context+memory.Block.Pointer(a0), a2
	adda.l d5, a2
find
	tst.l d5
	beq.w publish
	suba.w #CONTEXT_BYTES, a2
	cmp.l Context.RecordKey(a2), d2
	bne.w previous
	cmp.l Context.CaptureOffset(a2), d1
	beq.w found
previous
	subi.l #CONTEXT_BYTES, d5
	bra.w find
found
	move.l d5, d4
	lsr.l #CONTEXT_SHIFT, d4
	moveq #0, d0
	bra.w done
publish
	bsr.w appendContext
	bne.w done
	movea.l State.Context+memory.Block.Pointer(a0), a2
	adda.l State.Context+memory.Block.Used(a0), a2
	move.l d2, Context.RecordKey-CONTEXT_BYTES(a2)
done
	movem.l (sp)+, d5-d6/a2
	tst.l d0
	rts
	.bend  ; appendAuthoredGenerated

; A0=State,D1=slice handle. D0=retained line count. Other registers kept.
sliceCount	.block
	move.l a1, -(sp)
	movea.l State.Slices+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	move.l Slice.Count-1(a1), d0
	movea.l (sp)+, a1
	rts
	.bend  ; sliceCount

; A0=State,A1=raw candidate,D0=bytes,D1=signed context,D2=retained body key.
; Compare one ordered origin key and its exact emitted text under a pager lease.
; D0/CCR=0 equal, nonzero on mismatch or unavailable spelling. Others kept.
matchGenerated	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l d0, d7
	movea.l a1, a4
	bsr.w contextEntry
	bne.w done
	cmp.l Context.RecordKey(a1), d2
	bne.w different
	cmp.l Context.TextBytes(a1), d7
	bne.w different
	tst.l d7
	beq.w done
	move.l Context.TextOffset(a1), d1
	lea State.Text(a0), a0
	jsr pages.acquire
	bne.w done
	moveq #1, d6
	cmp.l d2, d7
	bhi.w release
compare
	cmpm.b (a4)+, (a1)+
	bne.w release
	subq.l #1, d7
	bne.w compare
	moveq #0, d6
release
	move.l d3, d1
	jsr pages.releaseView
	bne.w done
	move.l d6, d0
	bra.w done
different
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; matchGenerated

; A0=State,D1=negative context handle. D0/CCR=status,D1=synthetic line,
; D2=slice length,D3=zero-based slice start in Acquired. Others kept.
acquiredWindow	.block
	move.l a1, -(sp)
	bsr.w contextEntry
	bne.w done
	move.l Context.CaptureOffset(a1), d3
	movea.l State.Slices+memory.Block.Pointer(a0), a1
	adda.l d3, a1
	subq.l #1, a1
	move.l Slice.Count(a1), d2
	move.l Slice.First(a1), d3
	neg.l d1
	add.l State.SourceCount(a0), d1
	bcc.w done
	moveq #1, d0
done
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; acquiredWindow

	.priv
; A2=chosen context block; all other inputs/outputs as appendContext.
appendContextTo	.block
	movem.l d1/d5-d7/a0-a3, -(sp)
	movea.l a0, a3
	move.l d0, d7
	move.l d1, d6
	movea.l a2, a0
	move.l memory.Block.Used(a0), d5
	move.l d5, d0
	addi.l #CONTEXT_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	moveq #0, d1
	move.l d7, d0
	beq.w publish
	cmpa.w #0, a1
	beq.w bad
	lea State.Text(a3), a0
	jsr pages.append
	bne.w done
publish
	movea.l memory.Block.Pointer(a2), a0
	adda.l d5, a0
	move.l d6, Context.CaptureOffset(a0)
	move.l d1, Context.TextOffset(a0)
	move.l d7, Context.TextBytes(a0)
	move.l #PHYSICAL_CONTEXT_KEY, Context.RecordKey(a0)
	addi.l #CONTEXT_BYTES, memory.Block.Used(a2)
	move.l d5, d4
	lsr.l #CONTEXT_SHIFT, d4
	addq.l #1, d4
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/d5-d7/a0-a3
	tst.l d0
	rts
	.bend  ; appendContextTo

	.pub
; A0=State,D1=signed context handle. D0/CCR=0 with D3/D4
; the byte offset/length in State.Text, or 1 absent. Other registers kept.
contextLine	.block
	move.l a1, -(sp)
	bsr.w contextEntry
	bne.w done
	move.l Context.TextOffset(a1), d3
	move.l Context.TextBytes(a1), d4
done
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; contextLine

; A0=State,D1=one-based expanded source index. D0/CCR=status, A1=borrow
; until growth or release on success. Other registers preserved.
contextEntry	.block
	move.l a2, -(sp)
	lea State.Context(a0), a2
	move.l d1, d0
	bpl.w index
	neg.l d0
	lea State.Acquired(a0), a2
index
	subq.l #1, d0
	bcs.w bad
	cmpi.l #memory.LIMIT/CONTEXT_BYTES, d0
	bhs.w bad
	mulu.l #CONTEXT_BYTES, d0
	cmp.l memory.Block.Used(a2), d0
	bhs.w bad
	movea.l memory.Block.Pointer(a2), a1
	adda.l d0, a1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movea.l (sp)+, a2
	rts
	.bend  ; contextEntry

	.priv
appendRange	.block
	movem.l d1-d7/a0-a3, -(sp)
	movea.l a0, a3
	move.l d0, d7
	move.l d1, d6
	cmp.l d2, d3
	blo.w bad
	lea State.Rows(a3), a0
	move.l memory.Block.Used(a0), d5
	beq.w reserve
	movea.l memory.Block.Pointer(a0), a2
	adda.l d5, a2
	cmp.l Row.End-ROW_BYTES(a2), d2
	blo.w bad
reserve
	move.l d5, d0
	addi.l #ROW_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	moveq #0, d1
	tst.l d4
	bne.w storedText
	move.l d7, d0
	beq.w row
	cmpa.w #0, a1
	beq.w bad
	lea State.Text(a3), a0
	jsr pages.append
	bne.w bad
	bra.w row
storedText
	movea.l a3, a0
	move.l d4, d1
	bsr.w contextEntry
	bne.w bad
	move.l Context.TextOffset(a1), d1
	move.l Context.TextBytes(a1), d7
row
	movea.l State.Rows+memory.Block.Pointer(a3), a2
	adda.l d5, a2
	move.l d1, Row.TextOffset(a2)
	move.l d7, Row.TextBytes(a2)
	move.l d6, Row.Number(a2)
	move.l d4, Row.Context(a2)
	move.l d2, Row.Start(a2)
	move.l d3, Row.End(a2)
	bsr.w resetObservations
	addi.l #ROW_BYTES, State.Rows+memory.Block.Used(a3)
	addq.l #1, State.Count(a3)
	tst.l d6
	beq.w good
	addq.l #1, State.SourceCount(a3)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; appendRange

	.pub
; A0=State,D1=prepared record offset. D0/CCR=0 found with A1=writable Row,
; or 1 absent with A1=0. All other registers preserved. A row pointer is
; valid until append/release. Empty display rows own no record offset.
find	.block
	movem.l d2-d4/a2, -(sp)
	movea.l State.Rows+memory.Block.Pointer(a0), a2
	moveq #0, d2
	move.l State.Count(a0), d3
upperBound
	cmp.l d2, d3
	beq.w previous
	move.l d3, d4
	sub.l d2, d4
	lsr.l #1, d4
	add.l d2, d4
	move.l d4, d0
	mulu.l #ROW_BYTES, d0
	cmp.l Row.Start(a2, d0.l), d1
	blo.w lower
	move.l d4, d2
	addq.l #1, d2
	bra.w upperBound
lower
	move.l d4, d3
	bra.w upperBound
previous
	tst.l d2
	beq.w absent
	subq.l #1, d2
	mulu.l #ROW_BYTES, d2
	lea 0(a2, d2.l), a1
	cmp.l Row.End(a1), d1
	bhs.w absent
	moveq #0, d0
	bra.w done
absent
	suba.l a1, a1
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a2
	tst.l d0
	rts
	.bend  ; find

; A0=State,D0=record offset,D1=address,D2=payload offset,D3=bytes.
; Consecutive prepared records from one source line can share its display row.
observeBytes	.block
	movem.l d1/d4/a1, -(sp)
	move.l d0, d1
	bsr.w find
	bne.w done
	move.l (sp), d1
	move.l Row.DataBytes(a1), d4
	beq.w first
	move.l Row.DataOffset(a1), d0
	add.l d4, d0
	cmp.l d2, d0
	bne.w bad
	move.l Row.Address(a1), d0
	add.l d4, d0
	cmp.l d1, d0
	bne.w bad
	bra.w extend
first
	tst.l Row.Status(a1)
	bne.w bad
	move.l #EMIT, Row.Status(a1)
	move.l d2, Row.DataOffset(a1)
	move.l d1, Row.Address(a1)
extend
	add.l d3, Row.DataBytes(a1)
	bcs.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/d4/a1
	tst.l d0
	rts
	.bend  ; observeBytes

	.pub
; A0=State,D0=prepared operand's absolute byte offset,D1=source column.
; Strictly increasing offsets permit exact lookup during final traversal.
; D0/CCR=status, all other registers preserved.
appendAnchor	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l d0, d3
	lea State.Anchors(a0), a0
	move.l memory.Block.Used(a0), d2
	beq.w reserve
	movea.l memory.Block.Pointer(a0), a1
	cmp.l Anchor.Operand-ANCHOR_BYTES(a1, d2.l), d3
	bls.w bad
reserve
	move.l d2, d0
	addq.l #ANCHOR_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	move.l d3, Anchor.Operand(a1, d2.l)
	move.l d1, Anchor.Column(a1, d2.l)
	addq.l #ANCHOR_BYTES, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; appendAnchor

; A0=State,D0=prepared record offset,D1=absolute operand byte offset.
; A1=optional borrowed literal,D2=literal bytes. Own text in execution order.
; Loop flush copies the event
; extent with the other observations and resets the next visit.
observeWarning	.block
	movem.l d1-d6/a0-a3, -(sp)
	move.l a1, d5
	move.l d2, d6
	movea.l a0, a3
	move.l d0, d4
	bsr.w anchorColumn
	move.l d0, d3
	move.l d4, d1
	bsr.w find
	bne.w done
	tst.l Row.Number(a1)
	beq.w bad
	tst.l d5
	beq.w event
	lea State.WarningText(a3), a0
	move.l memory.Block.Used(a0), d4
	move.l d4, d0
	add.l d6, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l d5, a2
	movea.l memory.Block.Pointer(a0), a0
	adda.l d4, a0
	move.l d6, d0
copyText
	tst.l d0
	beq.w textReady
	move.b (a2)+, (a0)+
	subq.l #1, d0
	bra.w copyText
textReady
	add.l d6, State.WarningText+memory.Block.Used(a3)
	move.l d4, d5
	addq.l #1, d5
event
	lea State.Warnings(a3), a0
	move.l memory.Block.Used(a0), d2
	move.l Row.WarningEnd(a1), d1
	beq.w reserve
	cmp.l d2, d1
	bne.w bad
reserve
	move.l d2, d0
	addi.l #WARNING_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a2
	move.l d3, Warning.Column(a2, d2.l)
	move.l d5, Warning.Text(a2, d2.l)
	move.l d6, Warning.TextBytes(a2, d2.l)
	tst.l Row.WarningEnd(a1)
	bne.w finish
	move.l d2, Row.WarningStart(a1)
finish
	addi.l #WARNING_BYTES, d2
	move.l d2, memory.Block.Used(a0)
	move.l d2, Row.WarningEnd(a1)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d6/a0-a3
	tst.l d0
	rts
	.bend  ; observeWarning

; A0=State,D1=absolute prepared operand byte offset. D0=column, or zero
; if the row has no precise anchor. Preserve D1 and the borrowed state.
	.priv
anchorColumn	.block
	movem.l d2-d4/a2, -(sp)
	moveq #0, d2
	move.l State.Anchors+memory.Block.Used(a0), d3
	lsr.l #ANCHOR_SHIFT, d3
	movea.l State.Anchors+memory.Block.Pointer(a0), a2
next
	cmp.l d2, d3
	beq.w absent
	move.l d3, d4
	sub.l d2, d4
	lsr.l #1, d4
	add.l d2, d4
	move.l d4, d0
	lsl.l #ANCHOR_SHIFT, d0
	cmp.l Anchor.Operand(a2, d0.l), d1
	beq.w found
	blo.w lower
	move.l d4, d2
	addq.l #1, d2
	bra.w next
lower
	move.l d4, d3
	bra.w next
found
	move.l Anchor.Column(a2, d0.l), d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d2-d4/a2
	rts
	.bend  ; anchorColumn

	.pub
; A0=State,D0=record offset,D1=status,D2=value/count,D3=address.
observeNumeric	.block
	movem.l d1/a1, -(sp)
	move.l d0, d1
	bsr.w find
	bne.w done
	move.l (sp), Row.Status(a1)
	move.l d2, Row.Aux(a1)
	move.l d3, Row.Address(a1)
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; observeNumeric

; A0=State,D0=record offset,D1=one-based source slot or zero for outside.
; Final traversal observes only successful section transitions.
observeSection	.block
	movem.l d1/a1, -(sp)
	move.l d0, d1
	bsr.w find
	bne.w done
	move.l (sp), Row.SectionAfter(a1)
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; observeSection

; A0=State,D0=consumed loop control offset,D1=next executed record offset.
; Publish the rows visited before the control. The predecessor of the next
; record owns the boundary after which display resumes, even on a back edge.
; D0/CCR=status; other registers preserved.
loopTransition	.block
	movem.l d1-d2/a1, -(sp)
	tst.l d1
	beq.w bad
	subq.l #1, d1
	move.l d0, d2
	bsr.w find
	bne.w done
	move.l a1, d0
	sub.l State.Rows+memory.Block.Pointer(a0), d0
	addi.l #ROW_BYTES, d0
	move.l d2, d1
	move.l d0, d2
	bsr.w find
	bne.w done
	move.l a1, d0
	sub.l State.Rows+memory.Block.Pointer(a0), d0
	bsr.w flush
	bne.w done
	move.l d2, State.NextRow(a0)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	rts
	.bend  ; loopTransition

; A0=Skip,D0=package loop role from an inactive line. D0=1 if this line
; belongs to a skipped loop range, 0 otherwise. Only the opener's family nests.
skipLoop	.block
	tst.w Skip.Depth(a0)
	beq.w role
	cmp.w Skip.Close(a0), d0
	bne.w role
	subq.w #1, Skip.Depth(a0)
	bra.w hidden
role
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w hidden
	cmpi.l #abi.PRVM_LOOP_ENDWHILE, d0
	beq.w hidden
	cmpi.l #abi.PRVM_LOOP_MATCHED, d0
	beq.w forHead
	cmpi.l #abi.PRVM_LOOP_BFOR, d0
	beq.w forHead
	cmpi.l #abi.PRVM_LOOP_WHILE, d0
	beq.w whileHead
	cmpi.l #abi.PRVM_LOOP_BWHILE, d0
	bne.w plain
whileHead
	moveq #abi.PRVM_LOOP_ENDWHILE, d0
	bra.w open
forHead
	moveq #abi.PRVM_LOOP_ENDFOR, d0
open
	tst.w Skip.Depth(a0)
	beq.w start
	cmp.w Skip.Close(a0), d0
	bne.w hidden
start
	move.w d0, Skip.Close(a0)
	addq.w #1, Skip.Depth(a0)
hidden
	moveq #1, d0
	rts
plain
	tst.w Skip.Depth(a0)
	bne.w hidden
	moveq #0, d0
	rts
	.bend  ; skipLoop

; A0=listing,D0=loop role,D1=record offset,D2=next raw offset. Final layout
; still traverses each inactive record. Flush display only at the range end.
; D0/CCR=status; all other registers preserved.
inactiveLoop	.block
	movem.l d1/a0, -(sp)
	move.w State.Inactive+Skip.Depth(a0), -(sp)
	lea State.Inactive(a0), a0
	bsr.w skipLoop
	movea.l 6(sp), a0
	beq.w done
	tst.w (sp)
	bne.w pending
	move.l d1, State.InactiveStart(a0)
pending
	tst.w State.Inactive+Skip.Depth(a0)
	bne.w good
	move.l State.InactiveStart(a0), d0
	move.l d2, d1
	bsr.w loopTransition
	bra.w done
good
	moveq #0, d0
done
	addq.l #2, sp
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; inactiveLoop

; A0=State after final traversal. Publish display order for the existing
; artifact consumer. Display rows borrow the existing source text offsets.
; D0/CCR=status; other registers preserved. Safe for a listing without loops.
finish	.block
	tst.l State.NextRow(a0)
	beq.w good
	move.l State.Rows+memory.Block.Used(a0), d0
	bsr.w flush
	bne.w done
	movem.l a0-a1, -(sp)
	lea State.Rows(a0), a1
	movea.l a1, a0
	jsr memory.release
	movea.l (sp), a0
	move.l State.DisplayRows+memory.Block.Pointer(a0), (a1)+
	move.l State.DisplayRows+memory.Block.Capacity(a0), (a1)+
	move.l State.DisplayRows+memory.Block.Used(a0), (a1)
	move.l (a1), d0
	divu.w #ROW_BYTES, d0  ; memory.LIMIT bounds the quotient to a word
	move.l d0, State.Count(a0)
	clr.l State.DisplayRows+memory.Block.Pointer(a0)
	clr.l State.DisplayRows+memory.Block.Capacity(a0)
	clr.l State.DisplayRows+memory.Block.Used(a0)
	clr.l State.NextRow(a0)
	movem.l (sp)+, a0-a1
good
	moveq #0, d0
done
	rts
	.bend  ; finish

; A0=State with no active text leases. Release all rows and text, including
; any backing files. Repeated release is safe. Registers preserved.
release	.block
	move.l a0, -(sp)
	lea State.Text(a0), a0
	jsr pages.cleanup
	movea.l (sp), a0
	clr.l State.Count(a0)
	clr.l State.UnknownExpansion(a0)
	clr.l State.SourceCount(a0)
	clr.w State.Inactive+Skip.Depth(a0)
	lea State.Rows(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	clr.l State.NextRow(a0)
	lea State.DisplayRows(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Context(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Anchors(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Warnings(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.WarningText(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Acquired(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Slices(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp)+, a0
	rts
	.bend  ; release
	.priv

; A0=State,D0=exclusive end byte offset in Rows. Copy complete visited rows
; with their observations and clear the source observations for any revisit.
; Validate and reserve before publishing. Other registers preserved.
flush	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l a0, a3
	cmp.l State.Rows+memory.Block.Used(a3), d0
	bhi.w bad
	move.l State.NextRow(a3), d2
	sub.l d2, d0
	bcs.w bad
	beq.w good
	move.l d0, d3
	lea State.DisplayRows(a3), a0
	move.l memory.Block.Used(a0), d1
	add.l d1, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	movea.l State.Rows+memory.Block.Pointer(a3), a2
	adda.l d2, a2
next
	movea.l a2, a3
	moveq #ROW_BYTES/4-1, d0
copy
	move.l (a3)+, (a1)+
	dbra d0, copy
	bsr.w resetObservations
	movea.l a3, a2
	subi.l #ROW_BYTES, d3
	bne.w next
	move.l a1, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; flush

; A2=source row. Clear only final-pass observations.
resetObservations	.block
	clr.l Row.WarningStart(a2)
	clr.l Row.WarningEnd(a2)
	clr.l Row.DataOffset(a2)
	clr.l Row.DataBytes(a2)
	clr.l Row.Address(a2)
	clr.l Row.Aux(a2)
	clr.l Row.Status(a2)
	move.l #-1, Row.SectionAfter(a2)
	rts
	.bend  ; resetObservations
	.endsection
	.endmodule
