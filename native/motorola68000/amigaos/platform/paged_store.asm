; Dense byte pages with optional scratch backing, mutable leases and retirement.
; Resident chunks never move while pinned; directory rows
; can move on append, so callers retain numeric handles, never descriptor pointers.
; Retirement records module spans, while chunks remain the allocation/IO unit.
; Logical Used includes tombstones; resident capacity excludes fully retired rows.
; @opforge-owner: opforge.platform.paged_store
	.module opforge.platform.paged_store
	.cpu 68020
	.include "../debug/capture_telemetry.i"
	.include "../debug/hotspot_telemetry.i"
	.use opforge.platform.memory as memory
	.use opforge.platform.scratch_file as io
	.pub
State	.struct
Directory	.res memory.Block.Used+4
Retired	.res memory.Block.Used+4
Active	.long ?
Cached	.long ?
LogicalUsed	.long ?
Reserved	.long ?
Budget	.long ?
Configured	.long ?
Failure	.long ?
Victim	.long ?
Limit	.long ?  ; zero selects the signed-offset ceiling
Writer	.long ?  ; last dense row, including dedicated allocations
AdaptiveLimit	.long ?  ; zero selects eager backing
SpillEnd	.long ?  ; next physical offset when writes are deferred
FastHeadroom	.long ?  ; additional Fast RAM left for other owners
Io	.res io.CONTEXT_BYTES
.endstruct
Row	.struct
Base	.long ?
Storage	.res memory.Block.Used+4
Backed	.long ?  ; physical file offset plus one, or zero
Pins	.long ?
Live	.long ?
Dirty	.long ?
.endstruct
STATE_BYTES = State.Io+io.CONTEXT_BYTES
ROW_BYTES = Row.Dirty+4
Extent	.struct
Start	.long ?
End	.long ?
.endstruct
EXTENT_BYTES = Extent.End+4
ROW_SHIFT = 5
PAGE_BYTES = 32768
DEDICATED_THRESHOLD = 4096
RESIDENT_LIMIT = $7ffffff8
FAILURE_IO = 1
FAILURE_BUDGET = 2
FAILURE_ALLOCATION = 3
FAILURE_LEASE = 4
FAILURE_RANGE = 5
STORE_COUNT	.macro counter, value
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_CAPTURE_TELEMETRY
	move.w ccr, -(sp)
	move.l d0, -(sp)
	move.l .value, d0
	add.l d0, .counter
	move.l (sp)+, d0
	move.w (sp)+, ccr
.endif
.endif
.endif
.endmacro
STORE_PEAK	.macro
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_CAPTURE_TELEMETRY
	move.w ccr, -(sp)
	jsr observePeak
	move.w (sp)+, ccr
.endif
.endif
.endif
.endmacro
	.section code, kind=code
; A0=RAM State,A1=DOS base,A2=existing temporary directory,D0=payload budget.
; D0/CCR=status; others preserved. Budget includes every resident payload capacity.
; Directory metadata is separate. Existing RAM bytes survive a failed attachment;
; no new scratch path survives failure. Fully retired rows cannot attach.
; Configured operations latch the latest failure reason in State.Failure.
configure	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a0, a4
	andi.l #$fffffff8, d0
	beq.w budget
	move.l d0, d7
	tst.l State.Configured(a4)
	bne.w range
	bsr.w quiescent
	bne.w done
	lea State.Io(a4), a0
	jsr io.configure
	bne.w transport
	move.l #1, State.Configured(a4)
	move.l d7, State.Budget(a4)
	; A RAM owner may already contain a live prefix. Persist dense rows in
	; order before any eviction can expose an offset beyond scratch EOF.
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	move.l State.Directory+memory.Block.Used(a4), d6
persist
	tst.l d6
	beq.w trimBegin
	tst.l Row.Live(a2)
	beq.w rollback
	bsr.w flushRow
	bne.w rollback
	adda.w #ROW_BYTES, a2
	subi.l #ROW_BYTES, d6
	bra.w persist
trimBegin
	movea.l State.Directory+memory.Block.Pointer(a4), a2
trim
	move.l State.Reserved(a4), d0
	cmp.l State.Budget(a4), d0
	bls.w good
	move.l Row.Storage+memory.Block.Capacity(a2), d0
	beq.w next
	sub.l d0, State.Reserved(a4)
	move.l Row.Storage+memory.Block.Used(a2), d6
	lea Row.Storage(a2), a0
	.CAPTURE_RETAINED_RELEASE memory.Block.Capacity(a0)
	jsr memory.release
	move.l d6, Row.Storage+memory.Block.Used(a2)
	.STORE_COUNT Evictions, #1
	move.l a2, d0
	sub.l State.Directory+memory.Block.Pointer(a4), d0
	addq.l #1, d0
	cmp.l State.Writer(a4), d0
	bne.w next
	clr.l State.Active(a4)
	clr.l State.Writer(a4)
next
	adda.w #ROW_BYTES, a2
	bra.w trim
rollback
	lea State.Io(a4), a0
	jsr io.cleanup
	clr.l State.Configured(a4)
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	move.l State.Directory+memory.Block.Used(a4), d6
restore
	tst.l d6
	beq.w transport
	clr.l Row.Backed(a2)
	move.l #1, Row.Dirty(a2)
	adda.w #ROW_BYTES, a2
	subi.l #ROW_BYTES, d6
	bra.w restore
budget
	move.l #FAILURE_BUDGET, State.Failure(a4)
	bra.w failed
range
	move.l #FAILURE_RANGE, State.Failure(a4)
	bra.w failed
transport
	move.l #FAILURE_IO, State.Failure(a4)
failed
	moveq #1, d0
	bra.w done
good
	clr.l State.Failure(a4)
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; configure

; Same contract as configure, with D1=optional resident ceiling (eight-byte
; aligned, at most RESIDENT_LIMIT), D2=extra Fast RAM headroom. Defer writes
; until eviction when spare Fast RAM can hold an additional page. Each optional
; allocation rechecks headroom, including the extra bytes.
configureAdaptive	.block
	bsr.w configure
	bne.w done
	cmp.l State.Budget(a0), d1
	bls.w bounded
	jsr memory.optionalFastBytes
	sub.l d2, d0
	bcs.w bounded
	cmpi.l #PAGE_BYTES, d0
	blo.w bounded
	move.l d1, State.AdaptiveLimit(a0)
	move.l d2, State.FastHeadroom(a0)
	move.l State.LogicalUsed(a0), State.SpillEnd(a0)
bounded
	moveq #0, d0
done
	rts
	.bend  ; configureAdaptive

; A0=zero-initialized State,A1=record,D0=positive bytes. D0/CCR=status,
; D1=dense logical handle on success (zero on failure). Others preserved.
; Complete records are contiguous. Failed allocation preserves committed records;
; directory capacity may grow. memory telemetry observes all allocations/copies.
append	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a4
	clr.l State.Failure(a4)
	movea.l a1, a5
	move.l d0, d5
	beq.w bad
	cmpi.l #memory.LIMIT, d5
	bhi.w bad
	move.l State.LogicalUsed(a4), d6
	add.l d5, d6
	bcs.w bad
	tst.l d6
	bmi.w bad
	move.l State.Limit(a4), d0
	beq.w sizeReady
	cmp.l d0, d6
	bhi.w bad
sizeReady
	cmpi.l #DEDICATED_THRESHOLD, d5
	bhi.w newRow
	move.l State.Active(a4), d4
	beq.w newRow
	subq.l #1, d4
	movea.l State.Directory+memory.Block.Pointer(a4), a3
	adda.l d4, a3
	tst.l Row.Pins(a3)
	bne.w leased
	move.l Row.Storage+memory.Block.Capacity(a3), d0
	cmpi.l #PAGE_BYTES, d0
	bls.w capacityReady
	move.l #PAGE_BYTES, d0
capacityReady
	sub.l Row.Storage+memory.Block.Used(a3), d0
	cmp.l d5, d0
	bhs.w copyRecord
newRow
	bsr.w sealActive
	bne.w bad
	move.l State.Directory+memory.Block.Used(a4), d4
	move.l d4, d0
	addi.l #ROW_BYTES, d0
	lea State.Directory(a4), a0
	jsr memory.reserve
	bne.w allocationFailed
	movea.l State.Directory+memory.Block.Pointer(a4), a3
	adda.l d4, a3
	; An uncommitted row owns nothing, including after a failed allocation.
	clr.l Row.Storage+memory.Block.Pointer(a3)
	clr.l Row.Storage+memory.Block.Capacity(a3)
	clr.l Row.Storage+memory.Block.Used(a3)
	clr.l Row.Backed(a3)
	clr.l Row.Pins(a3)
	clr.l Row.Live(a3)
	clr.l Row.Dirty(a3)
	move.l #PAGE_BYTES, d0
	cmpi.l #DEDICATED_THRESHOLD, d5
	bls.w allocate
	move.l d5, d0
allocate
	tst.l State.Configured(a4)
	beq.w allocateReady
	cmp.l State.Budget(a4), d0
	bls.w boundedCapacity
	move.l State.Budget(a4), d0
boundedCapacity
	cmp.l d5, d0
	blo.w budgetFailed
allocateReady
	lea Row.Storage(a3), a0
	bsr.w provide
	bne.w bad
	move.l State.LogicalUsed(a4), Row.Base(a3)
	addi.l #ROW_BYTES, State.Directory+memory.Block.Used(a4)
	move.l d4, d0
	addq.l #1, d0
	move.l d0, State.Writer(a4)
	clr.l State.Active(a4)
	cmpi.l #DEDICATED_THRESHOLD, d5
	bhi.w copyRecord
	move.l d4, d0
	addq.l #1, d0
	move.l d0, State.Active(a4)
copyRecord
	.HOTSPOT_ENTER #HOTSPOT_CAPTURE_APPEND
	movea.l Row.Storage+memory.Block.Pointer(a3), a1
	adda.l Row.Storage+memory.Block.Used(a3), a1
	; Keep the record length in D5 for the live-byte and cursor updates.
	; Group longwords on full spans without reading past a short tail.
	move.l d5, d2
	lsr.l #5, d2
	beq.w remainder
groups
	.for 8
	move.l (a5)+, (a1)+
	.endfor
	subq.l #1, d2
	bne.w groups
remainder
	move.l d5, d2
	lsr.l #2, d2
	andi.l #7, d2
	beq.w tail
copyLong
	move.l (a5)+, (a1)+
	subq.l #1, d2
	bne.w copyLong
tail
	move.l d5, d2
	andi.l #3, d2
	beq.w copied
copyByte
	move.b (a5)+, (a1)+
	subq.l #1, d2
	bne.w copyByte
copied
	.HOTSPOT_LEAVE #HOTSPOT_CAPTURE_APPEND
	clr.l Row.Backed(a3)
	move.l #1, Row.Dirty(a3)
	add.l d5, Row.Live(a3)
	add.l d5, Row.Storage+memory.Block.Used(a3)
	move.l State.LogicalUsed(a4), d1
	move.l d6, State.LogicalUsed(a4)
	moveq #0, d0
	bra.w done
leased
	move.l #FAILURE_LEASE, State.Failure(a4)
	bra.w bad
budgetFailed
	move.l #FAILURE_BUDGET, State.Failure(a4)
	bra.w bad
allocationFailed
	move.l #FAILURE_ALLOCATION, State.Failure(a4)
bad
	tst.l State.Failure(a4)
	bne.w failed
	move.l #FAILURE_RANGE, State.Failure(a4)
failed
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; append

	.priv
CopyLocal	.struct
Count	.long ?
Destination	.long ?
	.endstruct
COPY_LOCAL_BYTES = CopyLocal.Destination+4

; A0=State,D1=global offset. D0/CCR=status,A1=Block,D1=local,
; D2=remaining live bytes,D3=numeric lease. Failure clears A1/D1-D3.
; Clobbers D4-D7/A2-A4, saved once by each public wrapper. A0 is preserved.
; Cached row lookup, residency and pin publication share this engine.
pin	.block
	movea.l a0, a4
	clr.l State.Failure(a4)
	cmp.l State.LogicalUsed(a4), d1
	bhs.w bad
	movea.l State.Directory+memory.Block.Pointer(a4), a3
	move.l State.Cached(a4), d4
	beq.w search
	subq.l #1, d4
	lea 0(a3, d4.l), a2
	move.l d1, d3
	sub.l Row.Base(a2), d3
	bcs.w search
	cmp.l Row.Storage+memory.Block.Used(a2), d3
	blo.w found
search
	moveq #0, d5
	move.l State.Directory+memory.Block.Used(a4), d6
	lsr.l #ROW_SHIFT, d6
searchLoop
	cmp.l d6, d5
	bhs.w bad
	move.l d5, d4
	add.l d6, d4
	lsr.l #1, d4
	move.l d4, d7
	lsl.l #ROW_SHIFT, d4
	lea 0(a3, d4.l), a2
	move.l d1, d3
	sub.l Row.Base(a2), d3
	bcs.w lower
	cmp.l Row.Storage+memory.Block.Used(a2), d3
	blo.w found
	move.l d7, d5
	addq.l #1, d5
	bra.w searchLoop
lower
	move.l d7, d6
	bra.w searchLoop
found
	move.l Row.Live(a2), d0
	beq.w bad
	cmp.l Row.Storage+memory.Block.Used(a2), d0
	bne.w sharedRow
	; File/module boundaries seal writers, so most rows have one live owner.
	; Only partially retired shared rows need the interval-directory lookup.
	move.l d0, d2
	sub.l d3, d2
	bra.w liveReady
sharedRow
	bsr.w liveSpan
	bne.w bad
liveReady
	move.l d2, d7
	tst.l Row.Storage+memory.Block.Pointer(a2)
	bne.w residentReady
	bsr.w resident
	bne.w bad
residentReady
	cmpi.l #-1, Row.Pins(a2)
	beq.w leased
	addq.l #1, Row.Pins(a2)
	move.l d4, d0
	addq.l #1, d0
	move.l d0, State.Cached(a4)
	lea Row.Storage(a2), a1
	move.l d3, d1
	move.l memory.Block.Used(a1), d2
	sub.l d1, d2
	cmp.l d7, d2
	bls.w spanReady
	move.l d7, d2
spanReady
	move.l d4, d3
	lsr.l #ROW_SHIFT, d3
	addq.l #1, d3
	moveq #0, d0
	rts
leased
	move.l #FAILURE_LEASE, State.Failure(a4)
bad
	suba.l a1, a1
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
	moveq #1, d0
	rts
	.bend  ; pin

	.pub
; A0=State,D1=offset. D0/CCR=status,A1=Block,D1=local,D2=remaining,
; D3=numeric lease. Other registers preserved. Resident hits perform no IO;
; pressure may flush/close an unpinned writer as the last reusable buffer.
; Block descriptors expire on directory growth; pinned payload allocations stay.
acquireBlock	.block
	movem.l d4-d7/a2-a4, -(sp)
	bsr.w pin
	movem.l (sp)+, d4-d7/a2-a4
	tst.l d0
	rts
	.bend  ; acquireBlock

; A0=State,D1=offset. D0/CCR=status,A1=bytes,D2=remaining,D3=lease.
; D1 and other registers preserved. Release the lease after any optional commit.
acquire	.block
	movem.l d1/d4-d7/a2-a4, -(sp)
	bsr.w pin
	bne.w done
	movea.l memory.Block.Pointer(a1), a1
	adda.l d1, a1
done
	movem.l (sp)+, d1/d4-d7/a2-a4
	tst.l d0
	rts
	.bend  ; acquire

; A0=State,D1=logical offset,A1=disjoint caller-owned destination,D0=positive
; bytes. D0/CCR=status; all other registers preserved. Copy one contiguous live
; extent; zero/short requests fail before writing. Destination capacity is caller-owned.
; One pin supplies existing residency/IO policy; every acquired lease is released.
; Pin failures retain their reason; explicit range and cleanup failures are observable.
; This 68020 module permits odd source/destination addresses for longword moves.
copy	.block
	movem.l d1-d7/a1-a4, -(sp)
	suba.w #COPY_LOCAL_BYTES, sp
	move.l d0, CopyLocal.Count(sp)
	move.l a1, CopyLocal.Destination(sp)
	tst.l d0
	beq.w range
	bsr.w pin
	bne.w done
	move.l CopyLocal.Count(sp), d4
	cmp.l d2, d4
	bhi.w short
	movea.l memory.Block.Pointer(a1), a2
	adda.l d1, a2
	movea.l CopyLocal.Destination(sp), a3
groups
	cmpi.l #32, d4
	blo.w longs
	.for 8
	move.l (a2)+, (a3)+
	.endfor
	subi.l #32, d4
	bra.w groups
longs
	cmpi.l #4, d4
	blo.w tail
longLoop
	move.l (a2)+, (a3)+
	subq.l #4, d4
	cmpi.l #4, d4
	bhs.w longLoop
tail
	tst.l d4
	beq.w copied
byteLoop
	move.b (a2)+, (a3)+
	subq.l #1, d4
	bne.w byteLoop
copied
	move.l d3, d1
	bsr.w releaseView
	bra.w done
short
	move.l #FAILURE_RANGE, State.Failure(a0)
	move.l d3, d1
	bsr.w releaseView
	; A failed release keeps its own reason; success retains FAILURE_RANGE.
	moveq #1, d0
	bra.w done
range
	move.l #FAILURE_RANGE, State.Failure(a0)
	moveq #1, d0
done
	adda.w #COPY_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a1-a4
	tst.l d0
	rts
	.bend  ; copy

; A0=State,D1=lease. Mark a pinned resident page dirty without writing it.
; D0/CCR=status; other registers preserved. Caller owns writes within Used only.
commitView	.block
	movem.l a1, -(sp)
	bsr.w leasedRow
	bne.w done
	move.l #1, Row.Dirty(a1)
	moveq #0, d0
done
	movem.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; commitView

; A0=State,D1=lease. Drop one pin without IO. D0/CCR=status; others preserved.
; Invalid/unbalanced lease leaves ownership unchanged and latches FAILURE_LEASE.
releaseView	.block
	movem.l a1, -(sp)
	bsr.w leasedRow
	bne.w done
	subq.l #1, Row.Pins(a1)
	moveq #0, d0
done
	movem.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; releaseView

; A0=State,D1=original logical offset. Drop a capture pin without IO.
; D0/CCR=status; other registers preserved.
releaseOffset	.block
	movem.l d1-d7/a1-a2, -(sp)
	cmp.l State.LogicalUsed(a0), d1
	bhs.w bad
	movea.l State.Directory+memory.Block.Pointer(a0), a1
	move.l State.Cached(a0), d4
	beq.w search
	subq.l #1, d4
	lea 0(a1, d4.l), a2
	move.l d1, d3
	sub.l Row.Base(a2), d3
	bcs.w search
	cmp.l Row.Storage+memory.Block.Used(a2), d3
	blo.w found
search
	moveq #0, d5
	move.l State.Directory+memory.Block.Used(a0), d6
	lsr.l #ROW_SHIFT, d6
searchLoop
	cmp.l d6, d5
	bhs.w bad
	move.l d5, d4
	add.l d6, d4
	lsr.l #1, d4
	move.l d4, d7
	lsl.l #ROW_SHIFT, d4
	lea 0(a1, d4.l), a2
	move.l d1, d3
	sub.l Row.Base(a2), d3
	bcs.w lower
	cmp.l Row.Storage+memory.Block.Used(a2), d3
	blo.w found
	move.l d7, d5
	addq.l #1, d5
	bra.w searchLoop
lower
	move.l d7, d6
	bra.w searchLoop
found
	tst.l Row.Pins(a2)
	beq.w bad
	subq.l #1, Row.Pins(a2)
	moveq #0, d0
	bra.w done
bad
	move.l #FAILURE_LEASE, State.Failure(a0)
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a1-a2
	tst.l d0
	rts
	.bend  ; releaseOffset

; A0=State. Close the writer boundary. Eagerly backed owners persist dirty pages.
; D0/CCR=status; other registers preserved. Reject pinned dirty pages.
; IO failure retains dirty ownership.
seal	.block
	movem.l d1/a2/a4, -(sp)
	movea.l a0, a4
	clr.l State.Failure(a4)
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	move.l State.Directory+memory.Block.Used(a4), d1
next
	tst.l d1
	beq.w good
	tst.l Row.Dirty(a2)
	beq.w advance
	tst.l Row.Pins(a2)
	bne.w leased
	tst.l State.AdaptiveLimit(a4)
	bne.w advance
	bsr.w flushRow
	bne.w done
advance
	adda.l #ROW_BYTES, a2
	subi.l #ROW_BYTES, d1
	bra.w next
leased
	move.l #FAILURE_LEASE, State.Failure(a4)
	moveq #1, d0
	bra.w done
good
	clr.l State.Active(a4)
	clr.l State.Writer(a4)
	moveq #0, d0
done
	movem.l (sp)+, d1/a2/a4
	tst.l d0
	rts
	.bend  ; seal

; A0=State,D1=start,D2=exclusive end of a nonempty committed logical span.
; D0/CCR=status; all other registers preserved. Reject overlapping retirement or
; any intersected pinned row before mutation. Extents are sorted module metadata;
; shared chunks remain until every byte retires. Logical handles never move.
retire	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a0, a4
	clr.l State.Failure(a4)
	move.l d1, d5
	move.l d2, d6
	cmp.l d6, d5
	bhs.w bad
	cmp.l State.LogicalUsed(a4), d6
	bhi.w bad
	movea.l State.Retired+memory.Block.Pointer(a4), a1
	move.l State.Retired+memory.Block.Used(a4), d7
	moveq #0, d4
extentLoop
	cmp.l d7, d4
	bhs.w validateRows
	cmp.l Extent.End(a1), d5
	bhs.w nextExtent
	cmp.l Extent.Start(a1), d6
	bhi.w bad
	bra.w validateRows
nextExtent
	addq.l #EXTENT_BYTES, d4
	addq.l #EXTENT_BYTES, a1
	bra.w extentLoop
validateRows
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	move.l State.Directory+memory.Block.Used(a4), d3
pinLoop
	tst.l d3
	beq.w reserveExtent
	bsr.w intersection
	beq.w nextPin
	tst.l Row.Pins(a2)
	bne.w leased
nextPin
	adda.l #ROW_BYTES, a2
	subi.l #ROW_BYTES, d3
	bra.w pinLoop
reserveExtent
	move.l d7, d0
	addq.l #EXTENT_BYTES, d0
	lea State.Retired(a4), a0
	jsr memory.reserve
	bne.w allocationFailed
	; Persist a retiring writer before discarding its last resident bytes.
	; An unrelated writer and its leases retain their existing boundary.
	move.l State.Writer(a4), d0
	beq.w writerReady
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	adda.l d0, a2
	subq.l #1, a2
	bsr.w intersection
	beq.w writerReady
	bsr.w sealActive
	bne.w failed
writerReady
	movea.l State.Retired+memory.Block.Pointer(a4), a1
	adda.l d7, a1
	move.l d7, d3
shift
	cmp.l d4, d3
	bls.w insert
	subq.l #EXTENT_BYTES, a1
	move.l Extent.Start(a1), d0
	move.l d0, Extent.Start+EXTENT_BYTES(a1)
	move.l Extent.End(a1), d0
	move.l d0, Extent.End+EXTENT_BYTES(a1)
	subq.l #EXTENT_BYTES, d3
	bra.w shift
insert
	move.l d5, Extent.Start(a1)
	move.l d6, Extent.End(a1)
	addq.l #EXTENT_BYTES, State.Retired+memory.Block.Used(a4)
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	move.l State.Directory+memory.Block.Used(a4), d3
retireLoop
	tst.l d3
	beq.w good
	bsr.w intersection
	beq.w nextRow
	sub.l d0, Row.Live(a2)
	bne.w nextRow
	move.l Row.Storage+memory.Block.Capacity(a2), d0
	sub.l d0, State.Reserved(a4)
	move.l Row.Storage+memory.Block.Used(a2), d7
	lea Row.Storage(a2), a0
	.CAPTURE_RETAINED_RELEASE memory.Block.Capacity(a0)
	jsr memory.release
	move.l d7, Row.Storage+memory.Block.Used(a2)
	clr.l Row.Backed(a2)
	clr.l Row.Dirty(a2)
nextRow
	adda.l #ROW_BYTES, a2
	subi.l #ROW_BYTES, d3
	bra.w retireLoop
good
	moveq #0, d0
	bra.w done
leased
	move.l #FAILURE_LEASE, State.Failure(a4)
	bra.w failed
allocationFailed
	move.l #FAILURE_ALLOCATION, State.Failure(a4)
	bra.w failed
bad
	move.l #FAILURE_RANGE, State.Failure(a4)
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; retire

; A0=State. Require every physical row lease closed before owner retirement.
; No storage changes on failure; lease violation is latched. D0/CCR=status,
; other registers preserved. Directory geometry is owned by this module.
quiescent	.block
	movem.l d1/a0-a1, -(sp)
	move.l State.Directory+memory.Block.Used(a0), d1
	movea.l State.Directory+memory.Block.Pointer(a0), a1
next
	tst.l d1
	beq.w good
	tst.l Row.Pins(a1)
	bne.w leased
	adda.l #ROW_BYTES, a1
	subi.l #ROW_BYTES, d1
	bra.w next
leased
	move.l #FAILURE_LEASE, State.Failure(a0)
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; quiescent

; A0=State. Free every owned chunk and directory, then zero State. Idempotent.
; Preserves all registers; CCR unspecified. No descriptor survives this call.
cleanup	.block
	movem.l d0-d2/a0-a2, -(sp)
	movea.l a0, a2
	movea.l State.Directory+memory.Block.Pointer(a2), a1
	move.l State.Directory+memory.Block.Used(a2), d2
next
	tst.l d2
	beq.w directory
	lea Row.Storage(a1), a0
	.CAPTURE_RETAINED_RELEASE memory.Block.Capacity(a0)
	jsr memory.release
	adda.l #ROW_BYTES, a1
	subi.l #ROW_BYTES, d2
	bra.w next
directory
	lea State.Retired(a2), a0
	jsr memory.release
	lea State.Io(a2), a0
	jsr io.cleanup
	lea State.Directory(a2), a0
	jsr memory.release
	move.w #STATE_BYTES/4-1, d2
clear
	clr.l (a2)+
	dbra d2, clear
	movem.l (sp)+, d0-d2/a0-a2
	rts
	.bend  ; cleanup
	.priv
; A2=Row,D5=start,D6=end. D0/CCR=intersection byte count; D1 clobbered.
intersection	.block
	move.l Row.Base(a2), d0
	move.l d0, d1
	add.l Row.Storage+memory.Block.Used(a2), d1
	cmp.l d5, d0
	bhs.w startReady
	move.l d5, d0
startReady
	cmp.l d6, d1
	bls.w endReady
	move.l d6, d1
endReady
	sub.l d0, d1
	bhi.w overlap
	moveq #0, d0
	rts
overlap
	move.l d1, d0
	rts
	.bend  ; intersection

; A4=State,D1=global offset. D0/CCR=status,D2=bytes until next retired
; interval (or logical end). Clobbers D5-D7/A1. Binary search sorted extents.
liveSpan	.block
	moveq #0, d5
	move.l State.Retired+memory.Block.Used(a4), d6
	lsr.l #3, d6
	move.l State.LogicalUsed(a4), d2
	sub.l d1, d2
	movea.l State.Retired+memory.Block.Pointer(a4), a1
loop
	cmp.l d6, d5
	bhs.w good
	move.l d5, d7
	add.l d6, d7
	lsr.l #1, d7
	move.l d7, d0
	lsl.l #3, d0
	cmp.l Extent.End(a1, d0.l), d1
	bhs.w higher
	cmp.l Extent.Start(a1, d0.l), d1
	bhs.w bad
	move.l Extent.Start(a1, d0.l), d2
	sub.l d1, d2
	move.l d7, d6
	bra.w loop
higher
	move.l d7, d5
	addq.l #1, d5
	bra.w loop
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; liveSpan

leasedRow	.block
	move.l d2, -(sp)
	move.l d1, d2
	beq.w bad
	subq.l #1, d2
	move.l State.Directory+memory.Block.Used(a0), d0
	lsr.l #ROW_SHIFT, d0
	cmp.l d0, d2
	bhs.w bad
	lsl.l #ROW_SHIFT, d2
	movea.l State.Directory+memory.Block.Pointer(a0), a1
	adda.l d2, a1
	tst.l Row.Pins(a1)
	beq.w bad
	tst.l Row.Storage+memory.Block.Pointer(a1)
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	move.l #FAILURE_LEASE, State.Failure(a0)
	moveq #1, d0
done
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; leasedRow

; A4=State. Close the last dense writer before a later row is created.
; D0/CCR=status; others preserved. A pinned writer cannot be closed or flushed.
sealActive	.block
	movem.l a2, -(sp)
	move.l State.Writer(a4), d0
	beq.w good
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	adda.l d0, a2
	subq.l #1, a2
	tst.l Row.Pins(a2)
	bne.w leased
	tst.l State.AdaptiveLimit(a4)
	bne.w close
	bsr.w flushRow
	bne.w done
close
	clr.l State.Writer(a4)
	clr.l State.Active(a4)
good
	moveq #0, d0
	bra.w done
leased
	move.l #FAILURE_LEASE, State.Failure(a4)
	moveq #1, d0
done
	movem.l (sp)+, a2
	tst.l d0
	rts
	.bend  ; sealActive

; A4=State,A2=row. Write dirty resident bytes before reuse or explicit seal.
; Deferred backing appends new extents so retired logical gaps need no writes.
; D0/CCR=status; other registers preserved. Never called for a pinned dirty row.
flushRow	.block
	movem.l d1-d2/a0-a1, -(sp)
	tst.l State.Configured(a4)
	beq.w good
	tst.l Row.Dirty(a2)
	beq.w good
	lea State.Io(a4), a0
	move.l Row.Base(a2), d1
	tst.l State.AdaptiveLimit(a4)
	beq.w write
	move.l Row.Backed(a2), d1
	subq.l #1, d1
	bcc.w write
	move.l State.SpillEnd(a4), d1
write
	movea.l Row.Storage+memory.Block.Pointer(a2), a1
	move.l Row.Storage+memory.Block.Used(a2), d2
	jsr io.write
	bne.w bad
	.STORE_COUNT DiskWrites, #1
	.STORE_COUNT DiskWriteBytes, d2
	clr.l Row.Dirty(a2)
	addq.l #1, d1
	move.l d1, Row.Backed(a2)
	tst.l State.AdaptiveLimit(a4)
	beq.w good
	subq.l #1, d1
	add.l d2, d1
	cmp.l State.SpillEnd(a4), d1
	bls.w good
	move.l d1, State.SpillEnd(a4)
good
	moveq #0, d0
	bra.w done
bad
	move.l #FAILURE_IO, State.Failure(a4)
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; flushRow

; A4=State,A0=empty Storage,D0=requested capacity. Used may retain an extent.
; D0/CCR=status; other registers preserved. Reuse an unpinned backed buffer
; under pressure; smaller victims may retire to make room for dedicated records.
provide	.block
	movem.l d1-d7/a0-a3, -(sp)
	movea.l a0, a3
	move.l d0, d7
	addq.l #7, d7
	bcs.w allocation
	andi.l #$fffffff8, d7
	tst.l State.Configured(a4)
	beq.w allocate
	cmp.l State.Budget(a4), d7
	bhi.w budget
	move.l State.Reserved(a4), d0
	add.l d7, d0
	bcs.w findVictim
	cmp.l State.Budget(a4), d0
	bls.w allocate
	cmp.l State.AdaptiveLimit(a4), d0
	bhi.w findVictim
	movea.l a3, a0
	move.l d7, d0
	move.l State.FastHeadroom(a4), d1
	.CAPTURE_GROW_BEGIN
	jsr memory.tryOptionalFast
	.CAPTURE_GROW_END
	beq.w charge
findVictim
	moveq #0, d5  ; unpinned writer is a last-resort victim only
	move.l State.Directory+memory.Block.Used(a4), d3
	move.l State.Victim(a4), d2
	cmp.l d3, d2
	blo.w room
	moveq #0, d2
room
	move.l State.Budget(a4), d0
	sub.l State.Reserved(a4), d0
	bcs.w inspectVictim
	cmp.l d7, d0
	bhs.w allocate
inspectVictim
	tst.l d3
	bne.w candidate
	tst.l d5
	beq.w budget
	move.l d5, d2
	subq.l #1, d2
	moveq #0, d5
	moveq #ROW_BYTES, d3
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	adda.l d2, a2
	bra.w evict
candidate
	movea.l State.Directory+memory.Block.Pointer(a4), a2
	adda.l d2, a2
	tst.l Row.Pins(a2)
	bne.w next
	tst.l Row.Storage+memory.Block.Pointer(a2)
	beq.w next
	move.l d2, d0
	addq.l #1, d0
	cmp.l State.Writer(a4), d0
	bne.w evict
	move.l d0, d5
	bra.w next
evict
	bsr.w flushRow
	bne.w failed
	move.l d2, d0
	addq.l #1, d0
	cmp.l State.Writer(a4), d0
	bne.w backed
	; Pressure may close an unpinned writer only after its full EOF extent
	; is durable. A direct resident read never reaches this path.
	clr.l State.Writer(a4)
	clr.l State.Active(a4)
backed
	move.l Row.Storage+memory.Block.Capacity(a2), d0
	cmp.l d7, d0
	blo.w discard
	move.l Row.Storage+memory.Block.Pointer(a2), memory.Block.Pointer(a3)
	move.l d0, memory.Block.Capacity(a3)
	clr.l Row.Storage+memory.Block.Pointer(a2)
	clr.l Row.Storage+memory.Block.Capacity(a2)
	.STORE_COUNT Evictions, #1
	addi.l #ROW_BYTES, d2
	move.l d2, State.Victim(a4)
	bra.w good
discard
	sub.l d0, State.Reserved(a4)
	move.l Row.Storage+memory.Block.Used(a2), d6
	lea Row.Storage(a2), a0
	.CAPTURE_RETAINED_RELEASE memory.Block.Capacity(a0)
	jsr memory.release
	move.l d6, Row.Storage+memory.Block.Used(a2)
	.STORE_COUNT Evictions, #1
next
	addi.l #ROW_BYTES, d2
	cmp.l State.Directory+memory.Block.Used(a4), d2
	blo.w cursor
	moveq #0, d2
cursor
	move.l d2, State.Victim(a4)
	subi.l #ROW_BYTES, d3
	bra.w room
allocate
	move.l memory.Block.Used(a3), d6
	clr.l memory.Block.Used(a3)
	movea.l a3, a0
	move.l d7, d0
	.CAPTURE_GROW_BEGIN
	jsr memory.reserveExact
	.CAPTURE_GROW_END
	move.l d6, memory.Block.Used(a3)
	tst.l d0
	bne.w allocation
charge
	move.l memory.Block.Capacity(a3), d0
	add.l d0, State.Reserved(a4)
	.STORE_PEAK
good
	moveq #0, d0
	bra.w done
budget
	move.l #FAILURE_BUDGET, State.Failure(a4)
	bra.w failed
allocation
	move.l #FAILURE_ALLOCATION, State.Failure(a4)
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; provide

; A4=State,A2=live nonresident row, checked by pin. Restore its stable extent.
; D0/CCR=status; other registers preserved. Failed IO drops only new storage.
resident	.block
	movem.l d1-d3/a0-a1, -(sp)
	tst.l Row.Backed(a2)
	beq.w allocation
	move.l Row.Storage+memory.Block.Used(a2), d3
	.STORE_COUNT Faults, #1
	move.l d3, d0
	lea Row.Storage(a2), a0
	bsr.w provide
	bne.w failed
	lea State.Io(a4), a0
	move.l Row.Backed(a2), d1
	subq.l #1, d1
	movea.l Row.Storage+memory.Block.Pointer(a2), a1
	move.l d3, d2
	jsr io.read
	beq.w readComplete
	move.l Row.Storage+memory.Block.Capacity(a2), d0
	sub.l d0, State.Reserved(a4)
	lea Row.Storage(a2), a0
	.CAPTURE_RETAINED_RELEASE memory.Block.Capacity(a0)
	jsr memory.release
	move.l d3, Row.Storage+memory.Block.Used(a2)
	move.l #FAILURE_IO, State.Failure(a4)
	bra.w failed
readComplete
	.STORE_COUNT DiskReads, #1
	.STORE_COUNT DiskReadBytes, d3
good
	moveq #0, d0
	bra.w done
allocation
	move.l #FAILURE_ALLOCATION, State.Failure(a4)
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; resident
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_CAPTURE_TELEMETRY
; A4=State; passive peak observation, preserves registers and caller's CCR via macro.
observePeak	.block
	move.l d0, -(sp)
	move.l State.Reserved(a4), d0
	cmp.l PeakPayload, d0
	bls.w done
	move.l d0, PeakPayload
done
	move.l (sp)+, d0
	rts
	.bend  ; observePeak
.endif
.endif
.endif
	.endsection
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_CAPTURE_TELEMETRY
	.pub
	.section bss, kind=bss
DiskReads	.res byte, 4
DiskReadBytes	.res byte, 4
DiskWrites	.res byte, 4
DiskWriteBytes	.res byte, 4
Faults	.res byte, 4
Evictions	.res byte, 4
PeakPayload	.res byte, 4
	.endsection
.endif
.endif
.endif
	.endmodule
