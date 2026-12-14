; Counted, iterable and conditional runtime repetition over packed, compiled records.
; The source text and package dictionary are absent during both assembly passes.
; @opforge-owner: opforge.assembler.language.repetition
	.module opforge.assembler.language.repetition
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.assembler.layout.hunk_references as references
	.use opforge.platform.memory as memory
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.values.values as values
	.use opforge.assembler.source.records as source
	.use opforge.assembler.symbols.materialized_scope as materialized
	.use opforge.debug.repetition_trace as trace
	.use opforge.assembler.values.guards as guards
	.use opforge.assembler.language.repeat_records as snapshots
	.use opforge.assembler.values.records as records
	.use opforge.assembler.language.repeat_inventory as inventory
	.use opforge.assembler.language.decl_activity as activity
	.use opforge.assembler.language.declaration as declaration
	.use opforge.assembler.language.repeat_frames as frames
	.use opforge.vm.prvm.packed_loop as parser
	.use opforge.vm.prvm.abi as abi
	.include "../../debug/memory_telemetry.i"
	.pub
LIMIT = 16
MAX_ITERATIONS = 65536
SNAPSHOT_ABSOLUTE = 4
RESULT_MATERIALIZED = 3
Slot	.struct
Body	.long ?  ; offset from current SourceBase
Remaining	.long ?
Iterable	.long ?  ; zero for counted loops, otherwise immutable descriptor kind
Descriptor	.long ?
Index	.long ?
Variable	.long ?
OldLow	.long ?
OldHigh	.long ?
OldKind	.long ?
OldDefined	.byte ?
OldSection	.byte ?
OldExecutionFacts	.byte ?
Padding	.byte ?
Header	.long ?  ; offset from current SourceBase
Kind	.long ?
Trace	.long ?
Iterations	.long ?
ScopeGroup	.long ?
Label	.long ?  ; -1 for anonymous repetition
Records	.long ?  ; typed list arena offset, published only after close
StartPc	.long ?
StartSection	.long ?
Materialized	.word ?
IterationActive	.word ?
CollectionTrace	.long ?
RecordCells	.res memory.Block.Used+4  ; provisional unknown-count collection
	.endstruct
SLOT_BYTES = Slot.RecordCells+memory.Block.Used+4
State	.struct
ScopeContext	.long ?
ScopeObserver	.long ?  ; optional callback: A0=ScopeContext,D0=iteration 0 enter/1 exit
Depth	.word ?
Deferred	.word ?  ; unresolved while observations cannot prove nonexecution
ConditionPc	.long ?
ConditionSection	.word ?
OpenImports	.word ?  ; layout guards must not observe external addends
SourceBase	.long ?  ; transient borrowed view refreshed between records
SourceBytes	.long ?
Sweep	.long ?
PendingTrace	.long ?
PendingKind	.long ?
PendingHeader	.long ?  ; offset from current SourceBase
PendingOperand	.long ?  ; PRVM operand offset within PendingHeader
Guard	.res guards.STATE_BYTES
Trace	.res trace.STATE_BYTES
Snapshots	.res snapshots.STATE_BYTES
Scopes	.res frames.STATE_BYTES
Activity	.res activity.STATE_BYTES
Slots	.res LIMIT*SLOT_BYTES
	.endstruct
SLOTS = State.Slots
STATE_BYTES = State.Slots+LIMIT*SLOT_BYTES
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=state,A1=inventory,A2=context,A3=records,D0=bytes. Initialize scoped
; replay ownership after preparation. D0/CCR=status; other registers preserved.
prepare	.block
	move.l d0, State.SourceBytes(a0)
	move.l a3, State.SourceBase(a0)
	move.l a0, -(sp)
	lea State.Scopes(a0), a0
	jsr frames.prepare
	movea.l (sp)+, a0
	move.l a0, -(sp)
	lea State.Activity(a0), a0
	jsr activity.prepare
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; prepare

; A0=state,A1=current records,D0=complete published bytes. Other registers
; preserved; D0/CCR=status. Offsets survive relocation; active envelope views
; are validated before rebasing. This does not publish inventory declarations.
refresh	.block
	movem.l d1-d3/a0-a2, -(sp)
	move.l a1, d1
	tst.l d0
	beq.w baseReady
	tst.l d1
	beq.w bad
baseReady
	add.l d0, d1
	bcs.w bad
	moveq #0, d2
	move.w State.Depth(a0), d2
	cmpi.w #LIMIT, d2
	bhi.w bad
	lea SLOTS(a0), a2
next
	tst.w d2
	beq.w publish
	tst.w Slot.Materialized(a2)
	beq.w envelope
	tst.w Slot.IterationActive(a2)
	beq.w following
envelope
	cmp.l Slot.Header(a2), d0
	bls.w bad
	move.l Slot.Header(a2), d1
	moveq #0, d3
	move.b 0(a1, d1.l), d3
	addq.l #1, d3
	add.l d1, d3
	bcs.w bad
	cmp.l d3, d0
	blo.w bad
	tst.w Slot.Materialized(a2)
	bne.w following
	move.l Slot.Body(a2), d1
	cmp.l d3, d1
	blo.w bad
	cmp.l Slot.Body(a2), d0
	blo.w bad
following
	adda.w #SLOT_BYTES, a2
	subq.w #1, d2
	bra.w next
publish
	move.l a1, State.SourceBase(a0)
	move.l d0, State.SourceBytes(a0)
	move.l a0, -(sp)
	lea State.Scopes(a0), a0
	jsr frames.refresh
	movea.l (sp)+, a0
	move.l State.SourceBytes(a0), d0
	lea State.Guard(a0), a0
	jsr guards.refresh
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; refresh

; A0=state,A1=stream base,D0=sweep identity. Start one source sweep.
begin	.block
	clr.w State.Depth(a0)
	clr.w State.Deferred(a0)
	move.l a1, State.SourceBase(a0)
	move.l d0, State.Sweep(a0)
	move.l a0, -(sp)
	lea State.Scopes(a0), a0
	jsr frames.beginGlobal
	movea.l (sp), a0
	bne.w done
	lea State.Activity(a0), a0
	jsr activity.beginSweep
done
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; begin

; A0=state,D0=branch control uncertainty. A complete source sweep must not end
; inside a repetition loop. D0/CCR=status; other registers preserved.
end	.block
	tst.w State.Depth(a0)
	beq.w complete
	moveq #1, d0
	bra.w done
complete
	or.w State.Deferred(a0), d0
	move.l a0, -(sp)
	lea State.Activity(a0), a0
	jsr activity.endSweep
	movea.l (sp)+, a0
done
	tst.l d0
	rts
	.bend  ; end

; A0=current record,A1=bounded stream end,A2=assembly context,A3=state.
; D0=0 ordinary record,1 consumed loop control,2 invalid loop,
; RESULT_MATERIALIZED for a consumed linear source-materialization boundary.
; For a consumed control A0 is the next record (possibly a loop back edge).
; Preserves D1-D7/A1-A6. All stored addresses are transient execution state,
; never part of the binary source representation.
step	.block
	movem.l d1-d7/a1-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	cmpi.w #9, d0
	blo.w ordinary
	movea.l a5, a4
	adda.w d0, a4
	cmpa.l a6, a4
	bhi.w invalid
	cmpi.b #materialized.TOKEN, materialized.Record.Kind(a5)
	beq.w materializedRecord
	movea.l package.Context.Package(a2), a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	movea.l a5, a0
	jsr parser.classify
	cmpi.l #abi.PRVM_LOOP_MALFORMED, d0
	beq.w invalid
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w closingFor
	cmpi.l #abi.PRVM_LOOP_ENDWHILE, d0
	beq.w closingWhile
	cmpi.l #abi.PRVM_LOOP_ORDINARY, d0
	beq.w ordinaryExtent
	move.l d2, State.PendingOperand(a3)
	move.l d0, State.PendingKind(a3)
	bsr.w captureHeader
	bsr.w openObservation
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_WHILE, State.PendingKind(a3)
	beq.w whileOpening
	cmpi.l #abi.PRVM_LOOP_BWHILE, State.PendingKind(a3)
	beq.w whileOpening
	move.l a4, d0
	sub.l a5, d0
	bra.w opening
whileOpening
	move.w State.Depth(a3), d7
	cmpi.w #LIMIT, d7
	bhs.w invalid
	movea.l a5, a0
	bsr.w evaluateWhile
	bne.w invalid
	tst.l d1
	beq.w skipBody
	mulu.w #SLOT_BYTES, d7
	lea SLOTS(a3), a1
	adda.w d7, a1
	clr.l Slot.Iterable(a1)
	move.l #frames.DYNAMIC_ITERATIONS, Slot.Remaining(a1)
	move.l a4, d0
	sub.l State.SourceBase(a3), d0
	move.l d0, Slot.Body(a1)
	bsr.w initializeSlot
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1)
	bne.w whileReady
	bsr.w openScope
	bne.w invalid
whileReady
	addq.w #1, State.Depth(a3)
	movea.l a4, a0
	bra.w consumed
opening
	move.l State.PendingOperand(a3), d3
	addq.l #3, d3
	cmp.l d3, d0
	blo.w invalid
	subq.l #3, d3
	lea 0(a5, d3.l), a0
	move.w State.Depth(a3), d7
	cmpi.w #LIMIT, d7
	bhs.w invalid
	cmpi.b #source.TOKEN_ITERATOR_BINDING, (a0)
	beq.w iterableOpening
	movea.l a4, a1
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w countedValue
	; Frozen module geometry needs an absolute count, even when two moving
	; labels currently cancel numerically. Inspect the actual reached scalar
	; after symbol seeding, then restore its exact cursor/end for ExprVM.
	; The proof retains no pointer and preserves the repetition/context owners.
	movem.l a0-a1, -(sp)
	jsr references.geometryExpression
	movem.l (sp)+, a0-a1
	tst.l d0
	bne.w invalid
countedValue
	tst.w State.OpenImports(a3)
	beq.w countReady
	jsr references.importFree
	bne.w invalid
countReady
	jsr expression.evaluate
	bne.w invalid
	cmpa.l a4, a0
	bne.w invalid
	tst.l d2
	bne.w invalid
	tst.l package.Context.High(a2)
	bne.w invalid
	cmpi.l #MAX_ITERATIONS, d1
	bhi.w invalid
	tst.l d1
	beq.w skipBody
	mulu.w #SLOT_BYTES, d7
	lea SLOTS(a3), a1
	clr.l Slot.Iterable(a1, d7.w)
	move.l a4, d0
	sub.l State.SourceBase(a3), d0
	move.l d0, Slot.Body(a1, d7.w)
	move.l d1, Slot.Remaining(a1, d7.w)
	adda.w d7, a1
	bsr.w initializeSlot
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a1)
	bne.w countedReady
	bsr.w openScope
	bne.w invalid
countedReady
	addq.w #1, State.Depth(a3)
	movea.l a4, a0
	bra.w consumed
iterableOpening
	addq.l #6, d3
	cmp.l d3, d0
	blo.w invalid
	moveq #0, d6
	move.w source.IteratorToken.Id(a0), d6
	cmp.l package.Context.Count(a2), d6
	bhs.w invalid
	adda.w #source.IteratorToken.Value, a0
	movea.l a4, a1
	jsr expression.evaluateValue
	bne.w invalid
	cmpa.l a4, a0
	bne.w invalid
	tst.l d2
	bne.w invalid
	tst.l package.Context.High(a2)
	bne.w invalid
	tst.l package.Context.Kind(a2)
	beq.w invalid
	cmpi.l #values.TYPED_LIST, package.Context.Kind(a2)
	bhi.w invalid
	move.l d1, d5
	movea.l package.Context.Owner(a2), a0
	move.l a0, d0
	beq.w invalid
	jsr values.compoundLength
	bne.w invalid
	tst.l d2
	bne.w invalid
	cmpi.l #MAX_ITERATIONS, d1
	bhi.w invalid
	tst.l d1
	beq.w skipBody
	move.l d1, d4
	; Validate the entire immutable snapshot before executing any body record.
	moveq #0, d3
validateElement
	move.l d3, d2
	move.l d3, -(sp)
	moveq #0, d3
	move.l d5, d1
	move.l package.Context.Kind(a2), d0
	bsr.w element
	move.l (sp)+, d3
	tst.l d0
	bne.w invalid
	addq.l #1, d3
	cmp.l d4, d3
	blo.w validateElement
	mulu.w #SLOT_BYTES, d7
	lea SLOTS(a3), a5
	adda.w d7, a5
	move.l a4, d0
	sub.l State.SourceBase(a3), d0
	move.l d0, Slot.Body(a5)
	move.l d4, Slot.Remaining(a5)
	move.l package.Context.Kind(a2), Slot.Iterable(a5)
	move.l d5, Slot.Descriptor(a5)
	movea.l a5, a1
	bsr.w initializeSlot
	bne.w invalid
	move.l d6, Slot.Variable(a5)
	move.l d6, d1
	jsr values.getKind
	bne.w invalid
	move.l d2, Slot.OldKind(a5)
	jsr values.getExecutionFacts
	bne.w invalid
	move.b d2, Slot.OldExecutionFacts(a5)
	movea.l package.Context.Values(a2), a1
	move.l d6, d1
	lsl.l #3, d1
	move.l 0(a1, d1.l), Slot.OldLow(a5)
	move.l 4(a1, d1.l), Slot.OldHigh(a5)
	movea.l package.Context.Defined(a2), a1
	move.b 0(a1, d6.l), Slot.OldDefined(a5)
	movea.l package.Context.SectionIds(a2), a1
	move.b 0(a1, d6.l), Slot.OldSection(a5)
	bsr.w bindElement
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a5)
	bne.w iterableReady
	; Bind before local roots are resolved; the iterator has its own lexical ID
	; and is not part of the owned declaration cells restored by enterScope.
	movea.l a5, a1
	bsr.w openScope
	bne.w invalid
	.MEMORY_COUNTER_INC IterableScopes
iterableReady
	addq.w #1, State.Depth(a3)
	movea.l State.SourceBase(a3), a0
	adda.l Slot.Body(a5), a0
	bra.w consumed
skipBody
	bsr.w emptyCollection
	bne.w invalid
	moveq #0, d1
	move.l State.PendingTrace(a3), d2
	bsr.w finishObservation
	bne.w invalid
	move.w State.Depth(a3), d7
	cmpi.w #LIMIT, d7
	bhs.w invalid
	move.l d7, d0
	mulu.w #SLOT_BYTES, d0
	lea SLOTS(a3), a0
	move.l State.PendingKind(a3), Slot.Kind(a0, d0.w)
	addq.w #1, d7
	movea.l a4, a0
skipLine
	cmpa.l a6, a0
	bhs.w invalid
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	cmpi.w #4, d0
	blo.w invalid
	movea.l a0, a4
	adda.w d0, a4
	cmpa.l a6, a4
	bhi.w invalid
	movea.l package.Context.Package(a2), a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	jsr parser.classify
	cmpi.l #abi.PRVM_LOOP_MALFORMED, d0
	beq.w invalid
	cmpi.l #abi.PRVM_LOOP_ORDINARY, d0
	beq.w skipNext
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w skipForClose
	cmpi.l #abi.PRVM_LOOP_ENDWHILE, d0
	beq.w skipWhileClose
	cmpi.w #LIMIT, d7
	bhs.w invalid
	move.l d7, d1
	mulu.w #SLOT_BYTES, d1
	lea SLOTS(a3), a1
	move.l d0, Slot.Kind(a1, d1.w)
	addq.w #1, d7
	bra.w skipNext
skipForClose
	moveq #abi.PRVM_LOOP_MATCHED, d0
	bra.w skipClose
skipWhileClose
	moveq #abi.PRVM_LOOP_WHILE, d0
skipClose
	subq.w #1, d7
	move.l d7, d1
	mulu.w #SLOT_BYTES, d1
	lea SLOTS(a3), a1
	cmpi.l #abi.PRVM_LOOP_MATCHED, d0
	bne.w skipKind
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a1, d1.w)
	beq.w skipMatched
skipKind
	cmpi.l #abi.PRVM_LOOP_WHILE, d0
	bne.w skipOrdinaryKind
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1, d1.w)
	beq.w skipMatched
skipOrdinaryKind
	cmp.l Slot.Kind(a1, d1.w), d0
	bne.w invalid
skipMatched
	cmp.w State.Depth(a3), d7
	beq.w skipped
skipNext
	movea.l a4, a0
	bra.w skipLine
skipped
	movea.l a4, a0
	bra.w consumed
closingFor
	moveq #abi.PRVM_LOOP_MATCHED, d0
	bra.w closing
closingWhile
	moveq #abi.PRVM_LOOP_WHILE, d0
closing
	move.w State.Depth(a3), d7
	beq.w invalid
	subq.w #1, d7
	mulu.w #SLOT_BYTES, d7
	lea SLOTS(a3), a1
	cmpi.l #abi.PRVM_LOOP_MATCHED, d0
	bne.w closingKind
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a1, d7.w)
	bne.w closingKind
	moveq #abi.PRVM_LOOP_BFOR, d0
closingKind
	cmpi.l #abi.PRVM_LOOP_WHILE, d0
	bne.w closingOrdinaryKind
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1, d7.w)
	bne.w closingOrdinaryKind
	moveq #abi.PRVM_LOOP_BWHILE, d0
closingOrdinaryKind
	cmp.l Slot.Kind(a1, d7.w), d0
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_WHILE, d0
	beq.w whileClosing
	cmpi.l #abi.PRVM_LOOP_BWHILE, d0
	beq.w whileClosing
	movea.l a1, a5
	adda.w d7, a5
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a5)
	bne.w captured
	bsr.w captureScope
	bne.w invalid
captured
	move.l Slot.Remaining(a1, d7.w), d1
	subq.l #1, d1
	beq.w exhausted
	move.l d1, Slot.Remaining(a1, d7.w)
	movea.l a1, a5
	adda.w d7, a5
	addq.l #1, Slot.Index(a5)
	addq.l #1, Slot.Iterations(a5)
	tst.l Slot.Iterable(a5)
	beq.w nextScope
	bsr.w bindElement
	bne.w invalid
nextScope
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a5)
	bne.w repeatBody
	bsr.w enterScope
	bne.w invalid
	bra.w repeatBody
repeatBody
	movea.l State.SourceBase(a3), a0
	adda.l Slot.Body(a5), a0
	bra.w consumed
whileClosing
	movea.l a1, a5
	adda.w d7, a5
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	bne.w whileGuard
	bsr.w captureScope
	bne.w invalid
	; Guards see only enclosing cells, after capturing the completed iteration.
	bsr.w restoreScope
	bne.w invalid
whileGuard
	movea.l State.SourceBase(a3), a0
	adda.l Slot.Header(a5), a0
	bsr.w evaluateWhile
	bne.w invalid
	tst.l d1
	beq.w finishWhile
	cmpi.l #MAX_ITERATIONS, Slot.Iterations(a5)
	bhs.w invalid
	addq.l #1, Slot.Index(a5)
	addq.l #1, Slot.Iterations(a5)
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	bne.w repeatBody
	bsr.w enterScope
	bne.w invalid
	bra.w repeatBody
finishWhile
	bsr.w closeObservation
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	bne.w popLoop
	bsr.w closeScope
	bne.w invalid
	bra.w popLoop
exhausted
	movea.l a1, a5
	adda.w d7, a5
	bsr.w closeObservation
	bne.w invalid
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a5)
	bne.w ordinaryExhausted
	bsr.w closeScope
	bne.w invalid
ordinaryExhausted
	tst.l Slot.Iterable(a5)
	beq.w popLoop
	movea.l package.Context.Owner(a2), a0
	move.l Slot.Variable(a5), d1
	move.l Slot.OldKind(a5), d2
	jsr values.setKind
	bne.w invalid
	moveq #0, d2
	move.b Slot.OldExecutionFacts(a5), d2
	jsr values.setExecutionFacts
	bne.w invalid
	move.l d1, d6
	lsl.l #3, d1
	movea.l package.Context.Values(a2), a1
	move.l Slot.OldLow(a5), 0(a1, d1.l)
	move.l Slot.OldHigh(a5), 4(a1, d1.l)
	movea.l package.Context.Defined(a2), a1
	move.b Slot.OldDefined(a5), 0(a1, d6.l)
	movea.l package.Context.SectionIds(a2), a1
	move.b Slot.OldSection(a5), 0(a1, d6.l)
popLoop
	subq.w #1, State.Depth(a3)
	movea.l a4, a0
consumed
	moveq #1, d0
	bra.w done
; Private source materialization is one-way: each iteration body is already
; present once. The existing trace/frame/snapshot owners retain pass parity
; and actual assembly addresses; collection cells accumulate until close.
materializedRecord
	movea.l a5, a0
	movea.l a6, a1
	jsr materialized.validate
	bne.w invalid
	moveq #0, d0
	move.b materialized.Record.Action(a5), d0
	cmpi.l #materialized.COLLECTION_OPEN, d0
	beq.w materializedCollectionOpen
	moveq #0, d7
	move.w State.Depth(a3), d7
	beq.w invalid
	subq.l #1, d7
	mulu.w #SLOT_BYTES, d7
	lea SLOTS(a3), a1
	adda.w d7, a1
	tst.w Slot.Materialized(a1)
	beq.w invalid
	moveq #0, d1
	move.w materialized.Record.Label(a5), d1
	cmpi.l #materialized.ANONYMOUS, d1
	bne.w markerNamed
	moveq #-1, d1
markerNamed
	cmp.l Slot.Label(a1), d1
	bne.w invalid
	bsr.w captureHeader
	movea.l a1, a5
	cmpi.l #materialized.ITERATION_OPEN, d0
	beq.w materializedIterationOpen
	cmpi.l #materialized.ITERATION_CLOSE, d0
	beq.w materializedIterationClose
	bra.w materializedCollectionClose
materializedCollectionOpen
	moveq #0, d7
	move.w State.Depth(a3), d7
	cmpi.l #LIMIT, d7
	bhs.w invalid
	tst.l materialized.Record.Index(a5)
	bne.w invalid
	bsr.w captureHeader
	bsr.w openObservation
	bne.w invalid
	mulu.w #SLOT_BYTES, d7
	lea SLOTS(a3), a1
	adda.w d7, a1
	move.w #1, Slot.Materialized(a1)
	clr.w Slot.IterationActive(a1)
	move.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1)
	clr.l Slot.ScopeGroup(a1)
	clr.l Slot.Index(a1)
	clr.l Slot.Iterations(a1)
	clr.l Slot.RecordCells+memory.Block.Used(a1)
	move.l State.PendingTrace(a3), Slot.Trace(a1)
	move.l State.PendingTrace(a3), Slot.CollectionTrace(a1)
	moveq #0, d1
	move.w materialized.Record.Label(a5), d1
	cmpi.l #materialized.ANONYMOUS, d1
	bne.w materializedLabel
	moveq #-1, d1
materializedLabel
	move.l d1, Slot.Label(a1)
	addq.w #1, State.Depth(a3)
	bra.w materializedConsumed
materializedIterationOpen
	tst.w Slot.IterationActive(a5)
	bne.w invalid
	movea.l State.SourceBase(a3), a0
	adda.l State.PendingHeader(a3), a0
	move.l materialized.Record.Index(a0), d0
	cmp.l Slot.Iterations(a5), d0
	bne.w invalid
	cmpi.l #MAX_ITERATIONS, d0
	bhs.w invalid
	bsr.w openObservation
	bne.w invalid
	move.l State.PendingTrace(a3), Slot.Trace(a5)
	move.l State.PendingHeader(a3), Slot.Header(a5)
	move.l #1, Slot.Remaining(a5)
	clr.l Slot.Index(a5)
	movea.l a5, a1
	bsr.w openScope
	bne.w invalid
	move.w #1, Slot.IterationActive(a5)
	bra.w materializedConsumed
materializedIterationClose
	tst.w Slot.IterationActive(a5)
	beq.w invalid
	movea.l State.SourceBase(a3), a0
	adda.l State.PendingHeader(a3), a0
	move.l materialized.Record.Index(a0), d0
	cmp.l Slot.Iterations(a5), d0
	bne.w invalid
	bsr.w captureScope
	bne.w invalid
	bsr.w restoreScope
	bne.w invalid
	moveq #1, d1
	move.l Slot.Trace(a5), d2
	bsr.w finishObservation
	bne.w invalid
	clr.w Slot.IterationActive(a5)
	addq.l #1, Slot.Iterations(a5)
	move.l Slot.Iterations(a5), Slot.Index(a5)
	move.l Slot.CollectionTrace(a5), Slot.Trace(a5)
	bra.w materializedConsumed
materializedCollectionClose
	tst.w Slot.IterationActive(a5)
	bne.w invalid
	movea.l State.SourceBase(a3), a0
	adda.l State.PendingHeader(a3), a0
	move.l materialized.Record.Index(a0), d0
	cmp.l Slot.Iterations(a5), d0
	bne.w invalid
	tst.l Slot.Label(a5)
	bmi.w materializedAnonymous
	movea.l Slot.RecordCells+memory.Block.Pointer(a5), a1
	move.l Slot.RecordCells+memory.Block.Used(a5), d1
	move.l Slot.Iterations(a5), d0
	movea.l package.Context.Owner(a2), a0
	jsr records.appendList
	bne.w invalid
	move.l Slot.Label(a5), d1
	bsr.w publishCollection
	bne.w invalid
materializedAnonymous
	bsr.w closeObservation
	bne.w invalid
	subq.w #1, State.Depth(a3)
materializedConsumed
	movea.l a4, a0
	moveq #RESULT_MATERIALIZED, d0
	bra.w done

ordinaryExtent
	move.l a4, d0
	sub.l a5, d0
ordinary
	; Rust's unscoped loops reject declarations/labels in its body. A
	; column-one name is a label; explicit ':' and '=' are labels at any indent.
	tst.w State.Depth(a3)
	beq.w ordinaryReady
	moveq #0, d1
	move.w State.Depth(a3), d1
	subq.w #1, d1
	mulu.w #SLOT_BYTES, d1
	lea SLOTS(a3), a1
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a1, d1.w)
	beq.w ordinaryReady
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1, d1.w)
	beq.w ordinaryReady
	movea.l a5, a0
	jsr declaration.requireUnlabeled
	bne.w invalid
ordinaryReady
	movea.l a5, a0
	moveq #0, d0
	bra.w done
invalid
	moveq #2, d0
done
	movem.l (sp)+, d1-d7/a1-a6
	tst.l d0
	rts
	.bend  ; step
	.pub
; A0=loop state. D0/CCR=zero when an enclosing scoped repetition owns live cells.
; Other registers preserved. Ordinary loops may reference enclosing scoped names.
scoped	.block
	movem.l d1/a1, -(sp)
	moveq #0, d1
	move.w State.Depth(a0), d1
	beq.w absent
	lea SLOTS(a0), a1
next
	subq.w #1, d1
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a1)
	beq.w found
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1)
	beq.w found
	adda.w #SLOT_BYTES, a1
	tst.w d1
	bne.w next
absent
	moveq #1, d0
	bra.w done
found
	moveq #0, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; scoped

; A0=loop state. D0/CCR=zero when bounded sizing can observe an unavailable
; guard. Retained global declaration activity provides the same pending proof
; as an enclosing scoped loop; final branch evaluation remains strict.
	.pub
provisionalControls	.block
	tst.l State.Activity+activity.State.Count(a0)
	beq.w scopedOnly
	moveq #0, d0
	rts
scopedOnly
	bra.w scoped
	.bend  ; provisionalControls

; A0=selected branch record,A3=loop state. Activate global or innermost scoped
; immutable declarations through shared dependency resolution. Ordinary loops
; retain the nearest enclosing scoped owner, or the enclosing global owner.
; D0/CCR=status; other registers kept.
activateBranch	.block
	movem.l d1-d2/a0/a5, -(sp)
	moveq #0, d2
	move.w State.Depth(a3), d2
	beq.w global
owner
	subq.w #1, d2
	move.l d2, d1
	mulu.w #SLOT_BYTES, d1
	lea SLOTS(a3), a5
	adda.w d1, a5
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a5)
	beq.w activate
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	beq.w activate
	tst.w d2
	bne.w owner
	bra.w global
activate
	move.l a0, d1
	sub.l State.SourceBase(a3), d1
	move.l Slot.ScopeGroup(a5), d0
	lea State.Scopes(a3), a0
	jsr frames.activate
	bra.w done
global
	move.l a0, d1
	sub.l State.SourceBase(a3), d1
	lea State.Scopes(a3), a0
	jsr frames.activateGlobal
	bra.w done
done
	movem.l (sp)+, d1-d2/a0/a5
	tst.l d0
	rts
	.bend  ; activateBranch

; A0=record,A2=context,A3=loop state. Record Rust's previous regular-line
; start PC, including conditional/empty lines. Driver loop controls do not set it.
; D0/CCR=status; others preserved. No text or CPU grammar enters this boundary.
observe	.block
	cmpi.b #8, (a0)
	blo.w regular
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, abi.LoopRecord.HeadDot(a0)
	beq.w directive
regular
	move.l package.Context.Pc(a2), State.ConditionPc(a3)
	move.w package.Context.CurrentSection(a2), State.ConditionSection(a3)
	moveq #0, d0
	rts
directive
	bsr.w loopRole
	cmpi.l #abi.PRVM_LOOP_MALFORMED, d0
	beq.w bad
	cmpi.l #abi.PRVM_LOOP_ORDINARY, d0
	bne.w ready
	move.l package.Context.Pc(a2), State.ConditionPc(a3)
	move.w package.Context.CurrentSection(a2), State.ConditionSection(a3)
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; observe

; A0=validated record,A2=context. D0/CCR=package loop role; others preserved.
loopRole	.block
	movem.l d1-d2/a1, -(sp)
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	movea.l package.Context.Package(a2), a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	jsr parser.classify
	movem.l (sp)+, d1-d2/a1
	rts
	.bend  ; loopRole

; A0=state,D0=assembly pass. D0/CCR=status; other registers preserved.
beginPass	.block
	clr.w State.OpenImports(a0)
	clr.l State.ConditionPc(a0)
	clr.w State.ConditionSection(a0)
	movem.l d1/a0, -(sp)
	move.l d0, d1
	lea State.Activity(a0), a0
	jsr activity.beginPass
	tst.l d0
	bne.w activityFailed
	move.l d1, d0
	movem.l (sp)+, d1/a0
	move.l a0, -(sp)
	move.l d0, -(sp)
	lea State.Guard(a0), a0
	jsr guards.beginPass
	move.l (sp)+, d0
	movea.l (sp)+, a0
	move.l a0, -(sp)
	lea State.Trace(a0), a0
	jsr trace.beginPass
	movea.l (sp)+, a0
	bne.w failed
	move.l a0, -(sp)
	moveq #0, d0
	move.w State.Trace+trace.State.Mode(a0), d0
	lea State.Scopes(a0), a0
	jsr frames.beginPass
	movea.l (sp)+, a0
failed
	rts
activityFailed
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; beginPass

; A0=active bounded record,A1=end,A2=context,A3=repetition state.
; D0/CCR=status; other registers preserved. Selection precedes ownership claims.
claim	.block
	move.l a3, -(sp)
	lea State.Activity(a3), a3
	jsr activity.claim
	movea.l (sp)+, a3
	tst.l d0
	rts
	.bend  ; claim

; A0=repetition state. D0/CCR=status,D1=changed/pending declaration owners.
; Other registers preserved. Complete sweep observations must precede this call.
activityChanged	.block
	move.l a0, -(sp)
	lea State.Activity(a0), a0
	jsr activity.endPass
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; activityChanged

; A0=state. Require the complete captured pass traversal. D0/CCR=status.
endPass	.block
	move.l a0, -(sp)
	lea State.Trace(a0), a0
	jsr trace.endPass
	movea.l (sp)+, a0
	rts
	.bend  ; endPass

; A0=state. Release transient observations on all assembly exits.
; All registers preserved; CCR unspecified.
release	.block
	movem.l d0-d3/a0-a3/a5, -(sp)
	movea.l a0, a3
	moveq #0, d3
	move.w State.Depth(a3), d3
restore
	tst.w d3
	beq.w restored
	subq.w #1, d3
	move.l d3, d0
	mulu.w #SLOT_BYTES, d0
	lea SLOTS(a3), a5
	adda.w d0, a5
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a5)
	beq.w restoreScoped
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	bne.w restore
restoreScoped
	tst.w Slot.Materialized(a5)
	beq.w restoreActive
	tst.w Slot.IterationActive(a5)
	beq.w restore
restoreActive
	bsr.w restoreScope
	bra.w restore
restored
	moveq #LIMIT-1, d3
	lea SLOTS(a3), a5
releaseCells
	lea Slot.RecordCells(a5), a0
	jsr memory.release
	clr.l Slot.RecordCells+memory.Block.Used(a5)
	adda.w #SLOT_BYTES, a5
	dbra d3, releaseCells
	movea.l a3, a0
	clr.w State.Depth(a0)
	clr.l State.ScopeContext(a0)
	clr.l State.ScopeObserver(a0)
	move.l a0, -(sp)
	lea State.Guard(a0), a0
	jsr guards.release
	movea.l (sp), a0
	lea State.Trace(a0), a0
	jsr trace.release
	movea.l (sp), a0
	lea State.Snapshots(a0), a0
	jsr snapshots.release
	movea.l (sp), a0
	lea State.Scopes(a0), a0
	jsr frames.release
	movea.l (sp), a0
	lea State.Activity(a0), a0
	jsr activity.release
	movea.l (sp)+, a0
	movem.l (sp)+, d0-d3/a0-a3/a5
	rts
	.bend  ; release

; A0/A1=compiled scalar guard range,A2=context,A3=loop state.
; D0/CCR=status,D1=truth. Strict source acquisition requires a finalized value.
testWhile	.block
	move.l d2, -(sp)
	moveq #GUARD_STABLE, d2
	bsr.w guardValue
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; testWhile

; Same ABI as testWhile. A section-relative frontier may select a source
; branch only when the observed PC has the active section's translation and
; the guard's scalar result is independent of that translation.
testRelativeWhile	.block
	move.w package.Context.CurrentSection(a2), d0
	beq.w bad
	cmp.w State.ConditionSection(a3), d0
	bne.w bad
	jsr references.proveIndependent
	bne.w bad
	bra.w testWhile
bad
	moveq #1, d0
	rts
	.bend  ; testRelativeWhile

; Same ABI as testWhile. A proved placement supplies the actual address.
; A guard that depends on origin must also agree with the initial unplaced
; sizing sweep, where both the PC and finalized labels are section offsets.
testPlacedWhile	.block
	movem.l d2-d5/a0/a4, -(sp)
	movea.l a0, a4
	bsr.w testRelativeWhile
	beq.w done
	moveq #0, d1
	move.w package.Context.CurrentSection(a2), d1
	beq.w bad
	cmp.w State.ConditionSection(a3), d1
	bne.w bad
	jsr references.sectionBase
	bne.w bad
	movea.l a4, a0
	move.l d1, d5
	bsr.w testWhile
	bne.w done
	tst.l d5
	beq.w done
	tst.l d1
	sne d4
	movea.l a4, a0
	moveq #GUARD_SECTION_OFFSETS, d2
	bsr.w guardValue
	bne.w done
	tst.l d1
	sne d3
	cmp.b d4, d3
	bne.w bad
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d5/a0/a4
	tst.l d0
	rts
	.bend  ; testPlacedWhile

	.priv
GUARD_STABLE = 1
GUARD_SECTION_OFFSETS = 2
; A0=while header,A2=context,A3=loop state. Read the operand using PRVM.
; D0/CCR=status,D1=truth,D2 scratch; other registers preserved.
evaluateWhile	.block
	movem.l d3/a0-a1, -(sp)
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	move.l d0, d3
	movea.l package.Context.Package(a2), a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	jsr parser.classify
	cmpi.l #abi.PRVM_LOOP_WHILE, d0
	beq.w classified
	cmpi.l #abi.PRVM_LOOP_BWHILE, d0
	bne.w failed
classified
	movea.l a0, a1
	adda.l d3, a1
	adda.l d2, a0
	moveq #0, d2
	bsr.w guardValue
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d3/a0-a1
	tst.l d0
	rts
	.bend  ; evaluateWhile

; A0/A1=compiled guard,A2=context,A3=loop state,D2=guard mode, zero for replay.
; D5=placed origin in GUARD_SECTION_OFFSETS mode.
; Both callers evaluate at the previous regular statement's start PC.
; D0/CCR=status,D1=truth,D2 scratch; other registers preserved.
guardValue	.block
	tst.w State.OpenImports(a3)
	beq.w guardReady
	jsr references.importFree
	beq.w guardReady
	rts
guardReady
	movem.l d4/d7, -(sp)
	move.l a0, -(sp)
	move.l d2, d7
	lea State.Guard(a3), a0
	jsr guards.enter
	movea.l (sp)+, a0
	bne.w failed
	move.l package.Context.Pc(a2), -(sp)
	move.l State.ConditionPc(a3), package.Context.Pc(a2)
	tst.l d7
	beq.w ordinary
	cmpi.l #GUARD_SECTION_OFFSETS, d7
	beq.w offsets
	jsr expression.evaluateWithStability
	bra.w evaluated
offsets
	sub.l d5, package.Context.Pc(a2)
	bcs.w invalid
	jsr expression.evaluateWithSectionOffsets
	bra.w evaluated
ordinary
	jsr expression.evaluate
	moveq #0, d4
evaluated
	tst.l d0
	bne.w invalid
	cmpa.l a1, a0
	bne.w invalid
	tst.l d4
	bne.w invalid
	tst.l d2
	beq.w ready
	tst.l d7
	bne.w invalid
	cmpi.w #1, package.Context.Pass(a2)
	bne.w invalid
	move.w #1, State.Deferred(a3)
ready
	or.l package.Context.High(a2), d1
	moveq #0, d0
	bra.w restore
invalid
	moveq #1, d0
restore
	move.l (sp)+, package.Context.Pc(a2)
	lea State.Guard(a3), a0
	jsr guards.leave
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d4/d7
	tst.l d0
	rts
	.bend  ; guardValue

; A1=new loop slot,A3=state. Initialize replay/path identity; others kept.
initializeSlot	.block
	clr.w Slot.Materialized(a1)
	clr.w Slot.IterationActive(a1)
	move.l State.PendingHeader(a3), Slot.Header(a1)
	move.l State.PendingKind(a3), Slot.Kind(a1)
	move.l State.PendingTrace(a3), Slot.Trace(a1)
	move.l #1, Slot.Iterations(a1)
	clr.l Slot.Index(a1)
	clr.l Slot.ScopeGroup(a1)
	moveq #-1, d0
	move.l d0, Slot.Label(a1)
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a1)
	beq.w scopedSlot
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1)
	bne.w ready
scopedSlot
	clr.l Slot.RecordCells+memory.Block.Used(a1)
	movem.l d1-d2/a0, -(sp)
	movea.l State.SourceBase(a3), a0
	adda.l Slot.Header(a1), a0
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, inventory.PackedRecord.NameKind(a0)
	bhi.w anonymous
	moveq #0, d1
	move.w inventory.PackedRecord.NameId(a0), d1
	move.l d1, Slot.Label(a1)
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a1)
	beq.w anonymous
	movea.l package.Context.Owner(a2), a0
	move.l Slot.Remaining(a1), d0
	jsr records.createList
	move.l d2, Slot.Records(a1)
	bra.w allocated
anonymous
	moveq #0, d0
allocated
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
ready
	moveq #0, d0
	rts
	.bend  ; initializeSlot

; A1=new scoped slot,A3=replay state. D0/CCR=status; other registers kept.
openScope	.block
	movem.l d1-d3/a0/a5, -(sp)
	movea.l a1, a5
	move.l Slot.Trace(a5), d0
	move.l Slot.Header(a5), d1
	move.l Slot.Remaining(a5), d2
	lea State.Scopes(a3), a0
	jsr frames.open
	bne.w done
	move.l d3, Slot.ScopeGroup(a5)
	bsr.w enterScope
done
	movem.l (sp)+, d1-d3/a0/a5
	tst.l d0
	rts
	.bend  ; openScope

; A5=scoped slot,A3=replay state. D0/CCR=status; other registers kept.
enterScope	.block
	move.l package.Context.Pc(a2), Slot.StartPc(a5)
	moveq #0, d0
	move.w package.Context.CurrentSection(a2), d0
	move.l d0, Slot.StartSection(a5)
	movem.l d1/a0, -(sp)
	move.l Slot.ScopeGroup(a5), d0
	move.l Slot.Index(a5), d1
	lea State.Scopes(a3), a0
	jsr frames.enter
	bne.w done
	tst.l State.ScopeObserver(a3)
	beq.w done
	moveq #0, d0
	bsr.w observeScope
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; enterScope

	.priv
; D0=iteration 0 enter/1 exit,A3=state with observer. D0/CCR=status; others preserved.
observeScope	.block
	movem.l a0-a1, -(sp)
	movea.l State.ScopeObserver(a3), a1
	movea.l State.ScopeContext(a3), a0
	jsr (a1)
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; observeScope

; A5=scoped slot,A3=replay state. D0/CCR=status; other registers kept.
captureScope	.block
	movem.l d1-d5/a0-a1, -(sp)
	move.l Slot.ScopeGroup(a5), d0
	move.l Slot.Index(a5), d1
	lea State.Scopes(a3), a0
	jsr frames.capture
	bne.w done
	tst.l State.ScopeObserver(a3)
	beq.w captured
	moveq #1, d0
	bsr.w observeScope
	bne.w done
captured
	tst.l Slot.Label(a5)
	bmi.w done
	move.l Slot.Header(a5), d0
	move.l Slot.StartPc(a5), d1
	move.l Slot.StartSection(a5), d2
	movea.l State.Scopes+frames.State.Inventory(a3), a1
	lea State.Snapshots(a3), a0
	jsr snapshots.capture
	bne.w done
	suba.w #values.CELL_BYTES, sp
	move.l d3, values.Cell.Low(sp)
	clr.l values.Cell.High(sp)
	move.l #records.ADDRESS_RECORD, values.Cell.Kind(sp)
	clr.l values.Cell.Provenance(sp)
	movea.l sp, a1
	movea.l package.Context.Owner(a2), a0
	move.l Slot.Records(a5), d0
	move.l Slot.Index(a5), d1
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	beq.w dynamicRecord
	jsr records.set
	bra.w recordStored
dynamicRecord
	bsr.w appendRecordCell
recordStored
	adda.w #values.CELL_BYTES, sp
done
	movem.l (sp)+, d1-d5/a0-a1
	tst.l d0
	rts
	.bend  ; captureScope

; A5=scoped slot,A3=replay state. D0/CCR=status; other registers kept.
closeScope	.block
	move.l a0, -(sp)
	bsr.w restoreScope
	bne.w done
	tst.l Slot.Label(a5)
	bmi.w done
	movem.l d1-d2/a1, -(sp)
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a5)
	bne.w collectionReady
	movea.l Slot.RecordCells+memory.Block.Pointer(a5), a1
	move.l Slot.RecordCells+memory.Block.Used(a5), d1
	move.l Slot.Iterations(a5), d0
	movea.l package.Context.Owner(a2), a0
	jsr records.appendList
	bne.w collectionDone
	move.l d2, Slot.Records(a5)
collectionReady
	move.l Slot.Label(a5), d1
	move.l Slot.Records(a5), d2
	bsr.w publishCollection
collectionDone
	movem.l (sp)+, d1-d2/a1
done
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; closeScope

; A5=scoped slot,A3=state. Restore only enclosing cells; publication waits
; until the final guard is false. D0/CCR=status; other registers preserved.
restoreScope	.block
	move.l a0, -(sp)
	move.l Slot.ScopeGroup(a5), d0
	lea State.Scopes(a3), a0
	jsr frames.close
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; restoreScope

; A5=dynamic slot,A1=external typed Cell. Append a provisional record cell.
; D0/CCR=status; other registers preserved. No arena descriptor is published.
appendRecordCell	.block
	movem.l d1-d2/a0-a2, -(sp)
	movea.l a1, a2
	lea Slot.RecordCells(a5), a0
	move.l memory.Block.Used(a0), d2
	move.l d2, d0
	addi.l #values.CELL_BYTES, d0
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	adda.l d2, a1
	move.l (a2)+, (a1)+
	move.l (a2)+, (a1)+
	move.l (a2)+, (a1)+
	move.l (a2)+, (a1)+
	addi.l #values.CELL_BYTES, d2
	move.l d2, memory.Block.Used(a0)
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; appendRecordCell

; Publish completed collection D1=id,D2=descriptor. A2=context.
; D0/CCR=status; other registers preserved. No body cell escapes its owner.
publishCollection	.block
	movem.l d1-d4/a0-a1, -(sp)
	cmp.l package.Context.Count(a2), d1
	bhs.w bad
	move.l d1, d3
	move.l d2, d4
	movea.l package.Context.Owner(a2), a0
	moveq #records.TYPED_LIST, d2
	jsr values.setKind
	bne.w done
	move.l d3, d0
	lsl.l #3, d0
	movea.l package.Context.Values(a2), a0
	move.l d4, 0(a0, d0.l)
	clr.l 4(a0, d0.l)
	movea.l package.Context.Defined(a2), a0
	move.b #SNAPSHOT_ABSOLUTE+(1<<expression.COMPOUND_BIT), 0(a0, d3.l)
	movea.l package.Context.SectionIds(a2), a0
	clr.b 0(a0, d3.l)
	movea.l package.Context.Owner(a2), a0
	move.l d3, d1
	moveq #1, d2
	jsr values.setFinalized
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a1
	tst.l d0
	rts
	.bend  ; publishCollection

; A3=pending empty loop. Publish an empty typed list only for a labeled scoped loop.
; D0/CCR=status; all other registers preserved.
emptyCollection	.block
	movem.l d1-d3/a0, -(sp)
	cmpi.l #abi.PRVM_LOOP_BFOR, State.PendingKind(a3)
	beq.w scopedEmpty
	cmpi.l #abi.PRVM_LOOP_BWHILE, State.PendingKind(a3)
	bne.w ordinary
scopedEmpty
	movea.l State.SourceBase(a3), a0
	adda.l State.PendingHeader(a3), a0
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, inventory.PackedRecord.NameKind(a0)
	bhi.w ordinary
	moveq #0, d3
	move.w inventory.PackedRecord.NameId(a0), d3
	movea.l package.Context.Owner(a2), a0
	moveq #0, d0
	jsr records.createList
	bne.w done
	move.l d3, d1
	bsr.w publishCollection
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; emptyCollection

; A5=current complete record,A3=state. Preserve the classified action.
captureHeader	.block
	move.l d0, -(sp)
	move.l a5, d0
	sub.l State.SourceBase(a3), d0
	move.l d0, State.PendingHeader(a3)
	movem.l (sp)+, d0
	rts
	.bend  ; captureHeader

; A3=state with PendingHeader/Kind. Capture or match numeric ancestry.
; D0/CCR=status; other registers kept. Root parents carry the sweep identity.
openObservation	.block
	movem.l d1-d7/a0-a2, -(sp)
	move.l State.PendingHeader(a3), d0
	moveq #0, d2
	move.l State.Sweep(a3), d1
	ori.l #$ffffff00, d1
	move.w State.Depth(a3), d3
	beq.w observe
	subq.w #1, d3
	mulu.w #SLOT_BYTES, d3
	lea SLOTS(a3), a1
	move.l Slot.Trace(a1, d3.w), d1
	move.l Slot.Index(a1, d3.w), d2
observe
	lea State.Trace(a3), a0
	jsr trace.open
	tst.l d0
	bne.w done
	move.l d1, State.PendingTrace(a3)
done
	movem.l (sp)+, d1-d7/a0-a2
	tst.l d0
	rts
	.bend  ; openObservation

; A5=completed loop slot,A3=state. D0/CCR=status; other registers kept.
closeObservation	.block
	movem.l d1-d2, -(sp)
	move.l Slot.Iterations(a5), d1
	move.l Slot.Trace(a5), d2
	bsr.w finishObservation
	movem.l (sp)+, d1-d2
	rts
	.bend  ; closeObservation

; A3=state,D1=count,D2=observation offset. D0/CCR=status; others kept.
finishObservation	.block
	movem.l d1-d2/a0, -(sp)
	move.l d1, d0
	move.l d2, d1
	lea State.Trace(a3), a0
	jsr trace.finish
	movem.l (sp)+, d1-d2/a0
	rts
	.bend  ; finishObservation

; A0=Owner,D0=known descriptor kind,D1=descriptor,D2/D3=index low/high.
; D0/CCR=status,D1/D2=scalar low/high; others preserved. Iterator bindings
; discard shape and section identity, matching the assembler value iterator.
element	.block
	cmpi.l #values.TYPED_LIST, d0
	beq.w typed
	; Legacy descriptors keep their single validated view inside compoundGet.
	jmp values.compoundGet
typed
	movem.l d3-d6/a1, -(sp)
	move.l d1, d6
	tst.l d3
	bne.w bad
	move.l d2, d1
	move.l d6, d0
	jsr records.get
	bne.w done
	moveq #expression.MAX_DEPTH, d6
project
	tst.l d4
	beq.w scalar
	cmpi.l #records.ADDRESS_RECORD, d4
	bne.w bad
	subq.l #1, d6
	beq.w bad
	move.l d2, d0
	jsr records.project
	bne.w done
	bra.w project
scalar
	move.l d2, d1
	move.l d3, d2
	moveq #0, d0
	bra.w done
bad
	moveq #values.MALFORMED, d0
done
	movem.l (sp)+, d3-d6/a1
	tst.l d0
	rts
	.bend  ; element

; A5=iterable slot,A2=context. D0/CCR=status; clobbers D1-D3/D6/A0-A1.
; The descriptor offset survives arena relocation and body mutations.
; Elements project to absolute scalar bindings at the assembler iterator boundary.
bindElement	.block
	movea.l package.Context.Owner(a2), a0
	move.l Slot.Descriptor(a5), d1
	move.l Slot.Index(a5), d2
	moveq #0, d3
	move.l Slot.Iterable(a5), d0
	bsr.w element
	bne.w done
	move.l d1, d3
	move.l d2, d6
	move.l Slot.Variable(a5), d1
	moveq #values.SCALAR, d2
	jsr values.setKind
	bne.w done
	move.l d1, d2
	lsl.l #3, d1
	movea.l package.Context.Values(a2), a1
	move.l d3, 0(a1, d1.l)
	move.l d6, 4(a1, d1.l)
	movea.l package.Context.Defined(a2), a1
	move.b #SNAPSHOT_ABSOLUTE, 0(a1, d2.l)
	movea.l package.Context.SectionIds(a2), a1
	clr.b 0(a1, d2.l)
	movea.l package.Context.Owner(a2), a0
	move.l Slot.Variable(a5), d1
	; Iterator bindings are available without being finalized declarations.
	moveq #2, d2
	jsr values.setExecutionFacts
	.MEMORY_COUNTER_INC IterableBindings
done
	tst.l d0
	rts
	.bend  ; bindElement
	.endsection
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
	.pub
	.section bss, kind=bss
IterableScopes	.res long, 1
IterableBindings	.res long, 1
	.endsection
.endif
.endif
	.endmodule
