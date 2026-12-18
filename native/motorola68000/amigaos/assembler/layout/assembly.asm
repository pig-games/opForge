; Bounded sizing and final emission over binary source, with no text interface.
; Indexed section geometry converges over source-order sizing passes.
; @opforge-owner: opforge.assembler.layout.assembly

	.module opforge.assembler.layout.assembly
	.cpu 68020
	.use opforge.packages.candidate_ranges as candidateRanges
	.use opforge.packages.format as pkg
	.use opforge.packages.object_fields as objectFields
	.use opforge.assembler.layout.session as session
	.use opforge.assembler.values.values as values
	.use opforge.assembler.symbols.parameters as parameters
	.use opforge.assembler.layout.state as state
	.use opforge.assembler.prepare.expression as expr
	.use opforge.vm.exprvm.runtime as exprvm
	.use opforge.vm.prvm.abi as dataabi
	.use opforge.vm.prvm.macro_runtime as datavm
	.use opforge.assembler.layout.encoding as encoding
	.use opforge.vm.encoding.runtime as execution
	.use opforge.assembler.layout.dependencies as dependencies
	.use opforge.assembler.symbols.scalar_observations as scalarObservations
	.use opforge.assembler.symbols.mutable as mutable
	.use opforge.assembler.symbols.constants as constants
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.acquisition_decisions as decisions
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.output.control as outputControl
	.use opforge.assembler.layout.linklib as linklib
	.use opforge.assembler.output.symbol_rows as symbolRows
	.use opforge.assembler.source.listing_rows as listing
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.layout.hunk_mapping as mapping
	.use opforge.assembler.layout.hunk_placement as placement
	.use opforge.assembler.layout.hunk_references as hunkrefs
	.use opforge.assembler.language.repetition as repetition
	.use opforge.assembler.language.branches as branches
	.use opforge.assembler.values.guards as guards
	.use opforge.assembler.language.repeat_inventory as repeatInventory
	.use opforge.assembler.language.text_execution as textExecution
	.use opforge.assembler.language.text as text
	.use opforge.assembler.language.text_layout as textLayout
	.use opforge.assembler.language.string_provider as stringProvider
	.use opforge.platform.memory as memory
	.use opforge.assembler.modules.records as moduleRecords
	.use opforge.assembler.modules.registry as moduleRegistry
	.use opforge.assembler.modules.image as moduleImage
	.use opforge.assembler.modules.geometry as moduleGeometry
	.use opforge.assembler.modules.interface_store as moduleInterfaceStore
	.include "../../debug/memory_telemetry.i"
	.pub

	.priv
OBJECT_PLACE = 1
OBJECT_EMIT = 2
ObjectLink	.struct
Module	.long ?
Fragment	.long ?
Descriptor	.long ?  ; metadata borrow; contains no payload pointer
Placement	.long ?
LibraryBase	.long ?  ; first library relocation slot for this occurrence
	.endstruct
OBJECT_LINK_BYTES = ObjectLink.LibraryBase+4
; A numeric section control is eleven bytes; keep private stack scratch aligned.
OBJECT_CONTROL_BYTES = (source.CONCRETE_SECTION_BYTES+3)&$fffffffc

; Stack views: the statement owns Handled; a scalar call pushes Context/Pc.
DataStatement	.struct
Handled	.long ?
	.endstruct
DataEvaluation	.struct
Pc	.long ?
Context	.long ?
Handled	.long ?
	.endstruct
	.pub
Frame	.struct
Records	.long ?
RecordBytes	.long ?
Context	.long ?
Output	.long ?
Capacity	.long ?
Used	.long ?
Line	.word ?
Failure	.word ?
Allocate	.long ?
RecordOffset	.long ?
Sections	.long ?
AddReloc	.long ?
Emitted	.long ?
MemberKeys	.long ?  ; bounded numeric field IDs, indexed by context symbol
Warn	.long ?  ; optional final-pass source/data diagnostic callback
Warnings	.long ?  ; final-pass warning events, without per-event allocation
AsciiName	.word ?  ; prepared global source-origin encoding IDs
PetsciiName	.word ?
ModuleStarts	.long ?  ; ordered-relative numeric module boundaries
ModuleCount	.long ?
Instruction	.long ?  ; optional final selected Hunk instruction metadata callback
CaptureReserved	.long ?  ; optional final selected BSS extent callback
Aligned	.long ?  ; optional final alignment constraint callback, including zero padding
Seed	.long ?  ; optional incoming numeric values after reset/parameter loading
Registry	.long ?  ; optional compiled object owner
DataExpression	.long ?  ; optional exact data-expression recipe owner
OutputRecords	.long ?  ; optional caller-owned Block of resolved output descriptors
PendingSourceSelection	.long ?  ; 0 final,1 discovery sizing; pinned until release
DeclarationObserver	.long ?  ; optional sweep/label observer, pinned until release
SymbolRows	.long ?  ; optional caller-owned selected output observer, pinned until release
Listing	.long ?  ; optional prepared listing rows, updated only during final emission
Acquisition	.long ?  ; caller-owned Block of acquired guard decisions
AcquisitionPlace	.long ?  ; optional caller-owned packed placement proof
DecisionOrigin	.long ?  ; source details for FAILURE_ACQUISITION
DecisionIteration	.long ?
DeclarationProof	.long ?  ; optional private proof for a position-independent constant RHS
ObjectSections	.word ?  ; assemble a relocatable object in declared section order
ActionPackages	.word ?  ; frozen preparation reached an alternate action-bearing package
SwitchPackage	.long ?  ; optional validated runtime package lookup by CPU name ID
InstructionDiagnostic	.res pkg.DIAGNOSTIC_RESULT_BYTES
InstructionFailurePackage	.long ?  ; borrowed until failure reporting completes
AddressedFlat	.long ?  ; retain payload for a requested addressed flat image
LinkLibraries	.long ?  ; optional linklib.State, rebuilt each sweep
UnitNames	.long ?  ; borrowed module-level declarations for standalone output
OpeningHunk	.long ?  ; select opening code and concrete sections in declaration order
Store	.long ?  ; optional final byte sink, including initialized zero-fill
AssetRead	.long ?  ; returns a read-only A1 span valid until the next read
AssetContext	.long ?
	.endstruct

OutputReloc	.struct
Source	.byte ?
Target	.byte ?
Flags	.word ?
Offset	.long ?
	.endstruct
OUTPUT_RELOC_BYTES = OutputReloc.Offset+4
OUTPUT_RELOC_LITTLE_BIT = 0
OUTPUT_RELOC_FLAT_ONLY_BIT = 1
OUTPUT_RELOC_WORD_BIT = 2
FRAME_BYTES = Frame.AssetContext+4
UNIT_CODE = 2
UNIT_SECTIONS = 3
DECLARATION_BEGIN_SWEEP = 0
DECLARATION_LABEL = 1
DATA_UNHANDLED = 0
DATA_HANDLED = 1
DATA_INVALID = 2
FAILURE_NONE = 0
MAX_LAYOUT_ROUNDS = 8
	.priv
DECLARATION_VALUE = 2
DECLARATION_ABSOLUTE = 3
DECLARATION_DISPLAY_ADDRESS = 4
; Only traverse's suspension results cross the public advance boundary.
WALK_ADVANCED = session.ADVANCED
WALK_FRONTIER = session.FRONTIER
WALK_TERMINATED = session.TERMINATED
WALK_COMPLETE = 3
SWEEP_COMPLETE = 0
PASS_COMPLETE = 0
PASS_REPLAY = 1
	.pub
FAILURE_DATA_EVALUATION = 19
FAILURE_DATA_RELOCATION = 20
FAILURE_DATA_EMISSION = 21
FAILURE_ACQUISITION = 22

	.section bss, kind=bss
	.priv
	.align 4
ObjectState	.res byte, OBJECT_LINK_BYTES
ObjectPatch	.res byte, moduleImage.LINK_FRAME_BYTES
ObjectBuffer	.res byte, memory.Block.Used+4
ObjectReader	.res byte, moduleInterfaceStore.STATE_BYTES

TextExecution
	.res byte, textExecution.FRAME_BYTES
ModuleCursor	.res long, 1
TextState
	.res byte, textLayout.STATE_BYTES
Session
	.res byte, session.STATE_BYTES
LayoutRounds
	.res word, 1
SizingReplay
	.res word, 1
SizingRounds
	.res word, 1
SizingWidths	.res byte, memory.Block.Used+4
BranchChanged
	.res word, 1
SourceTracking
	.res word, 1
	.align 4
OperandBase	.res long, 1
DataPc	.res long, 1
PendingFlatGap	.res long, 1
DataBytes
	.res byte, 4
; Own diagnostic bytes independently of paged prepared-record views.
ErrorMessage
	.res byte, source.MAX_LINE
SectionState
	.res byte, sections.SCRATCH_BYTES
BranchState
	.res byte, branches.STATE_BYTES
RepeatState
	.res byte, repetition.STATE_BYTES
InventoryState
	.res byte, repeatInventory.STATE_BYTES
ScalarObservations
	.res byte, scalarObservations.STATE_BYTES
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
	.pub
TraversalPasses
	.res long, 1
TraversalRecords
	.res long, 1
SizingPasses
	.res long, 1
WidthQueries	.res long, 1
WidthStores	.res long, 1
WidthHits	.res long, 1
	.priv
.endif
.endif
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_PREPARATION_PROGRESS
	.pub
FailureStage
	.res long, 1
FailureName
	.res long, 1
Position
	.res byte, AssemblyPosition.Count+4
	.priv
.endif
.endif
.endif
	.endsection
	.section code, kind=code
	.pub

; Frozen-input lifecycle. Interior views in inventory/branches/repetition remain
; pinned to the same Frame.Records and RecordBytes until release. Advance uses
; that complete frozen frontier; relocation or partial publication is rejected.
; Context/count/cell buffers/member keys are likewise pinned until release.
; A0=Frame. Initialize semantic owners once and start sizing, without execution.
beginSizing	.block
	move.l d2, -(sp)
	moveq #session.BEGIN, d2
	bsr.w execute
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; beginSizing
; A0=Frame with an empty stream and fixed semantic inputs. Start sizing
; before its bounded source records have been acquired.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: facade
beginGrowingSizing	.block
	move.l d2, -(sp)
	moveq #session.BEGIN_GROWING, d2
	bsr.w execute
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; beginGrowingSizing
; A0=Frame with the whole extended stream. At a drained frontier the
; encoding may relocate, but bytes already published must be unchanged.
; Invalid records retire the session. Rejected lifecycle calls leave it live.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: facade
publish	.block
	move.l d2, -(sp)
	moveq #session.PUBLISH, d2
	bsr.w execute
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; publish
; A0=Frame,A1/A2=compiled guard range,D5=guard kind. Strictly evaluate
; at the drained source frontier using the control's runtime PC.
; D0/CCR=status,D1=truth, match scalar or availability; other registers preserved.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: facade
testGuardAtFrontier	.block
	movem.l d3/a0-a3/a5-a6, -(sp)
	movea.l a0, a5
	bsr.w growingFrontier
	bne.w done
	bsr.w validateSession
	bne.w done
	cmpa.l a1, a2
	bls.w unavailable
	tst.w BranchState+branches.State.Active
	beq.w unavailable
	tst.w BranchState+branches.State.Deferred
	bne.w unavailable
	tst.w RepeatState+repetition.State.Deferred
	bne.w unavailable
	movea.l a1, a0
	movea.l a2, a1
	movea.l a6, a2
	lea RepeatState, a3
	tst.w d5
	bne.w currentPc
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w relative
	jsr repetition.testWhile
	bra.w done
relative
	tst.l Session+session.State.AcquisitionPlace
	beq.w relativeOnly
	jsr repetition.testPlacedWhile
	bra.w done
relativeOnly
	jsr repetition.testRelativeWhile
	bra.w done
currentPc
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w unavailable
	cmpi.w #decisions.IF_GUARD, d5
	beq.w branchTruth
	cmpi.w #decisions.MATCH_AVAILABLE, d5
	beq.w available
	cmpi.w #decisions.MATCH_OPERAND, d5
	bhi.w unavailable
	jsr branches.testScalar
	bra.w done
available
	jsr expr.testAvailability
	bra.w done
branchTruth
	jsr branches.testGuard
	bra.w done
unavailable
	moveq #1, d0
done
	movem.l (sp)+, d3/a0-a3/a5-a6
	tst.l d0
	rts
	.bend  ; testGuardAtFrontier
; A0=Frame,A1/A2=compiled guard range outside the transcript block.
; D2=source line,D3=iteration,D4=origin,D5=guard kind. Evaluate at the drained
; frontier. D0/CCR=status,D1=truth, match scalar or availability.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: facade
selectGuardAtFrontier	.block
	move.l a0, -(sp)
	bsr.w testGuardAtFrontier
	bne.w done
	cmpi.w #decisions.MATCH_AVAILABLE, d5
	bne.w record
	tst.l d1
	beq.w done  ; an unavailable tail can be followed by no source include
record
	move.l Frame.Acquisition(a0), d0
	beq.w bad
	movea.l d0, a0
	move.l Session+session.State.Cursor, d0
	jsr decisions.append
	bra.w done
bad
	moveq #1, d0
done
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; selectGuardAtFrontier
; A0=Frame,D0=published bytes,D1=record budget (zero drains the frontier).
; D0/CCR=status,D1=ADVANCED/FRONTIER/TERMINATED. Suspend only after a complete
; record/control. An unfinished branch or repetition at frontier is not EOF.
advance	.block
	move.l d2, -(sp)
	moveq #session.ADVANCE, d2
	bsr.w execute
	move.l (sp)+, d2
	moveq #0, d1
	move.w Session+session.State.Result, d1
	tst.l d0
	rts
	.bend  ; advance
; A0=Frame. Seal the sizing frontier and run existing bounded convergence;
; allocate output only after stable geometry/branch observations.
finishSizing	.block
	move.l d2, -(sp)
	moveq #session.FINISH, d2
	bsr.w execute
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; finishSizing
; A0=Frame. Strict final emission after successful finishSizing.
emit	.block
	move.l d2, -(sp)
	moveq #session.EMIT, d2
	bsr.w execute
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; emit
; A0=Frame. Idempotent release of session semantic owners; caller buffers remain.
release	.block
	move.l d2, -(sp)
	moveq #session.RELEASE, d2
	bsr.w execute
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; release
; Complete frozen-input driver using the same public session lifecycle.
assemble	.block
	movem.l d1/a0, -(sp)
	bsr.w beginSizing
	bne.w return
	move.l Frame.RecordBytes(a0), d0
	moveq #0, d1
	bsr.w advance
	bne.w done
	bsr.w finishSizing
	bne.w done
	bsr.w emit
done
	move.l d0, -(sp)
	bsr.w release
	tst.l (sp)
	beq.w releaseResult
	move.l (sp), d0
releaseResult
	addq.l #4, sp
return
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; assemble

	.priv
; A0=Frame. Context values/defined arrays cover Count entries. The caller owns
; all buffers. Returns D0=0 only after stable sizing and checked final emission;
; Used=output bytes. Eligible unavailable guards enable bounded retained replay.
; Allocate callback: A0=Frame, D0=stable sizing output bytes; D0/CCR=status,
; preserves other registers, supplies Frame.Output/Capacity before final emission.
; Null Allocate measures only. Final emit still requires valid caller capacity.
; Optional Store(A3=Frame,A0=bytes or zero,D0=count,D1=routed offset) receives
; selected final-pass bytes. Frame.Output then holds the store context.
; Store returns D0/CCR=status and preserves other registers.
; PendingSourceSelection is pinned independently and always forbids emission.
; Optional Emitted(A0=Frame,D1=address,D2=buffer offset,D3=bytes,D4=source
; or zero for padding) runs only
; for nonempty initialized final-pass emissions, before advancing state. It returns D0/CCR
; status and preserves other registers. No text/CPU grammar enters the callback.
; Optional SwitchPackage(D0.L=canonical name ID) returns D0/CCR status
; and A1=runtime package on success, preserving all other registers.
; Optional Warn(A0=Frame,D1=low-u32 value,A1=optional literal,D2=literal bytes)
; reports final-pass source warnings or byte truncation when A1 is null;
; D0/CCR=status, other registers preserved. Warnings counts all such events.
; Other registers preserved; CCR reflects D0. No text/dictionary pointer enters
; this module. General variable-size convergence and discontiguous origins remain
; unsupported.
; Lifecycle dispatcher. Traversal returns only at complete records; convergence
; selects another sweep/pass or commits a stable phase. No per-record dispatch call.
execute	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	cmpi.w #session.BEGIN, d2
	beq.w startSession
	cmpi.w #session.BEGIN_GROWING, d2
	beq.w startSession
	cmpi.w #session.RELEASE, d2
	beq.w releaseSession
	tst.w Session+session.State.Phase
	beq.w invalidApi
	cmpa.l Session+session.State.Frame, a0
	bne.w invalidApi
	cmpi.w #session.PUBLISH, d2
	beq.w publishRecords
	move.w d2, Session+session.State.Operation
	move.l d0, -(sp)
	bsr.w validateSession
	tst.l d0
	movem.l (sp)+, d0
	bne.w invalidApi
	cmpi.w #session.EMIT, d2
	beq.w startEmission
	cmpi.w #session.SIZING, Session+session.State.Phase
	bne.w invalidApi
	moveq #0, d7
	move.w Session+session.State.Pass, d7
	moveq #0, d5
	move.w Session+session.State.Sweep, d5
	moveq #0, d4
	move.w Session+session.State.Selection, d4
	movea.l Frame.Records(a5), a4
	adda.l Session+session.State.Cursor, a4
	cmpi.w #session.FINISH, d2
	beq.w sealSizing
	cmpi.w #session.ADVANCE, d2
	bne.w invalidApi
	cmp.l Session+session.State.Bytes, d0
	bne.w invalidApi
	cmp.l Session+session.State.Cursor, d0
	blo.w invalidApi
	move.l d0, Session+session.State.Published
	move.l d1, Session+session.State.Budget
	clr.w Session+session.State.Unlimited
	tst.l d1
	bne.w boundedAdvance
	move.w #1, Session+session.State.Unlimited
boundedAdvance
	movea.l Frame.Records(a5), a3
	adda.l d0, a3
	bra.w walk
publishRecords
	bsr.w growingFrontier
	bne.w invalidApi
	cmp.l Frame.RecordBytes(a5), d3
	bhs.w invalidApi
	bsr.w validateOwners
	bne.w invalidApi
	tst.l Session+session.State.Bytes
	bne.w appendInventory
	movea.l Frame.Records(a5), a0
	move.l Frame.RecordBytes(a5), d0
	lea SectionState, a1
	jsr sections.admitGrowing
	bne.w fail
	tst.w SectionState+sections.State.Mode
	bne.w growingPlacement
	tst.l Frame.AcquisitionPlace(a5)
	bne.w fail
	bra.w appendInventory
growingPlacement
	move.l Frame.RecordBytes(a5), d0
	movea.l Frame.AcquisitionPlace(a5), a2
	jsr placement.scanWithHint
	bne.w fail
	movea.l Frame.AcquisitionPlace(a5), a1
	cmpa.w #0, a1
	beq.w appendInventory
	lea SectionState, a0
	jsr placement.validateHint
	bne.w fail
	movea.l a6, a1
	; Publish geometry before the prefix's CPU controls have executed.
	; The completed traversal supplies the target limit for final placement.
	moveq #-1, d0
	jsr placement.freeze
	bne.w fail
appendInventory
	lea InventoryState, a0
	movea.l Frame.Records(a5), a1
	movea.l a6, a2
	movea.l Frame.MemberKeys(a5), a3
	move.l Frame.RecordBytes(a5), d0
	tst.w SectionState+sections.State.Mode
	bne.w relativeAppend
	jsr repeatInventory.appendFlat
	bra.w inventoryReady
relativeAppend
	move.w #session.GROWING_SECTION, Session+session.State.Growing
	jsr repeatInventory.appendRelative
inventoryReady
	bne.w fail
	bsr.w refreshViews
	bne.w fail
	move.l Frame.Records(a5), Session+session.State.Base
	move.l Frame.RecordBytes(a5), Session+session.State.Bytes
	bra.w success
sealSizing
	tst.w Session+session.State.Ended
	bne.w sizingSealed
	move.l Session+session.State.Bytes, d0
	cmp.l Session+session.State.Published, d0
	bne.w invalidApi
	cmp.l Session+session.State.Cursor, d0
	bne.w invalidApi
sizingSealed
	movea.l Frame.Records(a5), a3
	adda.l Frame.RecordBytes(a5), a3
	bra.w completeSweep
startEmission
	cmpi.w #session.SIZED, Session+session.State.Phase
	bne.w invalidApi
	tst.l Session+session.State.PendingSourceSelection
	bne.w invalidApi
	moveq #2, d7
	bra.w pass
startSession
	tst.w Session+session.State.Phase
	bne.w invalidApi
	cmpi.l #1, Frame.PendingSourceSelection(a5)
	bhi.w invalidApi
	move.l Frame.RecordBytes(a5), d3
	clr.w Session+session.State.Growing
	cmpi.w #session.BEGIN_GROWING, d2
	bne.w startBase
	tst.l d3
	bne.w invalidApi
	tst.l Frame.PendingSourceSelection(a5)
	bne.w invalidApi
	move.w #session.GROWING_FLAT, Session+session.State.Growing
startBase
	move.l Frame.Records(a5), d4
	tst.l d3
	beq.w validFrozenBase
	tst.l d4
	beq.w invalidApi
validFrozenBase
	add.l d3, d4
	bcs.w invalidApi
	movea.l Frame.Context(a5), a6
	move.l a6, d3
	beq.w invalidApi
	move.l Frame.SymbolRows(a5), d0
	beq.w startInitialized
	movea.l d0, a0
	jsr symbolRows.invalidate
startInitialized
	movea.l a5, a0
	bsr.w initialize
	bne.w fail
	moveq #1, d7
pass
	bsr.w beginPass
	bne.w fail
sweep
	moveq #0, d4
	bsr.w beginSweep
	bne.w fail
walk
	bsr.w traverse
	bne.w fail
	cmpi.w #WALK_COMPLETE, d1
	bne.w suspend
completeSweep
	bsr.w finishSweep
	bne.w fail
	bsr.w finishPass
	bne.w fail
	bsr.w restoreInitialPackage
	cmpi.w #PASS_REPLAY, d1
	beq.w pass
	cmpi.w #session.FINISH, Session+session.State.Operation
	bne.w emittedComplete
	move.w #session.SIZED, Session+session.State.Phase
	bra.w success
emittedComplete
	move.l Frame.Listing(a5), d0
	beq.w emissionReady
	movea.l d0, a0
	jsr listing.finish
	bne.w fail
emissionReady
	move.w #session.EMITTED, Session+session.State.Phase
success
	moveq #0, d0
	bra.w done
releaseSession
	tst.w Session+session.State.Phase
	beq.w success
	cmpa.l Session+session.State.Frame, a0
	bne.w invalidApi
	move.w #session.RELEASE, Session+session.State.Operation
	; Release follows the captured owner even after a rejected caller mutation.
	movea.l Session+session.State.Context, a6
	moveq #0, d0
	bra.w cleanup
fail
	clr.l Frame.Used(a5)
	moveq #1, d0
cleanup
	bsr.w retire
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
invalidApi
	moveq #1, d0
	bra.w done
suspend
	; Walk results match the public advance results; completion stays private.
	move.w d1, Session+session.State.Result
	move.l a4, d0
	sub.l Frame.Records(a5), d0
	move.l d0, Session+session.State.Cursor
	move.w d7, Session+session.State.Pass
	move.w d5, Session+session.State.Sweep
	move.w d4, Session+session.State.Selection
	bra.w success
	.bend  ; execute

; A5=Frame. Verify the growing owner is live and its published extent has
; been consumed. D0/CCR=status,D3=last extent; others preserved.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
growingFrontier	.block
	cmpa.l Session+session.State.Frame, a5
	bne.w bad
	cmpi.w #session.SIZING, Session+session.State.Phase
	bne.w bad
	tst.w Session+session.State.Growing
	beq.w bad
	tst.w Session+session.State.Ended
	bne.w bad
	move.l Session+session.State.Bytes, d3
	cmp.l Session+session.State.Cursor, d3
	bne.w bad
	cmp.l Session+session.State.Published, d3
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; growingFrontier

; A5=Frame. Check pinned identities before refreshing interior semantic views.
; D0/CCR=status; preserves D1/D2 and caller-owned buffers. A6 becomes Context.
validateSession	.block
	move.l Frame.Records(a5), d3
	cmp.l Session+session.State.Base, d3
	bne.w bad
	move.l Frame.RecordBytes(a5), d3
	cmp.l Session+session.State.Bytes, d3
	bne.w bad
	bsr.w validateOwners
	bne.w bad
	bra.w refreshViews
bad
	moveq #1, d0
	rts
	.bend  ; validateSession

; A5=Frame. Validate semantic inputs shared by both sizing modes.
; D0/CCR=status, A6=Context. Preserves D1/D2.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
validateOwners	.block
	movea.l Frame.Context(a5), a6
	cmpa.l Session+session.State.Context, a6
	bne.w bad
	move.l pkg.Context.Package(a6), d3
	cmp.l Session+session.State.ActivePackage, d3
	bne.w bad
	move.l Frame.SwitchPackage(a5), d3
	cmp.l Session+session.State.SwitchPackage, d3
	bne.w bad
	move.l pkg.Context.Count(a6), d3
	cmp.l Session+session.State.Count, d3
	bne.w bad
	move.l pkg.Context.Values(a6), d3
	cmp.l Session+session.State.Values, d3
	bne.w bad
	move.l pkg.Context.Defined(a6), d3
	cmp.l Session+session.State.Defined, d3
	bne.w bad
	move.l pkg.Context.SectionIds(a6), d3
	cmp.l Session+session.State.SectionIds, d3
	bne.w bad
	move.l pkg.Context.Owner(a6), d3
	cmp.l Session+session.State.Owner, d3
	bne.w bad
	move.l Frame.MemberKeys(a5), d3
	cmp.l Session+session.State.MemberKeys, d3
	bne.w bad
	move.l Frame.ModuleStarts(a5), d3
	cmp.l Session+session.State.ModuleStarts, d3
	bne.w bad
	move.l Frame.ModuleCount(a5), d3
	cmp.l Session+session.State.ModuleCount, d3
	bne.w bad
	move.l Frame.OutputRecords(a5), d3
	cmp.l Session+session.State.OutputRecords, d3
	bne.w bad
	move.l Frame.PendingSourceSelection(a5), d3
	cmp.l Session+session.State.PendingSourceSelection, d3
	bne.w bad
	move.l Frame.DeclarationObserver(a5), d3
	cmp.l Session+session.State.DeclarationObserver, d3
	bne.w bad
	move.l Frame.SymbolRows(a5), d3
	cmp.l Session+session.State.SymbolRows, d3
	bne.w bad
	move.l Frame.Listing(a5), d3
	cmp.l Session+session.State.Listing, d3
	bne.w bad
	move.l Frame.Acquisition(a5), d3
	cmp.l Session+session.State.Acquisition, d3
	bne.w bad
	move.l Frame.AcquisitionPlace(a5), d3
	cmp.l Session+session.State.AcquisitionPlace, d3
	bne.w bad
	move.w Frame.AsciiName(a5), d3
	cmp.w Session+session.State.AsciiName, d3
	bne.w bad
	move.w Frame.PetsciiName(a5), d3
	cmp.w Session+session.State.PetsciiName, d3
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; validateOwners

; A5=validated new Frame,A6=Context. Initialize semantic owners and frozen input.
; D0/CCR=status; clobbers traversal scratch, never publishes a completed phase.
initialize	.block
	move.l a0, -(sp)
	movea.l pkg.Context.Package(a6), a0
	jsr candidateRanges.prepare
	movea.l (sp)+, a0
	move.l a6, Session+session.State.Context
	move.l pkg.Context.Package(a6), Session+session.State.InitialPackage
	move.l pkg.Context.Package(a6), Session+session.State.ActivePackage
	move.l Frame.SwitchPackage(a5), Session+session.State.SwitchPackage
	move.l pkg.Context.Count(a6), Session+session.State.Count
	move.l pkg.Context.Values(a6), Session+session.State.Values
	move.l pkg.Context.Defined(a6), Session+session.State.Defined
	move.l pkg.Context.SectionIds(a6), Session+session.State.SectionIds
	move.l pkg.Context.Owner(a6), Session+session.State.Owner
	move.l Frame.MemberKeys(a5), Session+session.State.MemberKeys
	move.l Frame.ModuleStarts(a5), Session+session.State.ModuleStarts
	move.l Frame.ModuleCount(a5), Session+session.State.ModuleCount
	move.l Frame.OutputRecords(a5), Session+session.State.OutputRecords
	move.l Frame.PendingSourceSelection(a5), Session+session.State.PendingSourceSelection
	move.l Frame.DeclarationObserver(a5), Session+session.State.DeclarationObserver
	move.l Frame.SymbolRows(a5), Session+session.State.SymbolRows
	move.l Frame.Listing(a5), Session+session.State.Listing
	move.l Frame.Acquisition(a5), Session+session.State.Acquisition
	move.l Frame.AcquisitionPlace(a5), Session+session.State.AcquisitionPlace
	clr.l Frame.DecisionOrigin(a5)
	clr.l Frame.DecisionIteration(a5)
	move.w Frame.AsciiName(a5), Session+session.State.AsciiName
	move.w Frame.PetsciiName(a5), Session+session.State.PetsciiName
	move.w #session.BEGIN, Session+session.State.Operation
	move.w #session.SIZING, Session+session.State.Phase
	move.l a0, Session+session.State.Frame
	move.l Frame.Records(a5), Session+session.State.Base
	move.l Frame.RecordBytes(a5), Session+session.State.Bytes
	clr.l Session+session.State.Cursor
	clr.l Session+session.State.Published
	clr.w Session+session.State.Ended
	move.l a0, Session+session.State.Frame
	.ASSEMBLY_FAILURE_STAGE FailureStage, #0
	.ASSEMBLY_POSITION_CLEAR Position
	.MEMORY_COUNTER_CLEAR TraversalPasses
	.MEMORY_COUNTER_CLEAR TraversalRecords
	.MEMORY_COUNTER_CLEAR SizingPasses
	.MEMORY_COUNTER_CLEAR WidthQueries
	.MEMORY_COUNTER_CLEAR WidthStores
	.MEMORY_COUNTER_CLEAR WidthHits
	.MEMORY_COUNTER_CLEAR branches.DeferredEvaluations
	.MEMORY_COUNTER_CLEAR repetition.IterableScopes
	.MEMORY_COUNTER_CLEAR repetition.IterableBindings
	.MEMORY_COUNTER_CLEAR scalarObservations.ActivePasses
	.MEMORY_COUNTER_CLEAR scalarObservations.ChangedRows
	.MEMORY_COUNTER_CLEAR scalarObservations.RestoredRows
	clr.l Frame.Used(a5)
	clr.l Frame.Warnings(a5)
	clr.w LayoutRounds
	clr.w SizingReplay
	clr.w SizingRounds
	clr.w Frame.Failure(a5)
	clr.l Frame.InstructionDiagnostic+pkg.DiagnosticResult.Text(a5)
	clr.l Frame.InstructionFailurePackage(a5)
	lea BranchState, a0
	jsr branches.release
	lea RepeatState, a0
	jsr repetition.release
	lea ScalarObservations, a0
	jsr scalarObservations.release
	jsr encoding.releaseBranchWidths
	bsr.w releaseObjects
	jsr dependencies.release
	lea InventoryState, a0
	jsr repeatInventory.release
	move.l #-1, Frame.RecordOffset(a5)
	movea.l Frame.Context(a5), a6
	movea.l pkg.Context.Owner(a6), a0
	move.l a0, d0
	beq.w scalarOwner
	jsr values.reset
	bne.w bad
scalarOwner
	move.l pkg.Context.Count(a6), d0
	beq.w bad
	cmpi.l #65536, d0
	bhi.w bad
	movea.l pkg.Context.Values(a6), a0
	movea.l pkg.Context.Defined(a6), a1
	movea.l pkg.Context.SectionIds(a6), a2
	; Count is 1..65536. The largest count starts DBRA at $ffff.
	subq.l #1, d0
clearSymbols
	clr.l (a0)+
	clr.l (a0)+
	clr.b (a1)+
	clr.b (a2)+
	dbra d0, clearSymbols
	movea.l a6, a0
	jsr parameters.load
	bne.w bad
	movea.l Frame.Seed(a5), a1
	cmpa.w #0, a1
	beq.w incomingReady
	movea.l a5, a0
	jsr (a1)
	bne.w bad
	; Incoming compound values belong to the immutable seed frontier, alongside
	; parameters. Layout replay must not rewind their arena storage away.
	movea.l pkg.Context.Owner(a6), a0
	cmpa.w #0, a0
	beq.w incomingReady
	move.l values.Owner.Arena+memory.Block.Used(a0), pkg.Context.RetainedValues(a6)
incomingReady
	move.l Frame.LinkLibraries(a5), d0
	beq.w linkLibrariesReady
	movea.l d0, a0
	clr.l linklib.State.Records+memory.Block.Used(a0)
	clr.l linklib.State.Count(a0)
	cmpi.w #UNIT_CODE, Frame.ObjectSections(a5)
	blo.w linkLibrariesReady
	movea.l Frame.UnitNames(a5), a1
	movea.l a6, a2
	jsr linklib.seedImports
	bne.w bad
linkLibrariesReady
	movea.l Frame.Records(a5), a0
	move.l Frame.RecordBytes(a5), d0
	movea.l a6, a2
	movea.l a0, a1
	movea.l Frame.MemberKeys(a5), a3
	lea InventoryState, a0
	jsr repeatInventory.prepare
	bne.w bad
	movea.l Frame.Records(a5), a0
	move.l Frame.RecordBytes(a5), d0
	movea.l InventoryState+repeatInventory.State.Declarations+memory.Block.Pointer, a1
	move.l InventoryState+repeatInventory.State.Globals, d1
	jsr dependencies.resolve
	tst.l d0
	bne.w bad
	lea RepeatState, a0
	lea InventoryState, a1
	movea.l a6, a2
	movea.l Frame.Records(a5), a3
	move.l Frame.RecordBytes(a5), d0
	jsr repetition.prepare
	bne.w bad
	movea.l Frame.Records(a5), a0
	move.l Frame.RecordBytes(a5), d0
	lea SectionState, a1
	movea.l pkg.Context.Package(a6), a2
	move.l pkg.Header.MaxAddress(a2), d1
	movea.l Frame.Registry(a5), a3
	moveq #0, d3
	tst.l Frame.Listing(a5)
	sne d3
	andi.w #sections.RETAIN_LISTING, d3
	tst.l Frame.AddressedFlat(a5)
	beq.w scanSections
	ori.w #sections.RETAIN_FLAT, d3
scanSections
	tst.l Frame.OpeningHunk(a5)
	beq.w scanMode
	ori.w #sections.OPENING_CODE, d3
scanMode
	tst.l Session+session.State.PendingSourceSelection
	beq.w finalSectionScan
	jsr sections.scanPending
	bra.w sectionScanReady
finalSectionScan
	jsr sections.scan
sectionScanReady
	bne.w bad
	lea SectionState+placement.BASES, a0
	move.l a0, pkg.Context.SectionBases(a6)
	lea SectionState, a1
	movea.l Frame.Records(a5), a0
	move.l Frame.RecordBytes(a5), d0
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a1)
	bne.w checkPlacementHint
	jsr placement.scan
	bne.w bad
checkPlacementHint
	movea.l Frame.AcquisitionPlace(a5), a1
	cmpa.w #0, a1
	beq.w placementReady
	tst.w Session+session.State.Growing
	bne.w placementReady  ; growing geometry is admitted on first publication
	lea SectionState, a0
	jsr placement.validateHint
	bne.w bad
placementReady
	move.l #SectionState, Frame.Sections(a5)

	clr.w pkg.Context.Relocatable(a6)
	lea SectionState, a0
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a0)
	bne.w outputReady
	; Both Hunk output and relocatable objects retain section-relative labels.
	tst.w Frame.ObjectSections(a5)
	bne.w relocatable
	tst.w sections.State.OutputSeen(a0)
	beq.w validateMapping
relocatable
	clr.w sections.State.ScalarFlat(a0)
	move.w #1, pkg.Context.Relocatable(a6)
validateMapping
	cmpi.w #UNIT_CODE, Frame.ObjectSections(a5)
	blo.w mapped
	tst.w sections.State.OutputSeen(a0)
	beq.w bad
	tst.w sections.State.FlatRequested(a0)
	bne.w bad
mapped
	jsr mapping.validate
	bne.w bad
outputReady
	lea RepeatState+repetition.State.Guard, a0
	movea.l Frame.Records(a5), a1
	move.l Frame.RecordBytes(a5), d0
	movea.l a6, a2
	lea InventoryState, a3
	jsr guards.prepare
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; initialize

; A5=Frame,A6=Context,D7=pass. Reset pass-wide observations and geometry.
; D0/CCR=status,D5=first sweep; traversal scratch may change.
beginPass	.block
	movea.l a6, a0
	jsr encoding.beginBranchWidths
	clr.w BranchChanged
	lea ScalarObservations, a0
	jsr scalarObservations.beginPass
	lea RepeatState, a0
	move.l d7, d0
	tst.w SizingReplay
	beq.w repetitionPass
	moveq #2, d0  ; retain iteration cells; compare the same invocation paths
repetitionPass
	jsr repetition.beginPass
	bne.w bad
	moveq #branches.POLICY_OWNED, d0
	cmpi.w #2, d7
	beq.w strictBranches
	; A frozen stream can finish recording labels needed by branch operands.
	tst.w Session+session.State.Growing
	bne.w branchPass
	moveq #branches.POLICY_LAYOUT_REPLAY, d0
	bra.w branchPass
strictBranches
	moveq #branches.POLICY_STRICT, d0
branchPass
	movem.l a0-a2, -(sp)
	lea BranchState, a0
	lea RepeatState, a1
	movea.l Frame.Records(a5), a2
	jsr branches.beginPass
	; An import placeholder is a relocation addend, never a branch value.
	; Permit location-based guards such as alignment tests in the same unit.
	cmpi.w #UNIT_CODE, Frame.ObjectSections(a5)
	blo.w branchReady
	movea.l Frame.LinkLibraries(a5), a1
	cmpa.w #0, a1
	beq.w branchReady
	tst.l linklib.State.Count(a1)
	beq.w branchReady
	move.l #hunkrefs.importFree, branches.State.Proof(a0)
	move.w #1, RepeatState+repetition.State.OpenImports
branchReady
	movem.l (sp)+, a0-a2
	move.w d7, pkg.Context.Pass(a6)
	clr.l pkg.Context.Pc(a6)
	clr.l Frame.Used(a5)
	clr.l PendingFlatGap
	lea SectionState, a0
	movea.l a6, a1
	jsr sections.beginPass
	moveq #0, d5  ; one source-order traversal per assembly pass
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; beginPass

; A5=Frame,A6=Context,D7=pass,D5=sweep,D4=empty selection.
; D0/CCR=status,A4=first record,A3=end. Rebuild source-ordered execution state.
beginSweep	.block
	clr.l Session+session.State.DecisionCursor
	; A complete replay rebuilds definitions; suspended advances retain them.
	move.l Frame.OutputRecords(a5), d0
	beq.w outputReady
	movea.l d0, a0
	clr.l memory.Block.Used(a0)
outputReady
	lea TextState, a0
	jsr text.release
	moveq #0, d1
	moveq #0, d2
	move.w Frame.AsciiName(a5), d1
	move.w Frame.PetsciiName(a5), d2
	jsr text.init
	bne.w bad
	move.l #TextState, pkg.Context.TextState(a6)
	jsr stringProvider.configure
	clr.l ModuleCursor
	movem.l a2, -(sp)
	movea.l pkg.Context.Package(a6), a2
	jsr state.reset
	movem.l (sp)+, a2
	bne.w bad
	.MEMORY_COUNTER_INC TraversalPasses
	.ASSEMBLY_POSITION Position, d7, d5, SectionState, sections.State.Mode, sections.State.HunkCurrent, sections.State.OrderCount
	lea RepeatState, a0
	movea.l Frame.Records(a5), a1
	move.l d5, d0
	jsr repetition.begin
	bne.w bad
	clr.l RepeatState+repetition.State.ScopeContext
	clr.l RepeatState+repetition.State.ScopeObserver
	cmpi.w #2, d7
	bne.w symbolRowsReady
	move.l Session+session.State.SymbolRows, d0
	beq.w symbolRowsReady
	move.l d0, RepeatState+repetition.State.ScopeContext
	move.l #symbolRows.observeIteration, RepeatState+repetition.State.ScopeObserver
	movea.l d0, a0
	move.l pkg.Context.Count(a6), d0
	jsr symbolRows.begin
	bne.w bad
symbolRowsReady
	clr.w SourceTracking
	movea.l pkg.Context.Owner(a6), a0
	move.l a0, d0
	beq.w stabilityReady
	movea.l pkg.Context.Defined(a6), a1
	moveq #dependencies.ABSOLUTE, d2
	jsr values.beginStability
	bne.w bad
	cmpi.w #1, d7
	bne.w stabilityReady
	tst.w SizingReplay
	bne.w stabilityReady
	; A growing source starts empty, so its declarations cannot have eager
	; forward values. Discovery must reject an unavailable action at its frontier.
	tst.w Session+session.State.Growing
	bne.w stabilityReady
	tst.w Frame.ActionPackages(a5)
	bne.w trackSource
	movea.l pkg.Context.Package(a6), a1
	move.l pkg.Header.StatePlan(a1), d0
	beq.w stabilityReady
	tst.w state.Header.Actions(a1, d0.l)
	beq.w stabilityReady
trackSource
	jsr values.beginSourceFacts
	bne.w bad
	move.w #1, SourceTracking
stabilityReady
	lea BranchState, a0
	jsr branches.begin
	moveq #DECLARATION_BEGIN_SWEEP, d0
	bsr.w observeDeclaration
	bne.w bad
	movea.l Frame.Records(a5), a4
	move.l a4, d0
	add.l Frame.RecordBytes(a5), d0
	bcs.w bad
	movea.l d0, a3
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; beginSweep

; Register-resident walk: A5=Frame,A6=Context,A4=cursor,A3=end; D7/D5/D4
; hold pass/sweep/selection. D0/CCR=status,D1=WALK_* on success. Suspend only
; after a complete record/control; no nested call is added to the record loop.
traverse	.block
line
	cmpi.w #session.BEGIN, Session+session.State.Operation
	beq.w advanced
	cmpi.w #session.ADVANCE, Session+session.State.Operation
	bne.w executeRecord
	tst.w Session+session.State.Ended
	bne.w terminated
	cmpa.l a3, a4
	beq.w frontier
	tst.w Session+session.State.Unlimited
	bne.w executeRecord
	tst.l Session+session.State.Budget
	beq.w advanced
	subq.l #1, Session+session.State.Budget
executeRecord
	.ASSEMBLY_FAILURE_STAGE FailureStage, #1
	move.l a4, d0
	sub.l Frame.Records(a5), d0
	move.l d0, Frame.RecordOffset(a5)
	move.l Session+session.State.Acquisition, d0
	beq.w decisionsReady
	tst.w Session+session.State.Growing
	bne.w decisionsReady
	movea.l d0, a0
	move.l Session+session.State.DecisionCursor, d1
	cmp.l memory.Block.Used(a0), d1
	beq.w decisionsReady
	bsr.w verifyDecisions
	bne.w bad
decisionsReady
	bsr.w moduleEntries
	bne.w bad
	cmpa.l a3, a4
	beq.w complete
	bhi.w bad
	moveq #0, d6
	move.b (a4), d6
	addq.w #1, d6
	cmpi.w #4, d6
	blo.w bad
	move.l a3, d0
	sub.l a4, d0
	cmp.l d0, d6
	bhi.w bad
	move.w 2(a4), Frame.Line(a5)
	moveq #0, d0
	move.b 1(a4), d0
	cmpi.b #source.FLAG_ALLOWED, d0
	bhi.w bad
	btst #3, d0
	bne.w omitted
	movea.l a4, a0
	movea.l a6, a2
	movea.l a3, a1
	lea RepeatState, a3
	jsr repetition.observe
	movea.l a1, a3
	bne.w bad
	btst #4, 1(a4)
	bne.w controlsReady
	movea.l a4, a0
	movea.l a3, a1
	movea.l a6, a2
	lea BranchState, a3
	jsr branches.prefix
	bne.w bad
	tst.l d1
	beq.w branchPrefixReady
	; The shared statement owner publishes the prepared lexical identity at PC
	; before the guard, including controls whose own arm will be unselected.
	movem.l d1-d7/a0-a6, -(sp)
	; An active label on a guard bypasses controlsReady. Retain the same
	; scalar observation as a standalone label across sizing passes.
	movea.l a1, a2
	movea.l a4, a1
	lea ScalarObservations, a0
	jsr scalarObservations.mark
	bne.w prefixDone
	lea source.RECORD_HEADER_BYTES(a4), a0
	movea.l a0, a1
	adda.l d1, a1
	movea.l a6, a2
	moveq #0, d0
	bsr.w statement
prefixDone
	movem.l (sp)+, d1-d7/a0-a6
	bne.w bad
branchPrefixReady
	jsr branches.step
	movea.l a1, a3
	cmpi.l #2, d0
	beq.w bad
	cmpi.l #branches.RESULT_SELECTED, d0
	beq.w selectedBranch
	tst.l d0
	bne.w inactiveBranch
	; Skipped/repeated bodies also govern state directives in source order.
	movea.l a4, a0
	movea.l a3, a1
	movea.l a6, a2
	lea RepeatState, a3
	.ASSEMBLY_FAILURE_STAGE FailureStage, #4
	jsr repetition.step
	movea.l a1, a3
	cmpi.l #2, d0
	beq.w bad
	cmpi.l #repetition.RESULT_MATERIALIZED, d0
	beq.w repetitionNext
	tst.l d0
	beq.w controlsReady
	cmpi.w #2, d7
	bne.w repetitionNext
	tst.l Frame.Listing(a5)
	beq.w repetitionNext
	bsr.w listRepetition
	bne.w bad
repetitionNext
	movea.l a0, a4
	bra.w line
inactiveBranch
	tst.l RepeatState+repetition.State.ScopeContext
	beq.w listInactiveBranch
	moveq #symbolRows.SKIPPED, d0
	bsr.w observeScopes
	bne.w bad
listInactiveBranch
	cmpi.w #2, d7
	bne.w omitted
	tst.l Frame.Listing(a5)
	beq.w omitted
	bsr.w listInactiveRepetition
	bne.w bad
	bra.w omitted
selectedBranch
	movea.l a4, a0
	movea.l a3, a1
	lea RepeatState, a3
	jsr repetition.activateBranch
	movea.l a1, a3
	bne.w bad
	bra.w omitted
controlsReady
	tst.l RepeatState+repetition.State.ScopeContext
	beq.w selectedScopesReady
	moveq #symbolRows.BEFORE, d0
	bsr.w observeScopes
	bne.w bad
selectedScopesReady
	; Declaration execution follows shared control selection;
	; the traversal owns a fresh immutable claim set.
	movea.l a4, a0
	movea.l a3, a1
	movea.l a6, a2
	lea RepeatState, a3
	jsr repetition.claim
	movea.l a1, a3
	bne.w bad
	movem.l a0-a2, -(sp)
	lea ScalarObservations, a0
	movea.l a4, a1
	movea.l a3, a2
	jsr scalarObservations.mark
	movem.l (sp)+, a0-a2
	bne.w bad
	; Text controls execute for active source records before section filtering.
	movem.l a0-a2, -(sp)
	lea TextExecution, a0
	move.l #TextState, textExecution.Frame.State(a0)
	move.l a6, textExecution.Frame.Context(a0)
	move.l a4, textExecution.Frame.Record(a0)
	move.l d6, textExecution.Frame.Bytes(a0)
	move.l #emitBytes, textExecution.Frame.Emit(a0)
	jsr textExecution.prepare
	movem.l (sp)+, a0-a2
	bne.w bad
selected
	.MEMORY_COUNTER_INC TraversalRecords
	.ASSEMBLY_FAILURE_STAGE FailureStage, #3
	move.w 2(a4), Frame.Line(a5)
	moveq #0, d0
	move.b 1(a4), d0
	cmpi.b #source.FLAG_ALLOWED, d0
	bhi.w bad
	btst #4, d0
	bne.w layoutControl
	btst #3, d0
	bne.w omitted
ordinaryStatement
	tst.l TextExecution+textExecution.Frame.Action
	beq.w ordinaryNonText
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w bad
	; Publish a grammar-validated label prefix through the shared statement owner.
	move.l TextExecution+textExecution.Frame.Results+dataabi.PRVM_TEXT_PREFIX_BYTES, d0
	beq.w textLabelReady
	lea source.RECORD_HEADER_BYTES(a4), a0
	movea.l a0, a1
	adda.l d0, a1
	movea.l a6, a2
	moveq #0, d0
	bsr.w statement
	bne.w bad
textLabelReady
	cmpi.l #textExecution.TEXT, TextExecution+textExecution.Frame.Action
	blo.w scopeRecordDone
	lea SectionState, a0
	jsr sections.checkInitialized
	bne.w bad
	lea TextExecution, a0
	jsr textExecution.emit
	bne.w bad
	bra.w scopeRecordDone
ordinaryNonText
	moveq #0, d0
	move.b 1(a4), d0
	andi.w #source.FLAG_INDENT+source.FLAG_DISPLAY_ADDRESS, d0
	lea 4(a4), a0
	movea.l a4, a1
	adda.l d6, a1
	movea.l a6, a2
	.ASSEMBLY_FAILURE_STAGE FailureStage, #5
	bsr.w statement
	cmpi.l #2, d0
	beq.w statementEnded
	tst.l d0
	bne.w bad
	bra.w scopeRecordDone
statementEnded
	tst.l RepeatState+repetition.State.ScopeContext
	beq.w terminalScopeReady
	moveq #symbolRows.AFTER, d0
	bsr.w observeScopes
	bne.w bad
terminalScopeReady
	adda.l d6, a4
	cmpa.l a3, a4
	bne.w terminalVerified
	bsr.w verifyFinalDecisions
	bne.w bad
terminalVerified
	cmpi.w #session.ADVANCE, Session+session.State.Operation
	bne.w complete
	move.w #1, Session+session.State.Ended
	bra.w terminated
layoutControl
	cmpi.b #source.LAYOUT_CAPTURE_LOCAL, source.LayoutRecord.Opcode(a4)
	beq.w captureLocal
	cmpi.b #source.LAYOUT_LINKLIB, source.LayoutRecord.Opcode(a4)
	beq.w libraryDescriptor
	cmpi.b #moduleRecords.OP_OBJECT, source.LayoutRecord.Opcode(a4)
	beq.w compiledObject
	cmpi.b #source.LAYOUT_MAP_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w outputDescriptor
	cmpi.b #source.LAYOUT_EXPORT_SECTIONS, source.LayoutRecord.Opcode(a4)
	beq.w outputDescriptor
	cmpi.b #source.LAYOUT_HUNK_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w outputDescriptor
	cmpi.b #source.LAYOUT_FLAT_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w outputDescriptor
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a4)
	beq.w outputDescriptor
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w outputDescriptor
	.ASSEMBLY_FAILURE_STAGE FailureStage, #6
	lea SectionState, a0
	movea.l a6, a1
	movea.l a4, a2
	jsr sections.control
	bne.w bad
	tst.l Frame.Listing(a5)
	beq.w sectionPosition
	bsr.w listSection
	bne.w bad
sectionPosition
	.ASSEMBLY_POSITION Position, d7, d5, SectionState, sections.State.Mode, sections.State.HunkCurrent, sections.State.OrderCount
	bra.w scopeRecordDone
captureLocal
	; Geometry controls can cross inactive branches. Capture writes cannot.
	tst.w BranchState+branches.State.Active
	beq.w omitted
	movea.l a4, a0
	move.l d6, d0
	movea.l a3, a1
	movea.l a6, a2
	bsr.w applyCaptureLocal
	bne.w bad
	move.l d1, d6
	bra.w scopeRecordDone
outputDescriptor
	.ASSEMBLY_FAILURE_STAGE FailureStage, #6
	movem.l a0-a3, -(sp)
	movea.l a4, a0
	movea.l a4, a1
	adda.l d6, a1
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a4)
	bne.w outputRecordReady
	jsr payloads.outputLabel
	bne.w outputRecordDone
	movem.l a1-a2, -(sp)
	lea source.NAME_TOKEN_BYTES+1(a0), a1
	movea.l a6, a2
	moveq #0, d0
	bsr.w statement
	movem.l (sp)+, a1-a2
	tst.l d0
	bne.w outputRecordDone
	movea.l a2, a0
outputRecordReady
	movea.l a6, a2
	movea.l Frame.OutputRecords(a5), a3
	jsr outputControl.observe
outputRecordDone
	movem.l (sp)+, a0-a3
	bne.w bad
	bra.w scopeRecordDone
libraryDescriptor
	cmpi.w #UNIT_CODE, Frame.ObjectSections(a5)
	bhs.w bad
	movem.l a0-a3, -(sp)
	movea.l a4, a0
	movea.l a4, a1
	adda.l d6, a1
	movea.l a6, a2
	movea.l Frame.LinkLibraries(a5), a3
	jsr linklib.observe
	movem.l (sp)+, a0-a3
	bne.w bad
	bra.w scopeRecordDone
compiledObject
	btst #source.FLAG_OMIT_BIT, source.RecordHeader.Flags(a4)
	bne.w omitted
	movea.l a4, a0
	move.l d6, d0
	movea.l a6, a2
	bsr.w emitCompiledObject
	bne.w bad
scopeRecordDone
	tst.l RepeatState+repetition.State.ScopeContext
	beq.w omitted
	moveq #symbolRows.AFTER, d0
	bsr.w observeScopes
	bne.w bad
omitted
	adda.l d6, a4
	bra.w line
complete
	moveq #WALK_COMPLETE, d1
	bra.w good
advanced
	moveq #WALK_ADVANCED, d1
	bra.w good
terminated
	moveq #WALK_TERMINATED, d1
	bra.w good
frontier
	bsr.w verifyFinalDecisions
	bne.w bad
	moveq #WALK_FRONTIER, d1
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; traverse

; Same traversal registers. Close scopes and choose the next section sweep.
; D0/CCR=status,D1=SWEEP_*; D5 advances only after a valid completed sweep.
finishSweep	.block
	move.l Session+session.State.Acquisition, d0
	beq.w decisionsComplete
	tst.w Session+session.State.Growing
	bne.w decisionsComplete
	movea.l d0, a0
	move.l Session+session.State.DecisionCursor, d0
	cmp.l memory.Block.Used(a0), d0
	beq.w decisionsComplete
	bsr.w missedDecision
	bra.w bad
decisionsComplete
	; The last module (or a component replay without a module schedule)
	; must close every definition scope before this traversal completes.
	tst.l TextState+textLayout.State.Scopes
	bne.w bad
	move.l ModuleCursor, d0
	cmp.l Frame.ModuleCount(a5), d0
	bne.w bad
	.ASSEMBLY_FAILURE_STAGE FailureStage, #7
	lea RepeatState, a0
	moveq #0, d0
	move.w BranchState+branches.State.Deferred, d0
	jsr repetition.end
	bne.w bad
	lea BranchState, a0
	jsr branches.end
	bne.w bad
complete
	moveq #SWEEP_COMPLETE, d1
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; finishSweep

; A5=Frame,A6=Context,D7=pass,D4=selection. Complete observations/geometry.
; D0/CCR=status,D1=PASS_*; bounded replays precede output allocation, and
; emission remains strict. This routine does not commit the public phase.
finishPass	.block
	lea RepeatState, a0
	jsr repetition.endPass
	bne.w bad
	lea BranchState, a0
	jsr branches.endPass
	or.w d0, BranchChanged
	lea RepeatState, a0
	jsr repetition.activityChanged
	bne.w bad
	or.w d1, BranchChanged
	lea ScalarObservations, a0
	jsr scalarObservations.endPass
	bne.w bad
	or.w d1, BranchChanged
	.ASSEMBLY_FAILURE_STAGE FailureStage, #9
	tst.w d4
	bne.w bad
	lea SectionState, a0
	movea.l a6, a1
	jsr sections.finishPass
	bne.w bad
	lea SectionState, a0
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a0)
	bne.w finishedLayout
	move.l d1, Frame.Used(a5)
	moveq #0, d2  ; provisional geometry changed, requiring a fresh pass one
	tst.w sections.State.MapCount(a0)
	beq.w placedBounds
	tst.w sections.State.MapReady(a0)
	beq.w mappedFreeze
	jsr mapping.check
	beq.w placedBounds
	cmpi.w #1, d7
	bne.w bad
mappedFreeze
	jsr mapping.freeze
	bne.w bad
	moveq #1, d2
placedBounds
	tst.w sections.State.PlaceCount(a0)
	beq.w layoutCompared
	movea.l pkg.Context.Package(a1), a2
	move.l pkg.Header.MaxAddress(a2), d0
	jsr placement.freeze
	bne.w bad
	or.l d1, d2
layoutCompared
	tst.l d2
	beq.w stableLayout
	cmpi.w #1, d7
	bne.w bad
	addq.w #1, LayoutRounds
	cmpi.w #MAX_LAYOUT_ROUNDS, LayoutRounds
	bhs.w bad
	jsr dependencies.resetLayout
	bne.w bad
	bra.w replay
stableLayout
	tst.w sections.State.MapCount(a0)
	beq.w finishedLayout
	cmpi.w #2, d7
	bne.w finishedLayout
	jsr mapping.merge
	bne.w bad
finishedLayout
	cmpi.w #1, d7
	bne.w emittedPass
	tst.w BranchChanged
	beq.w allocateOutput
	; Deferred controls or changed owner/value observations require bounded
	; sizing before allocation. Only numeric scalar history survives the compound
	; rewind; final emission remains strict and reproduces the completed controls.
	move.w #1, SizingReplay
	addq.w #1, SizingRounds
	cmpi.w #MAX_LAYOUT_ROUNDS, SizingRounds
	bhs.w bad
	.MEMORY_COUNTER_INC SizingPasses
	lea ScalarObservations, a0
	movea.l a6, a1
	jsr scalarObservations.prepare
	bne.w bad
	movea.l a6, a1
	jsr dependencies.resetLayout
	bne.w bad
	lea ScalarObservations, a0
	jsr scalarObservations.restore
	bsr.w beginSizingWidths
	bra.w replay
emittedPass
	tst.w BranchChanged
	bne.w bad
	move.l RepeatState+repetition.State.ScopeContext, d0
	beq.w complete
	movea.l d0, a0
	jsr symbolRows.finish
	bne.w bad
	bra.w complete
allocateOutput
	bsr.w releaseSizingWidths
	.ASSEMBLY_FAILURE_STAGE FailureStage, #18
	movea.l Frame.Allocate(a5), a1
	cmpa.w #0, a1
	beq.w complete  ; measure-only sizing still ran every semantic check
	movea.l a5, a0
	move.l Frame.Used(a5), d0
	jsr (a1)
	tst.l d0
	bne.w bad
complete
	moveq #PASS_COMPLETE, d1
	bra.w good
replay
	moveq #PASS_REPLAY, d1
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; finishPass

; A6=captured Context,D0=original status. Retire session semantic owners,
; preserving D0/CCR. Caller buffers and diagnostic fields remain caller-owned.
retire	.block
	bsr.w releaseSizingWidths
	move.l Session+session.State.InitialPackage, pkg.Context.Package(a6)
	suba.l a0, a0
	jsr candidateRanges.prepare
	; Provider borrows TextState only while this assembly session owns it.
	move.l d0, -(sp)
	lea TextState, a0
	jsr text.release
	jsr stringProvider.release
	suba.l a0, a0
	jsr stringProvider.configure
	clr.l pkg.Context.TextState(a6)
	move.l (sp)+, d0
	clr.w Session+session.State.Phase
	lea BranchState, a0
	jsr branches.release
	lea RepeatState, a0
	jsr repetition.release
	lea ScalarObservations, a0
	jsr scalarObservations.release
	jsr encoding.releaseBranchWidths
	bsr.w releaseObjects
	jsr dependencies.release
	lea InventoryState, a0
	jsr repeatInventory.release
	tst.l d0
	rts
	.bend  ; retire

; A4=visited frontier,A5=Frame,A6=Context. Check the optional transcript
; after the last regular record or a terminal statement at the physical end.
; D0/CCR=status; other registers preserved.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
verifyFinalDecisions	.block
	move.l Session+session.State.Acquisition, d0
	beq.w good
	tst.w Session+session.State.Growing
	bne.w good
	move.l a4, d0
	sub.l Frame.Records(a5), d0
	move.l d0, Frame.RecordOffset(a5)
	move.l Session+session.State.Acquisition, d0
	bra.w verifyDecisions
good
	moveq #0, d0
	rts
	.bend  ; verifyFinalDecisions

; A5=Frame,A6=Context,D0=transcript block. Compare all decisions at the
; current visited frontier. A skipped past offset fails without evaluation.
; D0/CCR=status; other registers preserved.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
verifyDecisions	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l d0, a0
next
	move.l Session+session.State.DecisionCursor, d0
	jsr decisions.read
	bne.w invalid
	cmpa.l #0, a1
	beq.w good
	move.l decisions.Row.Offset(a1), d0
	cmp.l Frame.RecordOffset(a5), d0
	blo.w changed
	bhi.w good
	tst.w BranchState+branches.State.Active
	beq.w changed
	move.l d1, d3
	move.w decisions.Row.Kind(a1), d2
	cmpi.w #decisions.MATCH_AVAILABLE, d2
	bhi.w invalid
	movem.l a0-a1, -(sp)
	movea.l a2, a0
	movea.l a3, a1
	movea.l a6, a2
	cmpi.w #decisions.MATCH_AVAILABLE, d2
	beq.w availability
	cmpi.w #decisions.MATCH_SELECTOR, d2
	bhs.w scalar
	cmpi.w #decisions.IF_GUARD, d2
	beq.w branch
	lea RepeatState, a3
	jsr repetition.testWhile
	bra.w compared
branch
	jsr branches.testGuard
	bra.w compared
scalar
	jsr branches.testScalar
	bra.w compared
availability
	jsr expr.testAvailability
compared
	movem.l (sp)+, a0-a1
	bne.w changed
	cmpi.w #decisions.MATCH_SELECTOR, decisions.Row.Kind(a1)
	bhs.w compareValue
	tst.l d1
	sne d1
	andi.l #1, d1
compareValue
	cmp.l decisions.Row.Value(a1), d1
	bne.w changed
	move.l d3, Session+session.State.DecisionCursor
	bra.w next
good
	moveq #0, d0
	bra.w done
changed
	bsr.w decisionSource
invalid
	move.w #FAILURE_ACQUISITION, Frame.Failure(a5)
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; verifyDecisions

; A0=transcript, A5=Frame, D0=next unvisited decision. Preserve the source
; diagnostic when early termination bypassed a recorded decision.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
missedDecision	.block
	move.w #FAILURE_ACQUISITION, Frame.Failure(a5)
	jsr decisions.read
	bne.w done
	bsr.w decisionSource
done
	rts
	.bend  ; missedDecision

; A1=decision,A5=Frame. Report its original input location and iteration.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
decisionSource	.block
	move.w decisions.Row.Line(a1), Frame.Line(a5)
	move.l decisions.Row.Origin(a1), Frame.DecisionOrigin(a5)
	move.l decisions.Row.Iteration(a1), Frame.DecisionIteration(a5)
	move.l decisions.Row.Offset(a1), Frame.RecordOffset(a5)
	rts
	.bend  ; decisionSource

; A5=Frame. Consume validated ordered-relative module entries at this frontier.
; Empty modules can share a boundary. Entries inside a record reject on the next
; complete frontier; source/file origins do not affect encoding selection.
; D0/CCR=status, all other registers preserved.
moduleEntries	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l Frame.ModuleCount(a5), d2
	cmpi.l #512, d2
	bhi.w bad
	move.l ModuleCursor, d1
	cmp.l d2, d1
	bhi.w bad
	beq.w good
	move.l Frame.ModuleStarts(a5), d3
	beq.w bad
	btst #0, d3
	bne.w bad
	movea.l d3, a1
	move.l d2, d0
	lsl.l #2, d0
	add.l d3, d0
	bcs.w bad
loop
	move.l d1, d3
	lsl.l #2, d3
	move.l 0(a1, d3.l), d3
	cmp.l Frame.RecordBytes(a5), d3
	bls.w available
	; A growing prefix starts empty even when the caller already knows the
	; offsets of earlier module entries. Consume each only when published.
	tst.w Session+session.State.Growing
	bne.w good
	bra.w bad
available
	cmp.l Frame.RecordOffset(a5), d3
	blo.w bad
	bhi.w good
	; Validate closure before resetting selection, including adjacent empty
	; modules. Reset must never erase evidence of an unclosed definition.
	tst.l TextState+textLayout.State.Scopes
	bne.w bad
	lea TextState, a0
	jsr text.resetProfile
	addq.l #1, d1
	move.l d1, ModuleCursor
	cmp.l d2, d1
	blo.w loop
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; moduleEntries

; A5=frozen Frame,A6=Context. Refresh owner-borrowed views at a complete
; record boundary, after frozen identity checks. No source publication occurs.
; D0/CCR=status; other registers preserved. DFS calls are never suspended.
refreshViews	.block
	movem.l d1-d3/a0-a3, -(sp)
	lea InventoryState, a0
	movea.l Frame.Records(a5), a1
	movea.l a6, a2
	movea.l Frame.MemberKeys(a5), a3
	move.l Frame.RecordBytes(a5), d0
	jsr repeatInventory.refresh
	bne.w done
	lea RepeatState, a0
	move.l Frame.RecordBytes(a5), d0
	jsr repetition.refresh
	bne.w done
	lea BranchState, a0
	jsr branches.refresh
	jsr dependencies.discardViews
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; refreshViews

	.priv

; A6=Context. Restore the bootstrap package after geometry finalization and
; before the next pass. Suspended advances keep the active package.
; All registers preserved. CCR unspecified.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
restoreInitialPackage	.block
	move.l a0, -(sp)
	movea.l Session+session.State.InitialPackage, a0
	cmpa.l pkg.Context.Package(a6), a0
	beq.w done
	move.l a0, pkg.Context.Package(a6)
	move.l a0, Session+session.State.ActivePackage
	bsr.w releaseSizingWidths
	jsr candidateRanges.prepare
done
	movea.l (sp)+, a0
	rts
	.bend  ; restoreInitialPackage

; A0/A1=bounded token range, A2=Context, D0=indent and display flags.
; D0 status, 2=.end. Token subviews pass zero for both flags.
statement	.block
	.ASSEMBLY_FAILURE_STAGE FailureStage, #10
	movem.l d1-d7/a0-a6, -(sp)
	clr.l -(sp)  ; current scalar is owned by DataExpression
	move.l d0, d7
	movea.l pkg.Context.Package(a2), a3
	cmpa.l a1, a0
	beq.w ok
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #5, d0
	blo.w dispatch
	cmpi.b #1, (a0)
	bhi.w dispatch
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, 4(a0)
	beq.w structDeclaration
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, 4(a0)
	beq.w constant
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	beq.w mutableDeclaration
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w mutableDeclaration
	cmpi.b #source.TOKEN_IGNORED_DECLARATION, 4(a0)
	beq.w ok
	cmpi.b #source.TOKEN_UPDATE_FIRST, 4(a0)
	blo.w labelPrefix
	cmpi.b #source.TOKEN_UPDATE_LAST, 4(a0)
	bls.w compoundUpdate
labelPrefix
	cmpi.b #5, 4(a0)
	bne.w dispatch
	.ASSEMBLY_FAILURE_STAGE FailureStage, #11
	tst.b 3(a0)
	bne.w bad
	moveq #0, d0
	move.w 1(a0), d0
	cmp.w pkg.Header.NameCount(a3), d0
	blo.w bad  ; package spellings are reserved in this bounded experiment
	cmp.l pkg.Context.Count(a2), d0
	bhs.w bad
	movea.l pkg.Context.Defined(a2), a4
	btst #source.FLAG_DISPLAY_ADDRESS_BIT, d7
	beq.w labelCell
	cmpi.b #dependencies.ABSOLUTE, 0(a4, d0.l)
	beq.w displayAddress
	move.l d0, d1
	jsr dependencies.eagerScalarOwner
	beq.w displayAddress
	move.l d1, d0
labelCell
	movea.l pkg.Context.Values(a2), a5
	move.l d0, d1
	lsl.l #3, d1
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w existingLabel
	tst.w SizingReplay
	bne.w storeLabel  ; retained labels are refreshed during strict sizing
	tst.b 0(a4, d0.l)
	bne.w bad
storeLabel
	moveq #1, d2
	tst.w pkg.Context.Relocatable(a2)
	beq.w labelDefined
	tst.w SectionState+sections.State.Active
	bne.w labelDefined
	moveq #mutable.SNAPSHOT_ABSOLUTE, d2  ; ambient PC has no section base
labelDefined
	move.b d2, 0(a4, d0.l)
	move.l pkg.Context.Pc(a2), exprvm.Value.Low(a5, d1.l)
	clr.l exprvm.Value.High(a5, d1.l)
	lea SectionState, a4
	; Closing a section restores the ambient PC. A label there is absolute;
	; only labels in active fragment layouts retain section provenance.
	movea.l pkg.Context.SectionIds(a2), a5
	move.l a5, d1
	beq.w labelReady
	moveq #0, d1
	tst.w sections.State.Active(a4)
	beq.w labelProvenance
	tst.w sections.State.ScalarFlat(a4)
	bne.w labelProvenance
	move.w sections.State.HunkCurrent(a4), d1
	addq.b #1, d1
labelProvenance
	move.b d1, 0(a5, d0.l)
	bra.w labelReady
existingLabel
	tst.l exprvm.Value.High(a5, d1.l)
	bne.w bad
	move.l pkg.Context.Pc(a2), d2
	cmp.l exprvm.Value.Low(a5, d1.l), d2
	bne.w bad  ; fail closed if this subset needs another layout iteration
labelReady
	bsr.w finalizeDeclaration
	bne.w bad
	moveq #DECLARATION_LABEL, d0
	bra.w observeLabel
displayAddress
	; Retain the existing scalar cell, including its relocation provenance.
	tst.w SectionState+sections.State.Active
	beq.w displayOperand
	move.l a0, -(sp)
	lea SectionState, a0
	moveq #0, d0
	move.w sections.State.HunkCurrent(a0), d0
	jsr placement.hasPlacementRule
	movea.l (sp)+, a0
	cmpi.l #placement.PLACE_ABSENT, d0
	bne.w bad
displayOperand
	lea 5(a0), a3
	cmpa.l a1, a3
	bne.w bad
	moveq #DECLARATION_DISPLAY_ADDRESS, d0
observeLabel
	bsr.w observeDeclaration
	bne.w bad
	addq.l #5, a0
	moveq #1, d7  ; an explicit label permits an instruction on the same line
dispatch
	cmpa.l a1, a0
	beq.w ok
	cmpi.b #7, (a0)
	beq.w directive
	tst.l d7
	beq.w bad
	bsr.w name
	bne.w bad
	; Name returns the numeric identity and qualifier without source reconstruction.
	moveq #encoding.SOURCE_NOT_REQUESTED, d2
	tst.w pkg.Context.Relocatable(a2)
	beq.w instructionReady
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w instructionReady
	move.l d0, d5
	movea.l a0, a5
	move.w d1, -(sp)  ; retain the mnemonic qualifier across reference counting
	jsr hunkrefs.operandBase
	move.l d2, OperandBase
	moveq #0, d2
	move.w d1, d2
	swap d2
	move.w d0, d2
	move.w (sp)+, d1
	cmpi.l #hunkrefs.STATUS_BAD, d0
	beq.w bad
	movea.l a5, a0
	move.l d5, d0
instructionReady
	move.w d0, d6  ; resolved instruction head, kept through accepted emission
	.ASSEMBLY_FAILURE_STAGE FailureStage, #12
	.ASSEMBLY_FAILURE_STAGE FailureName, d0
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w growingInstruction
	tst.w SourceTracking
	beq.w ordinaryInstruction
	bsr.w instructionMayChange
	beq.w restoreInstructionHead
	cmpi.l #1, d0
	bne.w bad
	move.w pkg.Context.ExpressionPolicy(a2), -(sp)
	bset #pkg.SOURCE_AVAILABILITY_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	moveq #0, d0
	move.w d6, d0
	jsr encoding.encode
	move.w (sp)+, pkg.Context.ExpressionPolicy(a2)
	bra.w checkOrdinaryEncoding
restoreInstructionHead
	moveq #0, d0
	move.w d6, d0
ordinaryInstruction
	tst.l SizingWidths+memory.Block.Pointer
	beq.w fullEncoding
	bsr.w sizingInstruction
	cmpi.l #-1, d0
	bne.w checkOrdinaryEncoding
	; Sizing consumes only the extent. Keep normal section and PC checks.
	move.l d1, d0
	suba.l a0, a0
	bsr.w emitBytes
	bra.w done
fullEncoding
	jsr encoding.encode
checkOrdinaryEncoding
	tst.l d0
	bne.w encodingFailed
	bra.w instructionEncoded
growingInstruction
	; A placed prefix can publish a width only when selection
	; and encoding have no dependence on the section translation.
	; The encoder checks fixup operands here as well as actual PC use.
	tst.w pkg.Context.CurrentSection(a2)
	beq.w bad
	move.w pkg.Context.ExpressionPolicy(a2), -(sp)
	bset #pkg.STABLE_SELECTION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	bset #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	jsr encoding.encode
	move.w (sp)+, pkg.Context.ExpressionPolicy(a2)
	tst.l d0
	bne.w encodingFailed
	tst.w encoding.Result.Geometry(a0)
	bne.w bad
	tst.w encoding.Result.Vm+execution.Result.PositionDependent(a0)
	bne.w bad
	tst.w encoding.Result.Vm+execution.Result.FixupCount(a0)
	bne.w bad
	tst.w encoding.Result.Vm+execution.Result.PositionProofCount(a0)
	bne.w bad
instructionEncoded
	tst.w Session+session.State.Growing
	beq.w instructionObserved
	tst.w encoding.Result.Unresolved(a0)
	beq.w instructionObserved
	bsr.w instructionMayChange
	bne.w bad
instructionObserved
	btst #execution.POSITION_SIZING_BIT, encoding.Result.Vm+execution.Result.PositionDependent+1(a0)
	beq.w instructionRelocs
	tst.w SizingReplay
	bne.w instructionRelocs
	tst.w BranchChanged
	bne.w instructionRelocs
	move.w #1, BranchChanged
	; A width observation has committed us to a retry. Seed from the
	; remaining frozen instructions without skipping discovery work.
	bsr.w beginSizingWidths
instructionRelocs
	move.w encoding.Result.Unresolved(a0), d7
	movea.l a1, a5
	move.l d1, d5
	.ASSEMBLY_FAILURE_STAGE FailureStage, #14
	bsr.w markInstructionRelocs
	bne.w bad
	movea.l a1, a0
	move.l d1, d0
	.ASSEMBLY_FAILURE_STAGE FailureStage, #17
	bsr.w emitBytes
	bne.w done
	movea.l pkg.Context.Package(a2), a3
	move.l pkg.Header.StatePlan(a3), d0
	beq.w ok
	tst.w state.Header.Actions(a3, d0.l)
	beq.w ok
	movea.l a5, a0
	move.w d6, d0
	move.l d5, d1
	move.w d7, d2
	move.l a2, -(sp)
	movea.l a3, a2
	jsr state.commitInstruction
	movea.l (sp)+, a2
	beq.w ok
	cmpi.l #1, d0
	bne.w bad
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	move.w #1, BranchChanged
	bra.w ok
encodingFailed
	movea.l Session+session.State.Frame, a0
	move.l pkg.Context.Package(a2), Frame.InstructionFailurePackage(a0)
	lea Frame.InstructionDiagnostic(a0), a0
	jsr encoding.copyFailureDiagnostic
	bra.w bad
compoundUpdate
	jsr mutable.update
	bra.w ordinaryDeclaration
mutableDeclaration
	jsr mutable.execute
	bra.w ordinaryDeclaration
structDeclaration
	moveq #0, d0
	move.b -3(a0), d0
	jsr constants.execute
	bra.w ordinaryDeclaration
constant
	.ASSEMBLY_FAILURE_STAGE FailureStage, #15
	movem.l a0-a3, -(sp)
	movea.l a0, a1
	movea.l 4(sp), a3
	lea RepeatState+repetition.State.Guard, a0
	jsr guards.declaration
	movem.l (sp)+, a0-a3
	bne.w bad
	moveq #DECLARATION_VALUE, d7
	move.w pkg.Context.ExpressionPolicy(a2), -(sp)
	movea.l Frame.DeclarationProof(a5), a3
	cmpa.w #0, a3
	beq.w constantPolicy
	move.l a0, -(sp)
	addq.l #5, a0
	jsr (a3)
	movea.l (sp)+, a0
	bne.w constantPolicy
	moveq #DECLARATION_ABSOLUTE, d7
	bclr #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
constantPolicy
	moveq #0, d0
	move.b -3(a0), d0
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w constantInitial
	tst.w SizingReplay
	beq.w constantInitial
	jsr constants.replay
	bra.w restorePolicy
constantInitial
	jsr constants.execute
restorePolicy
	move.w (sp)+, pkg.Context.ExpressionPolicy(a2)
	tst.w SourceTracking
	beq.w declarationDone
	tst.l d0
	bne.w done
	bsr.w finalizeDeclaration
	bne.w done
	jsr constants.observeSource
	bne.w done
	bra.w declarationFinalized
ordinaryDeclaration
	moveq #DECLARATION_VALUE, d7
declarationDone
	tst.l d0
	bne.w done
	bsr.w finalizeDeclaration
	bne.w done
declarationFinalized
	bsr.w listDeclaration
	bne.w done
	tst.l RepeatState+repetition.State.ScopeContext
	beq.w done
	move.l d7, d0
	bsr.w observeDeclaration
	bra.w done
directive
	.ASSEMBLY_FAILURE_STAGE FailureStage, #16
	addq.l #1, a0
	bsr.w name
	bne.w bad
	.ASSEMBLY_FAILURE_STAGE FailureName, d0
	cmp.w pkg.Header.FillDirective(a3), d0
	beq.w fillDirective
	cmp.w pkg.Header.AlignDirective(a3), d0
	beq.w align
	cmpi.w #source.CHECKED_DATA_QUALIFIER, d1
	beq.w fixedWidthDirective
	tst.l d1
	bne.w bad
	cmp.w pkg.Header.ErrorDirective(a3), d0
	beq.w errorDirective
	cmp.w pkg.Header.WarningDirective(a3), d0
	beq.w warningDirective
	cmp.w pkg.Header.CpuDirective(a3), d0
	beq.w cpu
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w fixedWidthDirective
	cmp.w pkg.Header.OrgDirective(a3), d0
	beq.w origin
	cmp.w pkg.Header.EndDirective(a3), d0
	beq.w end
	cmp.w pkg.Header.DsDirective(a3), d0
	beq.w reserveByteCount
	cmp.w pkg.Header.ResDirective(a3), d0
	beq.w reserve
	cmp.w pkg.Header.EmitDirective(a3), d0
	beq.w packedData
fixedWidthDirective
	moveq #1, d6
	cmp.w pkg.Header.ByteDirective(a3), d0
	beq.w data
	moveq #2, d6
	cmp.w pkg.Header.WordDirective(a3), d0
	beq.w data
	moveq #4, d6
	cmp.w pkg.Header.LongDirective(a3), d0
	beq.w data
	tst.l d1
	bne.w bad
	; Before placement, data width must depend only on the prepared statement.
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w bad
	move.l a4, -(sp)
	move.w pkg.Context.ExpressionPolicy(a2), -(sp)
	tst.w SourceTracking
	beq.w stateReady
	bset #pkg.SOURCE_PROVISIONAL_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
stateReady
	lea expr.evaluate, a4
	exg a2, a3
	jsr state.apply
	exg a2, a3
	move.w (sp)+, pkg.Context.ExpressionPolicy(a2)
	movea.l (sp)+, a4
	tst.l d0
	bne.w bad
	tst.l d1
	beq.w ok
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	tst.w Session+session.State.Growing
	bne.w bad
	move.w #1, BranchChanged
	bra.w ok
warningDirective
	; Provisional sizing must not diagnose a branch that later becomes inactive.
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w ok
	movea.l a0, a5  ; precise authored string anchor for listing diagnostics
	jsr payloads.errorLiteral
	bne.w bad
	movea.l a0, a1
	move.l d1, d2
	bsr.w warn
	bra.w done
errorDirective
	; Sizing may visit a provisional branch before a forward selector settles.
	; Report the authored error during the final, strict traversal.
	jsr payloads.errorLiteral
	bne.w bad
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w ok
	lea ErrorMessage, a4
	move.l d1, d2
copyError
	tst.l d2
	beq.w errorReady
	move.b (a0)+, (a4)+
	subq.l #1, d2
	bra.w copyError
errorReady
	movea.l Session+session.State.Frame, a0
	move.l a3, Frame.InstructionFailurePackage(a0)
	lea Frame.InstructionDiagnostic(a0), a0
	move.l #ErrorMessage, pkg.DiagnosticResult.Text(a0)
	bset #pkg.DIAGNOSTIC_LITERAL_BIT, d1
	move.w d1, pkg.DiagnosticResult.Prefix(a0)
	clr.w pkg.DiagnosticResult.Suffix(a0)
	bra.w bad
fillDirective
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	beq.w bad
	tst.l d1
	beq.w packedData
	cmpi.w #source.FILL_LITERAL_QUALIFIER, d1
	bne.w bad
packedData
	bsr.w emitData
	bra.w done
cpu
	bsr.w name
	bne.w bad
	tst.l d1
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	cmp.w pkg.Header.CpuName(a3), d0
	beq.w resetCpu
	move.l d0, d5
	tst.w BranchState+branches.State.Deferred
	beq.w switchCpu
	lea BranchState, a0
	jsr branches.provisional
	bne.w ok  ; no target effect on a provisionally visited arm
switchCpu
	movea.l Session+session.State.SwitchPackage, a4
	cmpa.w #0, a4
	beq.w bad
	move.l d5, d0
	jsr (a4)
	bne.w bad
	cmpa.w #0, a1
	beq.w bad
	cmp.w pkg.Header.CpuName(a1), d5
	bne.w bad
	movea.l a1, a3
	move.l a3, pkg.Context.Package(a2)
	move.l a3, Session+session.State.ActivePackage
	bsr.w releaseSizingWidths
	movea.l a3, a0
	jsr candidateRanges.prepare
resetCpu
	movem.l a2, -(sp)
	movea.l a3, a2
	jsr state.reset
	movem.l (sp)+, a2
	bra.w done
origin
	; A movable image has no owned absolute-origin recipe. Its consumer may
	; preserve alignment separately, but must not silently freeze a PC reset.
	btst #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	bne.w bad
	lea SectionState, a4
	; Outside a fragment, section entry/exit already saves/restores this ambient
	; PC. The presence of placed sections does not own an outside origin.
	tst.w sections.State.Active(a4)
	bne.w bad
	movea.l a2, a6
	bsr.w layoutScalar
	movea.l a6, a2
	tst.l d0
	bne.w bad
	tst.l d2
	bne.w bad
	tst.l pkg.Context.High(a2)
	bne.w bad
	; A zero high word admits the complete unsigned address domain. Negative
	; scalar values have a nonzero high word and were rejected above.
	cmpa.l a1, a0
	bne.w bad
	cmp.l pkg.Header.MaxAddress(a3), d1
	bhi.w bad
	; Flat source addresses may move in either direction. Final initialized
	; emissions carry their own address; output owns gaps and later overwrites.
	; A reservation before this origin must not migrate to the new address.
	clr.l PendingFlatGap
	move.l d1, pkg.Context.Pc(a2)
	move.l d1, RepeatState+repetition.State.ConditionPc
	moveq #listing.EQU, d0
	bsr.w listNumeric
	bra.w done
end
	cmpa.l a1, a0
	bne.w bad
	moveq #2, d0
	bra.w done
align
	move.w d1, d7
	beq.w alignmentHead
	cmpi.w #source.FILL_LITERAL_QUALIFIER, d7
	bne.w bad
alignmentHead
	; An image consumer must own the alignment constraint, never frozen padding.
	movea.l Session+session.State.Frame, a6
	tst.l Frame.Aligned(a6)
	bne.w alignmentOwned
	btst #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	bne.w bad
alignmentOwned
	moveq #0, d5
	movea.l a2, a6
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	bne.w evaluateAlignment
	; The frozen base must preserve padding from the initial unplaced sweep.
	; A growing prefix admits only alignment boundaries without address inputs.
	tst.l Session+session.State.AcquisitionPlace
	beq.w bad
	moveq #0, d1
	move.w pkg.Context.CurrentSection(a2), d1
	jsr hunkrefs.sectionBase
	bne.w bad
	move.l d1, d5
evaluateAlignment
	bsr.w alignmentScalar
	bne.w bad
	tst.l d1
	ble.w bad
	move.l d1, d6
	subq.l #1, d6
	move.l d6, d0
	and.l d1, d0
	bne.w bad
	move.l d5, d0
	and.l d6, d0
	bne.w bad
	cmpa.l a1, a0
	beq.w gapAlignment
	bsr.w filledAlignment
	bra.w done
gapAlignment
	tst.w d7
	bne.w bad
	moveq #0, d4
	moveq #0, d5
	moveq #1, d0  ; list the source reservation
	bsr.w emitAlignment
	bra.w done
reserveByteCount
	movea.l a2, a6
	bsr.w layoutScalar
	movea.l a6, a2
	tst.l d0
	bne.w bad
	tst.l d2
	bne.w bad
	tst.l pkg.Context.High(a2)
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	moveq #listing.RESERVE, d0
	bsr.w listNumeric
	bne.w done
	move.l d1, d0
	bsr.w reserveDataBytes
	bra.w done
reserve
	bsr.w name
	bne.w bad
	tst.l d1
	bne.w bad
	moveq #1, d6
	cmp.w pkg.Header.ByteDirective(a3), d0
	beq.w reserveCount
	moveq #2, d6
	cmp.w pkg.Header.WordDirective(a3), d0
	beq.w reserveCount
	moveq #4, d6
	cmp.w pkg.Header.LongDirective(a3), d0
	bne.w bad
reserveCount
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #4, (a0)+
	bne.w bad
	movea.l a2, a6
	bsr.w layoutScalar
	movea.l a6, a2
	tst.l d0
	bne.w bad
	tst.l d2
	bne.w bad
	tst.l pkg.Context.High(a2)
	bne.w bad
	moveq #0, d5
	cmpa.l a1, a0
	beq.w reserveSize
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #1+source.NUMBER_BYTES, d0
	bne.w bad
	cmpi.b #4, (a0)+
	bne.w bad
	cmpi.b #2, (a0)
	bne.w bad
	tst.l source.NumberToken.Value(a0)
	bne.w bad
	moveq #1, d5
reserveSize
	move.l d1, d0
	mulu.l d6, d0
	bvs.w bad
	move.l d0, d1
	moveq #listing.RESERVE, d0
	bsr.w listNumeric
	bne.w done
	move.l d1, d0
	tst.l d5
	beq.w bssReserve
	cmpi.w #sections.KIND_BSS, SectionState+sections.State.ActiveKind
	beq.w bssReserve
	; Unlike an address gap, the zero fallback owns its flat edges too.
	suba.l a0, a0
	bsr.w emitBytes
	bra.w done
bssReserve
	bsr.w reserveSectionBytes
	bra.w done
data
	move.w d1, d7  ; zero or CHECKED_DATA_QUALIFIER for the complete list
	move.l pkg.Context.Pc(a2), DataPc
dataValueStart
	clr.l DataStatement.Handled(sp)
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #source.TOKEN_BINARY_BYTES, (a0)
	beq.w dataBinary
	cmpi.b #3, (a0)
	bne.w dataExpression
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d1
	move.b 1(a0), d1
	move.l d1, d5
	addq.l #2, d5
	cmp.l d5, d0
	blo.w bad
	movea.l a0, a5
	adda.l d5, a5  ; source continuation survives encoding buffer ownership
	lea 2(a0), a4
	tst.w d7
	bne.w checkedString
	movem.l a1-a3, -(sp)
	movea.l a4, a1
	lea TextState, a0
	jsr stringProvider.encode
	movea.l a1, a4
	movem.l (sp)+, a1-a3
	bne.w bad
	tst.l d1
	beq.w bad
	cmpi.l #1, d1
	beq.w dataStringScalar
	bra.w stringBytes
checkedString
	; A checked byte list concatenates decoded bytes before text encoding.
	cmpi.w #1, d6
	bne.w bad
	tst.l d1
	beq.w bad
stringBytes
	move.l d1, d0
	movea.l a4, a0
	bsr.w emitBytes
	bne.w bad
	movea.l a5, a0
	bra.w dataNext
dataStringScalar
	moveq #0, d1
	move.b (a4), d1
	movea.l a5, a0
	bra.w dataEmitValue
dataBinary
	; Binary inclusion is initialized byte data, independent of text state.
	cmpi.w #1, d6
	bne.w bad
	jsr payloads.binary
	bne.w bad
	movea.l a0, a5
	adda.l d2, a5
	tst.b source.BinaryBytesToken.Length(a0)
	bne.w inlineData
	bsr.w emitExtent
	bne.w bad
	movea.l a5, a0
	bra.w dataNext
inlineData
	adda.l #source.BinaryBytesToken.Payload, a0
	move.l d1, d0
	bsr.w emitBytes
	bne.w bad
	movea.l a5, a0
	bra.w dataNext

dataExpression
	; Private captured text has direct-literal data semantics. Ordinary typed
	; strings stay on the shared scalar evaluator and package-endian packer.
	; Keep the exact compiled operand boundary before borrowing its descriptor.
	movem.l a0-a3, -(sp)
	bsr.w dataStringSymbol
	cmpi.l #1, d0
	beq.w ordinaryDataOperand
	tst.l d0
	bne.w invalidDataOperand
	movea.l a0, a5
	tst.w d7
	beq.w encodeCaptured
	movea.l a1, a4
	movem.l (sp)+, a0-a3
	bra.w checkedString
encodeCaptured
	lea TextState, a0
	jsr stringProvider.encode
	movea.l a1, a4
	movem.l (sp)+, a0-a3
	bne.w bad
	tst.l d1
	bne.w dataSymbolBytes
	movea.l a5, a0  ; unresolved sizing placeholder emits no bytes
	bra.w dataNext
dataSymbolBytes
	cmpi.l #1, d1
	beq.w dataStringScalar
	bra.w stringBytes
invalidDataOperand
	movem.l (sp)+, a0-a3
	bra.w bad
ordinaryDataOperand
	movem.l (sp)+, a0-a3
	.ASSEMBLY_FAILURE_STAGE FailureStage, #FAILURE_DATA_EVALUATION
	movea.l a0, a5
	move.l a2, -(sp)
	move.l pkg.Context.Pc(a2), -(sp)
	move.l DataPc, pkg.Context.Pc(a2)
	; The optional private owner may handle only its exact recognized scalar.
	; Its returned cursor/value follow ExprVM; ordinary sessions leave it zero.
	movea.l Session+session.State.Frame, a6
	movea.l Frame.DataExpression(a6), a6
	cmpa.w #0, a6
	beq.w ordinaryDataExpression
	move.l DataEvaluation.Pc(sp), d0  ; actual field PC, before the directive-PC substitution
	jsr (a6)
	cmpi.l #DATA_UNHANDLED, d0
	beq.w ordinaryDataExpression
	cmpi.l #DATA_HANDLED, d0
	beq.w ownedDataExpression
	moveq #DATA_INVALID, d0
	bra.w dataExpressionEvaluated
ownedDataExpression
	move.l #1, DataEvaluation.Handled(sp)
	moveq #0, d0
	bra.w dataExpressionEvaluated
ordinaryDataExpression
	jsr expr.evaluate
dataExpressionEvaluated
	movea.l DataEvaluation.Context(sp), a2
	move.l (sp)+, pkg.Context.Pc(a2)
	addq.l #4, sp
	tst.l d0
	bne.w bad
	tst.l d2
	beq.w dataValue
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	; Fixed-width unresolved data reserves layout in pass one. Its provisional
	; value and incomplete section provenance cannot prove range or relocation.
	moveq #0, d1
	bra.w dataEmitValue
dataValue
	tst.w d7
	beq.w ordinaryDataValue
	; Only settled values can prove the signed/unsigned field range. Keep
	; D1 and A5 intact for relocation classification and addend formation.
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w dataRangeOk
	bsr.w checkDataRange
	bne.w bad
	bra.w dataRangeOk
ordinaryDataValue
	; Shared data directives narrow to low u32, then to their output width.
	; Only byte truncation warns; .emit has its separate strict unit checks.
	cmpi.w #1, d6
	bne.w dataRangeOk
	cmpi.l #255, d1
	bls.w dataRangeOk
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w dataRangeOk
	bsr.w warnByte
	bne.w bad
dataRangeOk
	tst.l DataStatement.Handled(sp)
	bne.w dataEmitValue
	.ASSEMBLY_FAILURE_STAGE FailureStage, #FAILURE_DATA_RELOCATION
	bsr.w markDataReloc
	bne.w bad
dataEmitValue
	movea.l a0, a5
	lea DataBytes, a4
	move.l d6, d5
	tst.w pkg.Header.LittleEndian(a3)
	beq.w bigEndian
littleLoop
	move.b d1, (a4)+
	lsr.l #8, d1
	subq.w #1, d5
	bne.w littleLoop
	bra.w dataReady
bigEndian
	move.l d6, d4
	subq.l #1, d4
	lsl.l #3, d4
bigLoop
	move.l d1, d3
	lsr.l d4, d3
	move.b d3, (a4)+
	subi.l #8, d4
	subq.w #1, d5
	bne.w bigLoop
dataReady
	.ASSEMBLY_FAILURE_STAGE FailureStage, #FAILURE_DATA_EMISSION
	lea DataBytes, a0
	move.l d6, d0
	bsr.w emitBytes
	tst.l d0
	bne.w bad
	movea.l a5, a0
dataNext
	cmpa.l a1, a0
	beq.w ok
	cmpi.b #4, (a0)+
	bne.w bad
	bra.w dataValueStart
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #4, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; statement

; A0=successful declaration token,A2=Context. Listing observes the selected
; scalar value at execution time, independently of the later symbol footer.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
listDeclaration	.block
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w good
	movem.l d1/a1, -(sp)
	movea.l Session+session.State.Frame, a1
	tst.l Frame.Listing(a1)
	beq.w unlisted
	moveq #0, d1
	move.w source.NameToken.Id(a0), d1
	lsl.l #3, d1
	movea.l pkg.Context.Values(a2), a1
	move.l exprvm.Value.Low(a1, d1.l), d1
	moveq #listing.EQU, d0
	bsr.w listNumeric
	bra.w done
unlisted
	moveq #0, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
good
	moveq #0, d0
	rts
	.bend  ; listDeclaration

; A0=next record,A5=Frame. Record the final traversal's loop transition.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
listRepetition	.block
	movem.l d1/a0, -(sp)
	move.l a0, d1
	sub.l Frame.Records(a5), d1
	move.l Frame.RecordOffset(a5), d0
	movea.l Frame.Listing(a5), a0
	jsr listing.loopTransition
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; listRepetition

; A4=inactive record,D6=extent,A5=Frame,A6=context. D0/CCR=status.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
listInactiveRepetition	.block
	movem.l d1-d2/a0/a2, -(sp)
	movea.l a4, a0
	movea.l a6, a2
	jsr repetition.loopRole
	move.l Frame.RecordOffset(a5), d1
	move.l d1, d2
	add.l d6, d2
	movea.l Frame.Listing(a5), a0
	jsr listing.inactiveLoop
	movem.l (sp)+, d1-d2/a0/a2
	tst.l d0
	rts
	.bend  ; listInactiveRepetition

; A4=successful layout control,A5=Frame,D7=pass. Record the source fragment,
; whose listing name can differ from its mapped emission destination.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
listSection	.block
	cmpi.w #2, d7
	bne.w good
	moveq #0, d1
	cmpi.b #sections.CONTROL_END_SECTION, source.LayoutRecord.Opcode(a4)
	beq.w observe
	cmpi.b #sections.CONTROL_SECTION, source.LayoutRecord.Opcode(a4)
	beq.w opened
	cmpi.b #sections.CONTROL_LOGICAL_SECTION, source.LayoutRecord.Opcode(a4)
	bne.w good
opened
	move.w SectionState+sections.State.HunkFragment, d1
	addq.l #1, d1
observe
	movea.l Frame.Listing(a5), a0
	move.l Frame.RecordOffset(a5), d0
	jmp listing.observeSection
good
	moveq #0, d0
	rts
	.bend  ; listSection

; D0=listing status,D1=auxiliary value,A2=Context. Observe only final facts.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
listNumeric	.block
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w good
	movem.l d1-d3/a0-a1, -(sp)
	movea.l Session+session.State.Frame, a1
	movea.l Frame.Listing(a1), a0
	cmpa.w #0, a0
	beq.w unlisted
	move.l d1, d2
	move.l d0, d1
	move.l Frame.RecordOffset(a1), d0
	move.l pkg.Context.Pc(a2), d3
	jsr listing.observeNumeric
	bra.w done
unlisted
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
good
	moveq #0, d0
	rts
	.bend  ; listNumeric

; D0=declaration event,A0=successful name token,A1=end,A2=Context.
; Discovery's pinned callback sees BEGIN_SWEEP/LABEL. Output collects
; successful declarations and updates in the selected final sweep only.
; D0/CCR=status, other registers preserved.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
observeDeclaration	.block
	movem.l d1-d4/a0-a4, -(sp)
	move.l d0, d4
	movea.l a0, a3
	movea.l a2, a4
	movea.l Session+session.State.DeclarationObserver, a2
	cmpi.l #DECLARATION_VALUE, d4
	bhs.w outputFacts
	cmpa.w #0, a2
	beq.w checkOutput
	movea.l Session+session.State.Frame, a0
	tst.l d4
	beq.w begin
	bsr.w declarationFacts
	bra.w discover
begin
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
discover
	jsr (a2)
	bne.w done
checkOutput
	tst.l d4
	beq.w good
outputFacts
	move.l RepeatState+repetition.State.ScopeContext, d0
	beq.w good
	movea.l d0, a0
	bsr.w declarationFacts
	move.l d2, d0
	move.l d3, d1
	exg a1, a3
	movea.l a4, a2
	moveq #0, d2
	cmpi.l #DECLARATION_ABSOLUTE, d4
	seq d2
	cmpi.l #DECLARATION_DISPLAY_ADDRESS, d4
	bne.w symbolValue
	moveq #symbolRows.OBSERVE_DISPLAY_ADDRESS, d2
symbolValue
	jsr symbolRows.observe
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d4/a0-a4
	tst.l d0
	rts
	.bend  ; observeDeclaration

; A3=name token. D1=id,D2=source offset,D3=exact source slot+1 (0 ambient).
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
declarationFacts	.block
	moveq #0, d1
	move.w source.NameToken.Id(a3), d1
	move.l a0, -(sp)
	movea.l Session+session.State.Frame, a0
	move.l Frame.RecordOffset(a0), d2
	movea.l (sp)+, a0
	moveq #0, d3
	tst.w SectionState+sections.State.Active
	beq.w done
	move.w SectionState+sections.State.HunkFragment, d3
	addq.w #1, d3
done
	rts
	.bend  ; declarationFacts

; A5=Frame,D0=scope timing. Skipped records observe lexical namespaces only.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
observeScopes	.block
	movem.l d1/a0, -(sp)
	move.l d0, d1
	movea.l RepeatState+repetition.State.ScopeContext, a0
	move.l Frame.RecordOffset(a5), d0
	jsr symbolRows.scopes
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; observeScopes

; D6.W=head,A2=Context. D0/CCR=0 absent,1 action,2 invalid.
; Other registers retained, including an optional borrowed encoding result.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
instructionMayChange	.block
	move.l a2, -(sp)
	movea.l pkg.Context.Package(a2), a2
	move.w d6, d0
	jsr state.mayChange
	movea.l (sp)+, a2
	rts
	.bend  ; instructionMayChange

; A0=successful declaration name,A2=Context. Availability stays owned by the
; declaration evaluator; this records only completion at this source position.
; D0/CCR=status; other registers preserved. Standalone scalar contexts may omit
; the value owner and therefore have no assembly stability epoch.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
finalizeDeclaration	.block
	movem.l d1-d2/a0, -(sp)
	moveq #0, d1
	move.w source.NameToken.Id(a0), d1
	movea.l pkg.Context.Owner(a2), a0
	move.l a0, d0
	beq.w done
	moveq #1, d2
	jsr values.setFinalized
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; finalizeDeclaration

; D1=low-u32 byte value,A5=compiled operand. Dispatch the final-pass warning
; and retain it for the active listing visit. D0/CCR=status; others preserved.
warnByte	.block
	movem.l d2/a1, -(sp)
	suba.l a1, a1
	moveq #0, d2
	bsr.w warn
	movem.l (sp)+, d2/a1
	tst.l d0
	rts
	.bend  ; warnByte

; A1=optional literal,D2=literal bytes,A5=operand anchor. Final-pass event
; the callback borrows text and the listing owns its copy for publication.
; D0/CCR=status; other registers preserved.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
warn	.block
	movem.l d1-d2/a0-a1/a4, -(sp)
	movea.l Session+session.State.Frame, a0
	addq.l #1, Frame.Warnings(a0)
	bcs.w bad
	movea.l Frame.Warn(a0), a4
	move.l a4, d0
	beq.w capture
	jsr (a4)
	tst.l d0
	bne.w done
	movea.l Session+session.State.Frame, a0
capture
	tst.l Frame.Listing(a0)
	beq.w done
	move.l a5, d1
	sub.l Frame.Records(a0), d1
	bcs.w bad
	move.l Frame.RecordOffset(a0), d0
	movea.l Frame.Listing(a0), a0
	jsr listing.observeWarning
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1/a4
	tst.l d0
	rts
	.bend  ; warn

; A0/A1=bounded count or geometry expression,A2=Context. Same ABI as
; expr.evaluate. An unresolved link target cannot set the layout size.
; @opforge-owner: opforge.assembler.layout.assembly
; @opforge-role: delegation
layoutScalar	.block
	tst.w RepeatState+repetition.State.OpenImports
	beq.w evaluate
	jsr hunkrefs.importFree
	beq.w evaluate
	rts
evaluate
	jmp expr.evaluate
	.bend  ; layoutScalar

; Translate package-VM absolute-long output fixups to section-offset Hunk
; records. Instruction bytes and their fixup offsets came from the selected
; package program; no opcode or operand spelling is interpreted here.
; A0=borrowed encoding.Result,A2=Context,D5=instruction bytes,A5=output.
; Preserves caller registers. Instruction(A0=Frame,A4=normalized Result,
; D1=PC,D2=section,D3=length) runs only
; after final selected Hunk instruction proof succeeds; D0/CCR=status.
markInstructionRelocs	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	tst.w pkg.Context.Relocatable(a2)
	beq.w good
	lea SectionState, a4
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w good
	tst.w sections.State.HunkSelected(a4)
	beq.w good
	moveq #0, d6
	move.w encoding.Result.Vm+execution.Result.FixupCount(a6), d6
	cmpi.w #hunkrefs.STATUS_CLEAR, encoding.Result.SourceStatus(a6)
	beq.w countReady
	cmpi.w #hunkrefs.STATUS_SECTION, encoding.Result.SourceStatus(a6)
	bne.w bad
	moveq #0, d0
	move.w encoding.Result.Vm+execution.Result.PositionProofCount(a6), d0
	moveq #0, d1
	move.w encoding.Result.Vm+execution.Result.PositionProofTarget(a6), d1
	tst.l d0
	beq.w absoluteOnly
	; Every executed positional field must cancel the same sole section source.
	; Multiplicity is safe here; module replay still requires one exact field.
	cmpi.l #execution.POSITION_PROOF_MULTIPLE, d0
	bhi.w bad
	; Each absolute field still owns a separate relocation. The
	; positional field must account for the one remaining source.
	moveq #0, d3
	move.w encoding.Result.SourceCount(a6), d3
	sub.l d6, d3
	cmpi.l #1, d3
	bne.w bad
	; Projection binds an opaque target directly to its canonical section.
	; The package VM proved cancellation; it never interprets this identity.
	move.w d1, d2
	moveq #0, d3
	move.w sections.State.HunkCurrent(a4), d3
	addq.w #1, d3
	cmp.w d3, d2
	bne.w bad
	bra.w countReady
absoluteOnly
	tst.l d6
	bne.w countReady
	; A package may describe one signed external field whose displacement
	; has already been range-checked and emitted by the selected recipe.
	movea.l Session+session.State.Frame, a0
	cmpi.w #UNIT_CODE, Frame.ObjectSections(a0)
	blo.w bad
	cmpi.w #1, encoding.Result.SourceCount(a6)
	bne.w bad
	move.l OperandBase, d1
	jsr hunkrefs.baseSection
	bne.w bad
	subq.l #1, d1
	cmpi.l #source.LINKLIB_FIRST_TARGET, d1
	blo.w bad
	movea.l pkg.Context.Package(a2), a0
	move.l d5, d0
	jsr objectFields.externalWord
	bne.w bad
	add.l pkg.Context.Pc(a2), d2
	bcs.w bad
	moveq #0, d0
	move.w sections.State.HunkCurrent(a4), d0
	movea.l Session+session.State.Frame, a0
	movea.l Frame.AddReloc(a0), a1
	cmpa.w #0, a1
	beq.w bad
	move.l d5, -(sp)
	moveq #1<<OUTPUT_RELOC_WORD_BIT, d5
	jsr (a1)
	move.l (sp)+, d5
	tst.l d0
	bne.w bad
	bra.w instructionReady
countReady
	moveq #0, d7
nextFixup
	cmp.l d6, d7
	bhs.w instructionReady
	move.l d7, d0
	lsl.l #2, d0
	move.l encoding.Result.FixupOffsets(a6, d0.l), d1
	move.l encoding.Result.FixupAddends(a6, d0.l), d4
	move.l d7, d0
	add.w d0, d0
	lea encoding.Result.FixupWidths(a6), a0
	cmpi.w #4, 0(a0, d0.w)
	bne.w bad
	moveq #0, d3
	lea encoding.Result.FixupTargets(a6), a0
	move.w 0(a0, d0.w), d3
	move.l d1, d2
	addq.l #4, d2
	bcs.w bad
	cmp.l d5, d2
	bhi.w bad
	move.l d1, -(sp)  ; package field offset
	move.l d4, -(sp)  ; encoded absolute address
	move.l d3, d1
	jsr hunkrefs.sectionBase
	bne.w fixupBad
	move.l (sp)+, d4
	; Instruction fixups permit signed addends represented in the long field.
	sub.l d1, d4
	move.l d3, -(sp)  ; canonical target section
	move.l d4, d1
	move.l d7, d0
	movea.l a6, a0
	jsr encoding.patchOutputFixup
	bne.w targetBad
	move.l d4, d3  ; retain normalized addend after package patch
	move.l (sp)+, d4
	subq.l #1, d4
	move.l (sp)+, d2
	add.l pkg.Context.Pc(a2), d2
	bcs.w bad
	moveq #0, d1
	move.w sections.State.HunkCurrent(a4), d1
	addq.l #1, d1
	jsr hunkrefs.sectionBase
	bne.w bad
	sub.l d1, d2
	bcs.w bad
	move.l d4, d1
	move.l d3, d4
	move.l #hunkrefs.NO_BASE, d3
	; A private artifact consumer additionally needs the source identity. The
	; ordinary Hunk writer keeps its existing section/addend callback contract.
	movea.l Session+session.State.Frame, a0
	tst.l Frame.Instruction(a0)
	beq.w identityReady
	move.l d7, d0
	lsl.l #2, d0
	lea encoding.Result.FixupIdentities(a6), a0
	move.l 0(a0, d0.l), d3
identityReady
	moveq #0, d0
	move.w sections.State.HunkCurrent(a4), d0
	movea.l Session+session.State.Frame, a0
	movea.l Frame.AddReloc(a0), a1
	cmpa.w #0, a1
	beq.w bad
	move.l d5, -(sp)
	moveq #0, d5
	movea.l pkg.Context.Package(a2), a3
	tst.w pkg.Header.LittleEndian(a3)
	beq.w instructionFlags
	bset #OUTPUT_RELOC_LITTLE_BIT, d5
instructionFlags
	jsr (a1)
	move.l (sp)+, d5
	tst.l d0
	bne.w bad
	addq.l #1, d7
	bra.w nextFixup
	; Keep the bounded fixup stack balanced on every validation failure.
targetBad
fixupBad
	addq.l #4, sp
	addq.l #4, sp
	bra.w bad
instructionReady
	movea.l Session+session.State.Frame, a0
	movea.l Frame.Instruction(a0), a1
	cmpa.w #0, a1
	beq.w good
	move.l pkg.Context.Pc(a2), d1
	moveq #0, d2
	move.w sections.State.HunkCurrent(a4), d2
	move.l d5, d3
	movea.l a6, a4
	jsr (a1)
	tst.l d0
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; markInstructionRelocs

; Classify shared DATA expressions after the caller evaluates their scalar value.
; Same-section address differences are absolute; one surviving section base
; requires a long and records its section relocation only in pass two.
; A5=expression start,A1=bounded end,A2=Context,D6=unit bytes. D0/CCR=status.
; D1 returns the normalized scalar; other registers are preserved.
; AddReloc receives D3=original affine identity,D4=normalized addend
; alongside D0=source section,D1=target section,D2=field offset,D5=flags.
; ExprVM evaluation and unresolved handling stay caller-owned.
markDataReloc	.block
	movem.l d1-d7/a0-a6, -(sp)
	tst.w pkg.Context.Relocatable(a2)
	beq.w good
	lea SectionState, a4
	tst.w sections.State.HunkSelected(a4)
	bne.w classify
	; Omitted sections only need supported long addends for their listing.
	cmpi.w #4, d6
	bne.w good
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w good
	movea.l Session+session.State.Frame, a0
	tst.l Frame.Listing(a0)
	beq.w good
classify
	movea.l a5, a0
	jsr hunkrefs.affineTarget
	cmpi.l #hunkrefs.STATUS_CLEAR, d0
	beq.w good
	cmpi.l #hunkrefs.STATUS_SECTION, d0
	bne.w bad
	cmpi.w #4, d6
	bne.w bad
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w good
	move.l d1, d3  ; exact affine identity before canonical section binding
	jsr hunkrefs.baseSection
	bne.w bad
	move.l d1, d7
	jsr hunkrefs.sectionBase
	bne.w bad
	move.l (sp), d2  ; caller's evaluated scalar
	sub.l d1, d2
	bcs.w bad
	move.l d2, (sp)  ; returned value is now section relative
	moveq #0, d5
	tst.w sections.State.HunkSelected(a4)
	bne.w dataEndian
	tst.w sections.State.FlatRequested(a4)
	beq.w good
	bset #OUTPUT_RELOC_FLAT_ONLY_BIT, d5
dataEndian
	movea.l pkg.Context.Package(a2), a3
	tst.w pkg.Header.LittleEndian(a3)
	beq.w dataFlags
	bset #OUTPUT_RELOC_LITTLE_BIT, d5
dataFlags
	move.l d2, d4
	moveq #0, d1
	move.w sections.State.HunkCurrent(a4), d1
	addq.l #1, d1
	jsr hunkrefs.sectionBase
	bne.w failedReloc
	move.l pkg.Context.Pc(a2), d2
	sub.l d1, d2
	bcs.w failedReloc
	move.l d7, d1
	subq.l #1, d1
	moveq #0, d0
	move.w sections.State.HunkCurrent(a4), d0
	movea.l Session+session.State.Frame, a0
	movea.l Frame.AddReloc(a0), a1
	cmpa.w #0, a1
	beq.w failedReloc
	jsr (a1)
	tst.l d0
	bne.w failedReloc
good
	moveq #0, d0
	bra.w done
bad
	tst.w sections.State.HunkSelected(a4)
	beq.w good  ; listing an omitted expression preserves its ordinary value
failedReloc
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; markDataReloc

; Consume one bounded identifier token. D0=u16 ID, D1=u8 qualifier, A0 advances.
; CCR signals failure; on failure D0=-1. Other registers preserved.
name	.block
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	blo.w fail
	cmpi.b #1, (a0)
	bhi.w fail
	moveq #0, d0
	move.w 1(a0), d0
	moveq #0, d1
	move.b 3(a0), d1
	addq.l #4, a0
	cmp.l d0, d0  ; explicit successful CCR, independent of the numeric ID
	rts
fail
	moveq #-1, d0
	rts
	.bend  ; name

	.include "data_reserve.i"
	.include "sizing_widths.i"
	.include "fragments.i"
	.include "object_link.i"

; D0=padding count,A2=Context. Flat address gaps are uninitialized; placed
; section payloads retain initialized padding, as in Rust's section replay.
; Bin/Hunk storage stays zero-filled. D0/CCR=status; other registers preserved.
; An already-aligned statement is a no-op.
emitGap	.block
	tst.l d0
	beq.w done
	movem.l d1/a0-a1, -(sp)
	movea.l Session+session.State.Frame, a1
	move.l Frame.Emitted(a1), d1
	tst.w SectionState+sections.State.Mode
	bne.w sectionPadding
	clr.l Frame.Emitted(a1)
sectionPadding
	suba.l a0, a0
	bsr.w emitBytes
	move.l d1, Frame.Emitted(a1)
	movem.l (sp)+, d1/a0-a1
done
	tst.l d0
	rts
	.bend  ; emitGap

; A0=initialized bytes (zero means initialized zero-fill),D0=count,A2=Context.
; Updates PC and Used; only pass two copies output.
; D0=status; other registers preserved. CCR reflects D0.
emitBytes	.block
	movem.l d1-d4/a0-a3, -(sp)
	tst.l d0
	beq.w noPendingGap
	tst.l PendingFlatGap
	beq.w noPendingGap
	movem.l d0/a0, -(sp)
	move.l PendingFlatGap, d0
	clr.l PendingFlatGap
	sub.l d0, pkg.Context.Pc(a2)
	bsr.w emitGap
	movem.l (sp)+, d0/a0
	bne.w fail
noPendingGap
	movea.l a0, a3
	move.l d0, d4
	lea SectionState, a0
	movea.l a2, a1
	jsr sections.checkEmit
	bne.w fail
	movea.l a3, a0
	move.l d4, d0
	movea.l Session+session.State.Frame, a3
	move.l Frame.Used(a3), d1
	lea SectionState, a1
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a1)
	bne.w ordinaryOffset
	movem.l d0/a0-a1, -(sp)
	movea.l a1, a0
	movea.l a2, a1
	jsr sections.routeHunk
	movem.l (sp)+, d0/a0-a1
	bne.w fail
	tst.w d2
	beq.w unselectedEmit
	bra.w routedOffset
ordinaryOffset
	move.l Frame.Used(a3), d1
routedOffset
	move.l Frame.Used(a3), d2
	add.l d0, d2
	bcs.w fail
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w capacityReady
	cmp.l Frame.Capacity(a3), d2
	bhi.w fail
	move.l d1, d4
	add.l d0, d4
	bcs.w fail
	cmp.l Frame.Capacity(a3), d4
	bhi.w fail
capacityReady
	move.l pkg.Context.Pc(a2), d3
	add.l d0, d3
	bcs.w fail
	movea.l pkg.Context.Package(a2), a1
	move.l d3, d4
	tst.l d0
	beq.w checked
	subq.l #1, d4
	cmp.l pkg.Header.MaxAddress(a1), d4
	bhi.w fail
checked
	; Passive numeric observation is requested only by artifact consumers.
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w observed
	tst.l d0
	beq.w observed
	move.l Frame.Emitted(a3), d4
	beq.w observed
	movem.l d0-d4/a0-a3, -(sp)
	movea.l d4, a1
	move.l d0, d3
	move.l d1, d2
	move.l pkg.Context.Pc(a2), d1
	move.l a0, d4  ; byte source, zero for initialized padding
	movea.l a3, a0
	jsr (a1)
	tst.l d0
	movem.l (sp)+, d0-d4/a0-a3
	bne.w fail
observed
	move.l d3, pkg.Context.Pc(a2)
	move.l d2, Frame.Used(a3)
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w ok
	tst.l d0
	beq.w ok
	tst.l Frame.Store(a3)
	beq.w resident
	; The caller supplied a random-access destination. It owns the
	; same section offsets as the in-memory buffer, including padding.
	movea.l Frame.Store(a3), a1
	jsr (a1)
	bra.w done
resident
	movea.l Frame.Output(a3), a1
	adda.l d1, a1
	move.l a0, d3
	beq.w zeroCopy
copy
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copy
ok
	moveq #0, d0
	bra.w done
zeroCopy
	clr.b (a1)+
	subq.l #1, d0
	bne.w zeroCopy
	bra.w ok
unselectedEmit
	; Omitted payload still executes with a section-local PC and symbol state.
	move.l pkg.Context.Pc(a2), d3
	add.l d0, d3
	bcs.w fail
	move.l d3, pkg.Context.Pc(a2)
	bra.w ok
fail
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; emit

	.include "capture_locals.i"
	.include "data_strings.i"
	.include "data_emit.i"
	.align 2
	.endsection
	.endmodule
