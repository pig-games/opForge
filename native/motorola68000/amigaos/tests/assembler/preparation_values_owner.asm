; Preparation owner reservation, snapshot reset and durable ownership proof.
; @opforge-owner: opforge.tests.assembler.preparation_values_owner
.module opforge.tests.assembler.preparation_values_owner
.cpu 68020
.use opforge.assembler.symbols.scopes as scopes
.use opforge.assembler.symbols.scope_layout as layout
.use opforge.assembler.symbols.preparation_values as preparation
.use opforge.assembler.values.values as values
.use opforge.assembler.values.structs as structs
.use opforge.packages.format as pkg
.include "memory_telemetry.i"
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
	.MEMORY_PHASE #0
	jsr cases
	move.l d0, -(sp)
	lea StabilityOwner, a0
	jsr values.release
	lea Scope, a0
	jsr scopes.release
	lea ExportBefore, a0
	jsr values.release
	lea ExportAfter, a0
	jsr values.release
	.MEMORY_PHASE #3
	move.l (sp)+, d0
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
	.MEMORY_SAVE DosBase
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
; Owner status routines preserve all non-status registers and the stack.
OWNER_CALL	.macro routine, failure
	movem.l d1-d7/a0-a6, Before
	move.l sp, SavedSp
	jsr .routine
	move.w ccr, CallFlags
	move.l d0, CallStatus
	movem.l d1-d7/a0-a6, After
	move.l sp, d0
	cmp.l SavedSp, d0
	bne.w invalid
	lea Before, a0
	lea After, a1
	moveq #13, d0
compare
	move.l (a0)+, d1
	cmp.l (a1)+, d1
	bne.w invalid
	dbra d0, compare
	; The documented CCR must agree with the returned status.
	move.w CallFlags, d0
	andi.w #4, d0
	tst.l CallStatus
	beq.w zero
	tst.w d0
	bne.w invalid
	bra.w valid
zero
	tst.w d0
	beq.w invalid
valid
	movea.l SavedSp, sp
	movem.l Before, d1-d7/a0-a6
	move.l CallStatus, d0
	tst.l d0
	bra.w done
invalid
	movea.l SavedSp, sp
	movem.l Before, d1-d7/a0-a6
	moveq #1, d0
	bra.w .failure
done
.endmacro
; Local execution, eager immutable proof, nonlocal binding proxy, reset/grow,
; bounds, and no-epoch behavior share the existing ABI/CCR owner assertion.
stabilityCases	.block
	lea StabilityOwner, a0
	moveq #3, d0
	.OWNER_CALL values.init, bad
	moveq #0, d1
	jsr values.getFinalized
	bne.w bad
	cmpi.l #1, d2
	bne.w bad
	.OWNER_CALL values.configureStability, bad
	moveq #0, d1
	.OWNER_CALL values.markLocal, bad
	moveq #1, d1
	.OWNER_CALL values.markLocal, bad
	lea StabilityDefined, a1
	moveq #2, d2
	.OWNER_CALL values.beginStability, bad
	moveq #0, d1
	jsr values.getFinalized
	bne.w bad
	tst.l d2
	bne.w bad
	moveq #1, d1
	jsr values.getFinalized
	bne.w bad
	cmpi.l #1, d2
	bne.w bad
	moveq #2, d1
	jsr values.getFinalized
	bne.w bad
	cmpi.l #1, d2  ; nonlocal proxy has no own available cell
	bne.w bad
	moveq #0, d1
	moveq #1, d2
	.OWNER_CALL values.setFinalized, bad
	jsr values.getFinalized
	bne.w bad
	cmpi.l #1, d2
	bne.w bad
	moveq #5, d0
	.OWNER_CALL values.growSymbols, bad
	jsr values.getFinalized
	bne.w bad
	cmpi.l #1, d2
	bne.w bad
	moveq #4, d1
	jsr values.getFinalized
	bne.w bad
	cmpi.l #1, d2  ; new incoming ID defaults stable in an active epoch
	bne.w bad
	moveq #0, d1
	moveq #2, d2
	.OWNER_CALL values.beginStability, bad
	jsr values.getFinalized
	bne.w bad
	tst.l d2
	bne.w bad
	moveq #5, d1
	jsr values.getFinalized
	beq.w bad  ; bounded ID domain, without altering another packed cell
	move.l #65536, d0
	.OWNER_CALL values.growSymbols, bad
	move.l #65535, d1
	moveq #0, d2
	.OWNER_CALL values.setFinalized, bad
	jsr values.getFinalized
	bne.w bad
	tst.l d2
	bne.w bad
	move.l #65536, d1
	jsr values.getFinalized
	beq.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; stabilityCases

BASE = 100
INITIAL = 32
; The 33rd binding grows numeric snapshot storage. In the copied fault image,
; that allocation fails once, before any lexical ID or spelling is published.
cases	.block
	bsr.w stabilityCases
	bne.w bad
	lea Scope, a0
	moveq #BASE, d0
	moveq #0, d1
	jsr scopes.begin
	bne.w bad
	moveq #0, d6
next
	bsr.w bindIndex
	bne.w bad
	addq.l #1, d6
	cmpi.l #INITIAL, d6
	blo.w next
	lea Scope+layout.VALUE_STATE, a0
	moveq #BASE, d0
	moveq #INITIAL, d1
	moveq #BASE, d7
	move.l #$12345678, d2
	moveq #-1, d3
	moveq #values.SCALAR, d4
	moveq #1, d5
	.OWNER_CALL preparation.setKnown, bad
	bne.w bad
	; Capacity alone never authorizes a cell outside the caller's live bounds.
	moveq #BASE, d0
	moveq #0, d1
	.OWNER_CALL preparation.setKnown, bad
	beq.w bad
	bsr.w checkFirst
	bne.w bad
	lea Scope+layout.VALUE_STATE, a0
	.OWNER_CALL preparation.begin, bad
	beq.w bad
	bsr.w checkFirst
	bne.w bad
	moveq #BASE, d0
	moveq #INITIAL, d1
	move.l #BASE+INITIAL, d7
	jsr preparation.known
	beq.w bad
	; Reject identity overflow independently of the later allocation fault.
	lea Scope+layout.VALUE_STATE, a0
	move.l #65536, d0
	moveq #BASE, d1
	.OWNER_CALL preparation.reserve, bad
	beq.w bad
	bsr.w checkFirst
	bne.w bad
	; An empty request still requires a representable absolute base.
	lea Scope+layout.VALUE_STATE, a0
	moveq #0, d0
	move.l #65536, d1
	.OWNER_CALL preparation.reserve, bad
	beq.w bad
	bsr.w checkFirst
	bne.w bad
	bsr.w bindIndex
	tst.l ExpectedFailure
	beq.w positive
	tst.l d0
	beq.w bad
	lea Scope, a0
	jsr scopes.count
	cmpi.l #BASE+INITIAL, d0
	bne.w bad
	bsr.w checkFirst
	bne.w bad
	; A failed reserve is retryable, with the same next dense identity.
	bsr.w bindIndex
positive
	tst.l d0
	bne.w bad
	cmpi.l #BASE+INITIAL, d1
	bne.w bad
	lea Scope, a0
	jsr scopes.count
	cmpi.l #BASE+INITIAL+1, d0
	bne.w bad
	bsr.w checkFirst
	bne.w bad
	bsr.w durableSnapshots
	bne.w bad
	; Clear/release/begin is reusable and carries no prior known availability.
	lea Scope, a0
	jsr scopes.release
	moveq #BASE, d0
	moveq #0, d1
	jsr scopes.begin
	bne.w bad
	moveq #0, d6
	bsr.w bindIndex
	bne.w bad
	lea Scope+layout.VALUE_STATE, a0
	moveq #BASE, d0
	moveq #1, d1
	moveq #BASE, d7
	jsr preparation.known
	bne.w bad
	tst.l d4
	bne.w bad
	jsr preparation.parameterView
	bne.w bad
	tst.l d1
	bne.w bad
	tst.l d2
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
.bend  ; cases
; Verify the externally visible cell, including both scalar halves, after
; rejection, growth and allocation failure; owner storage is never inspected.
checkFirst	.block
	lea Scope+layout.VALUE_STATE, a0
	moveq #BASE, d0
	moveq #INITIAL, d1
	moveq #BASE, d7
	jsr preparation.known
	bne.w bad
	cmpi.l #$12345678, d1
	bne.w bad
	cmpi.l #-1, d2
	bne.w bad
	tst.l d3
	bne.w bad
	cmpi.l #1, d4
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
.bend  ; checkFirst
; Equal compound parameter installs rewind their temporary copy. Snapshot reset
; clears availability while durable parameter bytes and schema export remain valid.
durableSnapshots	.block
	lea Scope+layout.VALUE_STATE, a0
	jsr preparation.knownOwner
	lea ListCells, a1
	moveq #2, d0
	moveq #16, d1
	jsr values.appendList
	bne.w bad
	move.l d2, d6
	lea Scope+layout.VALUE_STATE, a0
	moveq #BASE, d0
	moveq #INITIAL+1, d1
	moveq #BASE+1, d5
	moveq #0, d2
	moveq #0, d3
	moveq #values.LIST, d4
	.OWNER_CALL preparation.storeParameter, bad
	bne.w bad
	moveq #BASE, d0
	moveq #1, d3
	.OWNER_CALL preparation.storeParameter, bad
	bne.w bad
	jsr preparation.parameterBytes
	cmpi.l #pkg.PARAMETER_BYTES+24, d0
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	lea ParameterSnapshot, a1
	.OWNER_CALL preparation.copyParameters, bad
	bne.w bad
	; A schema belongs to the snapshot owner but survives its reset.
	jsr preparation.knownOwner
	moveq #BASE, d0
	moveq #4, d1
	suba.l a1, a1
	moveq #0, d3
	moveq #0, d4
	jsr structs.appendSeed
	bne.w bad
	tst.l d2
	bne.w bad
	moveq #0, d1
	jsr structs.captureReplaySeed
	bne.w bad
	lea ExportBefore, a0
	move.l #BASE+INITIAL+1, d0
	jsr values.init
	bne.w bad
	lea Scope+layout.VALUE_STATE, a0
	lea ExportBefore, a1
	.OWNER_CALL preparation.exportSeeds, bad
	bne.w bad
	lea ExportBefore, a0
	bsr.w checkSchema
	bne.w bad
	lea Scope+layout.VALUE_STATE, a0
	.OWNER_CALL preparation.clearSnapshots, bad
	bne.w bad
	moveq #BASE, d0
	moveq #INITIAL+1, d1
	moveq #BASE, d7
	jsr preparation.known
	bne.w bad
	tst.l d4
	bne.w bad
	moveq #BASE, d0
	moveq #INITIAL+1, d1
	moveq #BASE+1, d7
	jsr preparation.known
	bne.w bad
	tst.l d4
	bne.w bad
	jsr preparation.parameterBytes
	cmpi.l #pkg.PARAMETER_BYTES+24, d0
	bne.w bad
	lea ParameterAfter, a1
	.OWNER_CALL preparation.copyParameters, bad
	bne.w bad
	lea ParameterSnapshot, a1
	lea ParameterAfter, a2
	moveq #pkg.PARAMETER_BYTES+24-1, d0
compareParameter
	move.b (a1)+, d1
	cmp.b (a2)+, d1
	bne.w bad
	dbra d0, compareParameter
	jsr preparation.parameterView
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	cmpi.l #24, d2
	bne.w bad
	cmpi.w #BASE+1, pkg.Parameter.Id(a1)
	bne.w bad
	cmpi.w #values.LIST, pkg.Parameter.Kind(a1)
	bne.w bad
	move.l pkg.Parameter.Low(a1), d1
	jsr preparation.parameterRecord
	bne.w bad
	cmpi.l #values.LIST, values.Record.Kind(a1)
	bne.w bad
	cmpi.l #2, values.Record.Count(a1)
	bne.w bad
	cmpi.l #7, values.HEADER_BYTES(a1)
	bne.w bad
	cmpi.l #9, values.HEADER_BYTES+values.ELEMENT_BYTES(a1)
	bne.w bad
	lea ExportAfter, a0
	move.l #BASE+INITIAL+1, d0
	jsr values.init
	bne.w bad
	lea Scope+layout.VALUE_STATE, a0
	lea ExportAfter, a1
	.OWNER_CALL preparation.exportSeeds, bad
	bne.w bad
	lea ExportAfter, a0
	bsr.w checkSchema
	rts
bad
	moveq #1, d0
	rts
.bend  ; durableSnapshots
; Materialize an exported schema through the public specialized value API.
checkSchema	.block
	moveq #BASE, d1
	jsr structs.materializeNominal
	bne.w bad
	move.l d2, d1
	jsr values.view
	bne.w bad
	cmpi.l #values.STRUCT_TYPE, values.Record.Kind(a1)
	bne.w bad
	tst.l values.Record.Count(a1)
	bne.w bad
	cmpi.l #BASE, values.StructRecord.Nominal(a1)
	bne.w bad
	cmpi.l #4, values.StructRecord.Size(a1)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
.bend  ; checkSchema
; D6=index. D0/CCR=status,D1=ID. Clobbers D2-D3/A0-A1; keeps D4-D7/A2-A6.
bindIndex	.block
	move.w d6, d2
	lea Name+1, a0
	lea Hex, a1
	moveq #3, d3
hexDigit
	rol.w #4, d2
	move.w d2, d0
	andi.w #15, d0
	move.b 0(a1, d0.w), (a0)+
	dbra d3, hexDigit
	lea Name, a0
	lea Scope, a1
	moveq #5, d0
	jsr scopes.bind
	rts
.bend  ; bindIndex
.endsection
.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "Work:preparation-values-owner.bin", 0
Result	.byte $5a
Name	.byte "n0000"
Hex	.byte "0123456789ABCDEF"
.align 4
ExpectedFailure	.long 0
ListCells	.long 7, 0, 9, 0
.endsection
.section data, kind=data
StabilityDefined	.byte 1, 2, 0, 0, 0
.endsection

.section bss, kind=bss
.align 4
StabilityOwner	.res byte, values.OWNER_BYTES
Scope	.res byte, scopes.SCRATCH_BYTES
ExportBefore	.res byte, values.OWNER_BYTES
ExportAfter	.res byte, values.OWNER_BYTES
ParameterSnapshot	.res byte, pkg.PARAMETER_BYTES+24
ParameterAfter	.res byte, pkg.PARAMETER_BYTES+24
Before	.res long, 14
After	.res long, 14
SavedSp	.res long, 1
CallStatus	.res long, 1
CallFlags	.res word, 1
.align 4
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
.endsection
.output "preparation-values-owner.hunk", format=hunk, sections=entry, code, data, bss
.endmodule
