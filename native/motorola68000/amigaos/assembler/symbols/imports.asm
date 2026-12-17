; Preparation-only module aliases and origin-specific qualified reference IDs.
; @opforge-owner: opforge.assembler.symbols.imports
	.module opforge.assembler.symbols.imports
	.cpu 68020
	.include "../../debug/telemetry_macros.i"
	.include "../../debug/binding_telemetry.i"
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.memory as memory
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.preparation_values as prep
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.prepare.sections as sections
	.use opforge.assembler.prepare.expression as expression
	.use opforge.packages.format as pkg
	.use opforge.assembler.source.records as source
	.use opforge.assembler.symbols.bindings as bindings
	.use opforge.assembler.values.values as values
	.use opforge.assembler.values.structs as structs
	.use opforge.vm.exprvm.assignment as assignment
	.include "../../debug/hotspot_telemetry.i"
	.pub
Item	.struct
Target	.word ?
Qualifier	.word ?
Selected	.word ?
Unqualified	.word ?
Next	.word ?
Flags	.word ?  ; parser-owned spelling exposure facets, never inferred from names
MapRows	.word ?  ; exact rows of this import; zero is an explicit empty map
.endstruct
Selection	.struct
Name	.word ?
Alias	.word ?
Next	.word ?
StatementOnly	.word ?  ; dots are literal in a statement keyword, never a value path
.endstruct
ITEM_BYTES = Item.MapRows+2
EXPLICIT_QUALIFIER = 1
EXPLICIT_QUALIFIER_BIT = 0
SELECTION_BYTES = Selection.StatementOnly+2
COUNT = 0
RECORD_LIMIT = 65535; word links are index+1; zero remains the empty link
HEADS = 2
HEADS_POINTER = HEADS+memory.Block.Pointer
ITEMS = HEADS+memory.Block.Used+4
ITEMS_POINTER = ITEMS+memory.Block.Pointer
SELECTED_COUNT = ITEMS+memory.Block.Used+4
SELECTIONS = SELECTED_COUNT+2
SELECTIONS_POINTER = SELECTIONS+memory.Block.Pointer
PROXIES = SELECTIONS+memory.Block.Used+4
PARAM_BYTES = pkg.PARAMETER_BYTES
	.priv
RouteRow	.struct
Name	.long ?
Owner	.word ?  ; zero marks an invalid cache row
Count	.word ?  ; import append generation
Alias	.word ?  ; Item ordinal+1; zero means completed no-alias route
.endstruct
ROUTE_ROWS = 256
ROUTE_ROW_BYTES = RouteRow.Alias+2
ROUTES = PROXIES+256*2
; Each append-only selection chain has a unique nonzero head. A collision
; in the table or in the mask only requires another complete lookup.
; Each low five-bit initial has a byte of possible lengths modulo eight.
; ASCII case changes neither coordinate. Both dimensions can collide, so
; a set bit always leaves exact name and ambiguity checks to the scan.
FILTER_INITIALS = 32
LeafFilter	.struct
Head	.word ?
Mask	.res FILTER_INITIALS
	.endstruct
FILTER_BYTES = LeafFilter.Mask+FILTER_INITIALS
FILTER_ROWS = 16
FILTERS = ROUTES+ROUTE_ROWS*ROUTE_ROW_BYTES
	.pub
SCRATCH_BYTES = FILTERS+FILTER_ROWS*FILTER_BYTES
PROXY = 8
PARAMETER_CLAIMED = $40; import-owned complete incoming parameter-set claim
	.priv
UseLocal	.struct
StatementOnly	.word ?
Flags	.long ?
Sections	.long ?
MapRows	.long ?
	.endstruct
USE_LOCAL_BYTES = UseLocal.MapRows+4
PARAMETER_SEEN_BYTES = (pkg.PARAMETER_LIMIT+31)/32*4
ParameterLocal	.struct
Count	.long ?
Seen	.res PARAMETER_SEEN_BYTES
.endstruct
PARAMETER_LOCAL_BYTES = ParameterLocal.Seen+PARAMETER_SEEN_BYTES
; Caller-owned lexical views and spelling buffers. This outer frame sits above
; each routine's saved registers and existing locals; no borrowed cache view escapes.
ImportsLocal	.struct
EntryA	.res records.ENTRY_BYTES
EntryB	.res records.ENTRY_BYTES
IndexA	.long ?
IndexB	.long ?
NameA	.res layout.NAME_BYTES
NameB	.res layout.NAME_BYTES
.endstruct
CAPTURE_LOCAL_BYTES = ImportsLocal.IndexA+4
INVALIDATE_LOCAL_BYTES = ImportsLocal.IndexA+4
LINE_LOCAL_BYTES = ImportsLocal.NameB+layout.NAME_BYTES
QUALIFICATION_LOCAL_BYTES = ImportsLocal.IndexA+4
REFERENCE_LOCAL_BYTES = ImportsLocal.NameA+layout.NAME_BYTES
SELECTED_LOCAL_BYTES = ImportsLocal.NameB+layout.NAME_BYTES
FINISH_LOCAL_BYTES = ImportsLocal.IndexA+4
TEMPLATE_LOCAL_BYTES = ImportsLocal.IndexA+4
VALIDATE_LOCAL_BYTES = ImportsLocal.IndexA+4
RESOLVE_MODE = ImportsLocal.NameB+layout.NAME_BYTES
RESOLVE_PATH = RESOLVE_MODE+4
RESOLVE_FIRST = RESOLVE_PATH+4
RESOLVE_LOCAL_BYTES = RESOLVE_FIRST+4
TEMPLATE_PROBE = records.NAMESPACE_TEMPLATE|$100
TEMPORARY_PROXY = 2
	.pub
RESOLVED_LOOKUP = 2; binder performed a read-only lookup; skip dependency admission
	.priv
RESOLVE_CACHE_BIT = 0
RESOLVE_ADMISSION_BIT = 1
RESOLVE_TEMPLATE_CHECK_BIT = 2
TEMPLATE_EXPORT_ABSENT = 2
NEEDS_SPELLING = 3
PARAMETERS_LOCAL_BYTES = ImportsLocal.NameB+layout.NAME_BYTES
CLAIM_LOCAL_BYTES = ImportsLocal.IndexA+4
SEED_LOCAL_BYTES = ImportsLocal.IndexA+4
SCOPED_LOCAL_BYTES = ImportsLocal.NameB+layout.NAME_BYTES
EXPRESSION_LOCAL_BYTES = ImportsLocal.IndexA+4
WILDCARD_LOCAL_BYTES = ImportsLocal.NameB+layout.NAME_BYTES
IMPORT_VIEW_SAVED_BYTES = 4*4
SAVED_POINTER_BYTES = 4
NAMESPACE_BYTES = 2
PROXY_FLAGS_BYTES = 2
EXPRESSION_COPY_HEADER_BYTES = 4
CAPTURE_SAVED_BYTES = 14*4
INVALIDATE_SAVED_BYTES = 7*4
LINE_SAVED_BYTES = 14*4
QUALIFICATION_SAVED_BYTES = 14*4
REFERENCE_SAVED_BYTES = 14*4
SELECTED_SAVED_BYTES = 10*4
FINISH_SAVED_BYTES = 14*4
TEMPLATE_SAVED_BYTES = 13*4
VALIDATE_SAVED_BYTES = 5*4
RESOLVE_SAVED_BYTES = 11*4
PARAMETERS_SAVED_BYTES = 12*4
CLAIM_SAVED_BYTES = 7*4
SEED_SAVED_BYTES = 14*4
SCOPED_SAVED_BYTES = 12*4
EXPRESSION_SAVED_BYTES = 11*4
WILDCARD_SAVED_BYTES = 10*4
; Offsets include the caller's saved registers and current private stack locals.
; Each copy has its own retained index; helpers may acquire other lexical pages.
IMPORT_ENTRY	.macro ownerArg, sourceIndexArg, outputArg, entrySlotArg, indexSlotArg, failureArg
	movem.l d0-d1/a0-a1, -(sp)
	move.l .sourceIndexArg, d0
	move.l d0, .indexSlotArg+IMPORT_VIEW_SAVED_BYTES(sp)
	lea layout.LEXICAL_STATE(.ownerArg), a0
	lea .entrySlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1
	jsr lexical.readEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w .failureArg
	lea .entrySlotArg(sp), .outputArg
.endmacro
IMPORT_PUBLISH	.macro ownerArg, entrySlotArg, indexSlotArg, failureArg
	movem.l d0-d1/a0-a1, -(sp)
	move.l .indexSlotArg+IMPORT_VIEW_SAVED_BYTES(sp), d0
	lea layout.LEXICAL_STATE(.ownerArg), a0
	lea .entrySlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1
	jsr lexical.writeEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w .failureArg
.endmacro
; Expression probes keep a variable-size token copy below their fixed frame.
; Its leading longword is the current allocation size. These variants retain
; that explicit bias while acquiring the same caller-owned Entry view.
IMPORT_DYNAMIC_ENTRY	.macro ownerArg, sourceIndexArg, outputArg, entrySlotArg, indexSlotArg, failureArg
	movem.l d0-d1/a0-a1, -(sp)
	move.l .sourceIndexArg, d0
	move.l IMPORT_VIEW_SAVED_BYTES(sp), d1
	lea .indexSlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1
	adda.l d1, a1
	move.l d0, (a1)
	lea layout.LEXICAL_STATE(.ownerArg), a0
	lea .entrySlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1
	adda.l d1, a1
	jsr lexical.readEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w .failureArg
	move.l d0, -(sp)
	move.l EXPRESSION_COPY_HEADER_BYTES(sp), d0
	lea .entrySlotArg+EXPRESSION_COPY_HEADER_BYTES(sp), .outputArg
	adda.l d0, .outputArg
	move.l (sp)+, d0
.endmacro
IMPORT_DYNAMIC_PUBLISH	.macro ownerArg, entrySlotArg, indexSlotArg, failureArg
	movem.l d0-d1/a0-a1, -(sp)
	move.l IMPORT_VIEW_SAVED_BYTES(sp), d1
	lea .indexSlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1
	adda.l d1, a1
	move.l (a1), d0
	lea layout.LEXICAL_STATE(.ownerArg), a0
	lea .entrySlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1
	adda.l d1, a1
	jsr lexical.writeEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w .failureArg
.endmacro
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=fresh/released import scratch. D0/CCR=status; other registers preserved.
; Owned blocks must be released before clearing their descriptors.
begin	.block
	tst.l ITEMS_POINTER(a0)
	bne.w live
	tst.l SELECTIONS_POINTER(a0)
	bne.w live
	movem.l d1/a0, -(sp)
	move.w #SCRATCH_BYTES/2-1, d1
clear
	clr.w (a0)+
	dbra d1, clear
	movem.l (sp)+, d1/a0
	moveq #0, d0
	rts
live
	moveq #1, d0
	rts
	.bend  ; begin

; A0=import state,D0=minimum row count. D0/CCR=status; others kept.
; Stored links are indices, never row pointers. Borrowed rows cannot survive
; growth of their own owner; reload ITEMS_POINTER/SELECTIONS_POINTER afterward.
reserveItems	.block
	movem.l d1/a0, -(sp)
	lea ITEMS(a0), a0
	moveq #ITEM_BYTES, d1
	bsr.w reserveRows
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; reserveItems

; A0=import state,D0=minimum selection count. Same ownership/status contract.
reserveSelections	.block
	movem.l d1/a0, -(sp)
	lea SELECTIONS(a0), a0
	moveq #SELECTION_BYTES, d1
	bsr.w reserveRows
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; reserveSelections
	.include "import_dependencies.i"

; A0=import state,D0=minimum identity slots. D0/CCR=status; others kept.
reserve	.block
	cmpi.l #65535, d0
	bhi.w bad
	movem.l d1/a0, -(sp)
	add.l d0, d0
	move.l d0, d1
	lea HEADS(a0), a0
	jsr memory.reserve
	bne.w done
	cmp.l memory.Block.Used(a0), d1
	bls.w done
	move.l d1, memory.Block.Used(a0)
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; reserve

; A0=import state. Release every owned per-identity block; registers kept.
release	.block
	bsr.w clearRoutes
	move.l d0, -(sp)
	move.l a0, -(sp)
	lea ITEMS(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea SELECTIONS(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	clr.w COUNT(a0)
	clr.w SELECTED_COUNT(a0)
	lea HEADS(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp)+, a0
	move.l (sp)+, d0
	rts
	.bend  ; release

	.pub
; A0=normalized writer record,A1=scope state. Retain assignments known at this
; source position. Bound identities preserve lexical scope and shadowing.
; The expression VM handles typed values; labels and forward values remain unknown.
; D0/CCR=status; other registers preserved.
captureValue	.block
	suba.w #CAPTURE_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	; Known snapshots remain keyed by their lexical source IDs. Keeping
	; local assignments here also serves first-pass unit/conditional consumers.
	moveq #0, d0
	move.b (a0), d0  ; source.RecordHeader.Length
	addq.w #1, d0
	cmpi.w #source.DECLARATION_HEADER_BYTES+1, d0
	blo.w constantOk
	cmpi.b #source.TOKEN_NAME_MAX, source.DeclarationRecord.Name+source.NameToken.Kind(a0)
	bhi.w constantOk
	cmpi.b #source.TOKEN_STRUCT_DECLARATION, source.DeclarationRecord.Marker(a0)
	beq.w typeValue
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, source.DeclarationRecord.Marker(a0)
	beq.w scalarValue
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, source.DeclarationRecord.Marker(a0)
	beq.w scalarValue
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, source.DeclarationRecord.Marker(a0)
	beq.w scalarValue
	cmpi.b #source.TOKEN_UPDATE_FIRST, source.DeclarationRecord.Marker(a0)
	blo.w constantOk
	cmpi.b #source.TOKEN_UPDATE_LAST, source.DeclarationRecord.Marker(a0)
	bls.w updateValue
	bra.w constantOk
updateValue
	movea.l a0, a1
	adda.l d0, a1
	movea.l a0, a5
	moveq #0, d7
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d7
	moveq #0, d5
	move.b source.DeclarationRecord.Marker(a0), d5
	subi.w #source.TOKEN_UPDATE_FIRST, d5
	move.l d7, d0
	sub.w layout.State.Base(a6), d0
	bcs.w constantOk
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w constantOk
	; Deferred or repeated records have no single preparation-time value.
	move.w layout.State.LoopDepth(a6), d1
	cmp.w layout.State.MaterializedLoops(a6), d1
	bne.w constantUnknown
	tst.w layout.State.Deferred(a6)
	bne.w constantUnknown
	move.l d0, d6
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+CAPTURE_SAVED_BYTES, ImportsLocal.IndexA+CAPTURE_SAVED_BYTES, lexicalFailed
	move.w records.Entry.Flags(a0), d2
	andi.w #records.MUTABLE, d2
	beq.w constantUnknown
	bsr.w knownLocal
	bne.w constantUnknown
	tst.l d4
	beq.w constantUnknown
	tst.l d3
	bne.w constantUnknown
	move.l d2, d4
	move.l d1, d6
	lea source.DeclarationRecord.Rhs(a5), a0
	bsr.w evaluateValue
	bne.w constantUnknown
	tst.l d3
	bne.w constantUnknown
	move.l d1, d3
	move.l d2, d0
	move.l d6, d1
	move.l d4, d2
	move.l d0, d4
	move.l d5, d0
	jsr assignment.apply
	bne.w constantUnknown
	moveq #0, d3
	bra.w storeValue
typeValue
	moveq #0, d7
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d7
	cmpi.l #source.DECLARATION_HEADER_BYTES+4, d0
	bne.w constantUnknown
	move.l source.DeclarationRecord.Rhs(a0), d1
	movea.l a6, a0
	adda.l #layout.VALUE_STATE, a0
	jsr prep.knownOwner
	jsr structs.materialize
	tst.l d0
	bne.w constantUnknown
	move.l d2, d1
	moveq #0, d2
	moveq #values.STRUCT_TYPE, d3
	bra.w storeValue

scalarValue
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, source.DeclarationRecord.Marker(a0)
	bne.w scalarMetadataReady
	move.l a0, -(sp)
	moveq #0, d1
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d1
	sub.w layout.State.Base(a6), d1
	bcs.w scalarMetadataInvalid
	andi.l #$ffff, d1
	cmp.w layout.State.Count(a6), d1
	bhs.w scalarMetadataInvalid
	.IMPORT_ENTRY a6, d1, a0, ImportsLocal.EntryA+CAPTURE_SAVED_BYTES+4, ImportsLocal.IndexA+CAPTURE_SAVED_BYTES+4, lexicalMetadataFailed
	tst.w layout.State.Deferred(a6)
	beq.w markMutable
	; A deferred readonly replacement is retained solely for runtime rejection
	; if selected. It cannot invalidate or acquire mutable preparation ownership.
	move.w records.Entry.Flags(a0), d2
	andi.w #records.MUTABLE, d2
	beq.w deferredReadonly
markMutable
	ori.w #records.MUTABLE, records.Entry.Flags(a0)
	.IMPORT_PUBLISH a6, ImportsLocal.EntryA+CAPTURE_SAVED_BYTES+4, ImportsLocal.IndexA+CAPTURE_SAVED_BYTES+4, lexicalMetadataFailed
	movea.l (sp)+, a0
	bra.w scalarMetadataReady
deferredReadonly
	movea.l (sp)+, a0
	bra.w constantOk
scalarMetadataInvalid
	movea.l (sp)+, a0
	bra.w constantOk
scalarMetadataReady
	movea.l a0, a1
	adda.l d0, a1
	moveq #0, d7
	move.w source.DeclarationRecord.Name+source.NameToken.Id(a0), d7
	; A retained mutable assignment owns selection at runtime. Its replacement
	; may change this cell, so later preparation snapshots cannot assume its RHS.
	; Other declaration kinds retain their existing scoped preparation policy.
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, source.DeclarationRecord.Marker(a0)
	bne.w scalarExpression
	tst.w layout.State.Deferred(a6)
	bne.w constantUnknown
scalarExpression
	; Selected immutable ownership belongs to replay. A dormant candidate
	; neither probes its RHS nor replaces an earlier eager configuration cell.
	tst.w layout.State.Deferred(a6)
	bne.w constantOk
	lea source.DeclarationRecord.Rhs(a0), a0
	bsr.w evaluateValue
	bne.w constantUnknown
storeValue
	move.l d7, d0
	sub.w layout.State.Base(a6), d0
	bcs.w constantOk
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w constantOk
	moveq #1, d4
	bsr.w storeKnown
	bra.w constantDone
constantUnknown
	move.l d7, d0
	sub.w layout.State.Base(a6), d0
	bcs.w constantOk
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w constantOk
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
	bsr.w storeKnown
	bra.w constantDone
lexicalMetadataFailed
	movea.l (sp)+, a0
lexicalFailed
	moveq #1, d0
	bra.w constantDone
constantOk
	moveq #0, d0
constantDone
	movem.l (sp)+, d1-d7/a0-a6
	adda.w #CAPTURE_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; captureValue

; A0=normalized assignment,A1=scope. A possible conditional write makes an
; earlier mutable snapshot unavailable. Read-only snapshots retain their value.
; D0/CCR=status; other registers preserved.
invalidateMutable	.block
	suba.w #INVALIDATE_LOCAL_BYTES, sp
	movem.l d1-d3/a0-a3, -(sp)
	moveq #0, d1
	move.w source.NameToken.Id+4(a0), d1
	move.l d1, d3
	sub.w layout.State.Base(a1), d1
	bcs.w good
	cmp.w layout.State.Count(a1), d1
	bhs.w good
	move.l d1, d2
	.IMPORT_ENTRY a1, d2, a2, ImportsLocal.EntryA+INVALIDATE_SAVED_BYTES, ImportsLocal.IndexA+INVALIDATE_SAVED_BYTES, readFailed
	move.w records.Entry.Flags(a2), d2
	andi.w #records.MUTABLE, d2
	beq.w good
	movem.l d4-d7/a6, -(sp)
	movea.l a1, a6
	move.l d3, d7
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
	bsr.w storeKnown
	movem.l (sp)+, d4-d7/a6
	bra.w done
readFailed
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	adda.w #INVALIDATE_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; invalidateMutable

; A0=first .use target token,A1=scope,A2=ordinary binder callback.
; Resolve only its shared canonical module identity; no suffix, parameters or
; outgoing edge is executed. D0/CCR=status,D1=source module index+1;
; other registers preserved. The same primitive serves normal imports.line.
configurationTarget	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a1, a6
	movea.l a2, a5
	bsr.w boundModuleTarget
	bne.w done
	sub.w layout.State.Base(a6), d1
	bcs.w bad
	andi.l #$ffff, d1
	addq.l #1, d1
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; configurationTarget

; A0=name token,A1=caller NAME_BYTES buffer,A2=scope. D0/CCR=status,
; D1=spelling length. Share lexical extraction with the module import binder.
targetSpelling	.block
	movem.l a1-a2/a6, -(sp)
	movea.l a2, a6
	bsr.w tokenName
	bne.w done
	move.l d0, d1
	moveq #0, d0
done
	movem.l (sp)+, a1-a2/a6
	tst.l d0
	rts
	.bend  ; targetSpelling
; A0=first .use target,A1=scope,A2=binder. Admit an acquired import only
; when its provider is already prepared in this scope. Freeze that provider's
; configuration so the normal import parser can validate the complete suffix.
; D0/CCR=status; other registers preserved.
admitAcquired	.block
	movem.l d1-d2/a0, -(sp)
	bsr.w configurationTarget
	bne.w done
	cmp.w layout.MODULE_STATE+modules.State.Active(a1), d1
	beq.w bad
	cmp.w layout.State.Count(a1), d1
	bhi.w bad
	subq.l #1, d1
	add.l d1, d1
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a1), a0
	move.w 0(a0, d1.l), d2
	andi.w #modules.MODULE_ID, d2
	beq.w bad
	ori.w #PARAMETER_CLAIMED, 0(a0, d1.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; admitAcquired

	.priv
; A0=target token,A5=binder,A6=scope. Shared lexical target extraction and
; global binding. D0/CCR=status,D1=canonical source ID; caller supplies bounds.
boundModuleTarget	.block
	suba.w #layout.NAME_BYTES, sp
	movea.l sp, a1
	bsr.w tokenName
	bne.w done
	bsr.w globalBind
done
	adda.w #layout.NAME_BYTES, sp
	tst.l d0
	rts
	.bend  ; boundModuleTarget

; A6=scope,D6=active module. Synthetic template scopes are transparent
; for module imports. Explicit blocks and namespaces still own their scopes.
; D0/CCR=status; all other registers preserved.
moduleLevel	.block
	movem.l d1/a0-a1, -(sp)
	moveq #0, d1
	move.w layout.State.Current(a6), d1
	cmp.w d6, d1
	beq.w good
	suba.w #records.ENTRY_BYTES, sp
parent
	move.l d1, d0
	subq.l #1, d0
	bcs.w bad
	lea layout.LEXICAL_STATE(a6), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w bad
	btst #7, records.Entry.ScopeKind+1(a1)
	beq.w bad
	move.w records.Entry.Owner(a1), d1
	cmp.w d6, d1
	bne.w parent
	moveq #0, d0
	bra.w release
bad
	moveq #1, d0
release
	adda.w #records.ENTRY_BYTES, sp
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; moduleLevel

	.pub

; A0=.use token,A1=scope state,A2=binder callback,A3=section state,
; A4=record end.
; One or more selected names and an optional module alias; references stay separate.
; D0/CCR=status; other registers preserved.
line	.block
	suba.w #LINE_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #USE_LOCAL_BYTES, sp
	clr.l UseLocal.Flags(sp)
	move.l a3, UseLocal.Sections(sp)
	movea.l a1, a6
	movea.l a2, a5
	moveq #0, d6
	move.w layout.MODULE_STATE+modules.State.Active(a6), d6
	beq.w bad
	bsr.w moduleLevel
	bne.w bad
	addq.l #5, a0
	movea.l a0, a3
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #4, d0
	blo.w bad
	bsr.w boundModuleTarget
	bne.w bad
	move.l d1, d7
	sub.w layout.State.Base(a6), d7
	andi.l #$ffff, d7
	addq.l #4, a3
	movea.l a3, a0
	movea.l a6, a1
	movea.l UseLocal.Sections(sp), a2
	move.l d7, d0
	move.l d6, d1  ; active importing module, independent of lexical names
	jsr sections.importMap
	bne.w bad
	move.l d2, UseLocal.MapRows(sp)
	movea.l a3, a0
	bsr.w parameters
	bne.w bad
	moveq #0, d4  ; selected-name list head, zero means no selection
	moveq #0, d3  ; direct unqualified access
	cmpa.l a4, a3
	beq.w defaultQualifier
	cmpi.b #14, (a3)
	bne.w afterSelection
	addq.l #1, a3
	cmpa.l a4, a3
	bhs.w bad
	cmpi.b #20, (a3)
	bne.w selectedName
	addq.l #1, a3
	cmpa.l a4, a3
	bhs.w bad
	cmpi.b #15, (a3)
	bne.w bad
	addq.l #1, a3
	moveq #2, d3  ; wildcard direct availability
	bra.w afterSelection
selectedName
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #4, d0
	blo.w bad
	; tokenName returns the complete spelling for a qualified token.
	; Limit this extra syntax to the independent statement namespace.
	moveq #0, d0
	move.b source.NameToken.Qualifier(a3), d0
	move.w d0, UseLocal.StatementOnly(sp)
	movea.l a3, a0
	lea ImportsLocal.NameA+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w bad
	movea.l a0, a2
	move.l d0, d3
	move.l d7, d0
	lea ImportsLocal.NameB+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w entryName
	bne.w bad
	add.l d0, d3
	addq.l #1, d3
	cmpi.l #layout.NAME_BYTES-1, d3
	bhi.w bad
	lea layout.BUFFER(a6), a1
	move.l d0, d1
copyTarget
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w copyTarget
	move.b #'.', (a1)+
	movea.l a2, a0
	move.l d3, d1
	sub.l d0, d1
	subq.l #1, d1
copySelected
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w copySelected
	lea layout.BUFFER(a6), a0
	move.l d3, d0
	bsr.w globalBind
	bne.w bad
	sub.w layout.State.Base(a6), d1
	andi.l #$ffff, d1
	addq.w #1, d1
	move.w d1, d3  ; original selected target
	moveq #0, d5  ; exposed alias, zero keeps the original leaf
	addq.l #4, a3
	cmpa.l a4, a3
	bhs.w bad
	cmpi.b #1, (a3)
	bhi.w findSelection
	tst.b 3(a3)
	bne.w bad
	movea.l a3, a0
	lea ImportsLocal.NameA+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w bad
	cmpi.l #2, d0
	bne.w bad
	move.w (a0), d0
	ori.w #$2020, d0
	cmpi.w #$6173, d0  ; as
	bne.w bad
	addq.l #4, a3
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #4, d0
	blo.w bad
	tst.b 3(a3)
	bne.w bad
	movea.l a3, a0
	lea ImportsLocal.NameA+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w bad
	moveq #0, d5
	move.w 1(a3), d5
	sub.w layout.State.Base(a6), d5
	andi.l #$ffff, d5
	addq.w #1, d5
	addq.l #4, a3
findSelection
	lea layout.IMPORT_STATE(a6), a2
	move.l d4, d2
seenName
	tst.w d2
	beq.w appendName
	move.l d2, d0
	subq.w #1, d0
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a2), a0
	adda.l d0, a0
	cmp.w Selection.Name(a0), d3
	bne.w nextSeenName
	cmp.w Selection.Alias(a0), d5
	beq.w nextNameToken
nextSeenName
	moveq #0, d2
	move.w Selection.Next(a0), d2
	bra.w seenName
appendName
	moveq #0, d2
	move.w SELECTED_COUNT(a2), d2
	move.l d2, d0
	addq.l #1, d0
	movea.l a2, a0
	bsr.w reserveSelections
	bne.w bad
	move.l d2, d0
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a2), a0
	adda.l d0, a0
	move.w d3, Selection.Name(a0)
	move.w d5, Selection.Alias(a0)
	move.w d4, Selection.Next(a0)
	move.w UseLocal.StatementOnly(sp), Selection.StatementOnly(a0)
	move.l d2, d4
	addq.w #1, d4
	move.l d4, d0
	mulu.w #SELECTION_BYTES, d0
	move.l d0, SELECTIONS+memory.Block.Used(a2)
	move.w d4, SELECTED_COUNT(a2)
nextNameToken
	cmpa.l a4, a3
	bhs.w bad
	cmpi.b #4, (a3)
	beq.w anotherName
	cmpi.b #15, (a3)
	bne.w bad
	addq.l #1, a3
	moveq #1, d3
	bra.w afterSelection
anotherName
	addq.l #1, a3
	bra.w selectedName
afterSelection
	cmpa.l a4, a3
	beq.w defaultQualifier
	cmpi.w #2, d3
	beq.w bad  ; wildcard aliases are not supported
	move.l d4, d2
	lea layout.IMPORT_STATE(a6), a2
qualifiedSelection
	tst.w d2
	beq.w parseQualifier
	move.l d2, d0
	subq.w #1, d0
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a2), a0
	adda.l d0, a0
	tst.w Selection.Alias(a0)
	bne.w bad  ; per-item aliases expose direct names only
	moveq #0, d2
	move.w Selection.Next(a0), d2
	bra.w qualifiedSelection
parseQualifier
	move.l a4, d0
	sub.l a3, d0
	cmpi.l #8, d0
	bne.w bad
	tst.b 3(a3)
	bne.w bad
	movea.l a3, a0
	lea ImportsLocal.NameA+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w bad
	cmpi.l #2, d0
	bne.w bad
	move.w (a0), d0
	ori.w #$2020, d0
	cmpi.w #$6173, d0  ; as
	bne.w bad
	lea 4(a3), a0
	tst.b 3(a0)
	bne.w bad
	lea ImportsLocal.NameA+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w bad
	move.l #EXPLICIT_QUALIFIER, UseLocal.Flags(sp)
	moveq #0, d3
	bra.w qualifier
defaultQualifier
	cmpi.w #2, d3
	beq.w noQualifier
	tst.w d4
	bne.w noQualifier
	move.l d7, d0
	lea ImportsLocal.NameA+LINE_SAVED_BYTES+USE_LOCAL_BYTES(sp), a1
	bsr.w entryLeaf
	bne.w bad
	bra.w qualifier
noQualifier
	moveq #0, d5
	bra.w collisionStart
qualifier
	movea.l a6, a1
	jsr (a5)
	tst.l d0
	bne.w bad
	sub.w layout.State.Base(a6), d1
	andi.l #$ffff, d1
	move.l d1, d5
collisionStart
	lea layout.IMPORT_STATE(a6), a4
	move.l d6, d0
	subq.w #1, d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l HEADS_POINTER(a4), a3
	adda.l d0, a3
	moveq #0, d2
	move.w (a3), d2
collision
	tst.w d2
	beq.w append
	subq.w #1, d2
	mulu.w #ITEM_BYTES, d2
	movea.l ITEMS_POINTER(a4), a0
	adda.l d2, a0
	tst.w d5
	beq.w nextCollision
	cmp.w Item.Qualifier(a0), d5
	beq.w bad
nextCollision
	moveq #0, d2
	move.w Item.Next(a0), d2
	bra.w collision
append
	moveq #0, d0
	move.w COUNT(a4), d0
	move.l d0, d2
	addq.l #1, d0
	movea.l a4, a0
	bsr.w reserveItems
	bne.w bad
	move.l d2, d0
	move.l d0, d1
	mulu.w #ITEM_BYTES, d1
	movea.l ITEMS_POINTER(a4), a0
	adda.l d1, a0
	move.w d7, Item.Target(a0)
	move.w d5, Item.Qualifier(a0)
	move.w d4, Item.Selected(a0)
	move.w d3, Item.Unqualified(a0)
	move.w (a3), Item.Next(a0)
	move.w UseLocal.Flags+2(sp), Item.Flags(a0)
	move.w UseLocal.MapRows+2(sp), Item.MapRows(a0)
	addi.l #ITEM_BYTES, d1
	move.l d1, ITEMS+memory.Block.Used(a4)
	addq.w #1, d0
	move.w d0, (a3)
	move.w d0, COUNT(a4)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #USE_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	adda.w #LINE_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; line

; A0=name token,A1=scope state. Imported references get a proxy keyed by
; (module, original ID), sharing name bytes. D0/CCR=status; others kept.
reference	.block
	moveq #records.NAMESPACE_VALUE, d0
	bra.w referenceNamespace
	.bend  ; reference

; A0=source entry,A1=scope. D0/CCR=0 when ordinary qualified resolution
; finds a complete unconditional target,1 otherwise. Other registers preserved.
; Probe the existing resolver with a private origin and lookup-only binder:
; no identities, plans or value cells are allocated or published. Missing full
; targets retain numeric compound-member alternatives in the caller.
qualification	.block
	suba.w #QUALIFICATION_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	moveq #0, d0
	move.w records.Entry.Length(a0), d0
	bsr.w qualifiedTarget
	bne.w done
	; Conditional complete declarations join the existing numeric alternatives;
	; their inactive branch must not discard a valid compound-member fallback.
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	andi.l #$ffff, d0
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+QUALIFICATION_SAVED_BYTES, ImportsLocal.IndexA+QUALIFICATION_SAVED_BYTES, readFailed
	move.w records.Entry.Flags(a0), d0
	andi.w #records.CONDITIONAL_VALUE, d0
	beq.w done
readFailed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	adda.w #QUALIFICATION_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; qualification

; A0=source Entry,D0=prefix length,A1=scope. Lookup a declared qualified
; prefix through ordinary import routing. D0/CCR=status,D1=canonical ID;
; other registers preserved. No identities or values are allocated. Shortened
; views bypass the route cache, whose immutable name key denotes the full name.
qualifiedTarget	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a1, a6
	move.l d0, d2
	beq.w absent
	cmpi.l #layout.NAME_BYTES-1, d2
	bhi.w absent
	cmp.w records.Entry.Length(a0), d2
	bhi.w absent
	moveq #0, d0
	move.w layout.MODULE_STATE+modules.State.Active(a6), d0
	beq.w absent
	suba.w #records.ENTRY_BYTES, sp
	movea.l sp, a3
	movea.l a3, a1
	moveq #records.ENTRY_BYTES/4-1, d1
copy
	move.l (a0)+, (a1)+
	dbra d1, copy
	move.w d0, records.Entry.Owner(a3)
	clr.w records.Entry.Leaf(a3)
	clr.w records.Entry.Flags(a3)
	move.w layout.State.Current(a6), records.Entry.ProxyOriginScope(a3)
	moveq #1, d0
	cmp.w records.Entry.Length(a3), d2
	beq.w completeName
	moveq #0, d0
completeName
	move.w d2, records.Entry.Length(a3)
	lea layout.IMPORT_STATE(a6), a4
	lea findDeclaredBind, a5
	bsr.w resolveMode
	adda.w #records.ENTRY_BYTES, sp
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; qualifiedTarget

; A0=bound source Entry,D1=source ID,A1=scope. Admit immutable dependencies
; before generic value-prefix capture. D0=0 ordinary,1 invalid, DEFERRED=leave
; failed routing to the actual reference, or ADMITTED=canonical imported spelling
; acquired (D1=its ID, even if undeclared).
; Otherwise D1 and other registers are preserved. Qualification stays lookup-only.
ADMITTED = 2
DEFERRED = 3
admit	.block
	movem.l d2-d7/a0-a6, -(sp)
	move.l d1, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	movea.l a1, a6
	movea.l layout.State.DependencyBinder(a6), a5
	cmpa.w #0, a5
	beq.w ordinary
	moveq #0, d0
	move.w layout.MODULE_STATE+modules.State.Active(a6), d0
	beq.w ordinary
	movea.l sp, a3
	movea.l a3, a1
	moveq #records.ENTRY_BYTES/4-1, d1
copy
	move.l (a0)+, (a1)+
	dbra d1, copy
	move.w d0, records.Entry.Owner(a3)
	clr.w records.Entry.Leaf(a3)
	clr.w records.Entry.Flags(a3)
	move.w layout.State.Current(a6), records.Entry.ProxyOriginScope(a3)
	lea layout.IMPORT_STATE(a6), a4
	; Reuse cached aliases. A no-alias hit is rescanned because admission
	; distinguishes a unique imported full path from an unclaimed lexical name.
	moveq #(1<<RESOLVE_CACHE_BIT)|(1<<RESOLVE_ADMISSION_BIT), d0
	bsr.w resolveMode
	cmpi.l #ADMITTED, d0
	beq.w checked
	move.l records.ENTRY_BYTES(sp), d1
	tst.l d0
	beq.w checked
	; Admission may inspect an inactive/deferred occurrence. Preserve the
	; original reference for normal diagnostics; do not select a local fallback.
	moveq #DEFERRED, d0
	bra.w checked
ordinary
	move.l records.ENTRY_BYTES(sp), d1
	moveq #0, d0
checked
	tst.w layout.State.DependencyFailed(a6)
	beq.w done
	moveq #1, d0
done
	adda.w #records.ENTRY_BYTES+4, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; admit

; A0=name token,A1=scope state. Resolve invocation spelling independently
; of a numeric reference with the same spelling and origin.
; D0/CCR=status; other registers preserved.
referenceTemplate	.block
	moveq #records.NAMESPACE_TEMPLATE, d0
	bra.w referenceNamespace
	.bend  ; referenceTemplate

	.priv
; D0=namespace,A0=token,A1=scope state. The namespace joins the existing
; module, spelling and lexical-origin proxy key. Other registers preserved.
referenceNamespace	.block
	suba.w #REFERENCE_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a6, -(sp)
	move.w d0, -(sp)
	movea.l a1, a6
	movea.l a0, a5
	moveq #0, d4
	moveq #0, d7
	move.w layout.MODULE_STATE+modules.State.Active(a6), d7
	beq.w ok
	tst.b 3(a0)
	bne.w referenceProxy
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w ok  ; package-owned names have no import selection
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, ImportsLocal.IndexA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, bad
	btst #records.ITERATOR_HIGH_BIT, records.Entry.Flags(a3)
	bne.w ok  ; a lexical iterator never becomes an import selection/proxy
	bsr.w selectedTarget
	bne.w bad
	tst.w d4
	beq.w ok
	cmpi.w #$ffff, d4
	bne.w referenceProxy
	; Wildcard availability must not capture an existing lexical declaration
	; (for example the consumer's own struct size). Named selections retain
	; their explicit precedence. Test the requested namespace independently.
	moveq #0, d0
	move.w 1(a5), d0
	sub.w layout.State.Base(a6), d0
	andi.l #$ffff, d0
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, ImportsLocal.IndexA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, bad
	tst.w (sp)
	bne.w wildcardTemplateDeclaration
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	bne.w ok
	bra.w referenceProxy
wildcardTemplateDeclaration
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a3)
	bne.w ok
referenceProxy
	moveq #0, d6
	move.w 1(a0), d6
	sub.w layout.State.Base(a6), d6
	bcs.w ok
	andi.l #$ffff, d6
	cmp.w layout.State.Count(a6), d6
	bhs.w bad
	tst.b (sp)  ; probe mode occupies the high byte of the namespace word
	bne.w temporaryProxy
	move.l d6, d0
	eor.w d7, d0
	andi.w #255, d0
	andi.l #$ffff, d0
	add.l d0, d0
	lea layout.IMPORT_STATE(a6), a4
	lea PROXIES(a4), a4
	adda.l d0, a4
	moveq #0, d2
	move.w (a4), d2
find
	tst.w d2
	beq.w allocate
	subq.w #1, d2
	move.l d2, d0
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, ImportsLocal.IndexA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, bad
	moveq #records.NAMESPACE_VALUE, d0
	btst #records.TEMPLATE_PROXY_BIT, records.Entry.Flags+1(a3)
	beq.w namespaceReady
	moveq #records.NAMESPACE_TEMPLATE, d0
namespaceReady
	cmp.w (sp), d0
	bne.w next
	cmp.w records.Entry.Owner(a3), d7
	bne.w next
	move.w layout.State.Current(a6), d0
	cmp.w records.Entry.ProxyOriginScope(a3), d0
	bne.w next  ; the same spelling in distinct lexical scopes may shadow
	move.w records.Entry.ScopeKind(a3), d0
	subq.w #1, d0
	cmp.w d6, d0
	beq.w found
next
	moveq #0, d2
	move.w records.Entry.Next(a3), d2
	bra.w find
allocate
	moveq #0, d2
	move.w layout.State.Count(a6), d2
	move.l d2, d0
	addq.l #1, d0
	movea.l layout.State.ReserveRoutine(a6), a0
	move.l a0, d1
	beq.w bad
	movea.l a0, a1
	movea.l a6, a0
	jsr (a1)
	tst.l d0
	bne.w bad
	move.l d2, ImportsLocal.IndexA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES(sp)
	lea ImportsLocal.EntryA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES(sp), a3
	movea.l a3, a0
	moveq #records.ENTRY_BYTES/4-1, d0
clearProxy
	clr.l (a0)+
	dbra d0, clearProxy
	.IMPORT_ENTRY a6, d6, a0, ImportsLocal.EntryB+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, ImportsLocal.IndexB+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, bad
	move.l records.Entry.Name(a0), records.Entry.Name(a3)
	move.w records.Entry.Length(a0), records.Entry.Length(a3)
	move.w d7, records.Entry.Owner(a3)
	move.w d4, records.Entry.Leaf(a3)  ; selected target index+1, or zero
	move.w #PROXY, records.Entry.Flags(a3)
	tst.w (sp)
	beq.w proxyNamespaceReady
	ori.w #records.TEMPLATE_PROXY, records.Entry.Flags(a3)
proxyNamespaceReady
	move.w d6, records.Entry.ScopeKind(a3)
	addq.w #1, records.Entry.ScopeKind(a3)
	move.w layout.State.Current(a6), records.Entry.ProxyOriginScope(a3)
	clr.w records.Entry.MemberBase(a3)
	clr.w records.Entry.TemplateModule(a3)
	clr.w records.Entry.TemplateFlags(a3)
	clr.w records.Entry.StatementModule(a3)
	clr.l records.Entry.RegisterName(a3)
	move.w (a4), records.Entry.Next(a3)
	move.w layout.State.Base(a6), d0
	add.w d2, d0
	move.w d0, records.Entry.Target(a3)
	movem.l d0-d1/a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	lea ImportsLocal.EntryA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES+IMPORT_VIEW_SAVED_BYTES(sp), a1
	move.l ImportsLocal.IndexA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES+IMPORT_VIEW_SAVED_BYTES(sp), d0
	jsr lexical.appendEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w bad
	move.w d2, d0
	addq.w #1, d0
	move.w d0, (a4)
	move.w d0, layout.State.Count(a6)
	; Templates have no struct-member interpretation or numeric value remap.
	tst.w (sp)
	bne.w found
	; Struct definitions must exist at the reference site. Import and absolute
	; targets may still be forward references, so only gate the member fallback.
	moveq #0, d6
	move.w records.Entry.Length(a3), d6
	lea layout.LEXICAL_STATE(a6), a0
	move.l records.Entry.Name(a3), d0
	jsr lexical.namePath
	bne.w bad
	movea.l d1, a2
	move.l d1, d0
	jsr lexical.firstComponent
	bne.w bad
	cmp.l d6, d2
	bhs.w found
	move.l d2, d5
	move.l a2, d1
	moveq #1, d0
	bsr.w resolveStructMember
	bne.w found
	move.w d2, records.Entry.MemberBase(a3)
	.IMPORT_PUBLISH a6, ImportsLocal.EntryA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, ImportsLocal.IndexA+REFERENCE_SAVED_BYTES+NAMESPACE_BYTES, bad
found
	; Admit only immutable dependency targets at the actual reference boundary.
	; Later qualification remains lookup-only, including compile-time snapshots.
	bsr.w demandReference
	bne.w bad
	move.w records.Entry.Target(a3), 1(a5)
	bra.w ok
temporaryProxy
	; A2 points to the caller's temporary entry. Use the same origin, owner
	; and selection as the published proxy.
	move.l d6, d0
	movea.l a2, a1
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.readEntry
	bne.w bad
	move.w d7, records.Entry.Owner(a2)
	move.w d4, records.Entry.Leaf(a2)
	addq.w #1, d6
	move.w d6, records.Entry.ScopeKind(a2)
	move.w #records.TEMPLATE_PROXY, records.Entry.Flags(a2)
	moveq #TEMPORARY_PROXY, d0
	bra.w done
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #2, sp
	movem.l (sp)+, d1-d7/a0-a6
	adda.w #REFERENCE_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; referenceNamespace

; A3=reference entry,A6=scope. Missing local/forward names remain ordinary
; deferred work. A failed stored demand is sticky and cannot be replayed.
; D0/CCR=status; other registers preserved.
demandReference	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l layout.State.DependencyBinder(a6), a5
	cmpa.w #0, a5
	beq.w good
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a3)
	beq.w good
	lea layout.IMPORT_STATE(a6), a4
	bsr.w resolve
	tst.w layout.State.DependencyFailed(a6)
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
	.bend  ; demandReference

; A5=unqualified name token,A6=scope state,D7=active module.
; Values and templates use the exposed leaf; Name retains the canonical target.
; D4=selected
; target index+1 (zero when not imported), D0/CCR=status. Other registers kept.
selectedTarget	.block
	move.l d1, -(sp)
	bsr.w selectedWithProvider
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; selectedTarget

; Same lookup, additionally D1=authorized provider index+1 for a named match.
selectedWithProvider	.block
	suba.w #SELECTED_LOCAL_BYTES, sp
	movem.l d2-d3/d5-d7/a0-a4, -(sp)
	clr.l ImportsLocal.IndexA+SELECTED_SAVED_BYTES(sp)
	lea layout.IMPORT_STATE(a6), a4
	move.l d7, d0
	subq.w #1, d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l HEADS_POINTER(a4), a0
	moveq #0, d7
	move.w 0(a0, d0.l), d7
	beq.w ok
	movea.l a5, a0
	lea ImportsLocal.NameA+SELECTED_SAVED_BYTES(sp), a1
	bsr.w tokenName
	bne.w bad
	movea.l a0, a2
	move.l d0, d5
scan
	tst.w d7
	beq.w ok
	move.l d7, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a3
	adda.l d0, a3
	tst.w Item.Unqualified(a3)
	beq.w next
	cmpi.w #2, Item.Unqualified(a3)
	bne.w namedSelection
	cmpi.w #$ffff, d4
	beq.w next
	tst.w d4
	bne.w next
	move.w #$ffff, d4
	bra.w next
namedSelection
	moveq #0, d6
	move.w Item.Selected(a3), d6
	beq.w next
	bsr.w locateFilter
	cmp.w LeafFilter.Head(a0), d6
	bne.w learn
	moveq #0, d1
	move.b (a2), d1
	andi.w #FILTER_INITIALS-1, d1
	btst d5, LeafFilter.Mask(a0, d1.w)
	beq.w next
	bra.w scanList
learn
	; Invalidate a colliding row before filling it. Only a complete
	; traversal may publish the new selection head.
	clr.w LeafFilter.Head(a0)
	lea LeafFilter.Mask(a0), a1
	moveq #FILTER_INITIALS/4-1, d0
clearMask
	clr.l (a1)+
	dbra d0, clearMask
scanList
	move.l a0, d7
selected
	tst.w d6
	beq.w publish
	move.l d6, d0
	subq.w #1, d0
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a4), a1
	adda.l d0, a1
	moveq #0, d2
	move.w Selection.Next(a1), d2
	tst.w Selection.StatementOnly(a1)
	bne.w nextSelected
	moveq #0, d3
	move.w Selection.Name(a1), d3
	moveq #0, d0
	move.w Selection.Alias(a1), d0
	beq.w originalLeaf
	move.l d0, d1
	bra.w compareLeaf
originalLeaf
	move.l d3, d1
compareLeaf
	move.l d1, d0
	subq.w #1, d0
	lea ImportsLocal.NameB+SELECTED_SAVED_BYTES(sp), a1
	bsr.w entryLeaf
	bne.w bad
	; Index the exposed spelling, including aliases. Memory bit
	; operations select the low three length bits.
	movea.l d7, a1
	moveq #0, d1
	move.b (a0), d1
	andi.w #FILTER_INITIALS-1, d1
	bset d0, LeafFilter.Mask(a1, d1.w)
	cmp.w d5, d0
	bne.w nextSelected
	bsr.w prefixEqual
	bne.w nextSelected
	tst.w d4
	beq.w takeSelected
	cmpi.w #$ffff, d4
	bne.w bad  ; two direct imports claim the same name
takeSelected
	move.w d3, d4
	moveq #0, d0
	move.w Item.Target(a3), d0
	addq.l #1, d0
	move.l d0, ImportsLocal.IndexA+SELECTED_SAVED_BYTES(sp)
nextSelected
	move.l d2, d6
	bra.w selected
publish
	movea.l d7, a0
	move.w Item.Selected(a3), LeafFilter.Head(a0)
next
	moveq #0, d7
	move.w Item.Next(a3), d7
	bra.w scan
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l ImportsLocal.IndexA+SELECTED_SAVED_BYTES(sp), d1
	movem.l (sp)+, d2-d3/d5-d7/a0-a4
	adda.w #SELECTED_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; selectedWithProvider

; A0=scope state,A1=binder callback,A2=numeric member acquisition callback,
; A3=lookup-only canonical template binder. Validate completed import claims.
; Acquisition: A6=scope,D7=proxy index; D0=status,D1=acquired; all others kept.
; It redirects the owned Entry.Target when acquired and may relocate entries.
; Existing captured member plans never enter this import-proxy scan.
; D0/CCR=status; other registers preserved.
	.pub
FinishFrame	.struct
Acquire	.long ?
TemplateLookup	.long ?
.endstruct
FINISH_FRAME_BYTES = FinishFrame.TemplateLookup+4
finish	.block
	suba.w #FINISH_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #FINISH_FRAME_BYTES, sp
	move.l a2, FinishFrame.Acquire(sp)
	move.l a3, FinishFrame.TemplateLookup(sp)
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movea.l a0, a6
	movea.l a1, a5
	lea layout.IMPORT_STATE(a6), a4
	tst.w layout.MODULE_STATE+modules.State.Selection(a6)
	bne.w selectedModules
	moveq #0, d7
modulesLoop
	cmp.w COUNT(a4), d7
	bhs.w proxies
	move.l d7, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a0
	adda.l d0, a0
	moveq #0, d0
	.BINDING_ATTEMPT_WORD #binding_diagnostic.IMPORT_MODULE, Item.Target(a0), #-1
	move.w Item.Target(a0), d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	btst #3, 1(a0)
	suba.l d0, a0
	beq.w bad
	move.l d7, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a3
	adda.l d0, a3
	.BINDING_ATTEMPT_WORD #binding_diagnostic.IMPORT_SELECTION, Item.Target(a3), #-1
	bsr.w validateSelected
	bne.w bad
	addq.w #1, d7
	bra.w modulesLoop
selectedModules
	moveq #0, d6
selectedModule
	cmp.w layout.State.Count(a6), d6
	bhs.w proxies
	move.l d6, d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	btst #4, 1(a0)
	suba.l d0, a0
	beq.w nextSelectedModule
	movea.l HEADS_POINTER(a4), a0
	moveq #0, d7
	move.w 0(a0, d0.l), d7
selectedItem
	tst.w d7
	beq.w nextSelectedModule
	move.l d7, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a3
	adda.l d0, a3
	moveq #0, d0
	.BINDING_ATTEMPT_WORD #binding_diagnostic.SELECTED_MODULE, Item.Target(a3), d6
	move.w Item.Target(a3), d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	btst #3, 1(a0)
	suba.l d0, a0
	beq.w bad
	.BINDING_ATTEMPT_WORD #binding_diagnostic.SELECTED_SELECTION, Item.Target(a3), d6
	bsr.w validateSelected
	bne.w bad
	moveq #0, d7
	move.w Item.Next(a3), d7
	bra.w selectedItem
nextSelectedModule
	addq.w #1, d6
	bra.w selectedModule
proxies
	moveq #0, d7
loop
	cmp.w layout.State.Count(a6), d7
	bhs.w ok
	move.l d7, d0
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, ImportsLocal.IndexA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, bad
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a3)
	beq.w ordinaryEntry
	movea.l FinishFrame.TemplateLookup(sp), a0
	bsr.w checkTemplateClaim
	cmpi.l #TEMPLATE_EXPORT_ABSENT, d0
	bne.w bad  ; duplicate or unavailable metadata requires the ordinary fallback
ordinaryEntry
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a3)
	beq.w next
	btst #records.TEMPLATE_PROXY_BIT, records.Entry.Flags+1(a3)
	bne.w next  ; invocation proxies were checked when their bodies expanded
	tst.w layout.MODULE_STATE+modules.State.Selection(a6)
	beq.w resolveProxy
	moveq #0, d0
	move.w records.Entry.Owner(a3), d0
	beq.w next
	subq.w #1, d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	btst #4, 1(a0)
	suba.l d0, a0
	beq.w next
resolveProxy
	.BINDING_ATTEMPT #binding_diagnostic.MEMBER_ACQUISITION, d7, #-1
	movea.l FinishFrame.Acquire(sp), a0
	jsr (a0)
	tst.l d0
	bne.w bad
	tst.l d1
	bne.w next
	; Acquisition can grow the entry arena even without publishing a plan.
	move.l d7, d0
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, ImportsLocal.IndexA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, bad
	.BINDING_ATTEMPT #binding_diagnostic.PROXY, d7, #-1
	bsr.w resolve
	bne.w bad
	move.l d7, d0
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, ImportsLocal.IndexA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, bad
	move.w d1, records.Entry.Target(a3)
	ori.w #1, records.Entry.Flags(a3)  ; validated declaration target, not a new value
	.IMPORT_PUBLISH a6, ImportsLocal.EntryA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, ImportsLocal.IndexA+FINISH_SAVED_BYTES+FINISH_FRAME_BYTES, bad
	move.w #1, layout.State.Changed(a6)
next
	addq.w #1, d7
	bra.w loop
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.BINDING_DIAGNOSTIC_COMMIT d0, a6, BindingView
	.TELEMETRY_SERVICE_LEAVE
	adda.w #FINISH_FRAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	adda.w #FINISH_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; finish

; A0=mutable four-byte call-name token,A1=scope state,A2=scope binder.
; D0=zero to publish an invocation proxy, nonzero for a resident-only probe.
; Resolve one template call through the same selected, wildcard and qualified
; import proxies as ordinary references. Only declared template targets are
; returned; cross-module targets require a matching .use and public visibility.
; D0/CCR=status,D1=canonical target ID; other registers preserved.
resolveTemplate	.block
	suba.w #TEMPLATE_LOCAL_BYTES, sp
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a3
	movea.l a1, a6
	movea.l a2, a5
	tst.l d0
	bne.w probe
	jsr referenceTemplate
	bne.w templateBad
	moveq #0, d1
	move.w 1(a3), d1
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w templateBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w templateBad
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+TEMPLATE_SAVED_BYTES, ImportsLocal.IndexA+TEMPLATE_SAVED_BYTES, templateBad
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a3)
	beq.w templateTarget
	lea layout.IMPORT_STATE(a6), a4
	jsr resolve
	beq.w templateTarget
	bra.w templateBad
probe
	lea ImportsLocal.EntryA+TEMPLATE_SAVED_BYTES(sp), a2
	move.w #TEMPLATE_PROBE, d0
	bsr.w referenceNamespace
	moveq #0, d1
	move.w source.NameToken.Id(a3), d1
	tst.l d0
	beq.w templateTarget
	subq.l #TEMPORARY_PROXY, d0
	bne.w templateBad
	movea.l a2, a3
	lea layout.IMPORT_STATE(a6), a4
	bsr.w resolveMode
	bne.w templateBad
templateTarget
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w templateBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w templateBad
	move.l d0, d6
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+TEMPLATE_SAVED_BYTES, ImportsLocal.IndexA+TEMPLATE_SAVED_BYTES, templateBad
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a3)
	beq.w templateBad
	moveq #0, d7
	move.w records.Entry.TemplateModule(a3), d7
	beq.w templateOk  ; unscoped global definitions remain visible
	cmp.w layout.MODULE_STATE+modules.State.Active(a6), d7
	beq.w templateOk
	movea.l a3, a1
	lea layout.MODULE_STATE(a6), a0
	jsr modules.checkTemplate
	bne.w templateBad
	moveq #0, d0
	move.w layout.MODULE_STATE+modules.State.Active(a6), d0
	beq.w templateBad
	subq.w #1, d0
	andi.l #$ffff, d0
	add.l d0, d0
	lea layout.IMPORT_STATE(a6), a4
	movea.l HEADS_POINTER(a4), a0
	moveq #0, d6
	move.w 0(a0, d0.l), d6
templateImport
	tst.w d6
	beq.w templateBad
	move.l d6, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a0
	adda.l d0, a0
	moveq #0, d6
	move.w Item.Next(a0), d6
	moveq #0, d0
	move.w Item.Target(a0), d0
	addq.w #1, d0
	cmp.w d7, d0
	bne.w templateImport
	moveq #0, d5
	move.w Item.Selected(a0), d5
	beq.w templateOk  ; unselected or wildcard import
	move.l d1, d2
	sub.w layout.State.Base(a6), d2
	andi.l #$ffff, d2
	addq.w #1, d2
templateSelection
	tst.w d5
	beq.w templateImport
	move.l d5, d0
	subq.w #1, d0
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a4), a1
	adda.l d0, a1
	tst.w Selection.StatementOnly(a1)
	bne.w nextSelection
	cmp.w Selection.Name(a1), d2
	beq.w templateOk
nextSelection
	moveq #0, d5
	move.w Selection.Next(a1), d5
	bra.w templateSelection
templateOk
	moveq #0, d0
	bra.w templateDone
templateBad
	moveq #1, d0
templateDone
	movem.l (sp)+, d2-d7/a0-a6
	adda.w #TEMPLATE_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; resolveTemplate

; A0=scope state,D0=call ID. Read-only named-selection hint, with no proxy
; allocation. D0/CCR=status,D1=definition ID; other registers preserved.
; Wildcard imports have no unique target and must use ordinary leaf candidates.
templateAliasTarget	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	moveq #0, d7
	move.w layout.MODULE_STATE+modules.State.Active(a6), d7
	beq.w missing
	subq.l #4, sp
	clr.b (sp)
	move.w d0, 1(sp)
	clr.b 3(sp)
	movea.l sp, a5
	moveq #0, d4
	bsr.w selectedTarget
	addq.l #4, sp
	bne.w missing
	tst.w d4
	beq.w missing
	cmpi.w #$ffff, d4
	beq.w missing
	moveq #0, d1
	move.w d4, d1
	subq.w #1, d1
	cmp.w layout.State.Count(a6), d1
	bhs.w missing
	add.w layout.State.Base(a6), d1
	moveq #0, d0
	bra.w done
missing
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; templateAliasTarget

; A0=scope state,D0=call ID,D1=definition ID. Reuse selectedTarget's
; read-only alias lookup before template call resolution may allocate a proxy.
; D0/CCR=zero when a selected rename exposes this definition.
templateAliasCandidate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.w d1, d6
	sub.w layout.State.Base(a6), d6
	bcs.w aliasMissing
	andi.l #$ffff, d6
	cmp.w layout.State.Count(a6), d6
	bhs.w aliasMissing
	addq.w #1, d6
	moveq #0, d7
	move.w layout.MODULE_STATE+modules.State.Active(a6), d7
	beq.w aliasMissing
	subq.l #4, sp
	clr.b (sp)
	move.w d0, 1(sp)
	clr.b 3(sp)
	movea.l sp, a5
	moveq #0, d4
	bsr.w selectedTarget
	addq.l #4, sp
	bne.w aliasMissing
	cmp.w d6, d4
	bne.w aliasMissing
	moveq #0, d0
	bra.w aliasDone
aliasMissing
	moveq #1, d0
aliasDone
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; templateAliasCandidate
	.priv

; A3=import item,A6=scope state. Selected names must be declared and public
; even when no reached code references them. D0/CCR=status; others preserved.
validateSelected	.block
	suba.w #VALIDATE_LOCAL_BYTES, sp
	movem.l d1-d2/a0-a2, -(sp)
	move.w Item.Flags(a3), d0
	andi.w #$ffff-EXPLICIT_QUALIFIER, d0
	bne.w bad
	moveq #0, d2
	move.w Item.Selected(a3), d2
selected
	tst.w d2
	beq.w ok
	lea layout.IMPORT_STATE(a6), a2
	move.l d2, d0
	subq.w #1, d0
	cmp.w SELECTED_COUNT(a2), d0
	bhs.w bad
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a2), a1
	adda.l d0, a1
	move.w Selection.Next(a1), d2
	moveq #0, d0
	move.w Selection.Name(a1), d0
	subq.w #1, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d1
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+VALIDATE_SAVED_BYTES, ImportsLocal.IndexA+VALIDATE_SAVED_BYTES, bad
	tst.w Selection.StatementOnly(a1)
	beq.w allFacets
	move.w Item.Target(a3), d1
	addq.w #1, d1
	cmp.w records.Entry.StatementModule(a0), d1
	bne.w bad
	bra.w selectedStatement
allFacets
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a0)
	beq.w selectedTemplate
	andi.l #$ffff, d1
	add.l d1, d1
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a1
	adda.l d1, a1
	btst #0, 1(a1)
	suba.l d1, a1
	beq.w selectedTemplate
	bra.w selected
selectedTemplate
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a0)
	beq.w selectedStatement
	btst #records.TEMPLATE_PUBLIC_BIT, records.Entry.TemplateFlags+1(a0)
	bne.w selected
selectedStatement
	btst #records.STATEMENT_DECLARED_BIT, records.Entry.TemplateFlags+1(a0)
	beq.w bad
	btst #records.STATEMENT_PUBLIC_BIT, records.Entry.TemplateFlags+1(a0)
	beq.w bad
	bra.w selected
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	adda.w #VALIDATE_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; validateSelected

; A3=proxy,A4=import state,A5=binder,A6=scope state. D1=canonical numeric ID,
; D0/CCR=status; other registers preserved. Alias precedence precedes exact names.
resolve	.block
	moveq #1, d0
	bra.w resolveMode
	.bend  ; resolve

; Same resolver, D0=mode bits: cached full-name routing or actual import
; admission. Shortened lookup-only probes use neither mode. Admission returns
; ADMITTED after canonical binding, before requiring a complete declaration.
resolveMode	.block
	suba.w #RESOLVE_LOCAL_BYTES, sp
	move.l d0, RESOLVE_MODE(sp)
	.HOTSPOT_ENTER #HOTSPOT_IMPORT_RESOLVE
	movem.l d2-d7/a0-a4, -(sp)
	move.w records.Entry.Flags(a3), -(sp)  ; retain namespace across moving bindings
	tst.w records.Entry.Leaf(a3)
	beq.w resolveQualified
	cmpi.w #$ffff, records.Entry.Leaf(a3)
	beq.w resolveWildcard
	bra.w resolveSelected
resolveQualified
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w routeMiss  ; completion already borrows a bounded relative spelling
	moveq #0, d6
	move.w records.Entry.Length(a3), d6
	lea layout.LEXICAL_STATE(a6), a0
	move.l records.Entry.Name(a3), d0
	jsr lexical.namePath
	bne.w bad
	btst #RESOLVE_CACHE_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w completePath
	move.l d1, d0
	move.l d6, d2
	jsr lexical.prefixAt
	bne.w bad
	tst.l d1
	beq.w bad
completePath
	move.l d1, RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp)
	move.l d1, d0
	jsr lexical.firstComponent
	bne.w bad
	cmp.l d6, d2
	bhs.w bad
	move.l d2, d5
	move.l d1, RESOLVE_FIRST+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp)
	btst #RESOLVE_CACHE_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w routeMiss
	bsr.w getRoute
	bne.w routeMiss
	tst.w d7
	bne.w cachedAlias
	btst #RESOLVE_ADMISSION_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w routeMiss
	.HOTSPOT_COUNT HOTSPOT_IMPORT_ROUTE_HITS, #1
	bra.w exact
cachedAlias
	.HOTSPOT_COUNT HOTSPOT_IMPORT_ROUTE_HITS, #1
	move.l d7, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a1
	adda.l d0, a1
	bra.w aliasFound
routeMiss
	.HOTSPOT_COUNT HOTSPOT_IMPORT_ROUTE_MISSES, #1
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w imports
	moveq #0, d5
prefix
	cmp.w d6, d5
	bhs.w bad
	adda.l d5, a2
	cmpi.b #'.', 0(a2)
	suba.l d5, a2
	beq.w imports
	addq.w #1, d5
	bra.w prefix
imports
	moveq #0, d0
	move.w records.Entry.Owner(a3), d0
	subq.w #1, d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l HEADS_POINTER(a4), a0
	moveq #0, d7
	move.w 0(a0, d0.l), d7
	move.l d7, d4
aliasLoop
	tst.w d7
	beq.w fullPaths
	move.l d7, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a1
	adda.l d0, a1
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w templateAlias
	moveq #0, d0
	move.w Item.Qualifier(a1), d0
	bsr.w entryPath
	bne.w bad
	move.l d1, d0
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.lastComponent
	bne.w bad
	cmp.l RESOLVE_FIRST+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d1
	bne.w aliasNext
	bra.w aliasCache
templateAlias
	tst.w Item.Qualifier(a1)
	beq.w aliasNext
	moveq #0, d0
	move.w Item.Qualifier(a1), d0
	move.l a1, -(sp)
	lea ImportsLocal.NameB+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+4(sp), a1
	bsr.w entryLeaf
	movea.l (sp)+, a1
	bne.w bad
	cmp.w d5, d0
	bne.w aliasNext
	bsr.w prefixEqual
	bne.w aliasNext
	bsr.w checkTemplateAliasSelection
	bne.w aliasNext
aliasCache
	btst #RESOLVE_CACHE_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w aliasFound
	bsr.w putRoute
aliasFound
	moveq #0, d0
	move.w Item.Target(a1), d0
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w aliasProvider
	move.l d0, d7
	bsr.w entryPath
	bne.w bad
	move.l d1, d3
	lea layout.LEXICAL_STATE(a6), a0
	move.l RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d0
	move.l d5, d2
	jsr lexical.prefixAt
	bne.w bad
	move.l d3, d2
	move.l RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d0
	jsr lexical.rebase
	bne.w bad
	move.l d1, d0
	bsr.w bindPath
	beq.w bound
	cmpi.l #NEEDS_SPELLING, d0
	bne.w bad
	lea ImportsLocal.NameA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), a1
	bsr.w loadQualifiedSpelling
	bne.w bad
	move.l d7, d0
	bra.w aliasName
aliasProvider
	move.l d0, d4
	addq.l #1, d4
aliasName
	lea ImportsLocal.NameB+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), a1
	bsr.w entryName
	bne.w bad
	move.l d6, d1
	sub.w d5, d1
	add.w d0, d1
	cmpi.w #layout.NAME_BYTES-1, d1
	bhi.w bad
	lea layout.BUFFER(a6), a1
	move.l d0, d2
copyModule
	move.b (a0)+, (a1)+
	subq.w #1, d2
	bne.w copyModule
	movea.l a2, a0
	adda.l d5, a0
	move.l d6, d2
	sub.w d5, d2
copySuffix
	move.b (a0)+, (a1)+
	subq.w #1, d2
	bne.w copySuffix
	lea layout.BUFFER(a6), a0
	move.l d1, d0
	bra.w bind
aliasNext
	moveq #0, d7
	move.w Item.Next(a1), d7
	bra.w aliasLoop
fullPaths
	move.l d4, d7
	moveq #0, d3
fullLoop
	tst.w d7
	beq.w fullPathsReady
	move.l d7, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a1
	adda.l d0, a1
	moveq #0, d0
	move.w Item.Target(a1), d0
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w templateFullPath
	bsr.w entryPath
	bne.w bad
	cmp.l d6, d2
	bhs.w fullNext
	move.l RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d0
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.hasPrefix
	beq.w matchedFullPath
	cmpi.l #1, d0
	beq.w fullNext
	bra.w bad
templateFullPath
	move.l a1, -(sp)
	lea ImportsLocal.NameB+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+4(sp), a1
	bsr.w entryName
	movea.l (sp)+, a1
	bne.w bad
	cmp.w d6, d0
	bhs.w fullNext
	adda.l d0, a2
	cmpi.b #'.', 0(a2)
	suba.l d0, a2
	bne.w fullNext
	bsr.w prefixEqual
	bne.w fullNext
	bsr.w checkWholeQualifiedImport
	bne.w fullNext
	moveq #0, d4
	move.w Item.Target(a1), d4
	addq.l #1, d4
matchedFullPath
	addq.w #1, d3
	cmpi.w #1, d3
	bhi.w bad
fullNext
	moveq #0, d7
	move.w Item.Next(a1), d7
	bra.w fullLoop
fullPathsReady
	; A unique full imported path is authoritative even before declaration.
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w ordinaryFullPath
	tst.w d3
	beq.w noTemplateExport
	movea.l a2, a0
	move.l d6, d0
	bra.w bind
ordinaryFullPath
	tst.w d3
	beq.w rememberExact
	btst #RESOLVE_ADMISSION_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w bindOriginal
rememberExact
	; D7 is zero only after the complete ambiguity-checked path scan.
	btst #RESOLVE_CACHE_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w exact
	bsr.w putRoute
exact
	; An unclaimed name has no import admission to perform. Keep its ordinary
	; lexical lookup and declaration availability with the scope owner.
	btst #RESOLVE_ADMISSION_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w exactTarget
	moveq #0, d0
	bra.w done
exactTarget
	move.w (sp), d0
	btst #records.TEMPLATE_PROXY_BIT, d0
	bne.w bindOriginal
	; Admission can materialize a stored export before member lookup. A
	; qualification probe sees only the declarations already present.
	tst.l layout.State.DependencyResolve(a6)
	beq.w numericMember
	lea findDeclaredBind, a0
	cmpa.l a0, a5
	beq.w numericMember
	move.l RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d0
	bsr.w bindPath
	beq.w numericMember
	cmpi.l #NEEDS_SPELLING, d0
	bne.w bad
	lea ImportsLocal.NameA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), a1
	bsr.w loadQualifiedSpelling
	bne.w bad
	movea.l a2, a0
	move.l d6, d0
	bsr.w globalBind
	bne.w bad
numericMember
	move.l RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d1
	moveq #0, d0
	bsr.w resolveStructMember
	bra.w done
bindOriginal
	move.l RESOLVE_PATH+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), d0
	bsr.w bindPath
	beq.w bound
	cmpi.l #NEEDS_SPELLING, d0
	bne.w bad
	lea ImportsLocal.NameA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES(sp), a1
	bsr.w loadQualifiedSpelling
	bne.w bad
	movea.l a2, a0
	move.l d6, d0
bind
	btst #RESOLVE_TEMPLATE_CHECK_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	bne.w templateExport
	bsr.w globalBind
	bne.w bad
bound
	btst #RESOLVE_ADMISSION_BIT, RESOLVE_MODE+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES+3(sp)
	beq.w declaredTarget
	moveq #ADMITTED, d0
	bra.w done
declaredTarget
	tst.w d1
	beq.w bad
	.BINDING_CANONICAL_TARGET #binding_diagnostic.TARGET_DECLARATION, d1, layout.State.Base(a6)
	moveq #0, d0
	move.w d1, d0
	sub.w layout.State.Base(a6), d0
	andi.l #$ffff, d0
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES, ImportsLocal.IndexA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES, bad
	move.w (sp), d0
	bsr.w targetDeclared
	bne.w bad
	moveq #0, d0
	bra.w done
templateExport
	bsr.w probeQualifiedTemplateExport
	bra.w done
noTemplateExport
	moveq #TEMPLATE_EXPORT_ABSENT, d0
	bra.w done
resolveWildcard
	bsr.w wildcardTarget
	bra.w done
resolveSelected
	moveq #0, d0
	move.w records.Entry.ScopeKind(a3), d0
	subq.w #1, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d2
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES, ImportsLocal.IndexA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES, bad
	move.w (sp), d0
	bsr.w targetDeclared
	beq.w selectedBound
	moveq #0, d0
	move.w records.Entry.Leaf(a3), d0
	subq.w #1, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d2
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES, ImportsLocal.IndexA+RESOLVE_SAVED_BYTES+PROXY_FLAGS_BYTES, bad
	move.w (sp), d0
	bsr.w targetDeclared
	bne.w bad
selectedBound
	move.w (sp), d0
	btst #records.TEMPLATE_PROXY_BIT, d0
	beq.w selectedValue
	move.l d2, d1
	add.w layout.State.Base(a6), d1
	bra.w selectedReady
selectedValue
	move.w records.Entry.Target(a0), d1
selectedReady
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #2, sp
	movem.l (sp)+, d2-d7/a0-a4
	adda.w #RESOLVE_LOCAL_BYTES, sp
	tst.l d0
	.HOTSPOT_LEAVE #HOTSPOT_IMPORT_RESOLVE
	rts
	.bend  ; resolveMode

; A0=canonical entry,D0=proxy flags. Test declaration in the selected
; namespace without consulting or rewriting numeric Target. Other regs kept.
targetDeclared	.block
	btst #records.TEMPLATE_PROXY_BIT, d0
	beq.w value
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a0)
	bra.w checked
value
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a0)
checked
	beq.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; targetDeclared

; A0=canonical entry,D0=proxy flags,D2=canonical source index,A6=scope.
; Test namespace-specific export visibility. D0/CCR=status; others kept.
targetPublic	.block
	movem.l d1/a1, -(sp)
	btst #records.TEMPLATE_PROXY_BIT, d0
	beq.w value
	btst #records.TEMPLATE_PUBLIC_BIT, records.Entry.TemplateFlags+1(a0)
	bra.w checked
value
	move.l d2, d1
	add.l d1, d1
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a1
	adda.l d1, a1
	btst #0, 1(a1)
checked
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; targetPublic

; A0=first suffix token,A4=end,A5=binder,A6=scope,D7=target module index.
; Capture scalar or compound parameters by numeric ID. On success A4 ends before
; the with clause, so the existing selection/alias parser sees its own suffix.
; Other registers preserved; D0/CCR=status.
parameters	.block
	suba.w #PARAMETERS_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a3/a5, -(sp)
	suba.w #PARAMETER_LOCAL_BYTES, sp
	movea.l a0, a3
	movea.l sp, a0
	moveq #PARAMETER_LOCAL_BYTES/4-1, d0
clearSeen
	clr.l (a0)+
	dbra d0, clearSeen
	moveq #0, d4
scanParameterSuffix
	cmpa.l a4, a3
	beq.w scanFinished
	bhi.w parametersBad
	cmpi.b #14, (a3)
	bne.w scanClose
	addq.w #1, d4
	bra.w scanAdvance
scanClose
	cmpi.b #15, (a3)
	bne.w scanWith
	tst.w d4
	beq.w parametersBad
	subq.w #1, d4
	bra.w scanAdvance
scanWith
	tst.w d4
	bne.w scanAdvance
	cmpi.b #1, (a3)
	bhi.w scanAdvance
	movea.l a3, a0
	lea ImportsLocal.NameA+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w parametersBad
	cmpi.l #4, d0
	bne.w scanAdvance
	move.l (a0), d0
	ori.l #$20202020, d0
	cmpi.l #$77697468, d0  ; with
	bne.w scanAdvance
	move.l a3, d4  ; retain the suffix end before consuming the clause
	addq.l #4, a3
	cmpa.l a4, a3
	bhs.w parametersBad
	cmpi.b #14, (a3)+
	bne.w parametersBad
parameterItem
	cmpa.l a4, a3
	bhs.w parametersBad
	move.l a3, d6  ; name token address survives the binder
	cmpi.b #1, (a3)
	bhi.w parametersBad
	tst.b 3(a3)
	bne.w parametersBad
	movea.l a3, a0
	lea ImportsLocal.NameA+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES(sp), a1
	bsr.w tokenName
	bne.w parametersBad
	movea.l a0, a2
	move.l d0, d3
	move.l d7, d0
	lea ImportsLocal.NameB+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES(sp), a1
	bsr.w entryName
	bne.w parametersBad
	add.l d0, d3
	addq.l #1, d3
	cmpi.l #layout.NAME_BYTES-1, d3
	bhi.w parametersBad
	lea layout.BUFFER(a6), a3
	move.l d0, d1
copyParameterModule
	move.b (a0)+, (a3)+
	subq.l #1, d1
	bne.w copyParameterModule
	move.b #'.', (a3)+
	move.l d3, d1
	sub.l d0, d1
	subq.l #1, d1
copyParameterLeaf
	move.b (a2)+, (a3)+
	subq.l #1, d1
	bne.w copyParameterLeaf
	lea layout.BUFFER(a6), a0
	move.l d3, d0
	bsr.w globalBind
	bne.w parametersBad
	move.l d1, d5  ; canonical ID
	movea.l sp, a0
	bsr.w markParameterKey
	bne.w parametersBad
	sub.w layout.State.Base(a6), d1
	bcs.w parametersBad
	andi.l #$ffff, d1
	cmp.w layout.State.Count(a6), d1
	bhs.w parametersBad
	.IMPORT_ENTRY a6, d1, a0, ImportsLocal.EntryA+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES, ImportsLocal.IndexA+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES, parametersBad
	moveq #0, d3
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a0)
	beq.w newParameter
	moveq #1, d3
	bra.w parameterValue
newParameter
	ori.w #1, records.Entry.Flags(a0)
	move.w d7, d0
	addq.w #1, d0
	move.w d0, records.Entry.Owner(a0)
	.IMPORT_PUBLISH a6, ImportsLocal.EntryA+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES, ImportsLocal.IndexA+PARAMETERS_SAVED_BYTES+PARAMETER_LOCAL_BYTES, parametersBad
	move.l d5, d0
	sub.w layout.State.Base(a6), d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l layout.MODULE_STATE+modules.OWNERS_POINTER(a6), a0
	move.w d7, 0(a0, d0.l)
	adda.l d0, a0
	addq.w #1, 0(a0)
	suba.l d0, a0
	; The module-private flag is zero, independent of importer visibility.
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	andi.w #$fffe, 0(a0)
	suba.l d0, a0
parameterValue
	movea.l d6, a3
	addq.l #4, a3  ; parameter name
	cmpa.l a4, a3
	bhs.w parametersBad
	cmpi.b #34, (a3)+
	bne.w parametersBad
	move.l a3, -(sp)
	moveq #0, d2
parameterExpression
	cmpa.l a4, a3
	bhs.w expressionBad
	cmpi.b #10, (a3)
	beq.w expressionOpen
	cmpi.b #12, (a3)
	beq.w expressionOpen
	cmpi.b #14, (a3)
	bne.w expressionClose
expressionOpen
	addq.w #1, d2
	bra.w expressionAdvance
expressionClose
	cmpi.b #11, (a3)
	beq.w expressionEnd
	cmpi.b #13, (a3)
	beq.w expressionEnd
	cmpi.b #15, (a3)
	bne.w expressionComma
expressionEnd
	tst.w d2
	beq.w expressionReady
	subq.w #1, d2
	bra.w expressionAdvance
expressionComma
	cmpi.b #4, (a3)
	bne.w expressionAdvance
	tst.w d2
	beq.w expressionReady
expressionAdvance
	movea.l a3, a0
	bsr.w nextParameterToken
	bne.w expressionBad
	movea.l a0, a3
	bra.w parameterExpression
expressionReady
	movea.l (sp)+, a0
	tst.w layout.State.SeededUse(a6)
	bne.w parameterDelimiter
	movea.l a3, a1
	move.l d3, -(sp)
	bsr.w evaluateValue
	move.l d4, -(sp)
	move.l d3, d4
	move.l 4(sp), d3
	move.l d1, d6
	tst.l d0
	beq.w expressionStored
	move.l (sp)+, d4
	addq.l #4, sp
	bra.w parametersBad
expressionBad
	addq.l #4, sp
	bra.w parametersBad
expressionStored
	movea.l a6, a0
	lea layout.VALUE_STATE(a0), a0
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	jsr prep.storeParameter
	move.l (sp)+, d4
	addq.l #4, sp
	tst.l d0
	bne.w parametersBad
parameterDelimiter
	cmpa.l a4, a3
	bhs.w parametersBad
	cmpi.b #4, (a3)
	bne.w parameterClose
	addq.l #1, a3
	bra.w parameterItem
parameterClose
	cmpi.b #15, (a3)+
	bne.w parametersBad
	cmpa.l a4, a3
	bne.w parametersBad
	movea.l d4, a4
	bra.w parametersOk
scanAdvance
	movea.l a3, a0
	bsr.w nextParameterToken
	bne.w parametersBad
	movea.l a0, a3
	bra.w scanParameterSuffix
scanFinished
	tst.w d4
	bne.w parametersBad
parametersOk
	movea.l sp, a0
	bsr.w claimParameterSet
	bne.w parametersBad
	moveq #0, d0
	bra.w parametersDone
parametersBad
	moveq #1, d0
parametersDone
	adda.w #PARAMETER_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a3/a5
	adda.w #PARAMETERS_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; parameters

; A0=per-use ParameterLocal,A6=scope,D5=canonical key,D7=target index.
; D0/CCR=status; other registers preserved. Existing parameter slots provide
; stable compact bitmap identities. A previous complete claim forbids new keys.
markParameterKey	.block
	movem.l d1-d3/a1-a2, -(sp)
	moveq #0, d1
	moveq #0, d2
	movem.l d1/a0/a2, -(sp)
	lea layout.VALUE_STATE(a6), a0
	jsr prep.parameterView
	move.l d1, d2
	movem.l (sp)+, d1/a0/a2
	tst.l d0
	bne.w bad
find
	cmp.l d2, d1
	bhs.w new
	cmp.w pkg.Parameter.Id(a1), d5
	beq.w found
	adda.w #PARAM_BYTES, a1
	addq.l #1, d1
	bra.w find
new
	tst.w layout.State.SeededUse(a6)
	bne.w bad
	cmpi.l #pkg.PARAMETER_LIMIT, d1
	bhs.w bad
	move.l d7, d3
	add.l d3, d3
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a2
	move.w 0(a2, d3.l), d3
	andi.w #PARAMETER_CLAIMED, d3
	bne.w bad
found
	move.l d1, d2
	lsr.l #3, d2
	andi.l #7, d1
	lea ParameterLocal.Seen(a0), a1
	adda.l d2, a1
	bset d1, (a1)
	bne.w bad
	addq.l #1, ParameterLocal.Count(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a1-a2
	tst.l d0
	rts
	.bend  ; markParameterKey

; A0=per-use ParameterLocal,A6=scope,D7=target index. D0/CCR=status;
; other registers preserved. Complete key sets include an empty first use.
; Values were compared with immutable snapshots by storeParameter.
claimParameterSet	.block
	suba.w #CLAIM_LOCAL_BYTES, sp
	movem.l d1-d5/a1-a2, -(sp)
	moveq #0, d1
	movem.l d2/a0/a2, -(sp)
	lea layout.VALUE_STATE(a6), a0
	jsr prep.parameterView
	movem.l (sp)+, d2/a0/a2
	bne.w bad
	moveq #0, d2
	move.l d7, d5
	addq.l #1, d5
next
	tst.l d1
	beq.w counted
	moveq #0, d3
	move.w pkg.Parameter.Id(a1), d3
	sub.w layout.State.Base(a6), d3
	bcs.w bad
	andi.l #$ffff, d3
	cmp.w layout.State.Count(a6), d3
	bhs.w bad
	.IMPORT_ENTRY a6, d3, a2, ImportsLocal.EntryA+CLAIM_SAVED_BYTES, ImportsLocal.IndexA+CLAIM_SAVED_BYTES, bad
	cmp.w records.Entry.Owner(a2), d5
	bne.w advance
	addq.l #1, d2
advance
	adda.w #PARAM_BYTES, a1
	subq.l #1, d1
	bra.w next
counted
	cmp.l ParameterLocal.Count(a0), d2
	bne.w bad
	move.l d7, d3
	add.l d3, d3
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a2
	ori.w #PARAMETER_CLAIMED, 0(a2, d3.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a1-a2
	adda.w #CLAIM_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; claimParameterSet

	.pub
; A0=destination scope,D0=canonical parameter ID,D1=module source index+1,
; D2=low,D3=high,D4=kind,A1=source parameter arena,D6=arena bytes.
; A2=descriptor identity callback (A0=Owner,D2=offset; D0/CCR=status).
; Copy a private parameter before dependency body replay.
; Identities must already be bound in this scope. D0/CCR=status; other registers
; preserved. A conflict leaves this caller-owned preparation state releasable.
seedParameter	.block
	suba.w #SEED_LOCAL_BYTES, sp
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d0, d5
	move.l d1, d7
	tst.l d4
	beq.w scalarSeed
	move.l d3, -(sp)
	move.l d2, d1
	move.l d4, d3
	move.l d6, d0
	movea.l a6, a0
	adda.l #layout.VALUE_STATE, a0
	jsr prep.copyKnownRecord
	move.l (sp)+, d3
	tst.l d0
	bne.w bad
	jsr prep.knownOwner
	jsr (a2)
	bne.w bad
scalarSeed
	move.l d2, d6
	move.l d3, d2
	tst.l d7
	beq.w bad
	cmp.w layout.State.Count(a6), d7
	bhi.w bad
	move.l d5, d0
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d4, -(sp)
	move.l d0, d4
	.IMPORT_ENTRY a6, d0, a1, ImportsLocal.EntryA+SEED_SAVED_BYTES+4, ImportsLocal.IndexA+SEED_SAVED_BYTES+4, ownerBad
	moveq #0, d3
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a1)
	beq.w new
	moveq #1, d3
	cmp.w records.Entry.Owner(a1), d7
	bne.w ownerBad
	bra.w store
new
	ori.w #1, records.Entry.Flags(a1)
	move.w d7, records.Entry.Owner(a1)
	.IMPORT_PUBLISH a6, ImportsLocal.EntryA+SEED_SAVED_BYTES+4, ImportsLocal.IndexA+SEED_SAVED_BYTES+4, ownerBad
	add.l d4, d4
	movea.l layout.MODULE_STATE+modules.OWNERS_POINTER(a6), a1
	move.w d7, 0(a1, d4.l)
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a1
	andi.w #$fffe, 0(a1, d4.l)
store
	move.l (sp)+, d4
	movea.l a6, a0
	lea layout.VALUE_STATE(a0), a0
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	jsr prep.storeParameter
	bra.w done
ownerBad
	addq.l #4, sp
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	adda.w #SEED_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; seedParameter

	.pub
; A0..A1=complete numeric token range,A2=scope state. Resolve a known
; module-scope value from inside a block before evaluating a first-pass
; conditional. Only numeric
; IDs are changed, and the control record is discarded after this call.
; D1=known i64 low/D2=high on success, D0/CCR=status; other registers preserved.
evaluateScoped	.block
	suba.w #SCOPED_LOCAL_BYTES, sp
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a6
	move.l a0, -(sp)
scanScoped
	cmpa.l a4, a5
	beq.w scopedReady
	bhi.w scopedBad
	cmpi.b #1, (a5)
	bhi.w scopedNext
	tst.b 3(a5)
	bne.w scopedNext
	moveq #0, d0
	move.w 1(a5), d0
	sub.w layout.State.Base(a6), d0
	bcs.w scopedNext
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w scopedNext
	bsr.w availableLocal
	beq.w scopedNext
	move.l d0, d1
	.IMPORT_ENTRY a6, d1, a3, ImportsLocal.EntryA+SCOPED_SAVED_BYTES+4, ImportsLocal.IndexA+SCOPED_SAVED_BYTES+4, scopedBad
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	bne.w scopedNext  ; a local declaration shadows the module value
	lea ImportsLocal.NameA+SCOPED_SAVED_BYTES+SAVED_POINTER_BYTES(sp), a1
	bsr.w entryLeafBytes
	bne.w scopedBad
	move.l d0, d6
	movea.l a0, a2
	moveq #0, d7
	move.w layout.MODULE_STATE+modules.State.Active(a6), d7
	beq.w scopedNext
	moveq #0, d4
candidate
	cmp.w layout.State.Count(a6), d4
	bhs.w scopedNext
	move.l d4, d0
	bsr.w availableLocal
	bne.w candidateNext
	move.l d4, d0
	.IMPORT_ENTRY a6, d0, a3, ImportsLocal.EntryA+SCOPED_SAVED_BYTES+4, ImportsLocal.IndexA+SCOPED_SAVED_BYTES+4, scopedBad
	cmp.w records.Entry.Owner(a3), d7
	bne.w candidateNext
	lea ImportsLocal.NameB+SCOPED_SAVED_BYTES+SAVED_POINTER_BYTES(sp), a1
	bsr.w entryLeafBytes
	bne.w scopedBad
	cmp.w d6, d0
	bne.w candidateNext
	movea.l a0, a1
	movea.l a2, a0
	move.l d6, d3
compareLeaf
	moveq #0, d1
	move.b (a0)+, d1
	bsr.w fold
	move.b d1, d2
	move.b (a1)+, d1
	bsr.w fold
	cmp.b d2, d1
	bne.w candidateNext
	subq.w #1, d3
	bne.w compareLeaf
	move.w records.Entry.Target(a3), 1(a5)
	bra.w scopedNext
candidateNext
	addq.w #1, d4
	bra.w candidate
scopedNext
	movea.l a5, a0
	bsr.w nextParameterToken
	bne.w scopedBad
	movea.l a0, a5
	bra.w scanScoped
scopedReady
	movea.l (sp)+, a0
	movea.l a4, a1
	bsr.w evaluateRange
	bra.w scopedDone
scopedBad
	addq.l #4, sp
	moveq #1, d0
scopedDone
	movem.l (sp)+, d3-d7/a0-a6
	adda.w #SCOPED_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; evaluateScoped
	.priv

; A3=entry,A6=scope state. Return A0=last dotted component, D0=its bytes.
; Explicit qualified bindings have Leaf=0, so scan the stored name itself.
entryLeafBytes	.block
	movem.l d1-d2/a2, -(sp)
	movea.l a1, a2
	moveq #0, d2
	move.w records.Entry.Length(a3), d2
	move.l records.Entry.Name(a3), d0
	move.l d2, d1
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.copyName
	bne.w done
	movea.l a2, a0
	move.l d2, d0
	movea.l a0, a1
	adda.l d0, a1
	movea.l a1, a2
leafBack
	cmpa.l a0, a1
	beq.w leafReady
	cmpi.b #'.', -(a1)
	bne.w leafBack
	lea 1(a1), a0
leafReady
	move.l a2, d0
	sub.l a0, d0
	cmp.l d0, d0
done
	movem.l (sp)+, d1-d2/a2
	rts
	.bend  ; entryLeafBytes

; A0..A1=complete numeric token range,A6=scope state. D1=known i64 low/D2=high on
; success, D0/CCR=status. The biased VM pointers are used only after every
; symbol ID has been checked against the bounded local-name arrays.
; Resolve already-declared import proxies in an owned token copy: neither source
; tokens nor proxy values are cached, so later mutable updates remain visible.
	.pub
evaluateRange	.block
	move.l d3, -(sp)
	moveq #1, d0  ; scalar consumers use the shared scalar adapter
	bsr.w evaluateValueMode
	bne.w done
	tst.l d3
	beq.w done
	moveq #1, d0
done
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; evaluateRange

	.pub
; A0=raw packed expression,A1=end,A2=scope. D0/CCR=status,D1/D2=value
; low/high,D3=kind. Strict known values only; no address/forward placeholders.
evaluateKnown	.block
	move.l a6, -(sp)
	movea.l a2, a6
	bsr.w evaluateValue
	movea.l (sp)+, a6
	tst.l d0
	rts
	.bend  ; evaluateKnown

; Same validated token binding, preserving compound values and owned offsets.
evaluateValue	.block
	moveq #0, d0
	bra.w evaluateValueMode
	.bend  ; evaluateValue
	.priv

; D0=nonzero for a scalar consumer; binding and frame setup remain shared.
evaluateValueMode	.block
	suba.w #EXPRESSION_LOCAL_BYTES, sp
	movem.l d4-d7/a0-a6, -(sp)
	move.l d0, d6
	subq.l #4, sp
	clr.l (sp)
	move.l a1, d0
	sub.l a0, d0
	beq.w rangeBad
	bcs.w rangeBad
	move.l d0, d1
	addq.l #1, d0
	andi.l #$fffffffe, d0
	suba.l d0, sp
	move.l d0, (sp)
	lea 4(sp), a2
	move.l d1, d0
	movea.l a2, a1
copyExpressionToken
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyExpressionToken
	movea.l a2, a5
	movea.l a1, a4
	lea layout.IMPORT_STATE(a6), a3
	moveq #0, d7  ; any known compound forces typed lowering
validateExpressionToken
	cmpa.l a4, a5
	beq.w compileExpression
	bhi.w rangeBad
	moveq #0, d0
	move.b (a5), d0
	cmpi.b #6, d0
	beq.w rangeBad  ; current address is unavailable at an import site
	cmpi.b #1, d0
	bhi.w nextExpressionToken
	move.l a4, d0
	sub.l a5, d0
	cmpi.l #4, d0
	blo.w rangeBad
	cmpi.b #source.FIELD_KEY_QUALIFIER, 3(a5)
	beq.w nextExpressionToken
	cmpi.b #1, 3(a5)
	bhi.w rangeBad
	moveq #0, d0
	move.w 1(a5), d0
	move.l d0, d1
	jsr expression.isBuiltin
	bne.w ordinaryExpressionName
	; A call name has no value cell. Typed lowering validates its node role.
	moveq #1, d7
	bra.w nextExpressionToken
ordinaryExpressionName
	movem.l d1-d2/a0-a2, -(sp)
	movea.l layout.State.EarlierReference(a6), a2
	move.l a2, d0
	beq.w earlierReady
	movea.l a5, a0
	movea.l a6, a1
	jsr (a2)
	bra.w earlierDone
earlierReady
	moveq #0, d0
earlierDone
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	bne.w rangeBad
	moveq #0, d1
	move.w source.NameToken.Id(a5), d1
	movem.l d1-d2/a1, -(sp)
	lea layout.VALUE_STATE(a6), a0
	jsr prep.knownOwner
	jsr bindings.getBinding
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	bne.w ordinaryValueName
	; A numeric plan has completed lexical binding, including existing proxies.
	; The shared compiler accepts only normalized identifier qualifiers.
	clr.b source.NameToken.Qualifier(a5)
	moveq #1, d7
	bra.w nextExpressionToken
ordinaryValueName
	move.l d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w rangeBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w rangeBad
	move.l d0, d3
	.IMPORT_DYNAMIC_ENTRY a6, d0, a0, ImportsLocal.EntryA+EXPRESSION_SAVED_BYTES+4, ImportsLocal.IndexA+EXPRESSION_SAVED_BYTES+4, rangeBad
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a0)
	bne.w registeredExpressionSymbol
	; Struct extents precede scopes.line's normal reference walk. Use the same
	; import registration on our copy, including lexical origin and selections.
	movea.l a5, a0
	movea.l a6, a1
	bsr.w reference
	bne.w rangeBad
	moveq #0, d0
	move.w 1(a5), d0
	sub.w layout.State.Base(a6), d0
	bcs.w rangeBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w rangeBad
	move.l d0, d3
	.IMPORT_DYNAMIC_ENTRY a6, d0, a0, ImportsLocal.EntryA+EXPRESSION_SAVED_BYTES+4, ImportsLocal.IndexA+EXPRESSION_SAVED_BYTES+4, rangeBad
registeredExpressionSymbol
	; This token belongs to the owned expression copy, never runtime source.
	; Earlier lexical/member binding already ran on this owned copy.
	moveq #0, d0
	move.w source.NameToken.Id(a5), d0
	sub.w layout.State.Base(a6), d0
	bcs.w rangeBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w rangeBad
	move.l d0, d3
	.IMPORT_DYNAMIC_ENTRY a6, d0, a0, ImportsLocal.EntryA+EXPRESSION_SAVED_BYTES+4, ImportsLocal.IndexA+EXPRESSION_SAVED_BYTES+4, rangeBad
	; Snapshot probes share replay's reference availability policy. A loop
	; body may never execute; its numeric missing IDs fail only when consumed.
	move.w layout.State.LoopDepth(a6), d0
	cmp.w layout.State.MaterializedLoops(a6), d0
	bne.w deferredExpressionSymbol
	ori.w #records.REFERENCED, records.Entry.Flags(a0)
	bra.w expressionReferenceReady
deferredExpressionSymbol
	ori.w #records.OPTIONAL_REFERENCED, records.Entry.Flags(a0)
expressionReferenceReady
	.IMPORT_DYNAMIC_PUBLISH a6, ImportsLocal.EntryA+EXPRESSION_SAVED_BYTES+4, ImportsLocal.IndexA+EXPRESSION_SAVED_BYTES+4, rangeBad
	clr.b 3(a5)
	move.l d3, d0
	lea layout.MODULE_STATE(a6), a0
	jsr modules.reference
	move.l d3, d0
	.IMPORT_DYNAMIC_ENTRY a6, d0, a0, ImportsLocal.EntryA+EXPRESSION_SAVED_BYTES+4, ImportsLocal.IndexA+EXPRESSION_SAVED_BYTES+4, rangeBad
	btst #records.IMPORT_PROXY_BIT, records.Entry.Flags+1(a0)
	beq.w knownExpressionSymbol
	movem.l a2-a5, -(sp)
	movea.l a0, a3
	lea layout.IMPORT_STATE(a6), a4
	lea findDeclaredBind, a5  ; lookup only: forward declarations cannot be allocated
	bsr.w resolve
	movem.l (sp)+, a2-a5
	bne.w rangeBad
	moveq #0, d0
	move.w d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w rangeBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w rangeBad
	move.l d0, d4
	move.l d0, d1
	move.l d3, d0
	lea layout.MODULE_STATE(a6), a0
	jsr modules.check
	bne.w rangeBad
	move.l d4, d3
	move.l d3, d0
	add.w layout.State.Base(a6), d0
	move.w d0, 1(a5)
knownExpressionSymbol
	movem.l d1-d4, -(sp)
	move.l d3, d0
	bsr.w knownLocal
	bne.w unavailable
	tst.l d4
	beq.w unavailable
	move.l d3, d0
	movem.l (sp)+, d1-d4
	tst.l d0
	beq.w nextExpressionToken
	moveq #1, d7
	bra.w nextExpressionToken
unavailable
	movem.l (sp)+, d1-d4
	bra.w rangeBad
nextExpressionToken
	movea.l a5, a0
	bsr.w nextParameterToken
	bne.w rangeBad
	movea.l a0, a5
	bra.w validateExpressionToken
compileExpression
	movea.l a4, a1
	movea.l a2, a0
	lea layout.VALUE_STATE(a6), a2
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	jsr prep.evaluate
	bra.w rangeDone
rangeBad
	moveq #1, d0
rangeDone
	move.l (sp), d4
	adda.l d4, sp
	addq.l #4, sp
	movem.l (sp)+, d4-d7/a0-a6
	adda.w #EXPRESSION_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; evaluateValueMode
	.priv

; A6=scope,D0=local index -> checked snapshot outputs D1/D2/D3/D4.
; D0/CCR=status; D7/A0 preserved. Lexical bounds remain scope-owned.
knownLocal	.block
	movem.l d7/a0, -(sp)
	move.l d0, d7
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	add.l d0, d7
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	lea layout.VALUE_STATE(a6), a0
	jsr prep.known
	movem.l (sp)+, d7/a0
	tst.l d0
	rts
	.bend  ; knownLocal
; A6=scope,D0=local index. CCR Z when available; all registers kept.
availableLocal	.block
	movem.l d0-d4, -(sp)
	bsr.w knownLocal
	bne.w done
	tst.l d4
	beq.w missing
	moveq #0, d0
	bra.w done
missing
	moveq #1, d0
done
	tst.l d0
	movem.l (sp)+, d0-d4
	rts
	.bend  ; availableLocal
; A6=scope,D7=identity,D1=low,D2=high,D3=kind,D4=defined.
; D0/CCR=status; others kept. Source policy chooses the value before this call.
storeKnown	.block
	movem.l d1-d5/a0, -(sp)
	move.l d4, d5
	move.l d3, d4
	move.l d2, d3
	move.l d1, d2
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	lea layout.VALUE_STATE(a6), a0
	jsr prep.setKnown
	movem.l (sp)+, d1-d5/a0
	tst.l d0
	rts
	.bend  ; storeKnown

; A0=token,A4=end. Advance one packed source token without inspecting its
; expression meaning. D0/CCR=status; D1 scratch.
nextParameterToken	.block
	cmpa.l a4, a0
	bhs.w badToken
	moveq #0, d1
	move.b (a0), d1
	cmpi.w #1, d1
	bls.w nameToken
	cmpi.w #3, d1
	beq.w stringToken
	cmpi.w #2, d1
	beq.w numberToken
	cmpi.w #source.TOKEN_WIDE_NUMBER, d1
	beq.w wideNumberToken
	cmpi.w #4, d1
	blo.w badToken
	cmpi.w #39, d1
	bhi.w badToken
	addq.l #1, a0
	bra.w tokenBounds
stringToken
	move.l a4, d1
	sub.l a0, d1
	cmpi.l #2, d1
	blo.w badToken
	moveq #0, d1
	move.b 1(a0), d1
	addq.l #2, d1
	adda.l d1, a0
	bra.w tokenBounds
nameToken
	addq.l #4, a0
	bra.w tokenBounds
numberToken
	adda.w #source.NUMBER_BYTES, a0
	bra.w tokenBounds
wideNumberToken
	adda.w #source.WIDE_NUMBER_BYTES, a0
tokenBounds
	cmpa.l a4, a0
	bhi.w badToken
	moveq #0, d0
	rts
badToken
	moveq #1, d0
	rts
	.bend  ; nextParameterToken

; A3=wildcard proxy,A4=import state,A5=binder,A6=scope state.
; Find one public declaration among wildcard imports of this module.
; The import itself never makes a named block live; remapped references do.
wildcardTarget	.block
	moveq #0, d0
	bra.w wildcardMode
	.bend  ; wildcardTarget

; A2/D6=exact exposed leaf, A3=origin, A5=resident lookup.
wildcardTemplateTarget	.block
	moveq #1, d0
	bra.w wildcardMode
	.bend  ; wildcardTemplateTarget

wildcardMode	.block
	suba.w #WILDCARD_LOCAL_BYTES, sp
	movem.l d2-d7/a0-a3, -(sp)
	move.w records.Entry.Flags(a3), -(sp)
	suba.l #layout.NAME_BYTES, sp  ; retain leaf across bindings that relocate names
	move.l d0, ImportsLocal.IndexB+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES(sp)
	tst.l d0
	beq.w numericLeaf
	movea.l a2, a0
	move.l d6, d0
	bra.w stableLeaf
numericLeaf
	moveq #0, d0
	move.w records.Entry.ScopeKind(a3), d0
	subq.w #1, d0
	lea ImportsLocal.NameB+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES(sp), a1
	bsr.w entryLeaf
	bne.w wildcardBad
	move.l d0, d6
stableLeaf
	cmpi.l #layout.NAME_BYTES-1, d6
	bhi.w wildcardBad
	movea.l sp, a1
	tst.l d0
	beq.w wildcardBad
copyStableLeaf
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyStableLeaf
	movea.l sp, a2
	moveq #0, d0
	move.w records.Entry.Owner(a3), d0
	subq.w #1, d0
	andi.l #$ffff, d0
	add.l d0, d0
	movea.l HEADS_POINTER(a4), a0
	moveq #0, d7
	move.w 0(a0, d0.l), d7
	moveq #0, d5
wildcardItem
	tst.w d7
	beq.w wildcardDone
	move.l d7, d0
	subq.w #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a3
	adda.l d0, a3
	moveq #0, d7
	move.w Item.Next(a3), d7
	cmpi.w #2, Item.Unqualified(a3)
	bne.w wildcardItem
	moveq #0, d0
	move.w Item.Target(a3), d0
	lea ImportsLocal.NameB+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES(sp), a1
	bsr.w entryName
	bne.w wildcardBad
	move.l d0, d4
	add.w d6, d4
	addq.w #1, d4
	cmpi.w #layout.NAME_BYTES-1, d4
	bhi.w wildcardBad
	lea layout.BUFFER(a6), a1
copyWildcardModule
	move.b (a0)+, (a1)+
	subq.w #1, d0
	bne.w copyWildcardModule
	move.b #'.', (a1)+
	movea.l a2, a0
	move.l d6, d0
copyWildcardLeaf
	move.b (a0)+, (a1)+
	subq.w #1, d0
	bne.w copyWildcardLeaf
	lea layout.BUFFER(a6), a0
	move.l d4, d0
	tst.l ImportsLocal.IndexB+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES(sp)
	bne.w wildcardTemplate
	bsr.w globalBind
	bne.w wildcardBad
	move.l d1, d2
	sub.w layout.State.Base(a6), d2
	bcs.w wildcardItem
	andi.l #$ffff, d2
	cmp.w layout.State.Count(a6), d2
	bhs.w wildcardBad
	move.l d2, d0
	.IMPORT_ENTRY a6, d0, a0, ImportsLocal.EntryA+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES, ImportsLocal.IndexA+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES, wildcardBad
	move.w layout.NAME_BYTES(sp), d0
	bsr.w targetDeclared
	bne.w wildcardItem
	move.w layout.NAME_BYTES(sp), d0
	bsr.w targetPublic
	bne.w wildcardItem
	tst.w d5
	beq.w wildcardMatch
	cmp.w d1, d5
	beq.w wildcardItem
	bra.w wildcardBad
wildcardMatch
	move.w d1, d5
	bra.w wildcardItem
wildcardTemplate
	moveq #0, d4
	move.w Item.Target(a3), d4
	addq.l #1, d4
	bsr.w probeQualifiedTemplateExport
	cmpi.l #TEMPLATE_EXPORT_ABSENT, d0
	beq.w wildcardItem
	bra.w wildcardExit
wildcardDone
	tst.l ImportsLocal.IndexB+WILDCARD_SAVED_BYTES+PROXY_FLAGS_BYTES+layout.NAME_BYTES(sp)
	beq.w wildcardNumericDone
	moveq #TEMPLATE_EXPORT_ABSENT, d0
	bra.w wildcardExit
wildcardNumericDone
	tst.w d5
	beq.w wildcardBad
	move.w d5, d1
	moveq #0, d0
	bra.w wildcardExit
wildcardBad
	moveq #1, d0
wildcardExit
	adda.l #layout.NAME_BYTES, sp
	addq.l #2, sp
	movem.l (sp)+, d2-d7/a0-a3
	adda.w #WILDCARD_LOCAL_BYTES, sp
	tst.l d0
	rts
	.bend  ; wildcardMode

; A0/D0=bytes to compare with A2 prefix. D0/CCR=status, others preserved.
prefixEqual	.block
	movem.l d1-d3/a0-a1, -(sp)
	movea.l a2, a1
	move.l d0, d3
loop
	moveq #0, d1
	move.b (a0)+, d1
	bsr.w fold
	move.w d1, d2
	move.b (a1)+, d1
	bsr.w fold
	cmp.b d1, d2
	bne.w bad
	subq.w #1, d3
	bne.w loop
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; prefixEqual

; A0=raw source-name token. Return A0/D0 lexical bytes (drop scope prefix for
; unqualified spellings). D0 is length on success, CCR Z explicitly signals success.
; D1/A1 scratch; A6=scope state.
tokenName	.block
	cmpi.b #1, (a0)
	bhi.w bad
	moveq #0, d1
	move.b 3(a0), d1
	cmpi.w #1, d1
	bhi.w bad
	move.l d1, -(sp)
	moveq #0, d0
	move.w 1(a0), d0
	sub.w layout.State.Base(a6), d0
	bcs.w popBad
	andi.l #$ffff, d0
	cmp.w layout.State.Count(a6), d0
	bhs.w popBad
	tst.l (sp)+
	beq.w leaf
	bsr.w entryName
	bne.w bad
	bra.w ok
leaf
	bsr.w entryLeaf
	bne.w bad
ok
	cmp.l d0, d0
	rts
popBad
	addq.l #4, sp
bad
	moveq #1, d0
	rts
	.bend  ; tokenName

; Copy only at a binder boundary that still takes contiguous source bytes.
; A3=origin,A1=destination,A6=scope,D6=length. D0/CCR=status,A2=destination.
loadQualifiedSpelling	.block
	movem.l d1/a0, -(sp)
	move.l records.Entry.Name(a3), d0
	move.l d6, d1
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.copyName
	movea.l a1, a2
	movem.l (sp)+, d1/a0
	rts
	.bend  ; loadQualifiedSpelling

; D0=entry index,A6=scope. D0/CCR=status,D1=path,D2=length. Other regs kept.
entryPath	.block
	movem.l a0-a1, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	andi.l #$ffff, d0
	lea layout.LEXICAL_STATE(a6), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w done
	moveq #0, d2
	move.w records.Entry.Length(a1), d2
	move.l records.Entry.Name(a1), d0
	jsr lexical.namePath
done
	adda.w #records.ENTRY_BYTES, sp
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; entryPath

; D0=entry index,A1=caller NAME_BYTES buffer,A6=scope state.
; A0/D0=owned full bytes; D1/A1 scratch.
entryName	.block
	movem.l d2/a2-a3, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	movea.l a1, a2  ; caller owns returned spelling
	andi.l #$ffff, d0
	lea layout.LEXICAL_STATE(a6), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w failed
	moveq #0, d2
	move.w records.Entry.Length(a1), d2
	move.l records.Entry.Name(a1), d0
	move.l d2, d1
	movea.l a2, a1
	jsr lexical.copyName
	bne.w failed
	movea.l a2, a0
	move.l d2, d0
	cmp.l d0, d0
	bra.w done
failed
	tst.l d0
done
	adda.w #records.ENTRY_BYTES, sp
	movem.l (sp)+, d2/a2-a3
	rts
	.bend  ; entryName

; Same as entryName, but derive the final component from the stored full name.
; Entry.Leaf describes first-intern context, which may have been a qualified
; declaration before this bare alias token. D1/A1 scratch.
entryLeaf	.block
	bsr.w entryName
	bne.w done
	movea.l a0, a1
	move.l d0, d1
scan
	cmpi.b #'.', (a1)+
	bne.w next
	movea.l a1, a0
	move.l d1, d0
	subq.w #1, d0
next
	subq.w #1, d1
	bne.w scan
	cmp.l d0, d0
done
	rts
	.bend  ; entryLeaf

; D1=qualified path,D5=first component bytes,D6=qualified bytes,A3=origin.
; D0=1 to record definition-time availability, 0 at completion. D0/CCR=status,
; D1=target,D2=struct ID plus one or zero for exact symbols. Other registers kept.
resolveStructMember	.block
	movem.l d3-d7/a0-a5, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	movea.l d0, a5
	movea.l d1, a4
	movea.l a4, a2
	lea layout.LEXICAL_STATE(a6), a0
parents
	moveq #0, d7
	move.w records.Entry.ProxyOriginScope(a3), d7
ancestor
	moveq #0, d3
	tst.w d7
	beq.w candidate
	move.l d7, d0
	subq.w #1, d0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d7
	move.w records.Entry.Owner(a1), d7
	moveq #0, d0
	move.w records.Entry.Length(a1), d0
	add.l d6, d0
	addq.l #1, d0
	cmpi.l #layout.NAME_BYTES-1, d0
	bls.w ownerPath
	cmpa.l a4, a2
	beq.w ancestor  ; an overlong exact candidate cannot hide outer scopes
	bra.w bad
ownerPath
	move.l records.Entry.Name(a1), d0
	jsr lexical.namePath
	bne.w bad
	move.l d1, d3
candidate
	move.l a2, d0
	tst.l d3
	beq.w declared
	moveq #0, d1
	move.l d3, d2
	jsr lexical.rebase
	bne.w bad
	move.l d1, d0
declared
	movea.l sp, a1
	bsr.w findDeclaredPath
	beq.w matched
	lea layout.LEXICAL_STATE(a6), a0
	tst.l d3
	bne.w ancestor
	cmpa.l a4, a2
	bne.w bad
	; For the member fallback the suffix must consist of a single field.
	cmpa.w #0, a5
	bne.w field
	tst.w records.Entry.MemberBase(a3)
	beq.w bad
field
	tst.l d5
	beq.w bad
	move.l a4, d0
	jsr lexical.parent
	bne.w bad
	movea.l d1, a2
	move.l d1, d0
	jsr lexical.parent
	bne.w bad
	tst.l d1
	bne.w bad
	bra.w parents
matched
	cmpa.l a4, a2
	beq.w exact
	btst #records.STRUCT_TYPE_BIT, records.Entry.Flags+1(a0)
	beq.w bad  ; a nearer nonstruct declaration shadows outer struct types
	moveq #0, d0
	move.w records.Entry.Target(a0), d0
	sub.w layout.State.Base(a6), d0
	addq.w #1, d0
	cmpa.w #0, a5
	bne.w fieldTarget
	cmp.w records.Entry.MemberBase(a3), d0
	bne.w bad
fieldTarget
	movea.l d0, a5
	move.l a4, d0
	tst.l d3
	beq.w fieldDeclared
	moveq #0, d1
	move.l d3, d2
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.rebase
	bne.w bad
	move.l d1, d0
fieldDeclared
	movea.l sp, a1
	bsr.w findDeclaredPath
	move.l a5, d2
	bra.w done
exact
	moveq #0, d2
	bra.w done
bad
	moveq #1, d0
done
	adda.w #records.ENTRY_BYTES, sp
	movem.l (sp)+, d3-d7/a0-a5
	tst.l d0
	rts
	.bend  ; resolveStructMember

; D0=path,A1=caller Entry destination,A6=scope. D0/CCR=status,D1=target,
; A0=caller's declared value Entry on success. Other registers kept.
findDeclaredPath	.block
	lea layout.LEXICAL_STATE(a6), a0
	moveq #0, d1
	jsr lexical.lookupPath
	bne.w done
	tst.w d1
	beq.w bad
	move.l d1, d0
	subq.w #1, d0
	jsr lexical.readEntry
	bne.w done
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a1)
	beq.w bad
	moveq #0, d1
	move.w records.Entry.Target(a1), d1
	movea.l a1, a0
	moveq #0, d0
	rts
bad
	moveq #1, d0
done
	rts
	.bend  ; findDeclaredPath

; Lookup-only binder adapter: discard the copied Entry before returning.
; A0/D0=name,A1=scope ignored,A6=scope. D0/status,D1=target; no view escapes.
findDeclaredBind	.block
	movem.l a0-a1, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	movea.l sp, a1
	bsr.w findDeclared
	adda.w #records.ENTRY_BYTES, sp
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; findDeclaredBind

; A0/D0=name bytes,A1=caller Entry destination,A6=scope.
; D0=status,D1=target,A0=caller-owned declared Entry.
; Preserve remaining registers. Only the value namespace has declarations.
findDeclared	.block
	movem.l d2/a1-a4, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	movea.l a1, a4
	movea.l a0, a1
	lea layout.LEXICAL_STATE(a6), a0
	moveq #0, d1
	moveq #0, d2
	jsr lexical.findBinding
	bne.w bad
	tst.w d1
	beq.w bad
	move.l d1, d0
	subq.w #1, d0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w bad
	movea.l sp, a3
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a3)
	beq.w bad
	moveq #0, d1
	move.w records.Entry.Target(a3), d1
	movea.l a4, a0
	movea.l a4, a1
	moveq #records.ENTRY_BYTES/4-1, d2
copyEntry
	move.l (a3)+, (a1)+
	dbra d2, copyEntry
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #records.ENTRY_BYTES, sp
	movem.l (sp)+, d2/a1-a4
	tst.l d0
	rts
	.bend  ; findDeclared

; D0=path,A5=binder,A6=scope. Bind an already indexed origin, optionally
; demanding a provider facet. Other binders and new identities use the
; caller's text path. D0/CCR=status or NEEDS_SPELLING,D1=bound ID on success.
bindPath	.block
	movem.l d2/a0-a3, -(sp)
	move.l d0, d2
	lea findDeclaredBind, a0
	cmpa.l a0, a5
	beq.w declared
	cmpa.l layout.State.DependencyBinder(a6), a5
	bne.w spelling
	lea layout.LEXICAL_STATE(a6), a0
	moveq #0, d1
	move.w layout.State.BindingNamespace(a6), d1
	jsr lexical.lookupPath
	bne.w done
	tst.w d1
	beq.w spelling
	subq.w #1, d1
	add.w layout.State.Base(a6), d1
	movea.l layout.State.DependencyResolve(a6), a3
	cmpa.w #0, a3
	beq.w good
	suba.l a0, a0
	move.l d2, d0
	movea.l a6, a1
	movea.l layout.State.DependencyContext(a6), a2
	jsr (a3)
	cmpi.l #2, d0
	bne.w done
good
	moveq #0, d0
	bra.w done
declared
	suba.w #records.ENTRY_BYTES, sp
	movea.l sp, a1
	bsr.w findDeclaredPath
	adda.w #records.ENTRY_BYTES, sp
	bra.w done
spelling
	moveq #NEEDS_SPELLING, d0
done
	movem.l (sp)+, d2/a0-a3
	tst.l d0
	rts
	.bend  ; bindPath

; A0/D0=qualified name,A5=binder,A6=scope state. D0/status,D1/ID,D2scratch;
; A0/A1 scratch. No process pointer is stored in preparation metadata.
; Optional DependencyResolve: A0/D0=original spelling, or null A0/D0=path.
; D1=bound consumer ID,
; A1=scope,A2=DependencyContext. D0=0 success,1 invalid,2 absent (retain D1).
; All other registers are preserved. Resolve preserves existing local facets.
globalBind	.block
	movem.l d2/a0-a3, -(sp)
	move.l d0, -(sp)
	move.w layout.State.Current(a6), -(sp)
	clr.w layout.State.Current(a6)
	movea.l a6, a1
	jsr (a5)
	move.w (sp)+, layout.State.Current(a6)
	cmpi.l #RESOLVED_LOOKUP, d0
	beq.w resident
	tst.l d0
	bne.w done
	movea.l layout.State.DependencyResolve(a6), a3
	cmpa.w #0, a3
	beq.w done
	; The ordinary binder owns caller-local identity and spelling precedence.
	; A dependency resolver fills only facets for this demanded spelling. It
	; must preserve local declarations and never enumerate provider exports.
	movea.l 8(sp), a0
	move.l (sp), d0
	movea.l a6, a1
	movea.l layout.State.DependencyContext(a6), a2
	jsr (a3)
	cmpi.l #2, d0  ; no configured provider: retain ordinary binding
	bne.w done
resident
	moveq #0, d0
done
	addq.l #4, sp
	movem.l (sp)+, d2/a0-a3
	tst.l d0
	rts
	.bend  ; globalBind

; D1=ASCII byte; other registers preserved.
fold	.block
	cmpi.b #'A', d1
	blo.w done
	cmpi.b #'Z', d1
	bhi.w done
	addi.b #32, d1
done
	rts
	.bend  ; fold
	.include "imports_template_collisions.i"
	.include "import_statements.i"
	.include "import_routes.i"
	.include "../language/template_exposure.i"
	.priv
; A0=owned Block,D0=row count,D1=row width. No Used/count publication.
; Failure retains old payload and all descriptor fields; D0/CCR=status.
reserveRows	.block
	cmpi.l #RECORD_LIMIT, d0
	bhi.w bad
	mulu.w d1, d0
	mulu.w #RECORD_LIMIT, d1
	jsr memory.reserveBounded
	rts
bad
	moveq #1, d0
	rts
	.bend  ; reserveRows
	.endsection

.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_PREPARATION_PROGRESS
	.section data, kind=data
	.priv
BindingView	.word layout.State.Count, layout.State.Base, layout.State.Current
	.word layout.LEXICAL_STATE, layout.LEXICAL_STATE, 0
	.word records.ENTRY_BYTES, records.Entry.Name, records.Entry.Length, records.Entry.Flags
	.word records.Entry.Owner
	.long lexical.copyName, lexical.readEntry
	.word records.Entry.Target
	.word layout.MODULE_STATE+modules.FLAGS, layout.MODULE_STATE+modules.OWNERS, layout.MODULE_STATE+modules.ORIGINS
	.endsection
.endif
.endif
.endif
	.endmodule
