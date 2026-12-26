; Preparation-only lexical scopes. Packed records retain numeric identities only.
; @opforge-owner: opforge.assembler.symbols.scopes
	.module opforge.assembler.symbols.scopes
	.cpu 68020
	.include "../../debug/telemetry_macros.i"
	.include "../../debug/binding_telemetry.i"
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.platform.memory as memory
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.symbols.preparation_values as prep
	.use opforge.assembler.values.values as values
	.use opforge.assembler.prepare.expression as expr
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.sections as sections
	.use opforge.assembler.prepare.output_metadata as outputMetadata
	.use opforge.assembler.language.structs as structs
	.use opforge.assembler.values.structs as struct_values
	.use opforge.packages.format as pkg
	.use opforge.packages.names as package_names
	.use opforge.vm.prvm.packed_branch as branch_parser
	.use opforge.vm.prvm.packed_loop as loop_parser
	.use opforge.vm.prvm.abi as loop_abi
	.use opforge.assembler.symbols.iterators as iterators
	.use opforge.assembler.symbols.binding_plans as plans
	.use opforge.assembler.symbols.bindings as bindings
	.include "../../debug/hotspot_telemetry.i"
	.pub
LIMIT = layout.LIMIT
ENTRY_BYTES = records.ENTRY_BYTES
AMBIGUOUS_BINDING_OWNER = plans.AMBIGUOUS_OWNER
INDEX = layout.INDEX
BUFFER = layout.BUFFER
MODULE_STATE = layout.MODULE_STATE
IMPORT_STATE = layout.IMPORT_STATE
DECLARED = 1
REFERENCED = records.REFERENCED
OPTIONAL_REFERENCED = records.OPTIONAL_REFERENCED; skipped conditional RHS still carries graph references
EXPLICIT = 4
FIELD_BUFFER_BYTES = layout.NAME_BYTES
; Caller-owned per-line reference policy; offsets are relative to operand tail.
REFERENCE_MASK_BYTES = (source.MAX_LINE+7)/8
ReferencePolicy	.struct
Valid	.word ?
TailBytes	.word ?
Opcode	.word ?
Qualifier	.byte ?
Reserved	.byte ?
Used	.res REFERENCE_MASK_BYTES
Additive	.word ?  ; complete per-operand structural proofs
Update	.word ?  ; exact packed register update operands
	.endstruct
REFERENCE_POLICY_BYTES = ReferencePolicy.Update+2
SAVED_FIELD_STATE_BYTES = 3*2
SAVED_BASE_BYTES = 4
KIND_BLOCK = 1
KIND_NAMESPACE = 2
KIND_TEMPLATE_ORIGIN = 4; unindexed spelling metadata, never an actual scope opener
KIND_LOOKUP_ORIGIN = 5; bare occurrence whose owner-qualified spelling cannot fit
KIND_NAMESPACE_PART = 6; shares its closing directive with the parent namespace
LEXICAL_BLOCK_BIT = 7
LEXICAL_BLOCK = 1<<LEXICAL_BLOCK_BIT; preparation-only: macro hygiene without a reachability unit
INDENT_FLAG_BIT = source.FLAG_INDENT-1
KEY_BLOCK = 1
KEY_ENDBLOCK = 2
KEY_END = 3
KEY_NAMESPACE = 4
KEY_ENDNAMESPACE = 5
KEY_MODULE = 6
KEY_ENDMODULE = 7
KEY_PUB = 8
KEY_PRIV = 9
KEY_USE = 10
KEY_SECTION = 11
KEY_ENDSECTION = 12
KEY_REGION = 13
KEY_PLACE = 14
KEY_SEGMENT = 15
KEY_ENDSEGMENT = 16
KEY_MACRO = 17
KEY_ENDMACRO = 18
KEY_OUTPUT = 19
KEY_STRUCT = structs.KEY_STRUCT
KEY_ENDSTRUCT = structs.KEY_ENDSTRUCT
KEY_DB = structs.KEY_DB
KEY_DW = structs.KEY_DW
KEY_IF = 24
KEY_ELSE = 25
KEY_ELSEIF = 26
KEY_ENDIF = 27
KEY_IFDEF = 28
KEY_IFNDEF = 29
KEY_MATCH = 30
KEY_CASE = 31
KEY_DEFAULT = 32
KEY_ENDMATCH = 33
KEY_PACK = 34
KEY_MAPFILE = 35
KEY_EXPORT_SECTIONS = 36
KEY_LINKLIB = 37
KEY_SPLICE = 38
KEY_LOCAL_LET = 39
KEY_LOCAL_VAR = 40
KEY_LOCAL_ASSIGN = 41
KEY_IFLET = 42
KEY_GUARDLET = 43
KEY_ENDGUARD = 44
KEY_GUARD = 45
KEY_ISSET = 46
KEY_EXPORT = 47
KEY_EXTERN = 48
SECTION_STATE = IMPORT_STATE+imports.SCRATCH_BYTES
STRUCT_STATE = SECTION_STATE+sections.SCRATCH_BYTES
BINDING_PLANS = STRUCT_STATE+structs.SCRATCH_BYTES
VIEWS = BINDING_PLANS+plans.STATE_BYTES
; Only a package ID below Base can match. $ffff is always outside that range.
PACKAGE_ID = VIEWS+4
PACKAGE_ROLE = PACKAGE_ID+2
SCRATCH_BYTES = PACKAGE_ROLE+2
	.include "scope_views.i"
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; One lexical-session owner, organized by responsibility below. These literal
; facets share this module, its private helpers and its current code section.
; Keep their order: visibility and emitted instruction/table order are shared.
	.include "scope_session.i"  ; Session lifetime, identity allocation and the common name binder.
	.include "scope_bindings.i"  ; Occurrence plans, member proxies and declaration/configuration availability.
	.include "scope_operand_identities.i"  ; Package register candidates and temporary iterator identities.
	.include "scope_configuration.i"  ; Configuration statement binding and typed snapshot transfer/remapping.
	.include "scope_records.i"  ; Ordinary record lowering, earlier references and update visibility.
	.include "scope_completion.i"  ; Staged layout/output completion, forward binding and nominal identities.
	.include "scope_declarations.i"  ; Module authorization, labels/repetition and lexical scope declarations.
	.include "scope_lookup.i"  ; Name composition, hashed lexical lookup and shared directive keyword lookup.
	.include "scope_templates.i"  ; Directive classification and declaration-context template rebinding/visibility.

	.pub
; A0=numeric writer record,A1=scope. D0=existing shared scope KEY_* role;
; other registers preserved. No binding effects. May remember a package role.
statementRole	.block
	movem.l d1-d3/a0-a2/a6, -(sp)
	movea.l a1, a6
	bsr.w directiveHead
	bne.w absent
	move.l d1, d0
	bsr.w keyword
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a2/a6
	rts
	.bend  ; statementRole

; A0=writer record,A1=scope. Apply namespace controls while an assembler
; branch is known inactive. A labelled opener supplies only a lexical identity.
; D0/CCR=status; other registers preserved. No other scope effects are run.
inactiveNamespace	.block
	movem.l d1-d3/d7/a0-a6, -(sp)
	movea.l a1, a6
	movea.l a0, a5
	bsr.w directiveHead
	bne.w ordinary
	tst.b 1+source.NameToken.Qualifier(a2)
	bne.w ordinary
	move.l d1, d0
	bsr.w keyword
	cmpi.l #KEY_NAMESPACE, d0
	beq.w namespace
	cmpi.l #KEY_ENDNAMESPACE, d0
	bne.w ordinary
namespace
	move.l d0, d1
	moveq #0, d0
	move.b source.RecordHeader.Length(a5), d0
	lea 1(a5, d0.w), a4
	lea source.RECORD_HEADER_BYTES(a5), a0
	moveq #-1, d7
	cmpa.l a0, a2
	beq.w headReady
	moveq #0, d7
	move.w source.NameToken.Id(a0), d7
headReady
	movea.l a2, a0
	moveq #KIND_NAMESPACE, d2
	.VIEW_ENTER a6
	cmpi.l #KEY_NAMESPACE, d1
	beq.w opening
	bsr.w closeScope
	bra.w scoped
opening
	tst.l d7
	bmi.w unlabelled
	bsr.w openScope.lexicalName
	bra.w scoped
unlabelled
	bsr.w openScope
scoped
	.VIEW_LEAVE a6
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/d7/a0-a6
	tst.l d0
	rts
	.bend  ; inactiveNamespace

; A0=numeric writer record. D0/CCR=0 found,1 absent; D1=head ID,
; A2=dot token. Other registers preserved.
directiveHead	.block
	moveq #0, d1
	move.b (a0), d1
	addq.w #1, d1
	cmpi.w #9, d1
	blo.w absent
	lea 4(a0), a2
	cmpi.b #1, (a2)
	bhi.w head
	cmpi.b #7, 4(a2)
	beq.w namedHead
	cmpi.b #5, 4(a2)
	bne.w absent
	cmpi.w #14, d1
	blo.w absent
	addq.w #5, a2
	bra.w head
namedHead
	cmpi.w #13, d1
	blo.w absent
	addq.w #4, a2
head
	cmpi.b #7, (a2)
	bne.w absent
	cmpi.b #1, 1(a2)
	bhi.w absent
	moveq #0, d1
	move.w 2(a2), d1
	moveq #0, d0
	rts
absent
	moveq #1, d0
	rts
	.bend  ; directiveHead
	.priv
	.priv
Words
	.byte KEY_END, 3, "end"
	.byte KEY_BLOCK, 5, "block"
	.byte KEY_ENDBLOCK, 8, "endblock"
	.byte KEY_ENDBLOCK, 4, "bend"
	.byte KEY_NAMESPACE, 9, "namespace"
	.byte KEY_ENDNAMESPACE, 12, "endnamespace"
	.byte KEY_ENDNAMESPACE, 4, "endn"
	.byte KEY_MODULE, 6, "module"
	.byte KEY_ENDMODULE, 9, "endmodule"
	.byte KEY_PUB, 3, "pub"
	.byte KEY_PRIV, 4, "priv"
	.byte KEY_USE, 3, "use"
	.byte KEY_SECTION, 7, "section"
	.byte KEY_ENDSECTION, 10, "endsection"
	.byte KEY_REGION, 6, "region"
	.byte KEY_PLACE, 5, "place"
	.byte KEY_PACK, 4, "pack"
	.byte KEY_OUTPUT, 6, "output"
	.byte KEY_MAPFILE, 7, "mapfile"
	.byte KEY_EXPORT_SECTIONS, 14, "exportsections"
	.byte KEY_LINKLIB, 7, "linklib"
	.byte KEY_EXPORT, 6, "export"
	.byte KEY_EXTERN, 6, "extern"
	.byte KEY_SEGMENT, 7, "segment"
	.byte KEY_ENDSEGMENT, 10, "endsegment"
	.byte KEY_ENDSEGMENT, 4, "ends"
	.byte KEY_MACRO, 5, "macro"
	.byte KEY_ENDMACRO, 8, "endmacro"
	.byte KEY_ENDMACRO, 4, "endm"
	.byte KEY_STRUCT, 6, "struct"
	.byte KEY_ENDSTRUCT, 9, "endstruct"
	.byte KEY_DB, 2, "db"
	.byte KEY_DW, 2, "dw"
	.byte KEY_IF, 2, "if"
	.byte KEY_ELSE, 4, "else"
	.byte KEY_ELSEIF, 6, "elseif"
	.byte KEY_ENDIF, 5, "endif"
	.byte KEY_IFDEF, 5, "ifdef"
	.byte KEY_IFNDEF, 6, "ifndef"
	.byte KEY_MATCH, 5, "match"
	.byte KEY_CASE, 4, "case"
	.byte KEY_DEFAULT, 7, "default"
	.byte KEY_ENDMATCH, 8, "endmatch"
	.byte KEY_SPLICE, 6, "splice"
	.byte KEY_LOCAL_LET, 3, "let"
	.byte KEY_LOCAL_VAR, 3, "var"
	.byte KEY_LOCAL_ASSIGN, 6, "assign"
	.byte KEY_IFLET, 5, "iflet"
	.byte KEY_GUARDLET, 8, "guardlet"
	.byte KEY_ENDGUARD, 8, "endguard"
	.byte KEY_GUARD, 5, "guard"
	.byte KEY_ISSET, 5, "isset"
	.byte 0
	.align 2  ; the next module shares this instruction section
	.include "../language/statement_binding.i"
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
