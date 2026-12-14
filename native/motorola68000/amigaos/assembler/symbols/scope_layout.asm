; Shared preparation-only scope storage. Persisted names retain offsets and IDs.
; @opforge-owner: opforge.assembler.symbols.scope_layout
	.module opforge.assembler.symbols.scope_layout
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.symbols.preparation_values as prep
	.use opforge.platform.memory as memory
	.use opforge.assembler.symbols.iterators as iterators
	.use opforge.assembler.symbols.lexical_store as lexical
	.pub
; Source counts and index+1 links are words; zero denotes an empty link.
; The package base further bounds the available global identity range.
LIMIT = 65535
; Composed lexical paths include invocation scopes as well as source names.
NAME_BYTES = records.NAME_BYTES
ENTRY_BYTES = records.ENTRY_BYTES
State	.struct
Base	.word ?
Count	.word ?
Current	.word ?
Ended	.word ?
ArenaUsed	.long ?  ; logical spelling bytes, excluding terminators
FirstBound	.word ?
FirstExplicit	.word ?
DeclarationFlags	.long ?  ; spelling policy captured at first declaration
EndDirective	.word ?
Changed	.word ?
FileContent	.word ?
ReserveRoutine	.long ?
Package	.long ?  ; validated preparation capsule, never serialized
LoopDepth	.word ?
LoopBindings	.res iterators.SLOTS_BYTES
LoopParents	.res iterators.LIMIT*2
PendingRepeat	.word ?
Deferred	.word ?  ; shared conditional preparation depth for this record
MaterializedLoops	.word ?  ; physical preparation loops with selected iterations
PreviewBinding	.word ?  ; identity-only preview forbids candidate publication
BindingNamespace	.word ?  ; zero=value/template spelling, one=encoding name
EarlierReference	.long ?  ; preparation-only lexical snapshot binder
DependencyResolve	.long ?  ; optional demanded stored-interface binding callback
DependencyTemplateProbe	.long ?  ; optional metadata-only public template query
DependencyContext	.long ?  ; borrowed active dependency registry, never serialized
DependencyOwners	.long ?  ; optional sparse used-address whole-block owner bridge
DependencyBinder	.long ?  ; real binder for immutable dependency admission at references
DependencyFailed	.word ?  ; sticky failed demand; partial publication cannot be replayed
AcquiredUse	.long ?  ; one-shot callback after ordinary .use binding
SeededUse	.word ?  ; configuration already owns this acquired import's values
TemplateOwner	.word ?  ; defining module during generated template lookup only
Active	.word ?  ; scope has begun and owns its preparation tables
.endstruct
ITERATOR_STATE = State.LoopDepth
; The numeric post-binding block index has its own ordinary Block.
INDEX = State.Active+2
LEXICAL_STATE = INDEX+memory.Block.Used+4
BUFFER = LEXICAL_STATE+lexical.STATE_BYTES
MODULE_STATE = BUFFER+NAME_BYTES
VALUE_STATE = MODULE_STATE+modules.SCRATCH_BYTES
IMPORT_STATE = VALUE_STATE+prep.STATE_BYTES
	.endmodule
