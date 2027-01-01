# Native runtime boundary inventory

The [inventory check](../../scripts/workflow/check_native_runtime_boundary_inventory.py)
tracks selected native modules and follows their literal includes. Each entry
lists the complete set of files reviewed for that module. Runtime parity
requires separate execution tests.
The complementary [import contract](native-runtime-boundary-contract-v0_1.md)
documents the retained typed-value and package-validation dependencies beyond
the selected VM surfaces here; those semantic edges are not wire-only imports.

### Scope and reviewed responsibilities

| Owner | Responsibility and boundary |
| --- | --- |
| CLI entry | Resolve arguments, input and target; construct the driver request and present results. No grammar or encoding. |
| Assembly driver and helpers | Adapt CLI inputs to the source program, coordinate private module compilation and publication callbacks, manage capture/prepared storage lifetimes and route finalized outputs. The driver adapter supplies explicit module inputs to optional incremental lookup; invalid or unavailable metadata causes a per-module miss. The shared persistent `.ofm` image is adopted for incremental reuse and final linking; its validity metadata is invalidated before replacement. Publication retires the pending image borrow. |
| Source program | Own canonical path planning, discovery traversal, configuration frontend and source scheduling. It is the sole authority for configured module order before root macro execution. Root execution carries that order through `SELECTED`/`ENTRY_FILE` state and `ModuleStarts`; packed record spans are not independently reordered or mapped. Acquire and index sources, assemble Work rows and ordered Dependency spelling rows, then synchronously invoke publication through a borrowed View. The root and configuration frontends remain distinct stationary owners. |
| Module producer | Borrow acquisition callbacks for source/asset actions during private replay; physical I/O stays with acquisition. Copy each bounded Request into an owned Attempt; borrow its dependency rows and spelling pool through compilation. SeedScope independently supplies configuration bindings. Compile private frontends or adopt validated OFMI, bind declared sections and publish one numeric occurrence. Current Request rows retain dependency order and duplicates; no synthetic owner/reference stream or OFIP inventory remains. |
| Template format | Validate the flat interface’s immutable template rows and capsules independently of frontend capture; capture/install remains with its existing preparation owner. |
| Incremental objects | Compare an exact input key, source/dependency stamps and sparse persisted-origin guards before hydration. Publish each OFI marker only after its shared OFMI image; damaged or superseded metadata rebuilds that module. |
| Lexical store | Own copied numeric lexical identities over independent name/entry pager owners, with resident folded hashes and bucket links in the existing eight-byte bridge. Fixed-size semantic rows have checked dense offsets and remain in RAM chunks; only spelling backing has a 64 KiB payload budget. Semantic reads and writes retain their storage-failure behavior; post-binding retirement releases names while numeric entries remain available. |
| Configuration program | Build and validate sparse unbound configuration records in the existing `.ofi` transaction; evaluate through the same graph/configuration owners. No physical-reader cache or second schedule. |
| Preparation/frontend | Bind numeric source records, construct bounded VM requests and coordinate shared declarations/templates. Included request builders borrow session storage. The record sink copies a bounded diagnostic spelling for an identified prepared record while the lexical view is live. The native driver renders it only after that record fails instruction selection. Grammar and expansion remain with shared language/VM owners. |
| Preparation values | Own mutable source-position snapshots, durable parameter records and normalized numeric evaluation in a scope-independent state. Imports retain lexical normalization, visibility and parameter-set claims. Explicit published base/count bounds govern access; no second identity-count authority exists. Parameter rows and arena remain separately framed cache inputs; schema/replay exports survive snapshot reset. |
| Import routing | Resolve generic alias and full-path routes with a bounded ordinal cache. Provider lookup, binding, target availability and declaration semantics remain with their existing owners and are checked on each resolution. |
| Layout, dependencies and sections | Select source spans and compiled whole owners through one bounded queue. Follow immutable relocation edges, place fragments and emit bytes/fixups through assembly's private object facet. Shared directive dispatch precedes instruction encoding; unresolved directives do not fall through. Instruction candidates, predicates and encodings remain package-defined. |
| Module provider | Resolve demanded exports, remap identities and hydrate templates from stored interfaces. Value hydration acquires a validated export and complete descriptor through the interface reader; it no longer builds a synthetic one-export interface. The descriptor is copied before closure callbacks can invalidate its lease. Canonical lookup keys use internal scope binders that preserve source qualification and writer first-name metadata. Prefix routing uses an optional 1,280-byte numeric route table keyed by a verified immutable lexical name handle; module-list generation invalidates stale routes. It caches prefix selections only, never entity results or payload pointers. No CPU parsing. |
| Output plan and Hunk image | Validate finalized geometry and serialize caller-owned bytes/relocations. No source acquisition or instruction selection. |
| Candidate lookup | The assembly session verifies the package row order and retains owner boundaries until release. The encoder narrows the candidate span by numeric mnemonic and qualifier. Package predicates, candidate priority and encoding stay with their existing owners. |
| Package loader/validation | Acquire external or borrowed embedded packages and validate identity, bounds, regions and records. Preparation policy validation delegates to its shared VM owner. |
| VM executors | Execute numeric package contracts over bounded requests and caller storage. TKVM normalization/composition and encoding interval helpers belong here. EXVM's source-record import supplies wire constants, not assembler orchestration. ExprVM's configured string-provider callback is an explicit service ABI; its existing session state is not reentrant. |

Section preparation normalizes literal names through a scope-owned binder:
qualified occurrences keep the full spelling, while bare occurrences select the
final lexical component independently of stored leaf metadata. Complete literal
names drive slots, map keys and published section inventories. The binder's
address is excluded from incremental keys. Pending concrete/logical openings
carry their declaring module binding in a two-byte owner field; runtime geometry
ignores it. Compiled-object adapters supply the same owner for synthesized
openings. The persisted module-image format is unchanged.

Ordinary placed-section Bin output reuses the final-pass emission callback and
canonical sparse spans used by raw-PC Bin. Placement owns origins and bounds;
the span owner orders initialized ranges by address, independently of payload
order, and the existing flat stream fills holes. Hunk and explicit section
selection retain indexed payload geometry. BIN/PRG descriptors send their resolved
range directly to the extracted fixed-range transport, without repeating output
selection or adding state. Harness-auto selection is unchanged.

Source output options use shared directive descriptors and EXVM constructor
observations. Preparation owns bounded drafts and transactional record publication;
assembly resolves expression-valued options at their selected source position,
and the existing output owner validates and writes canonical descriptors.
Template head queries reuse the shared fragment binder and required whole-line
recipes; composed calls retain their generated-call path. Argument values and
declaration heads share the scope rebinder with explicit iterator-priority policy.
Section and region identities use the preparation section owner’s exact-name bank,
separate from ordinary folded symbol IDs. Selected output, geometry and import-map
dispatch borrow one current lexical view, including reconstructed template lines.
Exact geometry spelling uses original TKVM source spans rather than policy-folded
lexemes. The existing fragment tokenizer joins once into caller-owned bounded
storage when that spelling must survive tokenization. Incremental map keys copy
concrete names from the same exact-name bank; logical map keys retain their folded
source identity.
Instruction-width selection observes declaration finalization through the value
owner and reached ExprVM reads. The existing wider-row rule consumes that fact
for raw, semantic and sequence candidates; no parallel evaluator is introduced.

Source discovery and replay use the same
[file-derived module name](../../native/motorola68000/amigaos/assembler/source/module_stem.i)
rule. Both take the stem before the final extension and add an underscore
if it begins with an ASCII digit. Discovery owns the stem buffer. Replay
borrows its preview buffer until the next preview.

Driver helpers remain private routines in their existing owner. Ordinary
source scheduling always uses `source.program`; per-module incremental lookup
may reuse a stored object but does not bypass discovery/configuration through a
second persisted schedule. The former cohort owner and its adapters are removed.
Fresh physical acquisition retains complete BODY recipes once, including static
children, and marks completion after the whole selected subtree closes. The
physical `.bcp` cache and its projection, suspend/resume and prefix-recovery state
are removed. A guarded `.ofi` hit installs actual sparse, body-incomplete captures
through acquisition; only a later object miss needs a separate selected BODY
read. Both paths preserve selection, source origins and ordinary capture leases.
Incremental module keys describe the package/tool/root settings, incoming typed
configuration and map state, the spellings consumed by configuration remapping,
and ordered configured provider spellings. Exact keys retain no unrelated lexical
inventory. OIC3 metadata retains a sparse path guard for every nonzero template
`Def.Origin` and optional statement `Row.Origin` in its actual stored OFMI.
Reuse checks the complete guard sequence before hydration; shifted IDs, missing
paths or incomplete metadata produce a safe miss. No shared lexical journal,
revision authority, origin dirty bitmap or reset notification remains. Early admission replays a sparse, unbound
configuration program through these same graph/evaluator owners. Its independent
`modules.configuration_program` owner builds and validates the offset-only wire;
it does not evaluate expressions or publish bindings. The existing object
transaction owns source stamps, bounded lookup and payload integrity. Acquisition
alone remaps origins and installs actual incomplete capture regions; a late
object miss follows normal body acquisition. Literal first-candidate includes
are certified at acquisition, then reauthorized and stamp/access checked before
installation; unsafe selections use physical preparation instead. There is no
second scheduler or saved ambient state. Early admission replays a sparse, unbound
configuration program through these same graph/evaluator owners. Its independent
`modules.configuration_program` owner builds and validates the offset-only wire;
it does not evaluate expressions or publish bindings. The existing object
transaction owns source stamps, bounded lookup and payload integrity. Acquisition
alone remaps origins and installs actual incomplete capture regions; a late
object miss follows normal body acquisition. Literal first-candidate includes
are certified at acquisition, then reauthorized and stamp/access checked before
installation; unsafe selections use physical preparation instead. There is no
second scheduler or saved ambient state.
Acquisition reports each acquired source/asset owner and borrowed path directly
to its cache session's synchronous source recorder, including assets whose later
stream fails. No notification packet or path-change comparison remains. Its
origin map retains registration/rebinding; its author path remains real
resolution input.
`amigaos.dos.interface.Fib` is the shared directory-entry layout for source
acquisition and cache invalidation. Native callers own their open DOS base
pointers and use the interface's inline helpers after loading the pointer
into `A6`. The interface has no base storage to replay in the root frontend.
The `amigaos.dos` module also supplies a `base` slot for its default calls.

The reviewed sources preserve package ownership of CPU/family semantics and
shared handling of generic directives. Each VM has its own consolidated v1
contract; native execution assumes that contract while retaining package/container
integrity and bounds checks. See the
[current parity gaps](../plans/native-runtime-reset.md#remaining-parity-and-qualification-gaps).

The provider binding-scan diagnostic review retains the existing ownership
boundaries. Its changes add only gated hotspot measurements and counter identities;
the provider routines, possible imports, section declarations and literal include
closure remain unchanged. The shared hotspot macro includes also refresh the
source fingerprints for the driver, frontend, expression preparation and import
routing closures without adding runtime responsibilities to those owners. Disabled
measurements retain the original calls and conditional branches and emit no
observer code, imports or storage.

The qualified-template admission review adds leading-dot heads to the frontend's
existing guarded probe. Its routines, imports, storage, diagnostics and literal
include closure are unchanged; only that reviewed source fingerprint changes.
The template owner's existing idle-session installation boundary is unchanged.

The unscoped-loop review moves the existing frontend source-control callback
after declaration normalization and conditional selection. The source controller
adds one declaration-owner import and reuses the runtime label restriction; it
retains its existing routines and storage. Its depth comparison leaves retained
nested-loop policy with runtime repetition. Frontend routines, imports, storage
and literal include closure are unchanged.

The call-argument review keeps whole-call syntax validation in the installed
ExprVM grammar and selected argument interpretation in existing package
projections. Operand binding produces a caller-owned, tail-relative consumption
mask only after complete structural row proof; scope publication borrows it for
that instruction. Successful candidate masks are unioned, opaque candidates stay
conservative, and ordinary callers retain all references. The frontend owns the
40-byte handoff; the operand producer adds 76 scratch bytes and the scope consumer
eight private bytes. A separate 256-byte syntax copy reuses lexical qualifier
normalization without changing the source record. No persistent symbol flags,
serialized policy, VM opcode or target-specific grammar is introduced.

The call-value projection now reads a selected packed number when the
child spans exactly one numeric token. This preserves the direction literal
inserted by PRVM. Other scalar inputs retain the compiled evaluator.
The encoding module's routines, imports, storage and diagnostic surface are
unchanged. The operand-path helper uses the existing bounded tuple selector
for a scalar prefix followed by parentheses. See the
[operand source forms](operand-source-forms.md) for both contracts.

### How to read and maintain the audit

`scripts/workflow/check_native_runtime_boundary_inventory.py` pins full source
text and repository-relative paths for each audited module's literal include
closure. Includes resolve relative to the including file, including nested
same-directory helpers. Shared includes are covered once per module. Imported
modules are independent owners and are not recursively included in that closure.

The lists below summarize possible static definitions across **both conditional
arms**. Debug imports are possible dependencies, not assertions about a release
executable. Macro bodies are hashed but not expanded or counted as module
routines, imports or sections. Repeated section declarations are retained;
public/private visibility is not inferred. The report's file-qualified diagnostic
mentions are lexical review hints, including comments, rather than reachable
error-path proof. Dynamic or template-local includes, missing files and include
cycles fail closed because this audit cannot safely summarize them.

The guard checks these documented facts as well as source hashes, representative
routine definitions and required imports. A helper-only change therefore needs
review too. Review responsibilities, callbacks, state and imports before changing
snapshots; do not regenerate them merely to silence drift. `--report` prints the
validated inventory and diagnostic hints. This check supplies structural drift
evidence, not semantic enforcement, timing, memory or fresh native proof.

## `opforge.assembler.driver`

Source: `native/motorola68000/amigaos/assembler/driver.asm`

Entry: `assemble`. Static routines: 109. Possible imports: 83. Section declarations: `code`, `data`, `bss`, `bss`, `data`, `code`.

Literal include closure (27 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/binding_telemetry.i`, `native/motorola68000/amigaos/debug/binding_telemetry_noop.i`, `native/motorola68000/amigaos/debug/binding_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/capture_telemetry.i`, `native/motorola68000/amigaos/debug/capture_telemetry_noop.i`, `native/motorola68000/amigaos/debug/capture_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/capture_lifetime.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_noop.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/driver_archives.i`, `native/motorola68000/amigaos/assembler/driver_progress.i`, `native/motorola68000/amigaos/assembler/driver_diagnostics.i`, `native/motorola68000/amigaos/assembler/driver_prepared_store.i`, `native/motorola68000/amigaos/assembler/driver_selection.i`, `native/motorola68000/amigaos/assembler/driver_lexical_store.i`, `native/motorola68000/amigaos/assembler/driver_packages.i`, `native/motorola68000/amigaos/assembler/source/live_sizing.i`, `native/motorola68000/amigaos/assembler/modules/private.i`, `native/motorola68000/amigaos/assembler/modules/private_seed.i`, `native/motorola68000/amigaos/assembler/modules/incremental.i`, `native/motorola68000/amigaos/assembler/modules/interfaces.i`, `native/motorola68000/amigaos/assembler/source/cursor.i`, `native/motorola68000/amigaos/assembler/source/acquisition_adapter.i`.

Routines: `assemble`, `assembleRequest`, `executeOnce`, `readExact`, `prepare`, `archiveNeedsSource`, `prepareCliInputs`, `readManifestPath`, `closeInput`, `run`, `appendHunkEmission`, `appendEmission`, `allocateOutput`, `appendReloc`, `copy`, `planExplicitSources`, `replayCapturedSpan`, `releaseScheduledFrontend`, `releaseCapturedSources`, `orderFailureLocation`, `prepareOrderedSources`, `publishSource`, `assembleWithArchives`, `notifyProgress`, `beginProgress`, `beginModuleProgress`, `endModuleProgress`, `finishModuleProgress`, `finishProgress`, `replayReportedSpan`, `reportFailure`, `sourceOriginPath`, `locateFailure`, `hexField`, `reportWarning`, `reportMessage`, `writeDiagnostic`, `reportInstructionFailure`, `reportTokenizerFailure`, `completeRootRecords`, `visitRootRecords`, `completeObjectLayouts`, `flushRootLayouts`, `completeObjectSections`, `closeRootObjectSection`, `visitPreparedPages`, `indexPreparedStore`, `materializePreparedStore`, `captureLogicalSelection`, `prepareSelectionDiscovery`, `resolveLogicalSelection`, `observeSelectionDeclaration`, `configureLexicalStorage`, `activatePackage`, `packageForLayout`, `admitLayoutCpu`, `findPackage`, `retainPackageLeases`, `releasePackageLeases`, `testAcquisitionWhile`, `testAcquisitionIf`, `testAcquisitionMatch`, `testAcquisitionGuard`, `previewAcquisitionPlace`, `openAcquisitionSizing`, `acquisitionModuleEntries`, `publishAcquisitionPrefix`, `normalizeAcquisitionLayout`, `acquisitionRecordView`, `retireAcquisitionSizing`, `sealAcquisitionBindings`, `tryPrivateModule`, `privateCheckText`, `privateCheckStoredText`, `prepareProducer`, `persistProducer`, `privateReleaseAttempt`, `incrementalRestorePublication`, `privateRetainKnown`, `privateGlobalSeed`, `cacheInspect`, `incrementalBegin`, `prepareCacheRequest`, `incrementalTry`, `incrementalAccepted`, `incrementalSave`, `incrementalReleaseAttempt`, `incrementalInvariantKey`, `configureModuleObjects`, `storeModuleObject`, `incrementalPublished`, `incrementalFinish`, `buildConfigurationProgram`, `storedInterfaceModuleId`, `beginStoredInterfaces`, `configureSourceReplay`, `observeAcquiredUse`, `captureAcquiredParameters`, `captureView`, `releaseCaptureView`, `drainPrepared`, `beginSourceAcquisition`, `beginRootFrontend`, `sourceAcquisitionFailure`, `prepareSequentialSources`, `retireSourcePublicationBorrows`, `savePlannedRoot`, `materializeSourceBody`, `retireSourceBody`.

Imports: `amigaos.exec`, `amigaos.dos.interface`, `opforge.assembler.symbols.lexical_store`, `opforge.assembler.modules.bindings`, `opforge.assembler.prepare.frontend`, `opforge.assembler.prepare.name_observations`, `opforge.assembler.language.statement_execution`, `opforge.assembler.source.acquisition`, `opforge.assembler.source.program`, `opforge.assembler.source.captures`, `opforge.assembler.source.replay`, `opforge.assembler.source.record_sink`, `opforge.assembler.source.listing_rows`, `opforge.assembler.source.capture`, `opforge.platform.paged_store`, `opforge.assembler.symbols.scopes`, `opforge.assembler.layout.assembly`, `opforge.assembler.layout.state`, `opforge.assembler.layout.session`, `opforge.assembler.prepare.expression`, `opforge.assembler.symbols.acquisition_bindings`, `opforge.assembler.source.acquisition_decisions`, `opforge.assembler.layout.sections`, `opforge.assembler.layout.hunk_placement`, `opforge.assembler.layout.section_claims`, `opforge.assembler.prepare.section_selection`, `opforge.assembler.output.artifacts`, `opforge.assembler.output.hunk_debug`, `opforge.assembler.output.numbers`, `opforge.assembler.output.symbol_rows`, `opforge.assembler.modules.output_symbols`, `opforge.assembler.output.plan`, `opforge.assembler.output.records`, `opforge.assembler.output.spans`, `opforge.assembler.prepare.metadata`, `opforge.packages.format`, `opforge.packages.loader`, `opforge.assembler.api`, `opforge.platform.files`, `opforge.assembler.layout.linklib`, `opforge.assembler.source.archive_build`, `opforge.assembler.modules.incremental`, `opforge.packages.source_profiles`, `opforge.assembler.modules.configuration_program`, `opforge.assembler.modules.configuration`, `opforge.platform.memory`, `opforge.assembler.source.records`, `opforge.assembler.symbols.storage`, `opforge.assembler.values.values`, `opforge.assembler.modules.graph`, `opforge.assembler.source.record_view`, `opforge.assembler.layout.block_index`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.source.paths`, `opforge.assembler.modules.compiler`, `opforge.assembler.modules.producer`, `opforge.assembler.modules.templates`, `opforge.assembler.language.templates`, `opforge.assembler.language.statements`, `opforge.assembler.modules.statement_image`, `opforge.assembler.modules.image`, `opforge.assembler.modules.records`, `opforge.assembler.modules.registry`, `opforge.assembler.modules.object_store`, `opforge.assembler.modules.assembly_interface`, `opforge.assembler.modules.interfaces`, `opforge.assembler.modules.admission`, `opforge.assembler.prepare.sections`, `opforge.assembler.symbols.imports`, `opforge.assembler.symbols.preparation_values`, `opforge.assembler.language.repeat_activation`, `opforge.assembler.language.branches`, `opforge.assembler.language.repetition`, `opforge.assembler.symbols.scalar_observations`, `opforge.assembler.layout.encoding`, `opforge.assembler.source.control`, `opforge.assembler.source.defines`, `opforge.assembler.symbols.binding_records`, `opforge.debug.memory_profile`, `opforge.debug.binding_diagnostic`, `opforge.debug.capture_profile`, `opforge.debug.capture_lifetime`, `opforge.debug.hotspot_profile`.

## `opforge.assembler.prepare.frontend`

Source: `native/motorola68000/amigaos/assembler/prepare/frontend.asm`

Entry: `captureStatementRole`. Static routines: 212. Possible imports: 64. Section declarations: `bss`, `front_code`, `code`, `data`, `bss`, `data`.

Literal include closure (20 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/capture_telemetry.i`, `native/motorola68000/amigaos/debug/capture_telemetry_noop.i`, `native/motorola68000/amigaos/debug/capture_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_noop.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_profile.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_unique.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_structured.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_generated_capture.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_structured_layout.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_fragment_req.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_template_spelling.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_dictionary.i`, `native/motorola68000/amigaos/assembler/ascii_equal.i`, `native/motorola68000/amigaos/assembler/prepare/frontend_occurrences.i`, `native/motorola68000/amigaos/assembler/language/statement_frontend.i`.

Routines: `captureStatementRole`, `captureHead`, `selectConditional`, `scratchSize`, `begin`, `copyMemberKeys`, `exportBindings`, `exportSeeds`, `beginFileDerived`, `endFileDerived`, `setLine`, `line`, `captureLine`, `replayLine`, `previewCapture`, `previewAuthoredCall`, `previewCapturedPlace`, `capturedPreview`, `authoredCapture`, `authoredCall`, `previewPlace`, `bindCapture`, `bindCaptureWithSyntax`, `physicalCapture`, `copyCaptureBytes`, `captureCandidates`, `captureSpelling`, `captureHeadSpelling`, `captureCandidate`, `tokenizeLine`, `selectSourceSyntax`, `lowerTokens`, `logicalTokenView`, `writeWithHeadPolicy`, `resolveAttachedHead`, `selectLiveHead`, `selectHeadPolicy`, `namedDeclaration`, `writeTokens`, `namedFragmentCandidate`, `configureWriter`, `bodyFragmentCandidate`, `retainedFragmentBody`, `fragmentLinePlan`, `noteGeneratedGroup`, `textNameBody`, `substitutedHeadPlan`, `numericSuffixPlan`, `numericSuffixOverlap`, `retainedSuffixOverlap`, `fragmentSuffixOverlap`, `fragmentLine`, `initialPlan`, `setBodyReplay`, `sourceDirective`, `rejectSourceError`, `nextStructuredChoice`, `enterStructuredLayout`, `leaveStructuredLayout`, `prepareStructuredLocal`, `queueStructuredWrite`, `expireBranchLocals`, `retainLocalFailure`, `templateActivity`, `createCapturedRecipe`, `capturedLineRecipe`, `physicalLineRecipe`, `initLineRecipe`, `planSpelling`, `descriptorSpelling`, `sourceDescriptors`, `captureFragments`, `requestFragments`, `generatedPlan`, `expansionDepth`, `expansionCursor`, `groupedCall`, `templateRole`, `previewExpansion`, `scopeState`, `conditionalState`, `listingView`, `listingRecord`, `listingInvocation`, `setListingInvocation`, `visitListingInvocation`, `visitListingExtent`, `listingAnchors`, `listingSuppressed`, `nextExpansion`, `observeListingInvocation`, `nextTemplate`, `expandRecord`, `processRecord`, `mapRenderedWarningColumns`, `mapWarningColumns`, `data`, `sourceScalar`, `classifyFile`, `authoredInclude`, `fileOperand`, `unwrapCheckedData`, `wrapperName`, `exactTemplateName`, `leafName`, `runFilePlan`, `fileLine`, `endFile`, `complete`, `completeBegin`, `completeLayouts`, `completeLayoutsEnd`, `completeOutputs`, `completeBindings`, `completeRecords`, `completeEnd`, `parameterBytes`, `copyParameters`, `indexBlocks`, `selectBlocks`, `activate`, `finish`, `bindInstructionLine`, `captureDiagnosticSpelling`, `clearNameFacts`, `observeInstructionNames`, `clearRawSource`, `activeTemplateSource`, `rawSourceView`, `requiresLexicalView`, `metadataAuthority`, `configureOutputLexical`, `normalizeStateRecord`, `structuredStateHead`, `borrowOutputLexical`, `invokeOutputPrepare`, `outputDescriptors`, `checkLexicalSession`, `configure`, `activateGrammar`, `attachPackage`, `classifyCpuTransition`, `cpuTransition`, `switchPackage`, `updateRole`, `declarationRole`, `loopRole`, `fileRole`, `selectFileIdentity`, `bindMember`, `bind`, `bindTextName`, `templateIdentity`, `equal`, `profileSearch`, `assetSearch`, `profileCall`, `profilePhysicalName`, `profileNames`, `projectProfileLine`, `invocationToken`, `markInvocation`, `structuredReference`, `structuredBindIterator`, `structuredLocalMark`, `structuredLocalRewind`, `inspectStructuredOperands`, `inspectCapturedOperands`, `queueTextRead`, `declarationGuard`, `inspectDeclared`, `inspectKeyword`, `memberLeaf`, `replaceInspection`, `beginGeneratedCapture`, `endGeneratedCapture`, `captureGeneratedRow`, `structuredNewSlot`, `structuredSet`, `structuredCheckList`, `structuredCheckText`, `structuredTextChunk`, `packedCaptureLocal`, `structuredBranch`, `writeStructuredBranch`, `structuredError`, `prepareStructuredRecord`, `addTemplatePlanSpelling`, `setTemplateCallSpelling`, `templateListingInput`, `publishTemplateListing`, `tokenizeLabeledTemplate`, `planExpandedCall`, `buildDictionary`, `dictionaryBucket`, `nextDictionaryMatch`, `lookupPackage`, `lookupStateArgument`, `lookupDictionary`, `hasInstruction`, `classifyOccurrence`, `publishOccurrence`, `occurrenceSpelling`, `addOccurrence`, `derivedOccurrence`, `statementLine`, `statementRequest`, `statementInvoke`, `statementInvokeExpanded`, `invokeStatement`, `statementIntern`, `statementKeywordIntern`.

Imports: `opforge.assembler.prepare.output_metadata`, `opforge.assembler.prepare.state_directives`, `opforge.assembler.layout.state`, `opforge.assembler.prepare.name_observations`, `opforge.assembler.prepare.name_source`, `opforge.assembler.prepare.syntax_view`, `opforge.assembler.prepare.sections`, `opforge.assembler.symbols.lexical_store`, `opforge.packages.format`, `opforge.packages.candidate_ranges`, `opforge.packages.source_import`, `opforge.packages.source_translation`, `opforge.packages.names`, `opforge.assembler.source.records`, `opforge.assembler.source.payload_bounds`, `opforge.assembler.source.occurrences`, `opforge.assembler.symbols.members`, `opforge.assembler.prepare.member_syntax`, `opforge.assembler.prepare.prepare`, `opforge.assembler.prepare.operand_surface`, `opforge.assembler.prepare.operand_binding`, `opforge.assembler.prepare.expression`, `opforge.assembler.prepare.data`, `opforge.assembler.prepare.metadata`, `opforge.assembler.symbols.scopes`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.binding_records`, `opforge.assembler.language.structs`, `opforge.assembler.language.conditionals`, `opforge.assembler.source.defines`, `opforge.assembler.language.templates`, `opforge.assembler.language.template_index`, `opforge.assembler.source.capture`, `opforge.assembler.source.paths`, `opforge.assembler.language.macro_plans`, `opforge.assembler.language.statement_heads`, `opforge.assembler.language.statement_session`, `opforge.assembler.language.statement_execution`, `opforge.assembler.language.statements`, `opforge.assembler.symbols.imports`, `opforge.assembler.symbols.preparation_values`, `opforge.assembler.layout.block_index`, `opforge.assembler.modules.bindings`, `opforge.platform.memory`, `opforge.vm.tkvm.runtime`, `opforge.vm.tkvm.abi`, `opforge.vm.tkvm.fragments`, `opforge.assembler.language.macro_fragments`, `opforge.vm.tkvm.control`, `opforge.assembler.prepare.tokenizer_capsule`, `opforge.vm.prvm.macro_runtime`, `opforge.vm.prvm.macro_fragments`, `opforge.vm.prvm.packed_file`, `opforge.assembler.language.declaration`, `opforge.vm.prvm.packed_declaration`, `opforge.vm.prvm.packed_loop`, `opforge.vm.prvm.runtime`, `opforge.vm.prvm.abi`, `opforge.assembler.language.text_names`, `opforge.vm.prvm.packed_text`, `opforge.debug.memory_profile`, `opforge.debug.capture_profile`, `opforge.debug.hotspot_profile`, `opforge.vm.prvm.packed_branch`.

## `opforge.assembler.prepare.prepare`

Source: `native/motorola68000/amigaos/assembler/prepare/prepare.asm`

Entry: `line`. Static routines: 15. Possible imports: 12. Section declarations: `front_code`, `code`, `bss`.

Literal include closure (0 files): (none).

Routines: `line`, `lineUnfolded`, `lineObserved`, `lineWithRoles`, `lineMode`, `observeScalar`, `alignmentComma`, `copy`, `tupleTail`, `name`, `validateNameSequence`, `packageRegister`, `prepareTextDirective`, `string`, `compile`.

Imports: `opforge.packages.format`, `opforge.assembler.layout.state`, `opforge.assembler.source.records`, `opforge.assembler.prepare.expression`, `opforge.assembler.prepare.operand_wrappers`, `opforge.assembler.prepare.products`, `opforge.assembler.prepare.nested_operands`, `opforge.vm.prvm.packed_loop`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.packed_branch`, `opforge.vm.prvm.packed_text`, `opforge.vm.prvm.macro_runtime`.

## `opforge.assembler.prepare.operand_binding`

Source: `native/motorola68000/amigaos/assembler/prepare/operand_binding.asm`

Entry: `line`. Static routines: 35. Possible imports: 11. Section declarations: `code`.

Literal include closure (4 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`, `native/motorola68000/amigaos/packages/candidate_tables.i`.

Routines: `instructionHead`, `line`, `lineWithReferences`, `lineWithFacts`, `lineWithRefusal`, `lineWithIndex`, `keySpan`, `needsTrials`, `matchUnaccepted`, `normalizeOperandSurface`, `normalizeDefaultScalar`, `normalizeDefaultUpdate`, `insertDefaultScalar`, `copyRecord`, `needsCandidates`, `split`, `shape`, `originalSpan`, `trialSpan`, `span`, `table`, `rowProjections`, `projections`, `projection`, `rolePath`, `tupleLeaf`, `scalarSyntax`, `exactName`, `registerName`, `candidateNames`, `consumeCall`, `consumeSpan`, `conservativePolicy`, `publishPolicy`, `merge`.

Imports: `opforge.packages.format`, `opforge.packages.candidate_ranges`, `opforge.assembler.symbols.scopes`, `opforge.assembler.source.records`, `opforge.assembler.source.payload_bounds`, `opforge.assembler.prepare.nested_operands`, `opforge.assembler.prepare.register_mask`, `opforge.assembler.prepare.expression`, `opforge.assembler.prepare.products`, `opforge.vm.prvm.abi`, `opforge.debug.runtime_profile`.

## `opforge.assembler.prepare.expression`

Source: `native/motorola68000/amigaos/assembler/prepare/expression.asm`

Entry: `configure`. Static routines: 31. Possible imports: 14. Section declarations: `front_code`, `code`, `bss`.

Literal include closure (9 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`, `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_noop.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_enabled.i`.

Routines: `configure`, `deferCompile`, `configureBuiltins`, `isBuiltin`, `capsuleSpan`, `literalCapsule`, `normalizeSyntax`, `validateSyntax`, `bindFields`, `rawTokenEnd`, `compile`, `compileUnfolded`, `observeSyntax`, `observeAnchor`, `isLiteral`, `compileValue`, `compileValueUnfolded`, `configureRequest`, `compileMode`, `requiresTyped`, `compoundSymbols`, `bareTypeScalar`, `leafStability`, `evaluate`, `evaluateWithSymbols`, `evaluateWithObservations`, `evaluateWithStability`, `evaluateWithSectionOffsets`, `testAvailability`, `evaluateTransient`, `evaluateValue`.

Imports: `opforge.vm.prvm.abi`, `opforge.vm.exprvm.runtime`, `opforge.assembler.prepare.fold`, `opforge.vm.exvm.runtime`, `opforge.vm.exprvm.values_runtime`, `opforge.assembler.values.values`, `opforge.assembler.values.records`, `opforge.assembler.values.structs`, `opforge.assembler.symbols.bindings`, `opforge.platform.memory`, `opforge.assembler.source.records`, `opforge.debug.runtime_profile`, `opforge.debug.memory_profile`, `opforge.debug.hotspot_profile`.

## `opforge.assembler.symbols.preparation_values`

Source: `native/motorola68000/amigaos/assembler/symbols/preparation_values.asm`

Entry: `begin`. Static routines: 18. Possible imports: 6. Section declarations: `front_code`, `code`.

Literal include closure (0 files): (none).

Routines: `begin`, `reserve`, `release`, `clearSnapshots`, `knownOwner`, `parameterOwner`, `known`, `setKnown`, `localIndex`, `parameterView`, `parameterRecord`, `evaluate`, `storeParameter`, `parameterBytes`, `copyParameters`, `exportSeeds`, `copyKnownRecord`, `knownView`.

Imports: `opforge.platform.memory`, `opforge.assembler.values.values`, `opforge.assembler.values.structs`, `opforge.assembler.prepare.expression`, `opforge.packages.format`, `opforge.vm.exprvm.runtime`.

## `opforge.assembler.symbols.imports`

Source: `native/motorola68000/amigaos/assembler/symbols/imports.asm`

Entry: `resolve`. Static routines: 88. Possible imports: 17. Section declarations: `front_code`, `code`, `data`.

Literal include closure (16 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`, `native/motorola68000/amigaos/debug/binding_telemetry.i`, `native/motorola68000/amigaos/debug/binding_telemetry_noop.i`, `native/motorola68000/amigaos/debug/binding_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_noop.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/symbols/import_dependencies.i`, `native/motorola68000/amigaos/assembler/symbols/imports_template_collisions.i`, `native/motorola68000/amigaos/assembler/symbols/import_statements.i`, `native/motorola68000/amigaos/assembler/symbols/import_routes.i`, `native/motorola68000/amigaos/assembler/language/template_exposure.i`, `native/motorola68000/amigaos/assembler/language/template_keys.i`, `native/motorola68000/amigaos/platform/copy_bytes.i`.

Routines: `begin`, `reserveItems`, `reserveSelections`, `reserve`, `release`, `captureValue`, `invalidateMutable`, `configurationTarget`, `targetSpelling`, `admitAcquired`, `boundModuleTarget`, `moduleLevel`, `line`, `reference`, `qualification`, `qualifiedTarget`, `admit`, `referenceTemplate`, `referenceNamespace`, `demandReference`, `selectedTarget`, `selectedWithProvider`, `finish`, `resolveTemplate`, `templateAliasTarget`, `templateAliasCandidate`, `validateSelected`, `resolve`, `resolveMode`, `targetDeclared`, `targetPublic`, `parameters`, `markParameterKey`, `claimParameterSet`, `seedParameter`, `evaluateScoped`, `entryLeafBytes`, `evaluateRange`, `evaluateKnown`, `evaluateValue`, `evaluateValueMode`, `knownLocal`, `availableLocal`, `storeKnown`, `nextParameterToken`, `wildcardTarget`, `wildcardTemplateTarget`, `wildcardMode`, `prefixEqual`, `tokenName`, `loadQualifiedSpelling`, `entryName`, `entryLeaf`, `resolveStructMember`, `findDeclaredPath`, `findDeclaredBind`, `readDeclared`, `bindPath`, `globalBind`, `fold`, `reserveRows`, `seedDependency`, `checkWholeQualifiedImport`, `checkTemplateAliasSelection`, `checkTemplateClaim`, `checkUnqualifiedTemplateClaim`, `probeQualifiedTemplateExport`, `hasSelection`, `admitWildcardHead`, `nextDirect`, `matchSelection`, `clearRoutes`, `locateFilter`, `locateRoute`, `getRoute`, `putRoute`, `templateExposure`, `exposureImportHead`, `exposureLocalModule`, `exposureAdvanceItem`, `exposureRequest`, `exposureCursorCheck`, `exposureSpans`, `exposureSpanBound`, `exposureCommitCursor`, `exposurePublish`, `exposureCopy`, `statementKeywordBytes`.

Imports: `opforge.assembler.symbols.binding_records`, `opforge.platform.memory`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.preparation_values`, `opforge.assembler.symbols.lexical_store`, `opforge.assembler.modules.bindings`, `opforge.assembler.prepare.sections`, `opforge.assembler.prepare.expression`, `opforge.packages.format`, `opforge.assembler.source.records`, `opforge.assembler.symbols.bindings`, `opforge.assembler.values.values`, `opforge.assembler.values.structs`, `opforge.vm.exprvm.assignment`, `opforge.debug.runtime_profile`, `opforge.debug.binding_diagnostic`, `opforge.debug.hotspot_profile`.

## `opforge.assembler.prepare.data`

Source: `native/motorola68000/amigaos/assembler/prepare/data.asm`

Entry: `check`. Static routines: 1. Possible imports: 8. Section declarations: `front_code`, `code`, `bss`.

Literal include closure (0 files): (none).

Routines: `check`.

Imports: `opforge.assembler.symbols.lexical_store`, `opforge.packages.format`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.binding_records`, `opforge.assembler.symbols.imports`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.macro_runtime`, `opforge.assembler.source.records`.

## `opforge.assembler.layout.assembly`

Source: `native/motorola68000/amigaos/assembler/layout/assembly.asm`

Entry: `beginSizing`. Static routines: 77. Possible imports: 43. Section declarations: `bss`, `code`.

Literal include closure (10 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/layout/data_reserve.i`, `native/motorola68000/amigaos/assembler/layout/sizing_widths.i`, `native/motorola68000/amigaos/assembler/layout/fragments.i`, `native/motorola68000/amigaos/assembler/layout/object_link.i`, `native/motorola68000/amigaos/assembler/layout/capture_locals.i`, `native/motorola68000/amigaos/assembler/layout/data_strings.i`, `native/motorola68000/amigaos/assembler/layout/data_emit.i`.

Routines: `beginSizing`, `beginGrowingSizing`, `publish`, `testGuardAtFrontier`, `selectGuardAtFrontier`, `advance`, `finishSizing`, `emit`, `release`, `assemble`, `execute`, `growingFrontier`, `validateSession`, `validateOwners`, `initialize`, `beginPass`, `beginSweep`, `traverse`, `finishSweep`, `finishPass`, `retire`, `verifyFinalDecisions`, `verifyDecisions`, `missedDecision`, `decisionSource`, `moduleEntries`, `refreshViews`, `restoreInitialPackage`, `statement`, `listDeclaration`, `listRepetition`, `listInactiveRepetition`, `listSection`, `listNumeric`, `observeDeclaration`, `declarationFacts`, `observeScopes`, `instructionMayChange`, `finalizeDeclaration`, `warnByte`, `warn`, `layoutScalar`, `markInstructionRelocs`, `markDataReloc`, `name`, `emitGap`, `emitBytes`, `reserveDataBytes`, `emitExtent`, `beginSizingWidths`, `releaseSizingWidths`, `sizingInstruction`, `reserveSectionBytes`, `alignmentScalar`, `filledAlignment`, `emitPaddingBytes`, `emitAlignment`, `emitCompiledObject`, `closeObjectSection`, `objectFragment`, `releaseObjects`, `objectTarget`, `objectImportedTarget`, `objectResolve`, `objectApplyPatch`, `objectAddresses`, `objectRelocations`, `applyCaptureLocal`, `captureTextChunks`, `captureCellTriple`, `clearCaptureText`, `copyCaptureText`, `storeCaptureText`, `setCaptureTextCell`, `dataStringSymbol`, `checkDataRange`, `emitData`.

Imports: `opforge.packages.candidate_ranges`, `opforge.packages.format`, `opforge.packages.object_fields`, `opforge.assembler.layout.session`, `opforge.assembler.values.values`, `opforge.assembler.symbols.parameters`, `opforge.assembler.layout.state`, `opforge.assembler.prepare.expression`, `opforge.vm.exprvm.runtime`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.macro_runtime`, `opforge.assembler.layout.encoding`, `opforge.vm.encoding.runtime`, `opforge.assembler.layout.dependencies`, `opforge.assembler.symbols.scalar_observations`, `opforge.assembler.symbols.mutable`, `opforge.assembler.symbols.constants`, `opforge.assembler.source.records`, `opforge.assembler.source.acquisition_decisions`, `opforge.assembler.source.payload_bounds`, `opforge.assembler.output.control`, `opforge.assembler.layout.linklib`, `opforge.assembler.output.symbol_rows`, `opforge.assembler.source.listing_rows`, `opforge.assembler.layout.sections`, `opforge.assembler.layout.hunk_mapping`, `opforge.assembler.layout.hunk_placement`, `opforge.assembler.layout.hunk_references`, `opforge.assembler.language.repetition`, `opforge.assembler.language.branches`, `opforge.assembler.values.guards`, `opforge.assembler.language.repeat_inventory`, `opforge.assembler.language.text_execution`, `opforge.assembler.language.text`, `opforge.assembler.language.text_layout`, `opforge.assembler.language.string_provider`, `opforge.platform.memory`, `opforge.assembler.modules.records`, `opforge.assembler.modules.registry`, `opforge.assembler.modules.image`, `opforge.assembler.modules.geometry`, `opforge.assembler.modules.interface_store`, `opforge.debug.memory_profile`.

## `opforge.assembler.layout.encoding`

Source: `native/motorola68000/amigaos/assembler/layout/encoding.asm`

Entry: `encode`. Static routines: 75. Possible imports: 23. Section declarations: `bss`, `code`.

Literal include closure (9 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`, `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/packages/candidate_tables.i`, `native/motorola68000/amigaos/assembler/layout/branch_sizing.i`, `native/motorola68000/amigaos/assembler/layout/register_constraints.i`.

Routines: `encode`, `matchRefusal`, `copyFailureDiagnostic`, `configureScalarCapture`, `positionInterval`, `patchPosition`, `patchOutputFixup`, `bindCandidate`, `namePredicates`, `matchNameFacts`, `splitOperands`, `knownRegister`, `findRegisterClass`, `excludedName`, `requiredForms`, `tupleClasses`, `tupleOperandClass`, `skipToken`, `tryRow`, `unstableWiden`, `hasWiderRow`, `sequence`, `geometryUnproven`, `observeOperandGeometry`, `failedProjectionGeometry`, `captureScalar`, `evaluateScalar`, `observeInstability`, `evaluateOperandZero`, `storeWord`, `program`, `programId`, `project`, `projectionConstant`, `projectionTargetExpression`, `projectionAtomicTarget`, `targetOperand`, `projectFixup`, `projectionExpression`, `projectionHashScalar`, `scalarIdentity`, `projectionRegister`, `projectionRegisterIndex`, `projectionCallRegisterChoice`, `projectionCallValue`, `projectionNamed`, `skipHashPrefix`, `memberBase`, `projectionMemberShape`, `projectionMember`, `projectionWrappedRegister`, `projectionTupleItem`, `tupleRegisterLeaf`, `tupleProjectionSpan`, `tupleArity`, `projectionScalarExpression`, `projectionWrappedScalar`, `projectionTupleNamed`, `projectionRegisterMask`, `operandSpan`, `operandIndexSpan`, `exactTarget`, `exactName`, `register`, `lookupRegister`, `valueProgram`, `rememberValueRefusal`, `prepareExecution`, `beginBranchWidths`, `releaseBranchWidths`, `branchEligibility`, `branchTarget`, `sizedBranch`, `projectionBoundedRegister`, `projectionCallIndex`.

Imports: `opforge.packages.candidate_ranges`, `opforge.packages.format`, `opforge.platform.memory`, `opforge.assembler.layout.state`, `opforge.assembler.source.records`, `opforge.assembler.source.payload_bounds`, `opforge.assembler.prepare.shapes`, `opforge.assembler.prepare.operand_wrappers`, `opforge.assembler.prepare.nested_operands`, `opforge.assembler.prepare.tuples`, `opforge.assembler.prepare.products`, `opforge.assembler.prepare.operand_paths`, `opforge.assembler.layout.dependencies`, `opforge.assembler.symbols.mutable`, `opforge.assembler.layout.hunk_references`, `opforge.assembler.prepare.register_mask`, `opforge.assembler.prepare.expression`, `opforge.vm.exprvm.runtime`, `opforge.vm.prvm.abi`, `opforge.vm.encoding.runtime`, `opforge.vm.value.runtime`, `opforge.debug.runtime_profile`, `opforge.debug.memory_profile`.

## `opforge.assembler.layout.dependencies`

Source: `native/motorola68000/amigaos/assembler/layout/dependencies.asm`

Entry: `resolve`. Static routines: 17. Possible imports: 17. Section declarations: `bss`, `code`.

Literal include closure (3 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`.

Routines: `resolve`, `resolveLocal`, `activateLocal`, `activateGlobal`, `beginGlobal`, `release`, `observationMetadata`, `eagerScalarOwner`, `memberPlan`, `push`, `index`, `markOutputLabel`, `indexBranch`, `indexLoop`, `discardViews`, `resetLayout`, `graphStorage`.

Imports: `opforge.packages.format`, `opforge.platform.memory`, `opforge.assembler.values.values`, `opforge.assembler.symbols.bindings`, `opforge.assembler.prepare.expression`, `opforge.vm.exprvm.runtime`, `opforge.assembler.source.records`, `opforge.assembler.source.payload_bounds`, `opforge.assembler.symbols.materialized_scope`, `opforge.assembler.language.repeat_inventory`, `opforge.assembler.language.repeat_dependencies`, `opforge.assembler.language.repeat_activation`, `opforge.assembler.layout.dependency_layout`, `opforge.vm.prvm.packed_branch`, `opforge.vm.prvm.packed_loop`, `opforge.vm.prvm.abi`, `opforge.debug.runtime_profile`.

## `opforge.assembler.layout.sections`

Source: `native/motorola68000/amigaos/assembler/layout/sections.asm`

Entry: `scan`. Static routines: 18. Possible imports: 6. Section declarations: `code`.

Literal include closure (0 files): (none).

Routines: `scan`, `scanPending`, `admitGrowing`, `scanWithSelection`, `retainPayloadOrder`, `scanObject`, `scanHunkControl`, `slotAddress`, `beginPass`, `control`, `restoreOpening`, `finishHunk`, `checkHunkPc`, `routeHunk`, `reserve`, `checkInitialized`, `checkEmit`, `finishPass`.

Imports: `opforge.packages.format`, `opforge.assembler.source.records`, `opforge.assembler.source.payload_bounds`, `opforge.assembler.modules.records`, `opforge.assembler.modules.registry`, `opforge.assembler.modules.image`.

## `opforge.assembler.source.control`

Source: `native/motorola68000/amigaos/assembler/source/control.asm`

Entry: `begin`. Static routines: 27. Possible imports: 15. Section declarations: `front_code`, `code`.

Literal include closure (1 files): `native/motorola68000/amigaos/assembler/source/control_structured.i`.

Routines: `begin`, `finish`, `line`, `selectIf`, `selectMatch`, `scanBranchEffects`, `classifyLoop`, `scanBody`, `evaluateHeader`, `selectIterator`, `peek`, `peekMode`, `seek`, `fileAction`, `openIteration`, `openCollection`, `boundary`, `beginBatch`, `scalarDestination`, `appendScalar`, `finishBatch`, `structuredOperand`, `retainedStructuredLoop`, `snapshotStructuredLoop`, `selectStructuredCandidate`, `closeStructuredCandidate`, `structuredDestination`.

Imports: `opforge.assembler.symbols.preparation_values`, `opforge.assembler.prepare.frontend`, `opforge.packages.format`, `opforge.assembler.symbols.scopes`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.language.conditionals`, `opforge.assembler.language.declaration`, `opforge.assembler.symbols.imports`, `opforge.assembler.values.values`, `opforge.assembler.source.records`, `opforge.assembler.source.listing_rows`, `opforge.assembler.symbols.materialized_scope`, `opforge.vm.prvm.packed_loop`, `opforge.vm.prvm.abi`, `opforge.platform.memory`.

## `opforge.assembler.language.statement_execution`

Source: `native/motorola68000/amigaos/assembler/language/statement_execution.asm`

Entry: `begin`. Static routines: 11. Possible imports: 14. Section declarations: `bss`, `front_code`, `code`.

Literal include closure (4 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/language/statement_exec_req.i`.

Routines: `begin`, `finish`, `run`, `listArgument`, `validateProfile`, `prepareRequest`, `argumentCase`, `tailRequest`, `selectRequest`, `packRequest`, `callRequest`.

Imports: `opforge.platform.memory`, `opforge.packages.format`, `opforge.packages.source_import`, `opforge.assembler.source.records`, `opforge.assembler.language.statements`, `opforge.assembler.language.statement_session`, `opforge.assembler.language.statement_call`, `opforge.assembler.language.statement_tail`, `opforge.assembler.language.statement_arguments`, `opforge.assembler.language.templates`, `opforge.assembler.prepare.tokenizer_capsule`, `opforge.assembler.prepare.syntax_view`, `opforge.vm.prvm.statement_abi`, `opforge.debug.memory_profile`.

## `opforge.assembler.modules.provider`

Source: `native/motorola68000/amigaos/assembler/modules/provider.asm`

Entry: `begin`. Static routines: 31. Possible imports: 18. Section declarations: `code`.

Literal include closure (6 files): `native/motorola68000/amigaos/debug/hotspot_telemetry.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_noop.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/ascii_equal.i`, `native/motorola68000/amigaos/assembler/modules/provider_prefix.i`, `native/motorola68000/amigaos/assembler/modules/provider_tmpl.i`.

Routines: `begin`, `add`, `lookup`, `acquire`, `materialize`, `resolve`, `admitMemberBase`, `drain`, `hydrate`, `valueSlot`, `address`, `prepareRecord`, `ensure`, `bindMember`, `reference`, `equal`, `owners`, `seed`, `seal`, `release`, `prefixBucket`, `prefixPrepare`, `prefixFind`, `templateName`, `findTemplateName`, `ensureTemplate`, `drainTemplates`, `templateRow`, `templateDependency`, `templateResolve`, `probeTemplateExport`.

Imports: `opforge.assembler.prepare.frontend`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.lexical_store`, `opforge.assembler.symbols.binding_records`, `opforge.assembler.modules.interface_store`, `opforge.assembler.modules.semantic_exports`, `opforge.assembler.modules.scope`, `opforge.platform.memory`, `opforge.assembler.values.values`, `opforge.assembler.layout.assembly`, `opforge.packages.format`, `opforge.assembler.layout.dependencies`, `opforge.assembler.symbols.scopes`, `opforge.assembler.modules.remap`, `opforge.assembler.modules.templates`, `opforge.assembler.modules.template_names`, `opforge.vm.exprvm.runtime`, `opforge.debug.hotspot_profile`.

## `opforge.assembler.output.plan`

Source: `native/motorola68000/amigaos/assembler/output/plan.asm`

Entry: `next`. Static routines: 3. Possible imports: 5. Section declarations: `code`.

Literal include closure (0 files): (none).

Routines: `next`, `sectionData`, `spans`.

Imports: `opforge.assembler.layout.sections`, `opforge.assembler.layout.hunk_placement`, `opforge.assembler.output.records`, `opforge.assembler.source.records`, `opforge.assembler.output.providers`.

## `opforge.assembler.output.hunk_image`

Source: `native/motorola68000/amigaos/assembler/output/hunk_image.asm`

Entry: `validate`. Static routines: 6. Possible imports: 0. Section declarations: `code`, `hunk_image_code`, `code`.

Literal include closure (0 files): (none).

Routines: `validate`, `validateLibrary`, `validateUnit`, `body`, `measure`, `countTarget`.

Imports: (none).

## `opforge.packages.loader`

Source: `native/motorola68000/amigaos/packages/loader.asm`

Entry: `acquire`. Static routines: 10. Possible imports: 8. Section declarations: `code`, `bss`.

Literal include closure (3 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`.

Routines: `acquire`, `acquireCpu`, `retainRuntime`, `release`, `appendComponent`, `selectArchiveCapsule`, `acquireCommon`, `releaseCommon`, `readExact`, `close`.

Imports: `amigaos.dos.interface`, `opforge.packages.catalog`, `opforge.packages.format`, `opforge.packages.names`, `opforge.platform.digest`, `opforge.packages.validation`, `opforge.platform.memory`, `opforge.debug.memory_profile`.

## `opforge.packages.validation`

Source: `native/motorola68000/amigaos/packages/validation.asm`

Entry: `validate`. Static routines: 11. Possible imports: 14. Section declarations: `code`.

Literal include closure (1 files): `native/motorola68000/amigaos/packages/candidate_validation.i`.

Routines: `validate`, `validateWithCommon`, `qualifierKnown`, `validateMessageTemplate`, `table`, `macro`, `preparationProgram`, `span`, `candidateStorage`, `projectionSpan`, `linkSpan`.

Imports: `opforge.packages.format`, `opforge.packages.names`, `opforge.assembler.layout.state`, `opforge.vm.tkvm.abi`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.packed_branch`, `opforge.vm.prvm.packed_declaration`, `opforge.vm.prvm.packed_text`, `opforge.vm.prvm.packed_metadata`, `opforge.vm.prvm.statement_abi`, `opforge.vm.prvm.statement_compile`, `opforge.vm.prvm.statement_match`, `opforge.vm.prvm.statement_head`, `opforge.vm.prvm.operand_surface`.

## `opforge.vm.exvm.runtime`

Source: `native/motorola68000/amigaos/vm/exvm/runtime.asm`

Entry: `compile`. Static routines: 35. Possible imports: 4. Section declarations: `code`, `data`.

Literal include closure (4 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`, `native/motorola68000/amigaos/vm/exvm/syntax_events.i`.

Routines: `compile`, `execute`, `parseSequence`, `parseStruct`, `parseIndex`, `parseMember`, `target`, `token`, `kindMatch`, `operatorMatch`, `construction`, `leaf`, `valuePush`, `push`, `pop`, `top`, `topAtCount`, `readFragment`, `valueName`, `semanticError`, `room`, `writing`, `requireTyped`, `emitByte`, `emitWord`, `literalLong`, `syntaxLeaf`, `syntaxBase`, `syntaxOperation`, `syntaxSequence`, `syntaxStruct`, `syntaxField`, `syntaxIndex`, `syntaxMember`, `syntaxEmit`.

Imports: `opforge.vm.tkvm.abi`, `opforge.assembler.source.records`, `opforge.vm.exprvm.runtime`, `opforge.debug.runtime_profile`.

## `opforge.vm.exprvm.runtime`

Source: `native/motorola68000/amigaos/vm/exprvm/runtime.asm`

Entry: `configureStringProvider`. Static routines: 5. Possible imports: 1. Section declarations: `code`, `bss`.

Literal include closure (0 files): (none).

Routines: `configureStringProvider`, `evaluateString`, `applyUnary64`, `applyBinary64`, `compareI64`.

Imports: `opforge.vm.exprvm.i64_math`.

## `opforge.vm.exprvm.values_runtime`

Source: `native/motorola68000/amigaos/vm/exprvm/values_runtime.asm`

Entry: `evaluate`. Static routines: 32. Possible imports: 7. Section declarations: `code`, `data`.

Literal include closure (3 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`.

Routines: `evaluate`, `evaluateCompact`, `evaluateAssembler`, `evaluateScalar`, `evaluateScalarCompact`, `evaluateCompactStability`, `evaluateAssemblerStability`, `evaluateScalarCompactStability`, `evaluateCompactOffsets`, `evaluateAssemblerOffsets`, `evaluateCompactObservations`, `evaluateAssemblerObservations`, `evaluateScalarCompactObservations`, `evaluateMode`, `initialize`, `splitStrings`, `complete`, `observeStability`, `observations`, `abort`, `literalAdmission`, `discard`, `top`, `push`, `bindingSymbol`, `unavailableChildren`, `project`, `arithmeticProvenance`, `byte`, `wordLe`, `longLe`, `listProjection`.

Imports: `opforge.assembler.values.values`, `opforge.assembler.values.records`, `opforge.assembler.values.structs`, `opforge.assembler.symbols.bindings`, `opforge.platform.memory`, `opforge.vm.exprvm.runtime`, `opforge.debug.runtime_profile`.

## `opforge.vm.exprvm.i64_math`

Source: `native/motorola68000/amigaos/vm/exprvm/i64_math.asm`

Entry: `multiplyV1`. Static routines: 4. Possible imports: 0. Section declarations: `code`.

Literal include closure (0 files): (none).

Routines: `multiplyV1`, `powerV1`, `divideModuloV1`, `multiplyCore`.

Imports: (none).

## `opforge.vm.prvm.runtime`

Source: `native/motorola68000/amigaos/vm/prvm/runtime.asm`

Entry: `prvmRun68000`. Static routines: 26. Possible imports: 4. Section declarations: `data`, `code`.

Literal include closure (3 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`.

Routines: `prvmRun68000`, `headCursor`, `leadingLabel`, `nextBoundary`, `operandSpan`, `validateResumeLocals`, `validateContinuationPc`, `currentTokenPtr`, `tokenPtrByIndex`, `readProgramTarget`, `pushCheckpoint`, `popCheckpointAddress`, `checkpointAddressForDepth`, `peekKind`, `resultRecordPtr`, `commitResultRecord`, `emitBeginStatement`, `emitLabelText`, `emitMnemonicText`, `emitDirectiveText`, `emitOperandTextSpan`, `emitOperandExprSlot`, `emitFinishLine`, `writeExpressionRequest`, `writeResumeState`, `validateExpressionResultSlot`.

Imports: `opforge.vm.prvm.abi`, `opforge.vm.prvm.request`, `opforge.vm.prvm.macro_runtime`, `opforge.debug.runtime_profile`.

## `opforge.vm.tkvm.runtime`

Source: `native/motorola68000/amigaos/vm/tkvm/runtime.asm`

Entry: `tkvmRun68000`. Static routines: 8. Possible imports: 6. Section declarations: `code`.

Literal include closure (6 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/vm/tkvm/local_frame.i`, `native/motorola68000/amigaos/vm/tkvm/numeric_normalization.i`, `native/motorola68000/amigaos/vm/tkvm/composed_names.i`.

Routines: `tkvmRun68000`, `normalizeLiteral`, `normalizeNumbers`, `markerEqual`, `composeNames`, `resetIterator`, `nextByte`, `markerRecord`.

Imports: `opforge.vm.tkvm.abi`, `opforge.vm.tkvm.state`, `opforge.vm.tkvm.char_predicates`, `opforge.vm.tkvm.scanner`, `opforge.debug.runtime_profile`, `opforge.debug.memory_profile`.

## `opforge.vm.encoding.runtime`

Source: `native/motorola68000/amigaos/vm/encoding/runtime.asm`

Entry: `semantic`. Static routines: 25. Possible imports: 2. Section declarations: `data`, `code`.

Literal include closure (4 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`, `native/motorola68000/amigaos/vm/encoding/branch_interval.i`.

Routines: `semantic`, `branchProgram`, `layoutBranch`, `fitsSignedWidth`, `runFixup`, `accumulatePositionProof`, `observeFixupField`, `applyTransform`, `validateAlignment`, `readI64`, `requireI32`, `loadFixupInput`, `recordFixup`, `validateFixupRange`, `runEncoding`, `integerToIeee`, `requireBytes`, `readU32`, `validateUnit`, `emitUnit`, `loadInput`, `table`, `validateBranchInterval`, `branchEmissionPrefix`, `intervalAvailable`.

Imports: `opforge.packages.format`, `opforge.debug.runtime_profile`.

## `opforge.vm.value.runtime`

Source: `native/motorola68000/amigaos/vm/value/runtime.asm`

Entry: `execute`. Static routines: 5. Possible imports: 1. Section declarations: `code`.

Literal include closure (3 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`.

Routines: `execute`, `executeUnsigned`, `executeCells`, `readInput`, `readI64Le`.

Imports: `opforge.debug.runtime_profile`.

## `opforge.cli.entry`

Source: `native/motorola68000/amigaos/cli/entry.asm`

Entry: `start`. Static routines: 2. Possible imports: 9. Section declarations: `code`, `data`, `bss`.

Literal include closure (0 files): (none).

Routines: `start`, `closeDos`.

Imports: `amigaos.exec`, `amigaos.dos.interface`, `opforge.assembler.api`, `opforge.cli.progress`, `opforge.cli.arguments`, `opforge.cli.input`, `opforge.cli.environment`, `opforge.cli.target`, `opforge.library.interface`.

## `opforge.assembler.symbols.lexical_store`

Source: `native/motorola68000/amigaos/assembler/symbols/lexical_store.asm`

Entry: `configure`. Static routines: 31. Possible imports: 4. Section declarations: `front_code`, `code`.

Literal include closure (0 files): (none).

Routines: `configure`, `configureConfiguration`, `configureNames`, `reserve`, `appendName`, `appendBoundName`, `reserveIndex`, `appendEntry`, `appendBinding`, `readEntry`, `writeEntry`, `findBinding`, `findBindingBelow`, `namePath`, `entryPath`, `firstComponent`, `lastComponent`, `hasPrefix`, `parent`, `prefixAt`, `rebase`, `lookupPath`, `findAncestor`, `bindingAt`, `copyName`, `check`, `retireNames`, `release`, `status`, `invalidIndex`, `copyEntry`.

Imports: `opforge.platform.memory`, `opforge.platform.paged_store`, `opforge.assembler.symbols.binding_records`, `opforge.assembler.symbols.name_paths`.

## `opforge.assembler.symbols.name_paths`

Source: `native/motorola68000/amigaos/assembler/symbols/name_paths.asm`

Entry: `resolveBelow`. Static routines: 23. Possible imports: 3. Section declarations: `front_code`, `code`.

Literal include closure (1 files): `native/motorola68000/amigaos/assembler/ascii_equal.i`.

Routines: `configure`, `resolveBelow`, `resolveRetained`, `find`, `firstComponent`, `lastComponent`, `parent`, `prefixAt`, `rebase`, `hasPrefix`, `reparentLeaf`, `remember`, `copy`, `release`, `parse`, `searchText`, `equalComponent`, `insertText`, `pair`, `nodeAt`, `head`, `addNode`, `growBuckets`.

Imports: `opforge.assembler.symbols.binding_records`, `opforge.platform.memory`, `opforge.platform.paged_store`.

## `opforge.assembler.output.artifacts`

Source: `native/motorola68000/amigaos/assembler/output/artifacts.asm`

Entry: `configure`. Static routines: 55. Possible imports: 31. Section declarations: `code`.

Literal include closure (15 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/output/artifact_archive_build.i`, `native/motorola68000/amigaos/assembler/output/artifact_providers.i`, `native/motorola68000/amigaos/assembler/output/artifact_map.i`, `native/motorola68000/amigaos/assembler/output/artifact_exports.i`, `native/motorola68000/amigaos/assembler/output/artifact_flat.i`, `native/motorola68000/amigaos/assembler/output/artifact_bins.i`, `native/motorola68000/amigaos/assembler/output/artifact_listing.i`, `native/motorola68000/amigaos/assembler/output/artifact_backing.i`, `native/motorola68000/amigaos/assembler/output/artifact_hunk.i`, `native/motorola68000/amigaos/assembler/output/artifact_object.i`, `native/motorola68000/amigaos/assembler/output/artifact_destinations.i`, `native/motorola68000/amigaos/assembler/output/artifact_references.i`.

Routines: `configure`, `write`, `finish`, `transport`, `writeAll`, `beginOutputs`, `copyOutputPath`, `writeFixed`, `reserveStream`, `writeRecords`, `recordView`, `writeLibraryOutput`, `writeProvider`, `planFlatProvider`, `emitFlatProvider`, `planHunkProvider`, `writeAuto`, `requireNoLibraries`, `writeMap`, `readMapRow`, `writeExportedSections`, `writeFlatArtifact`, `projectFlatRelocs`, `reverseRelocBytes`, `writeFlat`, `planSourceFlat`, `configureFlat`, `streamFlat`, `writeMetadataBins`, `writeListing`, `listingSymbolName`, `listingNext`, `configureBacking`, `storePayload`, `appendChunk`, `bindHunkBacking`, `readPayload`, `copySpan`, `writeHunk`, `packedNext`, `planHunkParts`, `collectRelocs`, `collectHunkInfo`, `appendHunkSymbols`, `collectLibraryIndex`, `writeObject`, `objectName`, `unitParts`, `unitExternals`, `objectDefinitions`, `checkUnitOutputs`, `claimPath`, `isUnit`, `requireNoImports`, `objectReferences`.

Imports: `opforge.platform.copy_span`, `opforge.assembler.api`, `opforge.assembler.layout.assembly`, `opforge.assembler.layout.sections`, `opforge.assembler.source.records`, `opforge.assembler.output.hunk_image`, `opforge.assembler.output.hunk_stream`, `opforge.assembler.output.hunk_debug`, `opforge.assembler.output.hunk_library`, `opforge.assembler.output.hunk_link_session`, `opforge.assembler.layout.linklib`, `opforge.assembler.source.archive_build`, `opforge.assembler.output.destinations`, `opforge.assembler.output.map_geometry`, `opforge.assembler.output.map_text`, `opforge.assembler.output.listing_text`, `opforge.assembler.output.ordinal_sort`, `opforge.assembler.source.listing_rows`, `opforge.platform.paged_store`, `opforge.assembler.output.symbol_rows`, `opforge.assembler.prepare.geometry_names`, `opforge.assembler.output.plan`, `opforge.assembler.output.io`, `opforge.assembler.output.records`, `opforge.assembler.output.spans`, `opforge.assembler.output.flat`, `opforge.assembler.prepare.metadata`, `opforge.assembler.output.metadata`, `opforge.platform.files`, `opforge.platform.memory`, `opforge.debug.memory_profile`.

## `opforge.assembler.modules.interfaces`

Source: `native/motorola68000/amigaos/assembler/modules/interfaces.asm`

Entry: `beginRoot`. Static routines: 25. Possible imports: 13. Section declarations: `code`.

Literal include closure (0 files): (none).

Routines: `moduleId`, `dependency`, `binding`, `closeTemplates`, `closeRows`, `seal`, `declareModule`, `beginRoot`, `beginAttempt`, `_moduleId`, `_dependency`, `_binding`, `_swapCache`, `rootAddress`, `privateAddress`, `swapBlocks`, `releaseAttempt`, `releaseSession`, `addRoot`, `addPrivate`, `seedRoot`, `sealRoot`, `seedPrivate`, `external`, `prepareAttempt`.

Imports: `opforge.platform.memory`, `opforge.assembler.prepare.frontend`, `opforge.assembler.modules.provider`, `opforge.assembler.modules.registry`, `opforge.assembler.modules.interface_store`, `opforge.assembler.modules.object_store`, `opforge.assembler.modules.assembly_interface`, `opforge.assembler.modules.semantic_exports`, `opforge.assembler.modules.templates`, `opforge.assembler.modules.template_names`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.scopes`, `opforge.assembler.values.values`.

## `opforge.assembler.modules.incremental`

Source: `native/motorola68000/amigaos/assembler/modules/incremental.asm`

Entry: `begin`. Static routines: 82. Possible imports: 21. Section declarations: `code`, `data`.

Literal include closure (10 files): `native/motorola68000/amigaos/assembler/modules/incremental_configuration.i`, `native/motorola68000/amigaos/assembler/modules/incremental_read.i`, `native/motorola68000/amigaos/assembler/modules/incremental_schedule.i`, `native/motorola68000/amigaos/assembler/modules/incremental_origins.i`, `native/motorola68000/amigaos/assembler/modules/incremental_key.i`, `native/motorola68000/amigaos/assembler/modules/incremental_inputs.i`, `native/motorola68000/amigaos/assembler/modules/incremental_sources.i`, `native/motorola68000/amigaos/assembler/modules/incremental_objects.i`, `native/motorola68000/amigaos/assembler/modules/incremental_tool.i`, `native/motorola68000/amigaos/assembler/modules/incremental_commit.i`.

Routines: `copy`, `clear`, `swapBlocks`, `samePath`, `setRequest`, `begin`, `preflight`, `invariant`, `earlyConfiguration`, `releaseConfiguration`, `refreshOrigins`, `recordSource`, `save`, `retireRequest`, `takeImage`, `accept`, `inspect`, `published`, `releaseAttempt`, `finish`, `configureObjects`, `storeObject`, `_earlyConfiguration`, `_configurationCandidate`, `_configurationAuthorize`, `_configurationString`, `_configurationName`, `_configurationFiles`, `_releaseConfiguration`, `_discardConfiguration`, `_releaseConfigurationFiles`, `_configurationSource`, `_begin`, `_try`, `_checkContentDigest`, `_checkDependencies`, `_paths`, `_modulePaths`, `join`, `_digest`, `_digestBytes`, `openSchedule`, `scheduleReadable`, `checkScheduleAccess`, `adoptScheduleSources`, `skipArchiveSources`, `closeSchedule`, `stageSchedule`, `commitSchedule`, `discardSchedule`, `_measureOriginGuards`, `_writeOriginGuards`, `_checkOriginGuards`, `_walkOriginGuards`, `_originGuard`, `_buildKey`, `_invariantKey`, `_keyString`, `_keyNumber`, `_keyField`, `_keyAppend`, `_inputId`, `_inputName`, `_configurationInputs`, `_structInputs`, `_mapInputs`, `_inputSectionName`, `_providerInputs`, `_recordSource`, `sourceStamp`, `_checkSources`, `_currentSources`, `_configureModuleObjects`, `_storeModuleObject`, `_invalidateModuleCache`, `_toolIdentity`, `_save`, `_writeConfiguration`, `_published`, `equal`, `_releaseAttempt`, `_finish`.

Imports: `amigaos.dos.interface`, `opforge.assembler.modules.configuration_program`, `opforge.platform.memory`, `opforge.platform.digest`, `opforge.platform.files`, `opforge.assembler.modules.registry`, `opforge.assembler.modules.object_store`, `opforge.assembler.modules.image`, `opforge.assembler.modules.assembly_interface`, `opforge.assembler.language.templates`, `opforge.assembler.modules.statement_image`, `opforge.assembler.language.statements`, `opforge.assembler.symbols.lexical_store`, `opforge.assembler.symbols.binding_records`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.preparation_values`, `opforge.assembler.symbols.scopes`, `opforge.assembler.prepare.sections`, `opforge.assembler.values.values`, `opforge.packages.format`, `opforge.assembler.source.paths`.

## `opforge.assembler.source.paths`

Source: `native/motorola68000/amigaos/assembler/source/paths.asm`

Entry: `resolve`. Static routines: 10. Possible imports: 0. Section declarations: `front_code`, `code`.

Literal include closure (0 files): (none).

Routines: `parent`, `directory`, `base`, `resolve`, `normalize`, `sameNormalized`, `same`, `authorize`, `allowed`, `fold`.

Imports: (none).

## `opforge.assembler.source.captures`

Source: `native/motorola68000/amigaos/assembler/source/captures.asm`

Entry: `append`. Static routines: 15. Possible imports: 4. Section declarations: `front_code`, `code`.

Literal include closure (0 files): (none).

Routines: `newRegion`, `complete`, `spanComplete`, `beginExtent`, `tokenize`, `select`, `configure`, `seal`, `retire`, `append`, `locate`, `acquire`, `releaseView`, `retireAll`, `cleanup`.

Imports: `opforge.assembler.source.capture`, `opforge.assembler.prepare.frontend`, `opforge.platform.paged_store`, `opforge.platform.memory`.

## `opforge.assembler.source.record_sink`

Source: `native/motorola68000/amigaos/assembler/source/record_sink.asm`

Entry: `append`. Static routines: 10. Possible imports: 6. Section declarations: `front_code`, `code`.

Literal include closure (0 files): (none).

Routines: `begin`, `append`, `appendRecord`, `appendBytes`, `recordOrigin`, `findDiagnosticSpelling`, `publishDiagnosticSpelling`, `reserveOccurrences`, `publishOccurrences`, `originRun`.

Imports: `opforge.assembler.prepare.frontend`, `opforge.platform.paged_store`, `opforge.assembler.source.records`, `opforge.assembler.source.occurrences`, `opforge.platform.memory`, `opforge.packages.format`.

## `opforge.assembler.source.replay`

Source: `native/motorola68000/amigaos/assembler/source/replay.asm`

Entry: `span`. Static routines: 63. Possible imports: 17. Section declarations: `front_code`, `code`.

Literal include closure (6 files): `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/assembler/source/replay_template_listing.i`, `native/motorola68000/amigaos/assembler/source/replay_structured.i`, `native/motorola68000/amigaos/assembler/source/module_stem.i`.

Routines: `begin`, `finish`, `libraryPath`, `visitLibraryNamespace`, `emitLibraryMember`, `location`, `preparedLocation`, `previewPlacement`, `fileAction`, `position`, `peek`, `peekWithMode`, `peekTail`, `tailDirective`, `drain`, `slice`, `child`, `skipSibling`, `openChildListing`, `physical`, `span`, `authoredContext`, `appendCreditContext`, `priorContext`, `captureContext`, `appendListing`, `appendHiddenListing`, `countHiddenListing`, `listingRange`, `appendCapturedListing`, `captureSpelling`, `listingBeforeSpan`, `listingAfterSpan`, `appendSkippedContext`, `appendTrivia`, `appendPhysicalRange`, `appendFront`, `appendWarningAnchors`, `appendGeneratedListing`, `appendGeneratedAuthoredContext`, `locate`, `acquire`, `releaseView`, `stem`, `reserveRuntimeListing`, `visitRuntimeListing`, `appendSkippedGeneratedContext`, `visitSkippedGeneratedContext`, `captureBody`, `restoreGeneratedCapture`, `peekCapturedBody`, `copyBodyCapture`, `spliceBody`, `queryBody`, `nodeTextWhitespace`, `queryRecord`, `queryPreview`, `publishStructuredLocal`, `publishCaptureText`, `publishTextReads`, `spliceStructuredLocal`, `appendStructuredPresence`, `appendStructuredRecord`.

Imports: `opforge.assembler.prepare.frontend`, `opforge.assembler.prepare.output_metadata`, `opforge.assembler.prepare.library_namespace`, `opforge.assembler.source.captures`, `opforge.assembler.source.capture`, `opforge.assembler.language.named_arguments`, `opforge.assembler.source.records`, `opforge.assembler.source.control`, `opforge.assembler.source.record_sink`, `opforge.assembler.source.listing_rows`, `opforge.assembler.layout.state`, `opforge.assembler.symbols.scopes`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.modules.configuration`, `opforge.vm.prvm.abi`, `opforge.platform.memory`, `opforge.debug.memory_profile`.

## `opforge.assembler.modules.producer`

Source: `native/motorola68000/amigaos/assembler/modules/producer.asm`

Entry: `compile`. Static routines: 23. Possible imports: 27. Section declarations: `code`.

Literal include closure (6 files): `native/motorola68000/amigaos/assembler/modules/producer_inventory.i`, `native/motorola68000/amigaos/assembler/modules/producer_admission.i`, `native/motorola68000/amigaos/assembler/modules/producer_helpers.i`, `native/motorola68000/amigaos/assembler/ascii_equal.i`, `native/motorola68000/amigaos/assembler/modules/producer_publish.i`, `native/motorola68000/amigaos/assembler/modules/producer_cached.i`.

Routines: `begin`, `compile`, `initialize`, `replayPrivate`, `hydrate`, `needsSymbolReplay`, `publish`, `release`, `moduleId`, `provider`, `persist`, `copy`, `inventory`, `resetRecord`, `eligible`, `findGlobalModule`, `equal`, `_publish`, `mapSections`, `clear`, `_release`, `appendObject`, `_restore`.

Imports: `opforge.assembler.prepare.frontend`, `opforge.assembler.source.replay`, `opforge.assembler.source.record_sink`, `opforge.assembler.source.acquisition`, `opforge.assembler.modules.compiler`, `opforge.assembler.modules.interfaces`, `opforge.assembler.modules.interface_store`, `opforge.assembler.modules.provider`, `opforge.assembler.modules.image`, `opforge.assembler.modules.registry`, `opforge.assembler.modules.admission`, `opforge.assembler.modules.records`, `opforge.assembler.modules.bindings`, `opforge.assembler.modules.assembly_interface`, `opforge.assembler.symbols.scopes`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.imports`, `opforge.assembler.symbols.lexical_store`, `opforge.assembler.symbols.binding_records`, `opforge.assembler.layout.sections`, `opforge.assembler.prepare.sections`, `opforge.assembler.source.records`, `opforge.assembler.source.captures`, `opforge.assembler.source.paths`, `opforge.platform.memory`, `opforge.packages.format`, `opforge.vm.prvm.abi`.

## `opforge.assembler.source.acquisition`

Source: `native/motorola68000/amigaos/assembler/source/acquisition.asm`

Entry: `readSelected`. Static routines: 69. Possible imports: 34. Section declarations: `front_code`, `code`, `data`.

Literal include closure (18 files): `native/motorola68000/amigaos/debug/hotspot_telemetry.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_noop.i`, `native/motorola68000/amigaos/debug/hotspot_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/memory_telemetry.i`, `native/motorola68000/amigaos/debug/memory_telemetry_noop.i`, `native/motorola68000/amigaos/debug/memory_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/capture_telemetry.i`, `native/motorola68000/amigaos/debug/capture_telemetry_noop.i`, `native/motorola68000/amigaos/debug/capture_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/capture_lifetime.i`, `native/motorola68000/amigaos/assembler/source/acquisition_scan.i`, `native/motorola68000/amigaos/assembler/source/acquisition_selected.i`, `native/motorola68000/amigaos/assembler/source/acquisition_configuration.i`, `native/motorola68000/amigaos/assembler/source/acquisition_reader.i`, `native/motorola68000/amigaos/assembler/source/acquisition_lookup.i`, `native/motorola68000/amigaos/assembler/source/acquisition_import.i`, `native/motorola68000/amigaos/assembler/source/acquisition_capture.i`, `native/motorola68000/amigaos/assembler/source/acquisition_selection.i`.

Routines: `configure`, `readSelected`, `adoptOrigins`, `captureOwner`, `originOwner`, `rootOwner`, `writer`, `resultView`, `lineView`, `origin`, `endConfiguration`, `retireCaptures`, `retireReaders`, `readAsset`, `finish`, `scanDeclarations`, `materialize`, `binary`, `keepJournalInputs`, `keepInput`, `libraryPath`, `queueArchive`, `visitLibraryNamespace`, `appendData`, `enterStatic`, `installConfiguration`, `validateConfiguration`, `startConfigurationRegion`, `finishConfigurationRegion`, `unsafeConfiguration`, `currentConfigurationRegion`, `constructReader`, `nextOrigin`, `bodyOrigin`, `readPhysical`, `verifyProvider`, `readSyntaxHeader`, `pushReader`, `popReader`, `closeCurrent`, `closePending`, `closeReaders`, `openPath`, `closeHandle`, `copyPath`, `retainOrigin`, `publishResult`, `assetSearch`, `find`, `tryPath`, `isCycle`, `nameFromPlan`, `notifyAcquired`, `notifyInput`, `automaticImport`, `observeProfileImport`, `captureOne`, `adaptLine`, `expandCapture`, `processCaptured`, `capturedRole`, `appendCaptured`, `staticRecord`, `listingInclude`, `bindStatic`, `parseStaticFile`, `staticLiteral`, `selectLine`, `foldSelectionByte`.

Imports: `opforge.assembler.source.captures`, `opforge.assembler.source.records`, `opforge.assembler.source.capture`, `opforge.assembler.source.line_input`, `opforge.assembler.source.paths`, `opforge.assembler.source.file_data`, `opforge.assembler.source.declarations`, `opforge.assembler.source.replay`, `opforge.assembler.source.listing_rows`, `opforge.assembler.source.record_sink`, `opforge.assembler.prepare.frontend`, `opforge.assembler.prepare.library_namespace`, `opforge.assembler.modules.configuration`, `opforge.assembler.modules.configuration_program`, `opforge.vm.tkvm.runtime`, `opforge.assembler.language.conditionals`, `opforge.assembler.source.defines`, `opforge.assembler.symbols.scopes`, `opforge.assembler.symbols.imports`, `opforge.packages.source_import`, `opforge.packages.source_translation`, `opforge.vm.tkvm.abi`, `opforge.assembler.symbols.scope_layout`, `opforge.packages.format`, `opforge.packages.source_profiles`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.macro_runtime`, `amigaos.dos.interface`, `opforge.platform.memory`, `opforge.assembler.source.archive_build`, `opforge.debug.hotspot_profile`, `opforge.debug.memory_profile`, `opforge.debug.capture_profile`, `opforge.debug.capture_lifetime`.

## `opforge.assembler.source.program`

Source: `native/motorola68000/amigaos/assembler/source/program.asm`

Entry: `run`. Static routines: 61. Possible imports: 19. Section declarations: `front_code`, `code`.

Literal include closure (8 files): `native/motorola68000/amigaos/debug/capture_telemetry.i`, `native/motorola68000/amigaos/debug/capture_telemetry_noop.i`, `native/motorola68000/amigaos/debug/capture_telemetry_enabled.i`, `native/motorola68000/amigaos/debug/capture_lifetime.i`, `native/motorola68000/amigaos/assembler/source/program_acquired_uses.i`, `native/motorola68000/amigaos/assembler/source/module_stem.i`, `native/motorola68000/amigaos/assembler/ascii_equal.i`, `native/motorola68000/amigaos/assembler/source/program_schedule.i`.

Routines: `copy`, `clearBytes`, `configurationContext`, `adoptPaths`, `collect`, `candidates`, `sortPaths`, `sortRows`, `stem`, `addEntry`, `scanRoot`, `sealPaths`, `walk`, `walkDirectory`, `walkCopy`, `walkAppend`, `walkSuffix`, `foldAscii`, `begin`, `setupConfiguration`, `scanCandidates`, `pathForFile`, `setFileSpec`, `captureFailureLocation`, `captureOwner`, `bindingName`, `selectEntryBinding`, `equalEntryName`, `selectFile`, `openConfiguration`, `acquireConfiguration`, `configureBinding`, `releaseConfig`, `configurationFailureLocation`, `fillWork`, `failureView`, `plan`, `appendName`, `appendModule`, `seedRoot`, `publish`, `retire`, `run`, `materialize`, `finish`, `checkAcquiredUses`, `countAcquiredModules`, `observeUse`, `indexAcquiredModules`, `acquiredModulePath`, `configureAcquiredUses`, `sameOwner`, `sameBytes`, `packBlock`, `unpackBlock`, `recordSchedule`, `readSchedule`, `rejectSchedule`, `claimFile`, `planName`, `restoreRoot`.

Imports: `opforge.platform.memory`, `opforge.assembler.prepare.frontend`, `opforge.assembler.modules.graph`, `opforge.assembler.modules.configuration`, `opforge.assembler.modules.configuration_program`, `opforge.assembler.modules.incremental`, `opforge.assembler.source.acquisition`, `opforge.assembler.source.captures`, `opforge.assembler.source.capture`, `opforge.assembler.source.declarations`, `opforge.assembler.symbols.scopes`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.lexical_store`, `opforge.assembler.symbols.binding_records`, `amigaos.dos.interface`, `opforge.assembler.symbols.imports`, `opforge.assembler.source.paths`, `opforge.debug.capture_profile`, `opforge.debug.capture_lifetime`.

## `opforge.assembler.modules.configuration`

Source: `native/motorola68000/amigaos/assembler/modules/configuration.asm`

Entry: `captureRole`. Static routines: 23. Possible imports: 14. Section declarations: `code`.

Literal include closure (0 files): (none).

Routines: `beginRoles`, `begin`, `indexDerived`, `index`, `endDerived`, `endIndex`, `beginConfiguration`, `configurePart`, `acquiredUse`, `endConfiguration`, `invalidateConditionalWrite`, `installConfigurationBindings`, `captureSchema`, `captureRole`, `outsideTemplateRole`, `classify`, `trackTemplateDepth`, `trackDepth`, `clearStaticValues`, `bindIndexRecord`, `resolveNext`, `clearSyntaxBorrow`, `bindRecord`.

Imports: `opforge.assembler.symbols.preparation_values`, `opforge.assembler.source.capture`, `opforge.assembler.source.records`, `opforge.assembler.symbols.scope_layout`, `opforge.assembler.symbols.scopes`, `opforge.assembler.prepare.sections`, `opforge.assembler.prepare.frontend`, `opforge.assembler.language.conditionals`, `opforge.assembler.modules.graph`, `opforge.assembler.symbols.imports`, `opforge.assembler.modules.bindings`, `opforge.platform.memory`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.statement_abi`.

## `opforge.assembler.modules.template_format`

Source: `native/motorola68000/amigaos/assembler/modules/template_format.asm`

Entry: `validate`. Static routines: 1. Possible imports: 5. Section declarations: `code`.

Literal include closure (2 files): `native/motorola68000/amigaos/assembler/modules/template_format_layout.i`, `native/motorola68000/amigaos/assembler/modules/assembly_interface_layout.i`.

Routines: `validate`.

Imports: `opforge.assembler.language.templates`, `opforge.assembler.modules.template_names`, `opforge.assembler.modules.statement_image`, `opforge.platform.memory`, `opforge.assembler.modules.semantic_exports`.

## `opforge.vm.prvm.operand_surface`

Source: `native/motorola68000/amigaos/vm/prvm/operand_surface.asm`

Entry: `run`. Static routines: 5. Possible imports: 3. Section declarations: `code`.

Literal include closure (3 files): `native/motorola68000/amigaos/debug/telemetry_macros.i`, `native/motorola68000/amigaos/debug/telemetry_macros_noop.i`, `native/motorola68000/amigaos/debug/telemetry_macros_enabled.i`.

Routines: `mayMatch`, `validateProgram`, `run`, `tick`, `extent`.

Imports: `opforge.vm.prvm.abi`, `opforge.vm.prvm.request`, `opforge.debug.runtime_profile`.

## `opforge.assembler.prepare.operand_surface`

Source: `native/motorola68000/amigaos/assembler/prepare/operand_surface.asm`

Entry: `line`. Static routines: 4. Possible imports: 6. Section declarations: `front_code`, `code`.

Literal include closure (0 files): (none).

Routines: `line`, `lineWithVisitor`, `notify`, `copy`.

Imports: `opforge.packages.format`, `opforge.assembler.source.records`, `opforge.assembler.prepare.operand_binding`, `opforge.assembler.prepare.nested_operands`, `opforge.vm.prvm.abi`, `opforge.vm.prvm.operand_surface`.
