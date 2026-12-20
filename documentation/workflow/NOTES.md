# Workflow notebook

A shared scratchpad for Erik and agents: recurring friction, promising approaches
not yet incorporated, and ideas worth trying. Add a few sentences when useful.
We revisit these at natural checkpoints using the [workflow](README.md#learn-as-we-work),
then remove notes once incorporated or obsolete. These are observations, not rules.

- **Measure physical I/O as well as logical work.** A 455 KB binding table reread
  2.10 GB per warm build under a 64 KiB entry cap. Existing RAM chunks removed
  that traffic with four fewer production lines and a measured memory tradeoff.
  Check working-set size and transfers before investing in more binding/cache logic.

- **Guest copies can preserve identical source timestamps.** Staged input
  variants produced different bytes with the same Amiga date/tick fields. Size
  changes masked this in some invalidation tests; equal-length edits need explicit
  distinct `SetDate` values, with their return codes checked. Delete previous
  phase outputs before each invocation so artifact snapshots cannot reuse them.

- **Reuse changes work accounting.** Preparation-cache restoration creates an
  owned mutable record without tokenization. Output and heap cleanup passed while
  the capture ledger initially missed those copies. Restores now use the existing
  construction/copy counters; tokenization counts still describe fresh parsing.
  A small cache-hit accounting control would expose this earlier than a full
  self-host campaign. The conservation check was preserved.

- **A smaller ownership model can need more implementation.** The direct-binding
  proposal budgeted foreign access and publication too cheaply: the candidate
  adds 2,227 production lines instead of removing 1,405–2,305. Scalar lookup did
  not expose the compound identity, deferred macro/default context and wire
  closure work. Future simplification estimates should trace those concrete
  cases and count the complete replacement early, before parallel cuts expand.
  The reference already avoided repeated positive installation; distinguishing
  that from its separate preparation/assembly lifetimes changed the redesign.
  Do not present a gross helper deletion as a net implementation saving.

- **Repeated workspace approvals.** During the workflow cleanup, editing the sibling
  worktree repeatedly required escalation because it was outside the session's
  writable roots. Worth exploring: start future work in a session whose writable
  workspace includes the chosen worktree. Verify that setup before assuming it
  removes the friction; do not bypass permissions.

- **Staging failure can leave a staged result.** The commit helper reported an
  ignored-directory error while staging tracked historical deletions, although
  the selected changes had entered the index. We inspected the index before
  continuing. Possible improvement: make the helper report partial completion
  clearly and handle tracked deletions under ignored directories reliably.

- **Host test startup delays.** Fresh Rust debug test executables have sometimes
  produced no harness output for a long interval; one B3 host-only invocation hit
  its 60-second deadline before any test output. Keep build/startup delays separate
  from workload and guest timings. Identify the cause before changing automation
  or raising timeouts; a host startup timeout is not native failure evidence.
  This recurred during shared-data qualification even with valid executable
  signatures; parallel test-list probing did not reliably resolve it.

- **Historical snapshots in broad checks.** The shared-data repair exposed stale
  B3 source assertions and tests pinning exact source bytes/import/export counts.
  Capacity tests now retain their real limits and report measured usage without
  rejecting every valid edit. The native inventory still pins whole-file hashes;
  consider whether checks of responsibility boundaries can retain its value with
  less refresh work. Do not silently raise capacity limits to pass a test.

- **Exercise assembly language features in real output formats.** The first native
  prepared-table implementation exposed two struct inconsistencies: the documented
  numeric struct-size expression is rejected by the instruction expression path,
  and struct-derived constants were treated as relocatable in Hunk output. Keep
  a small Hunk regression alongside the native use; named fields still express
  the layout, with frame size derived from the final field until the scalar-size
  contract is resolved.
  The binary-source harness exposed a further Hunk relocation gap: an absolute
  address written as `buffer + imported.Struct.field` was emitted without the
  buffer relocation. Loading the buffer address with `lea` and using the named
  field as an address-register displacement avoids that form. The authorized
  debugger localized the hang; this workaround does not fix the assembler's
  relocation handling. Cover this expression form in the future Hunk regression.

- **Document checks still depend on magic phrases.** M2's FS-UAE guide update
  exposed a check that rejects an existing valid invocation unless the document
  contains a literal allowance phrase. The guide now satisfies that check;
  consider replacing this wording requirement with validation of actual commands
  and execution safeguards when next improving workflow automation.

- **Guest startup dominates tiny native contracts.** M3's individual boundary
  checks took roughly 25 seconds per invocation, while small guest work completed
  in under a second. Consider batching independent cases through the existing
  runner while retaining each case's fresh challenge, exit, diagnostic/output and
  cleanup proof. This is an automation opportunity, not a reason to raise deadlines.
  Statement invocation now uses that runner for all thirty source controls in
  groups of eight, preserving live oracles and negative-case startup checks.

- **The installed doc-sync skill has stale paths.** Its audit still expects
  `src/assembler/cli.rs`, `CHANGELOG.md` and v3.1 notes. This workspace uses crates
  and tagged v0.9.x notes. Use current source/tests and the tagged-release policy
  when applying it; consider updating the skill instead of creating obsolete
  paths or rewriting released notes.

- **Case-insensitive local shadowing.** M6 timer cleanup used local `request` and
  `port` labels that shadowed module storage `Request` and `Port`. Host assembly
  succeeded; both native exits hung. The listing exposed code addresses where
  resource pointers belonged. Action names (`freeRequest`, `freePort`) fixed it.
  Consider a focused shadowing warning for code labels versus storage symbols;
  this does not justify restoring long module-qualified names everywhere.

- **Instruction alignment after embedded tables.** F4's odd-sized directive-name
  table left subsequent modules at odd instruction addresses in a shared 68020
  code section. Host assembly passed; native execution hung even on flat input.
  The generated listing exposed the issue, and explicit alignment fixed it.
  Consider a cheap emitted-instruction alignment check before emulator runs.

- **Keep delegation and cost evidence visible in small slices.** Recent compact
  runtime increments recorded functional parity but began to omit size/timing
  deltas and missed chances to hand off bounded inventory work. At each natural
  checkpoint, record the comparable measurements that exist (including image
  and linked memory cost), and consider a cheaper agent only for a separable task
  whose coordination cost is justified. Do not turn single-run emulator times
  into speed claims.

- **Later full code review: numeric offsets and constants.** Review the native
  implementation and corresponding Rust/package boundaries for unexplained
  record/program offsets, VM opcodes, token kinds, masks and other contract
  constants. Replace them with named fields or constants at their owning
  boundary, shared by consumers and validators. Keep ordinary arithmetic literals
  where clear. Verify generated code stays unchanged, or explain and measure any
  encoding, size or runtime change. The PRVM loop cleanup is a starting example;
  this broader review is deferred, not part of the current binding repair.

- **Finish multi-command native probes with a real command.** The CLI runner
  appends stdout/stderr redirects to its command template. A trailing newline
  created a bare redirected Shell line: all test phases ran, but no final DONE
  followed. End with a command such as `C:Type Work:final.txt`, without a newline,
  and keep explicit per-phase return/output checks. A locked-desktop report did
  not explain this particular stall; inspect the generated script before blaming
  emulator progress or calling partial outputs a pass. This recurred in the
  coordinator comparison; its composed-command regression now covers the final
  redirect, and another checks guest output names under case folding (`.START`
  and `.start` collide). Consider normalizing centrally in the runner and using
  a tiny complete guest control before long wrapper comparisons.
  Preparation-reuse probes also hid failed cold phases behind the final warm
  log. They now aggregate every phase's diagnostics before that final `Type`,
  and can export captured artifacts before reuse assertions unwind and clean up.


- **Shared validation batches.** The November native review launched overlapping
  broad assembler suites while agents were still changing embedded native
  fixtures. That duplicated several minutes of host assembly and mixed transient
  source errors with real failures. Assign one coordinator to broad qualification,
  freeze the affected source first, and let delegated work use focused tests.
  Generated test trees also need complete literal-include and module closures
  when production code gains a shared helper.

- **Close the finding, not just a mitigation.** The native review's driver
  decomposition was incorrectly reported complete after an import-map extraction.
  That change had passed its checks, but the accepted structural work remained.
  Keep partial findings visibly open and distinguish qualification of a change
  from completion of the requested outcome.

- **Proof expires after ABI edits.** A later cleanup added a saved register after
  the producer probe had passed, leaving its restore list behind. The integrated
  CLI caught the resulting stack corruption. Rerun the affected preservation
  probe after changing a prologue, epilogue or passive wrapper; an earlier green
  component run does not qualify the edited source. Wrapper removal also exposed
  a DOS FIB alignment dependency: the observer-only acquisition probe passed,
  but enabled cache recording stalled because `Examine` received a merely
  word-aligned stack buffer. The OS boundary now aligns its own buffer and the
  actual recorder/cache control passes. Register/CCR preservation alone does not
  prove OS buffer alignment. A locked-desktop report alone did not diagnose this
  regression; the preserved image and a tiny CLI control completed while the
  candidate failure remained reproducible.
  A later tokenizer-prefix removal also left a literal revision comparison in
  frontend configuration. Keyword searches and validator probes missed it; a
  positive full-CLI control caught it before self-host qualification. Pair
  negative controls with working positives and check the intended source location:
  an unrelated setup rejection cannot qualify an instruction rejection.

- **Wake completed delegates explicitly.** Sending a message to a completed agent
  delivers context but does not restart work. Use a follow-up task for a new
  assignment after its final response; otherwise the coordinator can wait for
  work that nobody is running.

- **CLI defaults can invalidate test labels.** After disk scratch became the native
  default, helpers that omitted `--capture-dir` still called that path resident.
  The new ordering controls distinguish default scratch from an explicit disk
  directory. Keep storage claims tied to actual configuration; ordinary capture
  replay ownership probes are separate from full resident-CLI qualification.

- **Exact test filters can succeed without executing a test.** The descriptor
  probe lives under `tests::`, not `fs_uae_smoke::`; the wrong qualified name
  returned exit zero with zero tests. Listing the exact test before launch and
  checking the executed count caught it before native evidence was reported.

- **Source-processing macros.** Explore accepting lists of structured assembly
  lines as macro arguments, including instructions, directives and their
  operands. A pre-processing hook could extend `prepare=` to inspect or
  transform selected source. A post-processing hook could operate on the
  corresponding structured result. Work out the phase boundaries and how
  transforms preserve source locations, symbol scope and relocation
  information. This is follow-up design work.

- **Enumeration literals and contextual shorthand.** A future feature iteration
  should add enumerations with implicit or explicit literal values. When a
  `.macro` or `.statement` parameter expects a particular enumeration, allow its
  argument to omit the enumeration name and use the literal directly, for example
  `.mymacrocall .value1` when the parameter expects `MyEnum` and `.value1` is one
  of its literals.

- **Procedure blocks and typed call signatures.** Explore a new `.proc` block
  type for procedures and routines. It should allow declarations of call
  signatures that include type information.

- **Comment spacing.** The Desktop beta at `6fdb5953` accepted both `;comment`
  and `; comment` in 12 cases covering 6502 and 68000 opForge syntax and
  68000 Motorola syntax. Each case combined a full-line comment (indented or
  in column one) with trailing comments. Both `.byte "a;b",$42` and its
  `DC.B` equivalent emitted `61 3B 62 42`, preserving the quoted semicolon.
  Erik's report that a space was required remains open. Check the original
  source context and repeat the cases on AmigaOS.
