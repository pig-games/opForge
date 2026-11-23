# Working on opForge

[AGENTS.md](../../AGENTS.md) defines the operating contract. This guide explains
its practical use. The workflow aims to shorten time to inspectable, testable
results, reduce total token cost and support coherent changes within agreed scope.
It makes no new decisions about opForge architecture or future project plans.

## Agree on outcomes, then work

Establish the requested outcome, scope, constraints and how to recognize success.
Use a brief conversation for ordinary work; write a plan or specification when it
resolves complexity or when requested. No fixed document, file prediction, edit
order, checkbox progression, sidecar or independent approval is required.

Examine the affected responsibilities before implementing. A coherent outcome may
span related modules. Discuss consequential tradeoffs and scope changes; use
judgment for routine details. Deliver a state that can be inspected or tested,
not just a list of helpers completed. Interactive requests set discussion points.

## Controlled experiments and integration

Before investing in an experiment, state the hypothesis, the baseline it will be
compared with, a focused correctness comparison, and what would count as success
or a reason to stop. Use a short note or conversation; no prescribed artifact is
required. Keep the work isolated and retain a working reference path while the
replacement is evaluated. Temporary duplication and incomplete prototypes are
acceptable within the agreed scope. Mark experimental interfaces as non-public.

For performance work, use reproducible before/after measurements with identified
inputs, build settings and environment. Distinguish measured gains from predictions
and incomplete diagnostic runs. Choose a useful result before investing further;
retain, revise or abandon the experiment according to the evidence. Discuss a
material change of direction, rather than automatically extending an unsuccessful
approach. There is no extra approval gate for routine experimental steps.

Before declaring integration readiness, inspect the combined diff and resulting
responsibilities, not just each intermediate patch. Remove superseded experiments,
dead switches and duplication where appropriate. Explain retained fallback paths
and unresolved compromises. Verify the integrated behavior and, for performance
work, measure the integrated result. A successful prototype alone is not the final
maintained implementation.

During a sustained sequence of related changes, pause after a few inspectable
steps for a brief direction review with Erik. Check whether the work still serves
the agreed architecture and product goal, whether responsibilities remain in the
right layer, and whether code, package size, memory or runtime costs are growing
out of proportion to the capability gained. Choose the next slice from that
evidence, including whether to consolidate or change direction. Record only the
decision where it helps ongoing work; this is a discussion point, not a new gate
or required document for each change.

At a meaningful completion boundary, identify affected user and technical docs,
update descriptions whose truth changed, and validate relevant commands, examples,
diagrams, cross-links and paths. Maintain stable interfaces as they become ready;
keep experimental notes provisional. Update affected documents, not every document.

## Recoverable commits

Commit when a recovery point is useful, not because a plan item changed state.
A checkpoint may preserve incomplete work, a failed experiment or a useful baseline
for code, documentation or planning. An optional `checkpoint:` subject makes its
purpose visible; describe known failures in the body. No full gate is required.

An integration commit captures a coherent change intended for the maintained
codebase. Validate that claim with relevant checks. A feature or release completion
claim may reference such a commit and carries its own qualification requirements.
A commit alone is neither approval nor a claim of completion.

Inspect staged changes. The optional explicit-path staging helper refuses staged
changes outside its selected paths. Preserve checkpoints until a replacement is
verified. Use another worktree to inspect old states when resetting would disturb
uncommitted work. Remote pushes require separate explicit authorization.

## Validation follows risk

Choose the affected scope explicitly. Existing engineering checks remain available;
none of these command names promises coverage outside the selected checks.

| Point in work | Expected evidence | Commands |
|---|---|---|
| Development | Fast checks for changed behavior and relevant invariants | `make workflow-check` for workflow changes; targeted `cargo test -p <crate> <filter>`, compile or assembly commands for product changes |
| Integration | Affected subsystem tests, engineering guards, focused differential/native checks when relevant | `make workflow-test` for workflow integration; selected subsystem commands for product changes |
| Qualification | Broad checks appropriate to the completed capability | `make quality-gate` runs the existing Rust quality gate; select native/corpus/self-host commands separately when applicable |

`make workflow-check` checks workflow links, the dependency ban, CPU boundary and
known benchmark selectors in production source. `make workflow-test` adds the
workflow Python test suite. `make workflow-gate` is its CI alias. These commands
do not compile or qualify product code. `make -n quality-gate` inspects Rust
qualification wiring without launching it. Product checks retain their existing
specific command names; select the affected scope explicitly.

`check_benchmark_selectors.py` is a narrow tripwire for known B01–B10 identities
and performance-fixture paths in production Rust/native source. Test files,
harnesses and performance tools are excluded; inline test code in production
files is still scanned. It ignores comments and native hexadecimal constants.
This lexical check does not detect arbitrary output-path or self-host-generation
switches, constructed identities or every form of test detection. Review remains
responsible for the broader prohibition in AGENTS.md.
The native deterministic gate remains available as
`python3 scripts/workflow/run_native_porting_quality_gate.py`. It includes the
current native import contract and reviewed source/include inventory alongside
ownership, instrumentation, proof-safeguard, generated OFMA layout and format checks. `--staged` narrows
change-oriented checks; import boundaries and the inventory always check their
complete current scope. The format check uses the Rust CLI and may compile it.
Real-native proof is governed by the
[native parity contract](../../agents/rules/native-rust-parity-porting.md).

Run focused checks repeatedly while developing. Broaden for cross-cutting changes,
unresolved failures and meaningful completion boundaries. Retain engineering CI;
local token efficiency is not grounds to disable useful integration checks.
Report what ran, what passed and material gaps. Do not repeatedly run an unchanged
broad suite after successful validation without a reason.

Keep the repository's `target` build cache only during an active build/test batch.
When that batch ends, including a failed batch, preserve needed deliverables and
diagnostic summaries outside `target`, then run the existing `make clean` before
handing the work back. Coordinate with active builds, tests or native runs sharing
`target`; wait for them to finish before cleaning so files are not removed underneath them.
This generated-artifact cleanup is already authorized and does not need repeated
approval. Cleaning removes cached outputs, so a later build or test will recompile.

`make clean` removes root `target` contents, including release and custom-profile
artifacts, and clears direct crate-local `crates/*/target` artifact directories,
leaving those directories in place. It skips symlinked crate and target paths so
cleanup cannot escape the repository or remove another project's artifacts. The
root `target` directory is left empty. Cleanup is scoped to this repository.
The existing general and reference test cleanup recipes use it; direct Cargo
commands and other multi-command batches need the same explicit cleanup at their
end.

## Spend effort where it changes the result

Script stable, repeated mechanics with clear inputs, output and failure behavior.
Scripts must not hide externally consequential actions or bypass authorization.
Keep substantial judgment with a capable coordinator. Delegate bounded work when
briefing, coordination, verification and likely rework cost less than direct work.
Use the cheapest capable configured model; escalate when uncertainty erases savings.
Return compact deliverables and evidence, not repeated conversation histories.
Avoid default reviewer chains or parallel agents with overlapping assignments.

### Delegation with GPT-6.1 Sol and Luna

Select the delegate model explicitly rather than inheriting the coordinator's
model by default. Current project defaults are:

| Model | Use when |
|---|---|
| GPT-6 Luna (`gpt-6-luna`) | Work is straightforward, bounded and easy to verify: targeted code searches, inventories, mechanical edits, focused documentation updates, or running established checks and summarizing failures. |
| GPT-6.1 Sol (`gpt-6.1-sol`) | Default for implementation, debugging, test design, code review, integration and routine planning or coordination. |
| GPT-6 Astra (`gpt-6-astra`) | Reserve for genuinely complex problems and high-level architectural design and planning where Sol is unlikely to be sufficient. |

These are project routing defaults, consistent with [OpenAI's model guidance](https://developers.openai.com/api/docs/models),
not guarantees about capability or savings. The current [6.1 Sol rates](https://developers.openai.com/api/docs/models/gpt-6.1-sol)
match [6 Sol](https://developers.openai.com/api/docs/models/gpt-6-sol) for uncached
input and output, with lower cached-input cost. Recheck prices when changing
these defaults; model age does not establish task cost. Choose Sol directly when a task's
complexity warrants it; there is no mandatory Luna attempt. If a Luna task grows
ambiguous or its result needs substantial repair, hand the findings to Sol or the
coordinator. Avoid repeated cheap attempts whose combined cost exceeds one capable
attempt. Escalate Sol work to Astra only when the problem warrants that level of
reasoning; ordinary uncertainty, coordination or integration is not sufficient.
Return bounded implementation work to Sol or Luna after resolving the difficult
decision. The coordinator is a responsibility, not a reason to select Astra. Keep
small, context-heavy work local when delegation would cost more. Use scripts for
deterministic recurring operations before adding agents.

Give each delegate a concise brief: intended outcome, relevant files and contracts,
owned edit scope, validation and stop conditions. Supply only the context it needs;
do not copy the full conversation by default. Request a compact result with changed
files, evidence and unresolved issues. Parallelize independent work with distinct
ownership while the coordinator makes useful progress. The coordinator inspects
and validates the combined result; delegation does not transfer that responsibility.

Use model IDs actually available in the current tool. If a preferred model is
unavailable, report the substitution and use another capable available model or
work locally. Keep automation model choices configurable. Revisit these defaults
through the workflow notebook when observed quality, rework or overhead warrants
it; do not add per-task accounting paperwork.

## Learn as we work

[NOTES.md](NOTES.md) is a shared notebook for recurring friction, promising
approaches not yet incorporated, and ideas worth trying. Erik and agents add brief
notes when useful. No required fields, scores or entry after every task.

Revisit it together at natural checkpoints, such as starting substantial work,
finishing a coherent change or encountering repeated friction. Decide whether to
try an idea, improve the workflow, scripts or automation, or drop it. Entries are
observations and suggestions, not instructions or authorization to create tasks
or automation. Remove notes once incorporated or obsolete; Git keeps the history.

## Keep a current working tree

Keep active artifacts and maintained references, tests, fixtures and benchmark tools.
Delete completed reports, superseded plans and transient receipts once enduring
facts have been incorporated into current documentation. Git preserves previous
states. Do not move obsolete files into an archive or regenerate historical receipts.
Check callers before deletion: a historical-looking file may still be runtime,
test or validation input. Preserve its engineering function in a maintained location.
Do not absorb uncommitted or unrelated work into cleanup.

Maintain documentation whose truth changes. A historical plan is not an instruction
for new work merely because it mentions unfinished tasks. The current user request
and an explicitly selected active artifact determine what is being worked on.

Existing `@opforge-slice` comments in native source are historical provenance,
not required inputs or active instructions. Their referenced plans are in Git
history. Remove those comments naturally when the associated source is next
changed; this cleanup preserves native source bytes.
