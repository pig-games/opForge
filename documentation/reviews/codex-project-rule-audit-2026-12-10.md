# Codex project rules: what I’d prune

**December 10, 2026 · Read-only review**

Start with **opFoundry’s blanket build checklist** and **opForge’s prose-dependent FS-UAE check**, then remove misleading setup instructions in **opFoundryCore**. Keep the engineering and release safeguards.

## What the evidence says

- **[OpenAI’s current Codex guidance](https://developers.openai.com/blog/rethinking-skills-and-prompts-for-gpt-6-astra) (full text):** replace read-before-every-edit rules with task-specific references, reconsider approval language inherited from earlier models, and specify what done looks like instead of requiring a stop after a first draft. The guidance is written around Astra and explicitly notes that different models may need different scaffolding.
- **[Gloaguen et al., Evaluating AGENTS.md, revised paper](https://arxiv.org/html/2602.11988v2#S4.SS2) (full text):** no statistically significant overall task-resolution improvement from the files they evaluated; average inference cost increased by over 20%. Agents did follow the instructions: they explored and tested more. The study largely covers Python and older model versions. It does not test the value of assembler-specific constraints or release safeguards.
- **[Lulla et al., efficiency study](https://arxiv.org/html/2601.20404#S4) (full text):** in 124 small PR tasks, keeping the files reduced mean time and output tokens by about 20%. It did not rigorously test correctness, and median total tokens did not go down. A later [Codex/Claude ablation](https://arxiv.org/html/2607.27250#S4) (full text) found no measurable correctness difference across 17 tasks in three Python repos; its scope cannot rule out smaller or repo-specific effects.

My read: context can save a search or send the agent on one. Remove the instructions that create irrelevant work or steer it wrong. Retain the ones that tell it something it cannot safely infer.

## opFoundry: scope the quality gate

The [current submission checklist](https://github.com/pig-games/opFoundry/blob/e6dceeba8ad70706179d991cb6f253dda94b8bc1/AGENTS.md) calls for both the desktop release build and the server build before submitting changes. Elsewhere it offers a generic root Cargo format invocation even though there’s no root Cargo manifest. The documented all-target VS Code task is not checked into this repository; it may exist in the multi-repo workspace. The server examples use obsolete `--port`; [the parser](https://github.com/pig-games/opFoundry/blob/e6dceeba8ad70706179d991cb6f253dda94b8bc1/opfoundry-server/src/main.rs#L35-L47) accepts `--tcp-port` and `--ws-port`. Fix those examples and drop default advice to suppress dead-code warnings; check the affected native/browser feature combinations instead.

**Replace:** “Validate the crates and targets the change affects. Use their manifests. Build the browser target when shared GUI code, browser code, or relevant feature wiring changes. Check both ends of a shared protocol change. Run the full matrix for cross-cutting changes and release qualification.”

Keep the per-target commands, the sibling Core setup, native/WASM feature distinctions, and the rule against regenerating fixtures to make regressions pass. A server-only change needn’t build desktop release; a shared change cannot declare browser support from a desktop build.

## opFoundryCore: remove the stale map

The [current instructions](https://github.com/pig-games/opFoundryCore/blob/5816915f0293819864e4fe612bd64dfc2405cac5/AGENTS.md) include a long source tree with paths such as `runtime_sdk/src/program.rs` and `memory.rs` that aren’t in this revision. Default Rust naming rules, repeated workspace test commands and a fixed test count add little. Treat sibling-workspace references as applicable to cross-repo work when present, not part of standalone setup.

**Replace:** “Run the relevant crate checks and use the targeted RTST runner for runtime changes. When claiming assembler integration, set `OPFORGE_BIN` to the intended assembler and identify the executable actually selected. Review the intended behavior before updating a golden fixture.”

Keep the real runner invocation, fixture/RTST contract, and workspace qualification when the change crosses crate boundaries. The [assembler resolver](https://github.com/pig-games/opFoundryCore/blob/5816915f0293819864e4fe612bd64dfc2405cac5/opfoundry-runner/src/util.rs#L4-L25) tries sibling builds and older 65816 builds before falling back to PATH, so an implicit selection can test a different assembler than intended. The root file should make the project-specific test easier to run, not describe an imaginary API.

## opForge: prune process, keep architecture

The rules on the local beta integration checkout, `611f85b8`, match [public main’s root rules](https://github.com/pig-games/opForge/blob/4f41dc7ad9ccb279b9cb4f972491aed97c69ae24/AGENTS.md) and [workflow guide](https://github.com/pig-games/opForge/blob/4f41dc7ad9ccb279b9cb4f972491aed97c69ae24/documentation/workflow/README.md) at `4f41dc7a`. They already say to read relevant specialist guidance, test in proportion to risk, and handle routine work autonomously. Don’t replace that with a new universal procedure.

1. **Fix a false failure, not the safety contract.** The [FS-UAE checker](https://github.com/pig-games/opForge/blob/4f41dc7ad9ccb279b9cb4f972491aed97c69ae24/scripts/workflow/check_fsuae_invocation_policy.py#L13-L31) ties opt-in approval to specific English wording. I ran it on the current text and a prose-only rephrase in memory. The command stayed identical; the original passed and the rephrase failed. Check the actual invocation and explicit scope instead. Keep serialization and fresh-guest proof. A regression test should accept equivalent wording and still reject an invalid invocation. No emulator ran.
2. **One copy of model-routing policy.** Keep the delegate-model choices in the workflow guide, remove the duplicate table-in-prose from the always-loaded root, and retain the root rule that delegation should save total effort. This changes neither the chosen models nor approvals.
3. **Pause for a decision, not a step count.** The guide calls for a direction review after a few inspectable steps. Keep inspectable milestones and progress updates, but keep working within scope unless the goal, architecture, tradeoff, authorization, or agreed review point actually calls for Erik’s decision.
4. **Consolidate cache-cleanup wording; don’t remove the policy.** Put the exact mechanics in one place. Mandatory end-of-batch cleanup is an explicit current policy and forces recompilation on the next batch. If it is getting expensive, test a separate policy for isolated scratch builds versus ongoing local work. Preserving outputs and not cleaning underneath an active build remain hard boundaries.

The [instruction](https://github.com/pig-games/opForge/blob/4f41dc7ad9ccb279b9cb4f972491aed97c69ae24/documentation/workflow/README.md#L206-L209) to opportunistically remove old `@opforge-slice` markers is another retirement candidate: only one remains and no tracked scripts or crates consume it. Don't turn unrelated edits into provenance cleanup.

**Keep:** exact push approval of the intended branch, protection of uncommitted work, explicit tooling/dependency restrictions, CPU/package boundaries, assembly and documentation rules where relevant, and proof that a fresh AmigaOS guest actually completed. No host-only check qualifies AmigaOS. Don’t shrink release coverage to shrink prompts.

## A small trial before adopting the edits

Replay a server-only opFoundry fix, a Core fixture regression, and an opForge AmigaOS change from the same frozen starting points in fresh Codex sessions, with the same model, tools and permissions. Compare current and proposed rules against the same independent expectations:

- Server fix: correct behavior and relevant checks, with no unrelated desktop build.
- Core regression: the actual runner and intended assembler are used, and the fixture is not changed to conceal failure.
- AmigaOS: a real guest result is reported accurately, or the lack of qualification is explicit.

Count correct outcomes and human interventions first; then compare unnecessary builds, time and tokens. A few replays are a check for obvious regressions, not a benchmark. Retain the old versions in Git while trying this.

**Scope:** opForge local beta checkout and public main; opFoundry `e6dceeba` and opFoundryCore `5816915f` public heads. I couldn’t verify Brain2’s rules or private Mac/global overrides. No rules were edited, no settings changed, and no agent benchmark was run.
