# Direct-binding candidate: disposition

**Checkpointed and not qualified.** Erik chose to stop qualification and revise
this design, then rejected the smaller 200–350-line binding cleanup as insufficient.
The completed broader replacement is [removing persistent lexical-context snapshots](native-structural-evolution.md#lexical-journal-removal).
No revised binding implementation is pursued; the separately qualified journal
removal retains the reference VM and object format. Keep the candidate recoverable; do not
layer the next replacement onto it.

## Candidate and reference

- `0f514f96` preserves the incomplete candidate. Native production physical lines
  grow from **120,378 to 122,605: +2,227**, rather than the estimated reduction of
  1,405–2,305. The original estimate is withdrawn.
- `54b82103` is the pre-candidate planning checkpoint; production source matches
  `1d1d2553`. It is the source baseline for the qualified journal removal.
- Frozen reference sources, executables and receipts remain under
  `/private/tmp/opforge-pager-r_40d674`; preserve `--reference-modules` too.

The candidate required immutable foreign ownership through all execution layers.
Dense publication, owner-aware compound cells and foreign macro invocation cost
more than the old remap/installation paths they replaced. Its 100-byte directory
and generated layout table remain part of the unqualified checkpoint, not the
reference's 84-byte stored contract.

The reference already fills the existing consumer slot for a demanded public
value and reuses positive bindings. Hidden identities serve private closure,
nominal types and template helpers. Preparation hydration and later assembly
seeding have separate destination lifetimes, so they are not automatically
redundant copies.

## Current provider-context review — 9 November 2026

Keep the current boundary. `provider_prefix.i::prefixFind` already returns the
provider and prefix length and retains the selected local module for resolution,
fallback and demand. Alias targets alone cannot prove the longest registered
provider: `foo.bar` may supersede `foo` for `foo.bar.member`. Ordinary binding
must also establish the combined value/template facets before provider selection.

The later stored-provider registration scan serves a different purpose: value
materialization chooses the first local registration or a transitive fallback,
while template draining deliberately does not update `FallbackModule`. Sharing
these scans or passing another context tuple would obscure those policies rather
than remove established redundant work. No new ABI, provider state or wrapper is
justified. The historical 200–350-line budget and 195 proposed dead lines are
superseded, not current deletions or resource predictions. This is a current-source
quality decision, not a new native performance or parity qualification.

## Qualification limits

Host component builds and native numeric-admission, typed-record and 242 PRVM
cases passed. Rust stored-module tests passed 20/22; two still consume an old
native-produced fixture. Unresolved or unqualified areas include nested/default
macro context, head-only recipes near the packed-record limit, imported aliases
and combined value/template facets.

There is **no candidate full cold/warm self-host, runtime comparison, peak-memory
result or 8 MiB fit proof**. Do not infer them from the component checks.

The preserved reference separately completed the frozen 305-file comparison in
**198 s cold / 56 s warm**, exact against Rust with 202 rebuilt/reused objects.
Separate tracked heap peaks were **3,415,744 / 3,279,000 bytes**, terminal ownership
zero. Bootstrap and frozen source are different revisions; these are comparison
baselines, not candidate self-host results.

Candidate evidence: `/private/tmp/opforge-direct-binding-djovnpfc`.
Reference receipts: `/private/tmp/opforge-pager-r_40d674`.
Read-only interface capacity inventory: `/private/tmp/opforge-interface-capacity.py`
and `/private/tmp/opforge-interface-capacity.json`. No production changes or new
builds/native runs were performed while revising these proposals.
