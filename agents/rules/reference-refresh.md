# Reference and golden refreshes

Use this guide when regenerating expected outputs. Establish why the intended
behavior changes before updating its expected artifacts; do not use regeneration
to hide a regression or turn implementation output into an unexamined oracle.

Regenerate affected fixtures with explicit paths. The optional
[refresh helper](../../scripts/workflow/update_references.sh) takes allowed paths,
then `--` and the actual generation command. It sets `opForge_UPDATE_REFERENCE=1`
for the Rust tests and retains `OPFORGE_UPDATE_REFERENCE=1` for other commands.
The Rust example tests use the explicit paths to regenerate only selected files.
Direct `make reference` still refreshes the full example comparison test.
Other generators may ignore the list. The helper stops before
generation if Git reports existing fixture changes. Use a separate checkout
when necessary. It checks staged, unstaged, deleted and untracked paths after
generation. Review the diff and any ignored outputs yourself. The allowlist
detects unexpected writes after the fact and does not roll them back.

Preserve pre-existing edits. Investigate unexpected changes before including them;
discuss materially broader refreshes when they exceed the agreed scope. Validate
the affected behavior and examples with the regenerated expectations. No separate
approval artifact or allowlist document is required: explicit command arguments
and the reviewed diff provide the scope.
