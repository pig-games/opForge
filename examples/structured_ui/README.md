# Structured macro UI experiment

This example assembles nested macros into a conventional retained
object tree, then renders that data as ANSI text. The renderer knows the binary
record format, but does not read assembly source or contain a component tree.
The `buildProject` handler is stored as a binding string; it is not executed.
`ShowEditor` generates the `.block`/`.bend` argument for `EditorPane`, passing
its `statusText` parameter through to the captured `Status` call.
The editor matches each child's captured mnemonic against Toolbar and Status.
It requires a Toolbar with `.guardlet` and emits Status only when `.iflet` binds
one. The initial `.guard` checks for an empty child list. Typed bodies, local
bindings, and splicing are experimental.

`ShowEditor` also passes the raw instruction `move.l d0,d1` to
`CheckMoveInstruction` twice, once in a `.block`/`.bend` argument and once
inline. Both forms must capture one node with the same source text. The check
uses inspection only, so the instruction contributes no bytes to the UI data.
The `UiTag` namespace groups the assembler constants for open and close
records. The entry point serializes the `UiFileHeader` struct as the magic
bytes and format version, then indexes the `demoText` string list to pass
the title and status text to `ShowEditor`.

From the repository root:

```sh
cargo build -p cli --bin opforge
target/debug/opforge --bin /tmp/opforge-editor.bin examples/structured_ui/editor.asm
python3 examples/structured_ui/render.py /tmp/opforge-editor.bin
OPFORGE="$PWD/target/debug/opforge" python3 -m unittest discover -s examples/structured_ui -p 'test_demo.py'
```

The [saved terminal output](editor.txt) shows the result of rendering with `--plain`:

```text
EditorPane: opForge IDE
  Toolbar
    Button: Build [onClick=buildProject]
  Status: Ready
```

The desktop test covers parent/child hierarchy, child order, button text and
handler binding, status text, and ANSI output.

With [FS-UAE configured](../../agents/rules/fs-uae.md), run the focused
capture and splice comparison against the live desktop assembler:

```sh
cargo test -p asm native_capture_splice_fs_uae -- --ignored --nocapture --test-threads=1
```

Native captures inline instructions and groups from source or from macro
expansion. It replays captured statements in their original caller scope, then
resumes the callee. The macro that generated a group continues after its
closing `.bend`.

The generated-group comparison checks substitution, caller-scope replay,
empty and nested groups, repeated splices, and lazy inspection:

```sh
cargo test -p asm native_generated_capture_fs_uae -- --ignored --nocapture --test-threads=1
```

Run the focused Native local-binding comparison separately:

```sh
cargo test -p asm native_structured_locals_fs_uae -- --ignored --nocapture --test-threads=1
```

This checks `.let` aliases, mutable `.var` bindings, and `.assign` in
source-selected macro branches. It verifies caller-scope replay through a
local and checks the immutable-binding diagnostic at the authored `.assign`.

The focused Native inspection and iteration comparison covers `.len`,
structured `.for`, mnemonic matching, and caller-scope child replay:

```sh
cargo test -p asm native_structured_inspection_fs_uae -- --ignored --nocapture --test-threads=1
```

The `.child.text` comparison checks original spelling and comment trimming
for inline, grouped, and macro-generated nodes, plus iteration over a
layout-selected capture:

```sh
cargo test -p asm native_structured_text_fs_uae -- --ignored --nocapture --test-threads=1
```

The focused Native presence-guard comparison exercises `.guard .isset(name)`
with set and unset bindings and with empty inline and grouped captures:

```sh
cargo test -p asm native_structured_isset_guard_fs_uae -- --ignored --nocapture --test-threads=1
```

The deferred-binding comparison checks forward flags and label differences that
control `.assign` during layout. It also checks optional bindings, caller-scope
replay, and errors when a required capture is unset.

```sh
cargo test -p asm native_structured_deferred_binding_fs_uae -- --ignored --nocapture --test-threads=1
```

The layout inspection comparison uses a forward-defined flag to select a
capture and checks `.len`, ordered `.for` iteration, empty captures, and
caller-scope replay.

```sh
cargo test -p asm native_structured_layout_inspection_fs_uae -- --ignored --nocapture --test-threads=1
```

The direct node text comparison reads `.selected.text` after a forward flag
chooses a node, including an alias that keeps an earlier selection:

```sh
cargo test -p asm native_structured_layout_text_fs_uae -- --ignored --nocapture --test-threads=1
```

The long-text comparison checks byte-exact results across prepared record
boundaries, including a 4000-byte node selected by a forward flag. It also
checks splitting long selected text into a string list and storing its measured
length in a numeric list and a struct:

```sh
cargo test -p asm native_structured_long_layout_text_fs_uae -- --ignored --nocapture --test-threads=1
```

The complete Native comparison assembles EditorPane and checks
the missing Toolbar diagnostic. To render the verified binary produced by the
FS-UAE guest on the desktop:

```sh
artifact_dir="$(mktemp -d)"
OPFORGE_EDITOR_GUEST_BINARY="$artifact_dir/editor.bin" \
  cargo test -p asm native_structured_ui_fs_uae -- --ignored --nocapture --test-threads=1
python3 examples/structured_ui/render.py --plain "$artifact_dir/editor.bin"
```

The binary begins with ASCII `OFUI1`. Each node is byte `1`, followed by three
NUL-terminated UTF-8 strings (kind, displayed text, handler). A byte `0` closes
the current node. Nodes appear in preorder, so child order is preserved. The
loader rejects malformed tags, incomplete trees, and multiple roots.
