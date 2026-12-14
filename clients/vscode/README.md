# opforge-lsp VS Code Reference Client

This folder contains a reference VS Code client for the `opforge-lsp` server.

The client recognizes `.s` and `.asm` sources and `.i` and `.inc` includes.
Use `opforgeLsp.defaultSyntax` to match the build regardless of extension.

## Development

1. Build the server:
   `cargo build --bin opforge-lsp`
2. Install extension dependencies:
   `npm install`
3. Compile extension:
   `npm run compile`
4. Launch an Extension Development Host from VS Code.

## Settings

The extension forwards these settings to the language server:

- `opforgeLsp.roots`
- `opforgeLsp.includePaths`
- `opforgeLsp.modulePaths`
- `opforgeLsp.defines`
- `opforgeLsp.defaultCpu`
- `opforgeLsp.defaultSyntax`
- `opforgeLsp.outputFormat` (defaults to `default`)
- `opforgeLsp.syntaxAliases` (defaults to `[]`)
- `opforgeLsp.validation.debounceMs`
- `opforgeLsp.validation.onSave`

For a build using `--hunk-object`, set `opforgeLsp.outputFormat` to
`hunk-object`. This enables the same implicit CODE section and export
checks during validation and statement previews. No files are emitted.
Supply each `--syntax-alias` argument as one string in
`opforgeLsp.syntaxAliases`. For example, use `["SHORT_BEQ=BEQ"]` only if
the build selects that short branch. The assembler validates each choice.
Settings changes revalidate open buffers. To clear these overrides, use
`"default"` and `[]`. Source output directives still apply.

A blank or whitespace-only `opforgeLsp.defaultCpu` uses normal per-file CPU selection, including `.cpu` declarations.

Match `opforgeLsp.defaultSyntax` to the build's `--syntax` value, either `opforge`
(the default) or `mot`. A file header takes precedence. With `mot` and a 68000-family
CPU, use **Convert selection to opForge notation** to preview and apply supported
token edits in the current buffer. See the [migration guide](../../documentation/motorola-source-migration.md).

The extension itself can be pointed at a specific language-server binary with:

- `opforgeLsp.serverPath`

`opforgeLsp.serverPath` is client-side only. It supports absolute paths, `${workspaceFolder}` expansion, `~/` home expansion, and workspace-relative paths. Updating it restarts the language client so the new server binary is picked up immediately.

`opforgeLsp.opforgePath` is deprecated and ignored. Validation now runs in-process inside `opforge-lsp` rather than shelling out to the CLI.

## Expanding statements

With a matching server and client, choose **Refactor… → Expand statement in place**
on a supported `compat.mot` call. Review the full expansion, including any alignment checks,
and choose **Apply** to update the open document. No file is saved.
For several calls, use **opForge: Expand Selected Statements in Place** or
**opForge: Expand All Statements in File** in the Command Palette. The file
must assemble as a root. The server checks the current buffers and the
selected definitions on demand. Review the complete change and apply it
as one edit. A blocked candidate prevents the batch from being applied.
The syntax header and imports stay in place.

Short previews show only the affected lines. Longer or wider previews
open a read-only diff. Scroll through the changes and use the notification
to **Apply** or **Cancel**. Closing the diff leaves the file unchanged.

In a 680x0 file using `mot`, all public `mot.i` statements are eligible.
Standard calls need no explicit `.use`. Instruction aliases still require
the matching project settings or an explicit import.
For ApolloDemo, open the configured Hunk object workspace and select
both calls in `ApolloEndianSwap8.s`. The preview emits an `.export` for each
name and keeps the DevPac padding check around the alignment calculation.
In `ApolloTakeOver.s`, select lines 5–9 to expand the export and all four
imports in one edit. Keep `allow_absolute` so SDK equates still resolve.
Press F12 on an external use to reach the matching exported label, an
included absolute definition, or the `.extern` declaration for a symbol
resolved by the linker.
See [setup and limits](../../documentation/motorola-source-migration.md#expand-statement-in-place).
Run `npm test` in this directory to compile and exercise the preview handler.

## Editing assembly

The opForge language mode provides VS Code syntax highlighting for instructions,
directives, macros, labels, literals and comments. The grammar works
as soon as a file opens. The file's language mode is shown in the status bar.

Completion follows the active `.cpu` and includes shared assembler directives
such as `.byte`, `.match`, and `.splice`. Completion offers local, imported,
and active included macros and segments at call sites. In a macro body, it
offers visible macro parameters and capture bindings, node properties, and
mutable targets for `.assign`. At a call, it offers unused named arguments.
Hover and Go to Definition work on
dot-prefixed macro and segment calls, including a macro passed as an inline
captured instruction. For included declarations, both follow the active
preprocessor branches using `opforgeLsp.defines`. Hover shows the declaration
and its source location. Rename updates resolvable call sites and import selectors.
Explicit aliases keep their spelling when the exported declaration is renamed.
In an expression like `Block.Pointer(a0)`, hover and Go to Definition follow the
struct declaration on `Block` and the field declaration on `Pointer`.

Validation checks the latest unsaved text after the configured debounce interval.
The server also checks source output layout without writing output files.
Parent-relative includes such as `../debug/constants.i` resolve within the
workspace. Use `opforgeLsp.includePaths` for dependencies outside the workspace.
Both workspace-relative and absolute search paths are accepted. Go to Definition
on a quoted `.include` filename opens the included file.
