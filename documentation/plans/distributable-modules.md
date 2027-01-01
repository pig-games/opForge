# Distributable modules for opForge 1.1

**Preliminary design for discussion.** The syntax, filenames and release
scope below are proposals. Existing projects would keep their current
[module lookup rules](../opForge-reference-manual.md#module-lookup).

Imagine publishing an AmigaDOS helper once and using it in several games.
A developer could select a release on a Mac, check the selection into the
project and transfer everything needed to build on an offline Amiga.
The game would still import the helper by its opForge module ID, even if
the author later moved the implementation into a static library.

## What the author and consumer would write

The consumer declares acceptable versions and the source in the project
root. Only the dependency declaration is new in this example.

```asm
.meta
    .dependency amiga.dos, version=">=1.2.0,<2.0.0", github="example/amiga-helpers"
.endmeta

.use amiga.dos as dos
```

The author could publish `amiga.dos` independently or release `amiga.dos`
and `amiga.exec` together under `amiga`. In the latter case the consumer
would pin `amiga` and keep the same `.use` line. The author lists the
members explicitly. A shared prefix grants no rights to other modules,
and importing one member does not import its siblings.

Today, imported modules cannot contain root metadata. One option is a
separate publication entry such as `release.opf`. It would declare the
version, member IDs, dependencies, files, licenses and optional artifacts.
The publisher would generate a manifest from that entry. The source files
would remain usable directly during development.

## Resolve once, assemble offline

```text
Project requirements + published releases
                   |
          Desktop resolver
                   |
              opforge.lock
                   |
      Verified files and module IDs
            /             \
    Desktop and LSP      AmigaOS
            \             /
       Existing .use rules
```

1. **Resolve or update explicitly.** Read literal requirements without
   running macros or choosing a CPU. Select one compatible version per
   release root across the project. Report both dependency chains on a
   conflict. Record exact versions, origins, revisions, content digests,
   member IDs and dependency edges in the lockfile.
2. **Prepare the files.** A module bundle carries one release. A project
   export carries the lock and every required release. Verify paths,
   sizes and contents before installation. Reject collisions on the
   destination filesystem. Installation runs no build scripts.
3. **Assemble locally.** Desktop, the LSP and AmigaOS use the same mapping
   from module ID to verified source file. Missing files, stale requirements
   or changed contents produce a diagnostic. Builds and editor operations
   never fetch dependencies or change the lock.

The lock determines which releases are available. The assembler still
determines which imports are active, evaluates `with` parameters and
applies visibility, aliases and selective imports. AmigaOS needs only a
bounded reader and verifier. Version solving and network access stay on
Desktop.

## Where the existing implementation needs care

- **Module discovery.** Both editions scan source directories recursively.
  Keep installed releases out of ordinary discovery and reject a local
  definition that claims a locked ID, including case variants. Leave
  filename-based `.include` and ordinary `-I` and `-M` behavior intact.
- **Static libraries.** A source interface can already declare a
  [Hunk archive](../opForge-reference-manual.md#static-hunk-archives-and-linking)
  through `.linklib`. For a published archive, require the exact verified
  file. A missing archive must never pick up a namesake from `-I` or
  trigger a `from` build. Keep macros and constants in the interface.
- **Visibility.** In a Desktop probe at `a21f7f15`, `.long dos.call`
  rejected a private archive binding while `jsr dos.call` linked it.
  Resolve that discrepancy and check both editions before relying on
  private bindings in a published interface.

## First proof and proposed scope

Start with two local releases and one unchanged caller. A manual Desktop
test selecting each directory with `-M` emitted `2A`, then `2B`, then
`2A`. Repeat it with both releases installed. The output should stay
`2A` until an explicit update selects the newer release. Restoring the
earlier lock should restore the original byte.

For the proposed 1.1 milestone, publish one tagged AmigaDOS helper with
a source interface and a prebuilt static library. Export it on Desktop,
build offline under FS-UAE with 8 MiB and on an A6000, compare Hunk bytes
and run the caller on AmigaOS. Check cold and warm builds, changed inputs
and conflicting requirements. Native qualification remains open.

Before freezing the format, decide how to declare publication metadata,
whether consumers must declare transitive imports directly, how to pin
target-specific artifacts and how to override a release during development.
Defer compiled modules, runtime-library installation and an opFoundry
catalog. The current [native OFM format](../architecture/native-stored-module-rust.md)
serves incremental builds. Distribution would need a separate compatibility
contract for parameters, target settings and tool versions.
