# opForge v1.0.0-beta.1 release qualification

## Evidence from the reviewed build

These results cover `6fdb595354cc4c5c49a6b6b9750cb35b6e5aebc7` only.
Record the final candidate and its artifact checksums separately.

| Scope | Result |
| --- | --- |
| Host checks | `make quality-gate` passed with 4,178 tests passed, 0 failed and 965 ignored. `make workflow-gate` passed 151 tests. |
| Desktop | Apple Silicon package, CLI, LSP and C ABI checks passed. Linux x86-64 cross-build and Windows MSVC type checks passed. Windows linking and Linux and Windows runtime checks remain open. |
| AmigaOS archive | The pinned Java-free LHa writer produced 35 files including 17 BS54 CPU capsules. Archive SHA-256 was `0b4523eb4229be67fe4402293fbc0cf0d706a5c3ffff6754b5ea19fff0da3d8e`. |
| FS-UAE | Clean Workbench installation on an expanded A4000 profile passed the earlier 12-byte native and Motorola examples. Removing `mot.i` returned 20 with no output. Restoring it restored the expected bytes. |
| Physical A6000 | No clean installation of this archive was tested on hardware. |

## Build one candidate

Recheck the [68080 instruction forms](../opForge-reference-manual.md#68080-instruction-forms)
against Apollo’s official release when available. Until then use the
[public decoder](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/main/sources/official/cpu-decoder/decoder_cpu.ods)
and confirmed corrections from Gunnar. Check the README, release notes,
migration guide and all manual formats in both distributions. Keep
build-specific results and open questions in the
[engineering matrix](../../scripts/hardware/68080/README.md).

1. Decide the release version before building. Check the workspace version,
   CLI banners on both editions, the installer’s release notes filename,
   README and release notes together. A stable version needs a new build
   and qualification. The Rust API remains a preview and the [Desktop C API v1](../libopforge-c-api.md)
   has its own versioned contract.
2. Complete editorial review of the [reference manual](../opForge-reference-manual.md).
   Regenerate with `make manual-guide` and `make manual-pdf`, then run
   `make check-manual-guide`. Inspect the PDF and navigation. Commit any
   changes before recording the clean checkout's full SHA.
3. On that exact commit run [the quality and workflow gates](README.md#validation-follows-risk),
   native engineering checks and the release-note policy. Record tool versions,
   actual test counts and skips. Separate host tests, live Rust comparisons,
   emulator checks and physical runs.
4. With separate approval, dispatch [Release Binaries](../../.github/workflows/release-binaries.yml)
   on the candidate ref with `verify_only=true`. The optional `tag_name` must
   match the workspace version including the leading `v`. The workflow checks
   out the event SHA and derives archive and inner directory names from the
   version. Verify the SHA before accepting the build. A partial rerun cannot
   supply a complete set. Qualify one successful run and attempt.
5. Record the run ID, attempt and set digest from the final job. Download the
   four artifacts, extracting the Actions wrappers into a single empty
   directory called `pairs`. Keep the four inner archives and their four
   SHA-256 files unchanged. Record the SHA-256, inner drawer, OS, architecture
   and compiler for each archive. For a local qualification use a unique local
   build ID and record the absence of a hosted run explicitly.

From the candidate checkout, use the full commit as `SHA` and the run ID
and attempt joined with a hyphen as `RUN`. Write the record outside `pairs`.
The digest binds the workspace tag, commit, run and the exact names and bytes
of all eight files. Compare it to the original build record.

```sh
python3 scripts/workflow/release_set.py pairs --expected-sha "$SHA" --run "$RUN"
```

## Installed-only checks

- [ ] Verify checksums before execution. On each Desktop platform, run
  [the standalone smoke check](../../scripts/workflow/check_desktop_package.py)
  with Python 3.13 and the path to its trusted `.tar.gz` file. Keep the matching
  checksum beside the archive. It extracts into a temporary directory, runs
  the two README programs, loads the C registry and checks LSP initialization
  and shutdown. Record macOS, Linux and Windows results separately.
- [ ] Verify the [native writer and extraction check](../native-lha-packaging.md).
  On a clean disposable Workbench system with no checkout or prior library,
  run [the installer](../../native/README.md#install-on-amigaos). Compare
  installed files with the archive including the executable, `LIBS:opforge.library`,
  `cpu-support/`, `support/compat/mot.i`, documentation and icons. Remove the
  extracted drawer from search paths. Run separately on FS-UAE and the physical
  A6000 with the same archive. Record OS, CPU, memory, fresh completion
  markers, exit codes and output bytes. A job-local launch cannot establish
  that the Workbench installer completed.
- [ ] In an empty project directory run both [README examples](../../README.md#quick-start)
  from the installed tools with `--no-env`. Require exit 0 and `A9 2A 60` for
  `hello.bin`. The explicit `.use compat.mot` in `entry.asm` and `-M` selecting
  the installed support drawer are essential. Require exit 0 and
  `61 62 A0 00 FF FF 00 02 89 AB CD EF` for `out.bin`.
- [ ] Move the installed `mot.i` outside all search roots. Use a fresh output
  name and check the missing-module diagnostic, failure status and absence of
  output. Restore the file even on failure. Verify its bytes and repeat the
  12-byte check with another fresh name.
- [ ] Check [library visibility](../opForge-reference-manual.md#linklib)
  on both editions. Private cross-module calls and data references must fail
  without an output. Compare the public controls' Hunk bytes and relocations.
  Repeat the affected CLI and struct regressions, self-build and an Apollo
  program on the A6000 using AmigaCtl. Record physical performance separately
  from byte comparisons and keep claims within the
  [tested configurations](../../native/README.md#validation-and-performance-records).

## Promote the qualified files

Keep the original `pairs` directory and the approved digest outside it. The
workflow has read-only repository access. It never runs on publication. Stop
if the candidate, version, run, archive, checksum or test outcome changes.

Only with Erik’s approval for the exact set, use the existing matching remote
tag and an unpublished draft. Tagging, creating a draft and publishing it are
separate actions. Run the first command offline with the recorded digest.
The second command requires GitHub CLI access and approval to upload.

```sh
python3 scripts/workflow/release_set.py pairs --expected-sha "$SHA" --run "$RUN" --digest "$DIGEST"
python3 scripts/workflow/release_set.py pairs --expected-sha "$SHA" --run "$RUN" --digest "$DIGEST" --upload-to-draft
```

The upload checks the tag commit and rejects existing asset names. It
uploads a byte-verified copy and downloads all eight files for comparison.
On any partial upload or failed comparison, leave the draft unpublished
and inspect it. After approved publication, download the assets into a fresh
directory and repeat the offline digest check against the same record.
