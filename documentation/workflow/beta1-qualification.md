# opForge v1.0.0-beta.1 release qualification

## Evidence from the reviewed build

These results cover `6fdb595354cc4c5c49a6b6b9750cb35b6e5aebc7` only.
Record the final candidate and its artifact checksums separately.

| Scope | Result |
| --- | --- |
| Host checks | `make quality-gate` passed with 4,178 tests passed, 0 failed and 965 ignored. `make workflow-gate` passed 151 tests. |
| Desktop | Apple Silicon package, CLI, LSP and C ABI checks passed. Linux x86-64 cross-build and Windows MSVC type checks passed. Windows linking and Linux and Windows runtime checks remain open. |
| AmigaOS archive | The pinned Java-free LHa writer produced 35 files including 17 BS54 CPU capsules. Archive SHA-256 was `0b4523eb4229be67fe4402293fbc0cf0d706a5c3ffff6754b5ea19fff0da3d8e`. |
| FS-UAE | Clean Workbench installation on an expanded A4000 profile passed the installed-only checks below. Removing `mot.i` returned 20 with no output. Restoring it restored the expected bytes. |
| Physical A6000 | No clean installation of this archive was tested on hardware. |

## Final candidate checklist

- [ ] Recheck the [68080 instruction forms](../opForge-reference-manual.md#68080-instruction-forms)
  against Apollo's official release when available. Until then use the
  [public decoder](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/main/sources/official/cpu-decoder/decoder_cpu.ods)
  and confirmed corrections from Gunnar. Check the README, release notes,
  migration guide and all manual formats in both distributions. Keep
  build-specific results and open questions in the
  [engineering matrix](../../scripts/hardware/68080/README.md).
- [ ] Complete Erik's editorial review of the [reference manual](../opForge-reference-manual.md).
  After edits, regenerate the PDF and AmigaGuide and check examples and links.
- [ ] Record the final Git SHA. Run the [quality and workflow gates](README.md#validation-follows-risk)
  on that revision. List skipped cases and distinguish host checks, live Rust
  comparisons, emulator results and physical hardware results.
- [ ] With separate approval, run [Release Binaries](../../.github/workflows/release-binaries.yml)
  with `verify_only=true`. Confirm each job checked out the candidate SHA.
  Record the run, platform results and artifact checksums. Verify the
  [pinned LHa writer and extraction check](../native-lha-packaging.md) and
  confirm the executable, library, CPU packages and support files came from
  the same revision.
- [ ] Repeat the installed-only checks below on FS-UAE with the final archive.
- [ ] Run those checks separately on the A6000 with the same archive. Record
  the OS, CPU, memory, fresh completion markers, exit codes and output bytes
  for each run. Keep untested configurations explicit.
- [ ] Review the [known linker limitation](../../RELEASE_NOTES_v1.0.0-beta.1.md#known-limitation)
  before publication. While Desktop accepts a 68k `jsr` through a private
  imported `.linklib` binding that `.long` rejects, advise public bindings for
  cross-module calls. Keep memory and CPU support claims within the
  [tested configurations](../../native/README.md#validation-and-performance-records).

## Installed-only checks

1. Use a clean system with no checkout or prior library available. Run the
   [Workbench installer](../../native/README.md#install-on-amigaos). Compare
   installed files with the archive, including `LIBS:opforge.library`,
   `cpu-support/`, `support/compat/mot.i` and the migration guide. Remove the
   extracted drawer from the search paths.
2. Use fresh output names for each invocation. Assemble the native source below
   and the [Motorola example](../motorola-source-migration.md#amigaos-follow-up)
   using the installed CLI and `-M` pointing to the installed compatibility
   drawer. Expect exit 0 and `61 62 A0 00 FF FF 00 02 89 AB CD EF` from both.

   ```asm
   .cpu 68020
   .byte $61,$62,$a0,0
   .word $ffff,2
   .long $89abcdef
   ```

3. Move the installed `mot.i` outside all search roots. Repeat the Motorola
   command and check for failure with no new artifact. Restore the file even
   if the check fails, then rerun and verify the same 12 bytes.
