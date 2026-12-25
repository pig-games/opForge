# Native LHa packaging

Local and hosted AmigaOS packaging use the Java-free LHa for UNIX writer.
The installer pins upstream [release-20211125](https://github.com/jca02266/lha/tree/72b97b87a131e88cc95b9068d521f3ecb56af9db)
(commit `72b97b87a131e88cc95b9068d521f3ecb56af9db`) and verifies the source
archive SHA-256 `c164577ad479d806765c44f2a8037e78d2d6776079dd8a0b24beb0612925893a`
before building. It requires a C compiler, make, autoconf, automake, curl and
Python 3.11 or newer. GNU89 mode accommodates the upstream C source on current Clang.
On macOS install build prerequisites with `brew install autoconf automake libarchive`;
on Ubuntu use `sudo apt-get install autoconf automake build-essential libarchive-tools`.

## Build from a source checkout

Run these commands from the repository root with Rust, Cargo, Git and
`diff` available. For a source export without Git metadata, set
`OPFORGE_SOURCE_SHA` to the full 40-character commit used for the export.
Packaging uses it for links to checkout-only material.

```sh
sh scripts/workflow/install_native_lha.sh "$PWD/build/native-lha"
export PATH="$PWD/build/native-lha/bin:$PATH"
lha --version
AMIGAOS_REF=local make build-amigaos-package
```

Packaging requires `bsdtar` for independent extraction and compares every extracted
file with the staged drawer before writing checksums. Missing or unsupported
writers fail rather than selecting Java or another archive format. The writer
uses `ao51` (LH5, level 1 headers), including Workbench icons and directory paths.

The default `AMIGAOS_REF=local` build may refresh its own matching pair.
For a named build, choose a fresh `AMIGAOS_DIST` directory. Packaging refuses
to replace an existing named archive or checksum. The
[qualification procedure](workflow/beta1-qualification.md#build-one-candidate)
keeps the original archive and checksum together through promotion. For
installation, use the [packaged instructions](../README.md#installation).
