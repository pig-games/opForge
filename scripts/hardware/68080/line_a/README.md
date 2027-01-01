# Line-A on the native opForge CLI

This offline tool pairs an existing AmigaOS alert with an exact opForge build.
It never connects to a machine, launches the program or installs a handler.

## If another alert appears

1. Photograph the whole initial screen, including task, error, PC, module,
   segment, offset and any function information. Keep the original photos.
2. If **More…** is offered, photograph the expanded screen as well. Include
   PC, SR, D0–D7, A0–A7, SegTracker and the full stack area if present.
   Keep the alert open if practical. Tell the hardware owner and stop launches.
3. Save the original job ID and launch epoch, command, phase, last log,
   exact runner, manifest, executable, listing and hashes before recovery.
   A later server epoch belongs in a separate note. A missing terminal
   result remains unresolved. Do not retry the job to recover evidence.
4. Only use instruction and stack bytes already available from a supported
   capture of this process. Aim for 16 bytes either side of PC and up to 128
   bytes starting at the saved A7, within known bounds. Keep original
   addresses, provenance and raw bytes together. Leave unknowns absent.

The [alert dialog](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/exec/useralert.c#L53-L99)
can offer a second page. The [m68k trap handler](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/exec/traphandler.c#L49-L61)
saves USP as A7 and [copies the original context](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/exec/traphandler.c#L99-L122)
before redirecting execution. The [register formatter](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/arch/m68k-all/exec/alert_cpu.c#L28-L66)
prints the saved registers but has no working m68k frame unwinder. An empty
[stack trace](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/exec/alertextra.c#L42-L88) or a zero caller
doesn't prove that the stack was empty. These public sources are a reference.
The installed ApolloOS may differ.

AmigaCtl build 10 supplies job records, logs and outputs. A7 is an address.
Neither the address nor the job log supplies original stack bytes.
[RunCommand](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/dos/runcommand.c#L111-L172) uses a separate stack.
Never substitute the launcher's before/after bounds, the alert handler's
live registers or another invocation's addresses. Keep raw records private.

## Run on the host

Use Python 3.9 or later. Run these commands in the directory containing
`map_fault.py`, replacing the example paths with private, local paths.

```sh
python3 -B -m unittest -q test_map_fault
python3 -B map_fault.py --build /path/to/mapped-build
python3 -B map_fault.py --build /path/to/mapped-build --job-files /path/to/run /path/to/receipts --alert /path/to/alert.txt
```

The build directory must contain exactly one of `opforge` or `build/opforge`,
plus `opforge.lst` and `proof.json`. The proof fields `image` and `listing`
are the lowercase SHA-256 values of the exact Hunk and the listing. Use a
listing rebuild only if its Hunk is byte-identical to the launched program.
The mapper supports the source-linked CLI's four ordinary segments in order
`entry`, `code`, `data`, `bss` with 32-bit relocations. It checks all entry
and code listing bytes and alignment gaps. Listing numbers refer to the
physical listing. The source field can come from an included macro.

`--job-files` reads the local optimization run's `plan.json` and `probe`
and the matching receipt directory's `intent.json` and `start.json`. It
compares labels, executable and runner digests, fixture digest fields,
launch epoch and job ID. It does not recompute the fixture bundle or verify
completion. The runner and the command it executes have separate identities.
If the alert names a different program, keep its identity separate and avoid
attributing its PC to opForge.

Transcribe the original PC, error, Module, SegTracker, SR and register rows
into UTF-8 text. Preserve the Module line immediately after its PC. Copy
each D0, D4, A0 or A4 row as four eight-digit hex values in order. Use the
original photos for ambiguous characters. Only enter legible individual
registers via JSON when a row is incomplete. Use a question mark for each
unreadable PC digit, for example `PC: 0x12??5678`. This preserves a partial
record without inferring the PC from a segment, error or task address.
Instruction comparison requires a complete PC.

## Manual or additional capture

With no launch files, use a small JSON record. Replace the sample values
with that job's metadata. A PC can come from `--alert` or from `pc`.

```sh
python3 -B map_fault.py --build /path/to/mapped-build --capture /path/to/capture.json --alert /path/to/alert.txt
```

```json
{
  "job": "0000002a00000001",
  "epoch": 42,
  "image_sha256": "<64 lowercase hex characters>"
}
```

When using `--job-files`, omit these three fields from `--capture`.
The optional `fixture_blake2s` identifies the fixture. The remaining fields
can supplement an alert or replace a missing transcription. Here is an
illustration of the optional fields with invented addresses.

```json
{
  "synthetic": true,
  "error": "0x8000000A",
  "pc": "0x12340006",
  "sr": "0x0010",
  "registers": {"D1": "0xF1234567", "A7": "0x00008000"},
  "bases": {"code": "0x12340000"},
  "instructions": {"start": "0x12340004", "hex": "00 0E A1 00 00 06"},
  "stack_bounds": ["0x00007800", "0x00008100"],
  "stack": {"start": "0x00008000", "hex": "12 34 00 06 00 00 00 00"}
}
```

Synthetic records stay separate from real launch files. Omit `synthetic` for
observations. JSON numbers are decimal or prefixed hexadecimal strings.
Stack bounds use an exclusive upper limit. The stack window must include
saved A7 and stay within the bounds. Its maximum length is 1,024 bytes.
The instruction window must include the complete PC word and is limited
to 256 bytes. Duplicate JSON keys and conflicting observations are errors.

## Interpret the results

- Supply only independently recorded payload starts from this process.
  [LoadSeg](https://developer.amigaos3.net/autodocs/dos.library/LoadSeg.html)
  returns a segment list. The [AmigaDOS layout](https://wiki.amigaos.net/wiki/AmigaDOS_Data_Structures)
  and ApolloOS [command entry](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/dos/runcommand.c#L133-L146)
  place each payload at `BADDR(segment BPTR) + 4` on this 32-bit target.
  The four payloads can be discontiguous.
- The [Module reporter](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/exec/alertstrings.c#L513-L537)
  uses [DecodeLocation](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/debug/decodelocation.c#L257-L266).
  Its [Hunk registration](https://github.com/ApolloTeam-dev/ApolloOS/blob/d08427416c7ce7676b06941d3a8994c9d05d69db/rom/debug/registermodule.c#L328-L358)
  numbers from zero and starts at `BADDR(segment BPTR) - 4`.
  That convention adds eight bytes to the reported offset. Without a verified
  payload start, the mapper shows both interpretations as hypotheses. It
  never adjusts a PC or a SegTracker value automatically.
- Expected listing bytes include known relocations. `??` means a missing
  relocation base. Only bytes in `instructions` are reported as observed.
  A match on eight unchanged bytes on each side of a possibly damaged PC
  word can suggest a location without a base. The search excludes fixups,
  reports at most three matches and never promotes one to a verified map.
- A PC inside an instruction, inline data or an allocation is distinct from
  an instruction start. A mismatch warrants checking the job, load addresses,
  control flow and captured bytes before fault attribution.
- The stack scan checks even slots at or above A7 for values immediately
  following listed JSR or BSR instructions. These are candidate return
  addresses. Stale values and coincidences are possible, and indirect targets
  can remain unknown. No frame chain or CPU attribution follows from a hit.
