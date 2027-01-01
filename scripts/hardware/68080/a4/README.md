# A4 postincrement loads into D1

These controls isolate three instructions used in the bounded bytecode
readers at revision `001fff911b12af15244cbd649b087d9b4e7aad8c`. The
[Core 13062 results](../core13062.md#a4-postincrement-loads) cover all
16 starting offsets modulo 16. The controls run on private data, with no
self-build, exception handler or access to another process's buffers.

## Independent word check

[decoder.py](decoder.py) reads the INT sheet from the public Apollo
[decoder_cpu.ods](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/b4b1a26af43cd9579454e152975d126acd87c3f1/sources/official/cpu-decoder/decoder_cpu.ods).
The workbook SHA-256 is `3fc5226984993c1107ebc335832164808df874de1051ea913f7858c6798d5b7b`.
The check uses the sheet's ten high bits and six low bits for each form.
Postincrement mode `011` with A4 `100` supplies the low six bits of W1.
W2 starts with zero and Reg-B `001` for D1. Direction, reserved and both
bank fields are zero.

| Instruction | INT | W1 prefix | W2 suffix | Raw words | File offset in dir080 |
| --- | ---: | --- | --- | --- | --- |
| `MOVZ.B (A4)+,D1` | 72 | `0000111000` | `010110` | `0E1C 1016` | `$B872` |
| `MOVEX.W (A4)+,D1` | 64 | `0000111001` | `010000` | `0E5C 1010` | `$B890` |
| `MOVEX.L (A4)+,D1` | 65 | `0000111010` | `010000` | `0E9C 1010` | `$B8AE` |

The optional candidate check pins the exact dir080 file by SHA-256
`8bd00b595d6960c900ae31f4c412997cc5477d219416df6ccb54beffa755fb8b`.
Each word pair occurs once. The entire 80-byte reader body at file
offset `$B86E` has SHA-256 `ae166daa5f3becaddb143e29336b88165fb93132662f814d225bcb07c4a67f4a`.
The reader fixture checks that body at CODE offset 730. Its three load
sites are at 734, 764 and 794. Standalone loads are at CODE offset 290.
All CODE offsets here and in the TSV are decimal, measured from the first
byte after the fixture's 32-byte Hunk header.

## Reproduce offline

Use Python 3.9 or later and the standard library. Run from the repository
root with `OPFORGE` set to the host executable, `DECODER` to the workbook
and `DIR080` to the original Hunk. Omit `--candidate "$DIR080"` if the
private binary is unavailable. The scripts do not contact the A6000.

```sh
a4=scripts/hardware/68080/a4
python3 -B -m unittest discover -s "$a4"
python3 -B "$a4/prepare.py" --opforge "$OPFORGE" --decoder "$DECODER" \
  --candidate "$DIR080" a4-kit
python3 -B "$a4/verify.py" --kit a4-kit --decoder "$DECODER" --candidate "$DIR080"
```

The output directory must be new. For each of seven programs the builder
assembles raw `.word` and mnemonic sources with the default setting and
with `.apollo on` and `.apollo off`. All six Hunks must agree.
[hunk.py](hunk.py) checks the loop targets, calls, instructions, relocations,
input table, scratch bounds and output framing. The generated `cases.tsv`
and `manifest.json` preserve predictions and input digests before execution.
Their `NOT RUN` state belongs to this input plan.

Check one already downloaded `output.bin` by specifying its probe.

```sh
python3 -B "$a4/verify.py" --kit a4-kit --compare a4wodd /path/to/output.bin
```

Exit 0 means the supplied capture matched the model. Exit 1 reports
differing fields. Exit 2 indicates a malformed input, guard failure or
invalid kit. Verify job identity, terminal return code, fixture digest,
`OBS <probe>` log and download digest separately before attributing a
capture to a machine. Each Hunk runs alone, with fresh transfer checks
when the target or server epoch changes. Review any failure before continuing.

## What each case measures

The six direct programs walk every A4 residue, eight payloads and two
initial CCR values (`$0B` and `$17`). D1 starts at `$A55A6BC3`. The harness
copies individual bytes around the cursor, executes one raw load and
immediately samples CCR. Only the tested load performs a wide read at a
potentially odd address. The saved start address drives the readback.

The seventh program calls the three readers with exactly enough input,
four payloads and the same residues and seeds. A5 points just beyond
the input. The word reader clears D1 first. The reader return status sets
D0 to zero and Z to one. The byte reader preserves X through `MOVEQ`,
while the word and long readers clear X through `SUB.L D0,D0`. Those
flags describe the return path. Direct captures measure the load flags.

Records follow instruction, residue, payload and seed order. The
big-endian file starts with `$A5A5A5A5` and ends with `$5A5A5A5A`.

| Byte range in each 40-byte record | Meaning |
| --- | --- |
| 0–7 | D1 and CCR masked to XNZVC, one long each |
| 8–19 | Start modulo 16, A4 minus start and A5 minus start, one long each |
| 20–31 | D0, D2 and the CCR seed in D6, one long each |
| 32–39 | `$E76D`, four input bytes and `$39B4` read back from the original address |

A match says nothing about a partial input, a page fault or the caller's
control flow. The tests do not retry an interrupted self-build.
