# Hardware characterization diagnostics

These are diagnostic fixtures, not qualification passes. They capture observed
registers, pointer deltas, and memory in `output.bin` after executing the
instructions under investigation. A zero return code and exact `OBS <name>`
log line indicate only that the data capture succeeded; they do not establish
the expected CPU semantics. A nonzero return, timeout, incomplete capture, or
digest mismatch is a failed capture. Do not retry an uncertain execution blindly.

Assemble each file using the exact candidate assembler, retain its source and
Hunk hashes, and run in a fresh isolated fixture working directory where
writing `output.bin` is authorized. Confirm the live core before execution.
The original qualification probes remain separate and unchanged.

Each output consists of big-endian unsigned 32-bit words. The order follows
the labels in the respective source.

* `texture_diagnostic`: 10 rows of 5 words (200 bytes), D1, D3, D11,
  D19, D27. Source texture bytes are $40 + offset (lower base) and
  $80 + offset (upper base). The read-only TEX matrix varies integer/fractional
  coordinates, stride and destination banks, and upper address base. All
  candidate stride registers D2/D10/D18/D26 contain small safe values; the
  coordinate decoys distinguish address and data register selection.
  REX is deliberately not executed until these reads are characterized.
* `mac_diagnostic`: 12 rows of 4 words (192 bytes), first and second
  reads of ACC0, first and second reads of ACC1. Each row initializes both
  accumulators independently. The product patterns and equivalent shifts
  distinguish a readback slice issue, read-clear behavior, operation aliases,
  dual destinations and operand banking. No accumulator slice is assumed.
* `vmove_diagnostic`: 7 rows of 9 words (252 bytes), CCR, source pointer
  delta, destination pointer delta, leading canary, four payload longs,
  trailing canary. The cases cover zero count, saturation, upper count register,
  byte/word transparency, independent store mask, and scaled indexed source.
  Record observed bytes, including values inconsistent with expectations.

These fixtures must not replace the independently checked qualification probes
or be used to weaken their expected values. Diagnose discrepancies against
the confirmed decoder and current hardware, then update implementation or
test assumptions only with evidence.
