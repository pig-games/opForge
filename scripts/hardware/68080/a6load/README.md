# A6Load 1.0

A standalone AmigaOS 3+ load and integrity test for a 68020 or later.
It runs in one process and uses ordinary AmigaDOS files. No opForge
installation, AmigaCtl, network, direct media access or interrupt hooks
are needed. It can help separate a memory workload from a file workload
when investigating spontaneous reboots and freezes.

## Build and run

Build [LoadTest.c](LoadTest.c) from this directory with the Amiga GCC
cross-compiler. GCC 6.5 produced the tested executable with SHA-256
`8e21b92a03229540f62de85d69bb71e00bf0ba182ca123d39fd7c4e80b417d73`.

```sh
m68k-amigaos-gcc -std=gnu99 -noixemul -m68020 -O2 -fbbb=- -s -Wall -Wextra -Werror LoadTest.c -o LoadTest
```

Save work first. Use a fresh drawer on a known-good, backed-up scratch
volume with at least 256 MiB free. A freeze or reboot can lose recent
writes or damage the filesystem. Stop on any filesystem warning. Copy the
executable to the drawer, open a Shell and change to that drawer. Record
the boot time, board, core, EXP, OS, storage, filesystem, network state
and test start time. Run one command at a time. For a short smoke test use

```text
Stack 65536
LoadTest Quick
Echo $RC
```

The test creates output drawers relative to the **current directory**
except where a RAM: path is given. It refuses to reuse an output drawer.
Keep old runs and use a fresh location for repeats. Timed runs default
to 65 minutes, accept 1 through 90 and finish the current pass before
exiting. Ctrl-C requests a stop at the next check. It cannot interrupt
a blocked system call.

| Command | Workload | Report |
| --- | --- | --- |
| `LoadTest Quick` | One reduced mixed pass, 2 MiB of RAM and 17 files | `A6Quick/Report.csv` |
| `LoadTest QuickCheck` | Verify an existing Quick set | `A6Check/Report.csv` |
| `LoadTest Memory 65` | Fill and verify 128 MiB of Fast RAM | `RAM:A6Memory/Report.csv` |
| `LoadTest Logged 65` | Same memory workload with local report writes | `A6Logged/Report.csv` |
| `LoadTest Prep` | Generate and verify one input set | `A6Data/Report.csv` |
| `LoadTest Read 65` | Repeatedly verify the Prep set | `RAM:A6Read/Report.csv` |
| `LoadTest Disk 65` | Repeated writes and verified reads | `A6Disk/Report.csv` |
| `LoadTest Mixed 65` | Fill RAM, process files, then check RAM | `A6Mixed/Report.csv` |

For a read-only comparison, complete Prep with RC 0 first. To separate
the timed run from preparation, reboot before Read and return to the
same drawer. Save RAM: reports elsewhere before restarting. Capture
console output externally if a reboot might erase the only report.

Disk and Mixed use one 32 MiB file and 240 files of 4 to 64 KiB, totaling
40,928 KiB. They rewrite their own set at intervals of at least four
minutes and change the expected pattern each time. A 65-minute run writes
at most 17 sets (about 680 MiB) plus the report and filesystem metadata.
Each read pass checks all the data and EOF. Allow at least 32 MiB of
Fast RAM beyond the working set, including a contiguous 128 MiB block
for the full memory tests.

## Interpreting a capture

Require both a final `COMPLETE` row and Shell RC 0. A manual stop,
an error and an incomplete capture are separate outcomes. If the machine
freezes, note the time from an independent clock and photograph the last
lines. Preserve the test drawer and any requester details.

The program appends, flushes and closes the CSV at milestones and about
every ten seconds during progress. A reset can still lose buffered
writes. The last saved sample identifies the last observed progress.
It cannot identify which operation failed. On a mismatch, `detail`
gives the expected and actual bytes, XOR, full words and pattern seed.
The offset is zero based.

- `elapsed_ms` uses ReadEClock from program start. `wall_ms` uses DateStamp.
  Clock adjustments can affect the latter. The nominal VBlank frequency
  comes from Exec. It does not measure interrupts.
- Free memory, the largest Fast block and sampled minima are system-wide
  byte counts. Cumulative KiB and interval KiB/s exclude report bytes.
  Rates include computation, verification and possible cache hits.
- `max_gap_ms` measures time between checks, excluding the report itself.
  Checks occur between 256 KiB blocks and files. Scheduling delays count.
  A backward EClock, changed rate or check gap over 600 seconds stops the run.

Use [summary.py](summary.py) on the host. It returns nonzero for failed,
stopped, malformed or incomplete reports. Check the original Shell RC
separately. Run its offline tests from the same directory.

```sh
python3 summary.py /path/to/Report.csv
python3 -m unittest test_summary
```

## A6000 observation on Core 13062

The 31 December 2026 Disk run with networking and AmigaCtl disabled
froze. The report contains 142 rows from 13:21:49.54 through 13:43:57.34
CET. At 1,327.808 seconds it had verified 598 full sets and reached
`A6Disk/F000.bin` +13,369,344 bytes on the next pass. The sixth set
write had finished 114.468 seconds earlier. The log shows no mismatch,
I/O error or completion. It includes a successful rollover of the low
32 EClock bits. The final row was in the read phase, which also writes
progress to the disk report. The cause remains open.

The original incomplete CSV has SHA-256
`6e46aec1ba9744cd1d0ecf2ebb4693a33d75339d298409ae67f90dfdc448d5da`.
These observations are separate from the [CPU qualification](../core13083.md).
