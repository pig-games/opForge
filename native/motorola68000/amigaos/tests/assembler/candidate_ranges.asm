; Candidate range component lookup and immutable row ordering.
; @opforge-owner: opforge.tests.assembler.candidate_ranges
.module opforge.tests.assembler.candidate_ranges
.cpu 68020
.use amigaos.exec as exec
.use amigaos.dos.interface as dos
.use opforge.packages.candidate_ranges as ranges
.use opforge.packages.format as pkg
.priv
.pub
.section entry, kind=code
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	jsr cases
	move.l d0, d7
	suba.l a0, a0
	jsr ranges.prepare
	tst.l d7
	bne.w done
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	move.l d0, DosBase
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #dos.MODE_NEW_FILE, d2
	jsr dos.OPEN(a6)
	move.l d0, OutputHandle
	beq.w closeLibrary
	move.l d0, d1
	move.l #Result, d2
	moveq #1, d3
	jsr dos.WRITE(a6)
	cmpi.l #1, d0
	bne.w closeFile
	clr.l ReturnCode
closeFile
	move.l OutputHandle, d1
	jsr dos.CLOSE(a6)
	tst.l d0
	bne.w closeLibrary
	move.l #20, ReturnCode
closeLibrary
	movea.l DosBase, a1
	.exec.closeLibrary
done
	move.l ReturnCode, d0
	tst.l d0
	movem.l (sp)+, d2-d7/a2-a6
	rts
.bend  ; start
.endsection
.priv
.section code, kind=code
ROWS = 7
REGISTER_OFFSET = pkg.HEADER_BYTES+ROWS*pkg.ROW_BYTES
REGISTER_ROW = 6
; Populate the wire fields the component reads. Deliberately different priorities
; let the assertions detect any within-key reordering.
row	.macro mnemonic, suffix, rank, weight
	move.w #.mnemonic, pkg.Row.Name(a1)
	move.b #.suffix, pkg.Row.Qualifier(a1)
	move.b #.rank, pkg.Row.Owner(a1)
	move.w #.weight, pkg.Row.Priority(a1)
	adda.w #pkg.ROW_BYTES, a1
.endmacro
cases	.block
	lea Package, a0
	move.l #pkg.MAGIC, pkg.Header.Magic(a0)
	move.l #REGISTER_OFFSET+4*REGISTER_ROW, pkg.Header.Bytes(a0)
	move.l #pkg.HEADER_BYTES, pkg.Header.Rows(a0)
	move.l #ROWS, pkg.Header.RowCount(a0)
	lea Table, a1
	.row 0, 0, 1, 7
	.row 10, 0, 1, 900
	.row 10, 0, 1, 3
	.row 10, 2, 1, 20
	.row 10, 0, 7, 88
	.row 10, 0, 7, 4
	.row $ffff, $ff, 7, 1
	move.l #REGISTER_OFFSET, pkg.Header.RegisterRows(a0)
	move.l #4, pkg.Header.RegisterCount(a0)
	move.w #9, Registers
	move.w #10, Registers+REGISTER_ROW
	move.w #265, Registers+2*REGISTER_ROW
	move.w #9, Registers+3*REGISTER_ROW
	jsr ranges.prepare
	; Different names sharing a slot and repeated classes keep the whole span.
	lea Package, a6
	move.w #265, d1
	jsr ranges.registerSpan
	lea Registers, a2
	cmpa.l a2, a6
	bne.w bad
	cmpi.l #4, d0
	bne.w bad
	lea Package, a6
	moveq #10, d1
	jsr ranges.registerSpan
	lea Registers+REGISTER_ROW, a2
	cmpa.l a2, a6
	bne.w bad
	cmpi.l #1, d0
	bne.w bad
	; Replace a name at the same package address and check the old bucket.
	move.w #17, Registers+REGISTER_ROW
	lea Package, a0
	jsr ranges.prepare
	lea Package, a6
	jsr ranges.registerSpan
	tst.l d0
	bne.w bad
	; A disabled lease must expose all rows including collisions.
	suba.l a0, a0
	jsr ranges.prepare
	lea Package, a6
	jsr ranges.registerSpan
	cmpi.l #4, d0
	bne.w bad
	lea Registers, a2
	cmpa.l a2, a6
	bne.w bad
	; Invalid bounds must never publish an index. Oversized counts
	; use the full table without truncation to the byte-sized span.
	lea Package, a0
	move.l #5, pkg.Header.RegisterCount(a0)
	jsr ranges.prepare
	lea Package, a6
	jsr ranges.registerSpan
	cmpi.l #5, d0
	bne.w bad
	move.l #256, pkg.Header.RegisterCount(a0)
	jsr ranges.prepare
	lea Package, a6
	jsr ranges.registerSpan
	cmpi.l #256, d0
	bne.w bad
	move.l #4, pkg.Header.RegisterCount(a0)
	lea Package, a0
	jsr ranges.prepare
	moveq #10, d6
	moveq #0, d7
	bsr.w first
	lea Table+pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	cmpi.w #900, pkg.Row.Priority(a5)
	bne.w bad
	cmpi.w #3, pkg.Row.Priority+pkg.ROW_BYTES(a5)
	bne.w bad
	jsr ranges.next
	lea Table+4*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	cmpi.w #88, pkg.Row.Priority(a5)
	bne.w bad
	cmpi.w #4, pkg.Row.Priority+pkg.ROW_BYTES(a5)
	bne.w bad
	jsr ranges.next
	tst.l d3
	bne.w bad
	; Replay both spans through the same key with distinct owner cursors.
	bsr.w first
	lea Table+pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	jsr ranges.next
	lea Table+4*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	jsr ranges.next
	tst.l d3
	bne.w bad
	; Missing qualifier and a gap between numeric name IDs.
	moveq #1, d7
	bsr.w first
	tst.l d3
	bne.w bad
	moveq #1, d6
	moveq #0, d7
	bsr.w first
	tst.l d3
	bne.w bad
	; Repeat the miss and then reuse the same package storage with a new key.
	bsr.w first
	tst.l d3
	bne.w bad
	move.w #1, Table+pkg.ROW_BYTES+pkg.Row.Name
	lea Package, a0
	jsr ranges.prepare
	bsr.w first
	cmpi.l #1, d3
	bne.w bad
	lea Table+pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	move.w #10, Table+pkg.ROW_BYTES+pkg.Row.Name
	lea Package, a0
	jsr ranges.prepare
	bsr.w first
	tst.l d3
	bne.w bad
	; Both ends of the packed 24-bit key space.
	moveq #0, d6
	bsr.w first
	lea Table, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	move.l #$ffff, d6
	move.l #$ff, d7
	bsr.w first
	lea Table+6*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	jsr ranges.next
	tst.l d3
	bne.w bad
	; A different package cannot inherit the previous package's prepared ranges.
	lea Empty, a0
	move.l #pkg.MAGIC, pkg.Header.Magic(a0)
	move.l #pkg.HEADER_BYTES, pkg.Header.Bytes(a0)
	move.l #pkg.HEADER_BYTES, pkg.Header.Rows(a0)
	jsr ranges.prepare
	lea Empty, a0
	lea Empty+pkg.HEADER_BYTES, a5
	moveq #0, d3
	jsr ranges.first
	tst.l d3
	bne.w bad
	jsr ranges.next
	tst.l d3
	bne.w bad
	bsr.w first
	bsr.w linear
	bne.w bad
	; Clearing the lease restores the complete linear table exactly once.
	lea Package, a0
	jsr ranges.prepare
	suba.l a0, a0
	jsr ranges.prepare
	bsr.w first
	bsr.w linear
	bne.w bad
	; Descending keys reject preparation without changing row order or priority.
	move.w #11, Table+pkg.ROW_BYTES+pkg.Row.Name
	lea Package, a0
	jsr ranges.prepare
	bsr.w first
	bsr.w linear
	bne.w bad
	cmpi.w #900, Table+pkg.ROW_BYTES+pkg.Row.Priority
	bne.w bad
	; Repreparing repaired immutable input restores indexed lookup.
	move.w #10, Table+pkg.ROW_BYTES+pkg.Row.Name
	lea Package, a0
	jsr ranges.prepare
	moveq #10, d6
	moveq #0, d7
	bsr.w first
	cmpi.l #2, d3
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
.bend  ; cases
; Supply the full validated table as the caller does before first.
first	.block
	lea Package, a0
	lea Table, a5
	moveq #ROWS, d3
	jsr ranges.first
	rts
.bend  ; first
; Linear fallback returns the entire original table once, then exhausts.
linear	.block
	lea Table, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #ROWS, d3
	bne.w bad
	jsr ranges.next
	tst.l d3
	rts
bad
	moveq #1, d0
	tst.l d0
	rts
.bend  ; linear
.endsection
.section data, kind=data
DosName
	.dos.libraryName
OutputName	.byte "Work:candidate-ranges.bin", 0
Result	.byte $5a
.endsection
.section bss, kind=bss
.align 4
Package	.res byte, pkg.HEADER_BYTES
Table	.res byte, ROWS*pkg.ROW_BYTES
Registers	.res byte, 4*REGISTER_ROW
Empty	.res byte, pkg.HEADER_BYTES
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
.endsection
.output "candidate-ranges.hunk", format=hunk, sections=entry, code, data, bss
.endmodule
