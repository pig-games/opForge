; Candidate plans for ordered owners with non-contiguous operand shapes.
; @opforge-owner: opforge.tests.assembler.candidate_ranges
.module opforge.tests.assembler.candidate_ranges
.cpu 68020
.use amigaos.exec as exec
.use amigaos.dos.interface as dos
.use opforge.packages.candidate_ranges as ranges
.use opforge.packages.format as pkg
.use opforge.tests.assembler.operand_policy as policy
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
; Populate the wire fields the component reads. Deliberately different priorities
; let the assertions detect any within-key reordering.
; Opaque detail IDs witness that ranges preserve candidate identity and order.
row	.macro mnemonic, suffix, rank, identity
	move.w #.mnemonic, pkg.Row.Name(a1)
	move.b #.suffix, pkg.Row.Qualifier(a1)
	move.b #.rank, pkg.Row.Owner(a1)
	move.w #.identity, pkg.Row.Detail(a1)
	adda.w #pkg.ROW_BYTES, a1
.endmacro
cases	.block
	lea Package, a0
	move.l #pkg.MAGIC, pkg.Header.Magic(a0)
	move.l #pkg.HEADER_BYTES+ROWS*pkg.ROW_BYTES, pkg.Header.Bytes(a0)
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
	jsr ranges.prepare
	moveq #10, d6
	moveq #0, d7
	bsr.w first
	lea Table+pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	cmpi.w #900, pkg.Row.Detail(a5)
	bne.w bad
	cmpi.w #3, pkg.Row.Detail+pkg.ROW_BYTES(a5)
	bne.w bad
	; An intervening preparation search must leave layout's cursor alone.
	bsr.w binding
	bne.w bad
	jsr ranges.next
	lea Table+4*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	cmpi.w #88, pkg.Row.Detail(a5)
	bne.w bad
	cmpi.w #4, pkg.Row.Detail+pkg.ROW_BYTES(a5)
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
	; Only the second row in owner 1 matches shape 4. Owner 7 has none.
	move.b #4, Table+2*pkg.ROW_BYTES+pkg.Row.Shape
	lea Package, a0
	jsr ranges.prepare
	move.l #$000a0004, d5
	bsr.w query
	lea Table+2*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	jsr ranges.next
	tst.l d3
	bne.w bad
	; A cached start cannot hide the earlier row for a different shape.
	bsr.w first
	lea Table+pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	; Skip all of owner 1. Its absence cannot hide a later diagnostic
	; whose own shape differs from the requested one.
	move.b #pkg.RECIPE_DIAGNOSTIC, Table+5*pkg.ROW_BYTES+pkg.Row.Recipe
	; Name matching cannot skip an incompatible shape or a diagnostic.
	bsr.w binding
	bne.w bad
	lea Package, a0
	jsr ranges.prepare
	move.l #$000a0009, d5
	bsr.w query
	lea Table+5*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	bsr.w query
	cmpa.l a2, a5
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	jsr ranges.next
	tst.l d3
	bne.w bad
	clr.b Table+5*pkg.ROW_BYTES+pkg.Row.Recipe
	clr.b Table+2*pkg.ROW_BYTES+pkg.Row.Shape
	lea Package, a0
	jsr ranges.prepare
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
	bsr.w fallback
	bne.w bad
	lea Package, a0
	jsr ranges.prepare
	bsr.w first
	bsr.w linear
	bne.w bad
	cmpi.w #900, Table+pkg.ROW_BYTES+pkg.Row.Detail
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
	bsr.w binding
	bne.w bad
	bsr.w everyOwner
	bne.w bad
	lea Package, a0
	; One unique register, a low-byte collision and a duplicate full name.
	move.l #pkg.HEADER_BYTES+ROWS*pkg.ROW_BYTES, pkg.Header.RegisterRows(a0)
	move.l #pkg.HEADER_BYTES+ROWS*pkg.ROW_BYTES+4*pkg.REGISTER_BYTES, pkg.Header.Bytes(a0)
	move.l #4, pkg.Header.RegisterCount(a0)
	move.w #$abff, Registers
	move.w #$0001, Registers+pkg.REGISTER_BYTES
	move.w #$12ff, Registers+2*pkg.REGISTER_BYTES
	move.w #$abff, Registers+3*pkg.REGISTER_BYTES
	jsr ranges.prepare
	move.w #$0001, d1
	movea.l a0, a6
	jsr ranges.registerSpan
	cmpi.l #1, d0
	bne.w bad
	lea Registers+pkg.REGISTER_BYTES, a2
	cmpa.l a2, a6
	bne.w bad
	move.w #$0002, d1
	movea.l a0, a6
	jsr ranges.registerSpan
	tst.l d0
	bne.w bad
	move.w #$abff, d1
	movea.l a0, a6
	jsr ranges.registerSpan
	cmpi.l #4, d0
	bne.w bad
	lea Registers, a2
	cmpa.l a2, a6
	bne.w bad
	; The same address with a shorter register table must forget old slots.
	move.l #1, pkg.Header.RegisterCount(a0)
	jsr ranges.prepare
	move.w #$0001, d1
	movea.l a0, a6
	jsr ranges.registerSpan
	tst.l d0
	bne.w bad
	jmp policy.run
bad
	moveq #1, d0
	rts
.bend  ; cases
; Query both owner slices, independent of shape and of the layout lease.
binding	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea Package, a0
	lea Owners, a1
	jsr ranges.indexOwners
	move.l #$000a00ff, d0
	moveq #0, d1
	jsr ranges.keySpan
	cmpi.l #2, d5
	bne.w bad
	lea Table+pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	cmpi.w #1, d0
	bne.w bad
	move.w d0, d1
	move.l #$000a00ff, d0
	jsr ranges.keySpan
	tst.w d0
	bne.w bad
	cmpi.l #2, d5
	bne.w bad
	lea Table+4*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	; A missing qualifier and both ends of the 24-bit key space.
	moveq #0, d1
	move.l #$000a0100, d0
	jsr ranges.keySpan
	tst.l d5
	bne.w bad
	moveq #0, d0
	jsr ranges.keySpan
	cmpi.l #1, d5
	bne.w bad
	lea Table, a2
	cmpa.l a2, a5
	bne.w bad
	moveq #-1, d0
	jsr ranges.keySpan
	tst.w d0
	bne.w bad
	cmpi.l #1, d5
	bne.w bad
	lea Table+6*pkg.ROW_BYTES, a2
	cmpa.l a2, a5
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
.bend  ; binding

; Reuse the same storage with descending keys and with no ordering proof.
fallback	.block
	lea Package, a0
	lea Owners, a1
	jsr ranges.indexOwners
	bsr.w whole
	bne.w done
	suba.l a1, a1
whole
	lea Table, a5
	moveq #ROWS, d5
	moveq #0, d1
	moveq #-1, d0
	jsr ranges.keySpan
	tst.w d0
	bne.w bad
	cmpi.l #ROWS, d5
	bne.w bad
	lea Table, a2
	cmpa.l a2, a5
done
	rts
bad
	moveq #1, d0
	rts
.bend  ; fallback

; All byte-sized owner IDs including 255. Only the last owner has the key.
everyOwner	.block
	lea Wide, a0
	move.l #pkg.MAGIC, pkg.Header.Magic(a0)
	move.l #pkg.HEADER_BYTES+256*pkg.ROW_BYTES, pkg.Header.Bytes(a0)
	move.l #pkg.HEADER_BYTES, pkg.Header.Rows(a0)
	move.l #256, pkg.Header.RowCount(a0)
	lea WideRows, a2
	moveq #0, d2
fill
	move.b d2, pkg.Row.Owner(a2)
	adda.w #pkg.ROW_BYTES, a2
	addq.w #1, d2
	cmpi.w #256, d2
	blo.w fill
	lea WideRows+255*pkg.ROW_BYTES, a2
	move.w #1, pkg.Row.Name(a2)
	move.w #$5a5a, Fence
	lea Owners, a1
	jsr ranges.indexOwners
	move.l #$00010000, d0
	moveq #0, d1
	jsr ranges.keySpan
	tst.w d0
	bne.w bad
	cmpi.l #1, d5
	bne.w bad
	cmpa.l a2, a5
	bne.w bad
	cmpi.w #$5a5a, Fence
	rts
bad
	moveq #1, d0
	rts
.bend  ; everyOwner
; Default shape zero. Use the same packed key as encoding.encode.
first	.block
	move.w d6, d5
	swap d5
	move.w d7, d5
	lsl.w #8, d5
	bra.w query
.bend  ; first
query	.block
	lea Package, a0
	lea Table, a5
	moveq #ROWS, d3
	jsr ranges.first
	rts
.bend  ; query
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
Registers	.res byte, 4*pkg.REGISTER_BYTES
Empty	.res byte, pkg.HEADER_BYTES
Wide	.res byte, pkg.HEADER_BYTES
WideRows	.res byte, 256*pkg.ROW_BYTES
Owners	.res byte, ranges.OWNER_BYTES
Fence	.res word, 1
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
.endsection
.output "candidate-ranges.hunk", format=hunk, sections=entry, code, data, bss
.endmodule
