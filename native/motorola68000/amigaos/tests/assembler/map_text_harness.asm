; Completed views, expiring leases, formatter ABI, bounds and lifecycle proof.
; @opforge-owner: opforge.tests.assembler.map_text
.module main
.cpu 68020
.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
.use opforge.assembler.output.map_text as map
.use opforge.assembler.output.numbers as numbers
.use opforge.assembler.output.io as io
.use opforge.platform.memory as memory
.include "memory_telemetry.i"
.section entry, kind=code
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	.MEMORY_PHASE #0
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	move.l d0, DosBase
	beq.w cleanup
	jsr cases
	bne.w cleanup
	lea Output, a0
	move.l #OutputPath, io.Frame.Path(a0)
	move.l Results+memory.Block.Pointer, io.Frame.Data(a0)
	move.l Results+memory.Block.Used, io.Frame.Bytes(a0)
	movea.l DosBase, a6
	jsr io.write
	bne.w cleanup
	clr.l ReturnCode
cleanup
	lea Frame, a0
	jsr map.release
	lea Results, a0
	jsr memory.release
	.MEMORY_PHASE #3
	.MEMORY_SAVE DosBase
	move.l DosBase, d0
	beq.w done
	movea.l d0, a1
	.exec.closeLibrary
done
	move.l ReturnCode, d0
	movem.l (sp)+, d2-d7/a2-a6
	rts
	.bend
.endsection
.section code, kind=code
; The generator may return only D0/D1/A0. Check every other register and SP.
NEXT	.macro
	movem.l d2-d7/a1-a6, Before
	move.l sp, SavedSp
	jsr map.next
	move.l d0, Status
	move.l d1, Bytes
	move.l a0, Data
	movem.l d2-d7/a1-a6, After
	move.l sp, d0
	cmp.l SavedSp, d0
	bne.w bad
	lea Before, a0
	lea After, a1
	moveq #11, d0
compare
	move.l (a0)+, d1
	cmp.l (a1)+, d1
	bne.w bad
	dbra d0, compare
	movem.l Before, d2-d7/a1-a6
	movea.l Data, a0
	move.l Bytes, d1
	move.l Status, d0
	tst.l d0
.endmacro
beginChecked	.block
	movem.l d1-d7/a0-a6, Before
	move.l sp, SavedSp
	jsr map.begin
	move.w ccr, Flags
	move.l d0, Status
	movem.l d1-d7/a0-a6, After
	move.l sp, d0
	cmp.l SavedSp, d0
	bne.w bad
	lea Before, a0
	lea After, a1
	moveq #13, d0
compare
	move.l (a0)+, d1
	cmp.l (a1)+, d1
	bne.w bad
	dbra d0, compare
	move.w Flags, d0
	andi.w #4, d0
	tst.l Status
	beq.w zero
	tst.w d0
	bne.w bad
	bra.w restore
zero
	tst.w d0
	beq.w bad
restore
	movem.l Before, d1-d7/a0-a6
	move.l Status, d0
	tst.l d0
	rts
bad
	movea.l SavedSp, sp
	movem.l Before, d1-d7/a0-a6
	moveq #3, d0
	rts
	.bend

cases	.block
	move.l #readView, Frame+map.Frame.Read
	move.l #TestContext, Frame+map.Frame.Context
	move.l #Buffer, Frame+map.Frame.Buffer
	move.l #map.MIN_CAPACITY, Frame+map.Frame.Capacity
	move.l #REGION_COUNT, Frame+map.Frame.RegionCount
	move.l #SECTION_COUNT, Frame+map.Frame.SectionCount
	move.l #SYMBOL_COUNT, Frame+map.Frame.SymbolCount
	moveq #0, d7
mode
	lea Modes, a0
	move.l d7, d0
	lsl.l #2, d0
	move.l 0(a0, d0.l), Frame+map.Frame.Mode
	move.l TestContext+4, d6
	tst.l Frame+map.Frame.Mode
	bne.w configured
	move.l #$ffffffff, Frame+map.Frame.SymbolCount
configured
	lea Frame, a0
	bsr.w beginChecked
	bne.w bad
chunk
	lea Frame, a0
	.NEXT
	cmpi.l #map.END, d0
	beq.w complete
	tst.l d0
	bne.w bad
	tst.l d1
	beq.w bad
	movea.l a0, a2
	move.l d1, d4
	lea Results, a0
	move.l memory.Block.Used(a0), d0
	add.l d4, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	add.l d4, memory.Block.Used(a0)
copy
	move.b (a2)+, (a1)+
	subq.l #1, d4
	bne.w copy
	bra.w chunk
complete
	tst.l Frame+map.Frame.Mode
	bne.w nextMode
	cmp.l TestContext+4, d6
	bne.w bad
nextMode
	addq.l #1, d7
	cmpi.l #3, d7
	blo.w mode
	; Empty all-mode still emits Symbols; no callback executes.
	clr.l Frame+map.Frame.RegionCount
	clr.l Frame+map.Frame.SectionCount
	clr.l Frame+map.Frame.SymbolCount
	move.l #map.ALL, Frame+map.Frame.Mode
	lea Frame, a0
	bsr.w beginChecked
	bne.w bad
emptyChunk
	lea Frame, a0
	.NEXT
	cmpi.l #map.END, d0
	beq.w failures
	tst.l d0
	bne.w bad
	movea.l a0, a2
	move.l d1, d4
	lea Results, a0
	move.l memory.Block.Used(a0), d0
	add.l d4, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	add.l d4, memory.Block.Used(a0)
emptyCopy
	move.b (a2)+, (a1)+
	subq.l #1, d4
	bne.w emptyCopy
	bra.w emptyChunk
failures
	move.l #memory.LIMIT/4+1, Frame+map.Frame.RegionCount
	lea Frame, a0
	bsr.w beginChecked
	cmpi.l #map.STORAGE, d0
	bne.w bad
	move.l #1, Frame+map.Frame.RegionCount
	move.l #1, TestContext
	bsr.w beginChecked
	cmpi.l #1, d0
	bne.w bad
	jsr map.next
	cmpi.l #map.INVALID, d0
	bne.w bad
	clr.l TestContext
	lea Frame, a0
	move.l #map.MIN_CAPACITY-1, map.Frame.Capacity(a0)
	bsr.w beginChecked
	cmpi.l #1, d0
	bne.w bad
	move.l #map.MIN_CAPACITY, Frame+map.Frame.Capacity
	lea Frame, a0
	bsr.w beginChecked
	bne.w bad
	jsr map.release
	jsr map.release
	; Full unsigned64 decimal and both atomic numeric capacity failures.
	lea NumberBuffer, a0
	moveq #-1, d0
	moveq #-1, d1
	moveq #20, d2
	jsr numbers.decimal
	bne.w bad
	cmpi.l #20, d1
	bne.w bad
	lea DecimalMax, a1
	moveq #19, d3
maxDigit
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w bad
	dbra d3, maxDigit
	lea Guard, a0
	moveq #-1, d0
	moveq #-1, d1
	moveq #1, d2
	jsr numbers.decimal
	cmpi.l #1, d0
	bne.w bad
	cmpi.b #$a5, (a0)
	bne.w bad
	moveq #0, d0
	moveq #3, d1
	jsr numbers.address
	cmpi.l #1, d0
	bne.w bad
	cmpi.b #$a5, (a0)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend

; A borrowed window is invalidated on every read; fixed row facts must be
; copied before obtaining spelling, exactly like interface_store.symbolName.
readView	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	tst.l (a6)
	bne.w bad
	cmpi.l #map.SYMBOL, d0
	bne.w group
	addq.l #1, 4(a6)
group
	movea.l a1, a4
	movea.l a2, a5
	lsl.l #2, d0
	lea Tables, a0
	movea.l 0(a0, d0.l), a0
	mulu.l #map.ROW_BYTES+4, d1
	adda.l d1, a0
	movea.l (a0)+, a3
	lea Lease, a1
	moveq #map.ROW_BYTES/4-1, d3
leaseRow
	move.l (a0)+, (a1)+
	dbra d3, leaseRow
	lea Lease, a0
	movea.l a4, a1
	moveq #map.ROW_BYTES/4-1, d3
fixedRow
	move.l (a0)+, (a1)+
	dbra d3, fixedRow
	lea Lease, a0
	moveq #map.ROW_BYTES/4-1, d3
invalidate
	move.l #$deadbeef, (a0)+
	dbra d3, invalidate
	move.l map.Row.NameBytes(a4), d3
	beq.w bad
	cmp.l d2, d3
	bhi.w bad
	lea Lease, a0
	move.l d3, d4
leaseName
	move.b (a3)+, (a0)+
	subq.l #1, d4
	bne.w leaseName
	lea Lease, a0
copyName
	move.b (a0)+, (a5)+
	subq.l #1, d3
	bne.w copyName
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend
.endsection
.section data, kind=data
DosName
	.dos.libraryName
OutputPath	.byte "Work:map-text.bin", 0
DecimalMax	.byte "18446744073709551615"
Guard	.byte $a5, $a5, $a5, $a5
.align 4
Modes	.long map.ALL, map.PUBLIC, map.NONE
.include "map_text_views.i"
.endsection
.section bss, kind=bss
.align 4
Frame	.res byte, map.FRAME_BYTES
Buffer	.res byte, map.MIN_CAPACITY
Lease	.res byte, 256
NumberBuffer	.res byte, 20
TestContext	.res long, 2
Results	.res byte, memory.Block.Used+4
Output	.res byte, io.FRAME_BYTES
Before	.res long, 14
After	.res long, 14
SavedSp	.res long, 1
Flags	.res word, 1
.align 4
Status	.res long, 1
Bytes	.res long, 1
Data	.res long, 1
DosBase	.res long, 1
ReturnCode	.res long, 1
.endsection
.output "map-text.hunk", format=hunk, sections=entry, code, data, bss
.endmodule
