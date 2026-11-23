; Explicit cache sessions and one-owner image transfer.
; @opforge-owner: opforge.tests.assembler.incremental_probe
	.module opforge.tests.assembler.incremental_probe
	.cpu 68020
	.use opforge.assembler.modules.incremental as incremental
	.use opforge.platform.memory as memory
	.use opforge.platform.files as files
	.use opforge.platform.library_vectors as vectors
	.use opforge.tests.support.result_io as resultIo
	.priv
EXEC_BASE = 4
STALE_METADATA_BYTES = 26  ; existing "unrequested stale metadata" fixture
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l EXEC_BASE.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w bad
	move.l d0, Settings+incremental.Settings.Dos
	move.l #RootPath, Settings+incremental.Settings.Root
	; A disabled optional directory touches no filesystem.
	lea First, a0
	lea Settings, a1
	jsr incremental.begin
	bne.w bad
	lea Second, a0
	jsr incremental.begin
	bne.w bad
	lea First, a0
	lea Status, a2
	jsr incremental.inspect
	tst.l Status+incremental.Status.Enabled
	bne.w bad
	; Seed a real owned allocation to exercise the image ownership transfer.
	lea First+incremental.Session.Image, a0
	moveq #4, d0
	jsr memory.reserveExact
	bne.w bad
	move.l #4, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	move.l #$11223344, (a1)
	lea First, a0
	lea Destination, a1
	jsr incremental.takeImage
	bne.w bad
	tst.l First+incremental.Session.Image+memory.Block.Pointer
	bne.w bad
	tst.l Destination+memory.Block.Pointer
	beq.w bad
	; Refuse to overwrite another owner, preserving both allocations.
	jsr incremental.takeImage
	beq.w bad
	jsr incremental.releaseAttempt
	movea.l Destination+memory.Block.Pointer, a0
	cmpi.l #$11223344, (a0)
	bne.w bad
	; Opening the optional cache does not globally invalidate unrelated records.
	; A stale marker is checked only when its module is requested.
	lea First, a0
	jsr incremental.finish
	lea Second, a0
	jsr incremental.finish
	move.l #CacheDirectory, Settings+incremental.Settings.Directory
	move.w #1, Settings+incremental.Settings.Quiet
	lea First, a0
	lea Settings, a1
	jsr incremental.begin
	bne.w bad
	lea Status, a2
	jsr incremental.inspect
	cmpi.l #1, Status+incremental.Status.Enabled
	bne.w bad
	lea StaleMetadata, a0
	lea Info, a1
	movea.l DosBase, a2
	jsr files.stamp
	bne.w bad
	cmpi.l #STALE_METADATA_BYTES, Info+files.FileInfo.Bytes
	bne.w bad
	; Exercise the other possible word-aligned SP residue at the DOS boundary.
	clr.l Info+files.FileInfo.Bytes
	lea -2(sp), sp
	jsr files.stamp
	lea 2(sp), sp  ; keep the returned status CCR while restoring caller SP
	bne.w bad
	cmpi.l #STALE_METADATA_BYTES, Info+files.FileInfo.Bytes
	bne.w bad
	; Existing-directory Examine must accept both word-aligned SP residues too.
	lea CacheDirectory, a0
	jsr files.ensureDirectory
	bne.w bad
	lea -2(sp), sp
	jsr files.ensureDirectory
	lea 2(sp), sp
	bne.w bad
	lea First, a0
	jsr incremental.finish
	; A second session reopens the same optional directory independently.
	lea Second, a0
	lea Settings, a1
	jsr incremental.begin
	bne.w bad
	lea Status, a2
	jsr incremental.inspect
	cmpi.l #1, Status+incremental.Status.Enabled
	bne.w bad
	moveq #0, d0
	bra.w cleanup
bad
	moveq #20, d0
cleanup
	move.l d0, Result+4
	lea First, a0
	jsr incremental.finish
	lea Second, a0
	jsr incremental.finish
	lea Destination, a0
	jsr memory.release
	move.l DosBase, d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l Result+4, d0
	rts
	.bend  ; entry
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "output.bin", 0
	.align 4
Result	.long $49435231, 0  ; ICR1 plus checked status
RootPath	.byte "Work:incremental-owner-root.asm", 0
RootPathEnd
	.fill byte, incremental.PATH_BYTES-(RootPathEnd-RootPath), 0
CacheDirectory	.byte "Work:incremental-owner-cache", 0
CacheDirectoryEnd
	.fill byte, incremental.PATH_BYTES-(CacheDirectoryEnd-CacheDirectory), 0
StaleMetadata	.byte "Work:incremental-owner-cache/stale.ofi", 0
	.endsection
	.section bss, kind=bss
	.align 4
First	.res byte, incremental.SESSION_BYTES
Second	.res byte, incremental.SESSION_BYTES
Settings	.res byte, incremental.SETTINGS_BYTES
Status	.res byte, incremental.STATUS_BYTES
Destination	.res byte, memory.Block.Used+4
Info	.res byte, files.INFO_BYTES
DosBase	.res long, 1
	.endsection
	.output "incremental-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
