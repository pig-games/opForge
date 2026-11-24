; Copied lexical identities, bounded names, resident entries and late edits.
; @opforge-owner: opforge.tests.assembler.lexical_store_probe
	.module opforge.tests.assembler.lexical_store_probe
	.cpu 68020
	.use opforge.assembler.symbols.lexical_store as store
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.memory as memory
	.use opforge.platform.paged_store as pager
OPEN_LIBRARY = -552
CLOSE_LIBRARY = -414
; Private entry/name payload exceeds the prepared-source store's old 3 MiB cap.
COUNT = 12000
NAME_LENGTH = 255
ENTRIES_PER_PAGE = pager.PAGE_BYTES/records.ENTRY_BYTES
ENTRY_PAGES = (COUNT+ENTRIES_PER_PAGE-1)/ENTRIES_PER_PAGE
ENTRY_CAPACITY = ENTRY_PAGES*pager.PAGE_BYTES
	.pub
	.section code, kind=code
; D0/CCR=status; others preserved. Always releases storage and DOS ownership.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #88, d7
	lea State, a0
	jsr store.release
	movea.l 4.w, a6
	lea DosName, a1
	moveq #36, d0
	jsr OPEN_LIBRARY(a6)
	tst.l d0
	beq.w done
	move.l d0, DosBase
	lea Name, a1
	move.w #NAME_LENGTH-1, d0
fillName
	move.b #65, (a1)+
	dbra d0, fillName
	; Frontend initialization binds names before disk policy is configured.
	clr.b Name
	lea State, a0
	lea Name, a1
	move.l #NAME_LENGTH, d0
	moveq #0, d1
	jsr store.appendName
	bne.w finish
	lea Entry, a1
	move.l d1, records.Entry.Name(a1)
	move.w #NAME_LENGTH, records.Entry.Length(a1)
	clr.w records.Entry.Target(a1)
	moveq #0, d0
	jsr store.appendEntry
	bne.w finish
	movea.l DosBase, a1
	lea Scratch, a2
	jsr store.configure
	bne.w finish
	; Keep the bounded paging control independent of the guest RAM profile.
	clr.l store.State.Names+pager.State.AdaptiveLimit(a0)
	cmpi.l #store.NAME_LIMIT, store.State.Names+pager.State.Limit(a0)
	bne.w finish
	moveq #1, d6
append
	lea State, a0
	lea Name, a1
	move.b d6, (a1)
	move.l #NAME_LENGTH, d0
	move.l d6, d1
	jsr store.appendName
	bne.w finish
	lea Entry, a1
	move.l d1, records.Entry.Name(a1)
	move.w #NAME_LENGTH, records.Entry.Length(a1)
	move.w d6, records.Entry.Target(a1)
	move.l d6, d0
	jsr store.appendEntry
	bne.w finish
	addq.l #1, d6
	cmpi.l #COUNT, d6
	blo.w append
	; Names retain bounded backing; every dense semantic row remains resident.
	; Prior RAM row0 keeps its identity when only spelling backing attaches.
	cmpi.l #COUNT*NAME_LENGTH, store.State.Names+pager.State.LogicalUsed(a0)
	bne.w finish
	cmpi.l #COUNT*records.ENTRY_BYTES, store.State.Entries+pager.State.LogicalUsed(a0)
	bne.w finish
	cmpi.l #store.NAME_BUDGET, store.State.Names+pager.State.Reserved(a0)
	bhi.w finish
	tst.l store.State.Entries+pager.State.Configured(a0)
	bne.w finish
	cmpi.l #ENTRY_CAPACITY, store.State.Entries+pager.State.Reserved(a0)
	bne.w finish
	cmpi.l #ENTRY_PAGES*pager.ROW_BYTES, store.State.Entries+pager.State.Directory+memory.Block.Used(a0)
	bne.w finish
	movea.l store.State.Entries+pager.State.Directory+memory.Block.Pointer(a0), a1
	moveq #0, d4
	move.l #COUNT, d5
	moveq #ENTRY_PAGES-1, d6
entryRow
	tst.l pager.Row.Storage+memory.Block.Pointer(a1)
	beq.w finish
	cmpi.l #pager.PAGE_BYTES, pager.Row.Storage+memory.Block.Capacity(a1)
	bne.w finish
	tst.l pager.Row.Backed(a1)
	bne.w finish
	cmp.l pager.Row.Base(a1), d4
	bne.w finish
	move.l d5, d0
	cmpi.l #ENTRIES_PER_PAGE, d0
	bls.w lastRow
	move.l #ENTRIES_PER_PAGE, d0
lastRow
	sub.l d0, d5
	mulu.w #records.ENTRY_BYTES, d0
	cmp.l pager.Row.Storage+memory.Block.Used(a1), d0
	bne.w finish
	cmp.l pager.Row.Live(a1), d0
	bne.w finish
	add.l d0, d4
	adda.w #pager.ROW_BYTES, a1
	dbra d6, entryRow
	tst.l d5
	bne.w finish
	moveq #0, d6
read
	lea Entry, a1
	move.l d6, d0
	jsr store.readEntry
	bne.w finish
	cmp.w records.Entry.Target(a1), d6
	bne.w finish
	move.l records.Entry.Name(a1), d0
	moveq #0, d1
	move.w records.Entry.Length(a1), d1
	lea Copy, a1
	jsr store.copyName
	bne.w finish
	cmp.b (a1), d6
	bne.w finish
	cmpi.b #65, NAME_LENGTH-1(a1)
	bne.w finish
	tst.b NAME_LENGTH(a1)
	bne.w finish
	addq.l #1, d6
	cmpi.l #COUNT, d6
	blo.w read
	; A private canonical name can become an exported alias in a later module.
	lea Entry, a1
	move.w #1234, records.Entry.Target(a1)
	move.l #COUNT-1, d0
	jsr store.writeEntry
	bne.w finish
	move.l #COUNT, d0
	jsr store.appendEntry
	bne.w finish
	cmpi.l #ENTRY_CAPACITY, store.State.Entries+pager.State.Reserved(a0)
	bne.w finish
	lea Entry, a1
	move.l #COUNT-1, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #1234, records.Entry.Target(a1)
	bne.w finish
	move.l #COUNT, d0
	jsr store.readEntry
	bne.w finish
	move.l records.Entry.Name(a1), d0
	move.l #NAME_LENGTH, d1
	lea Copy, a1
	jsr store.copyName
	bne.w finish
	cmpi.b #65, NAME_LENGTH-1(a1)
	bne.w finish
	; A late low-index overwrite preserves both earlier and appended entries.
	moveq #0, d0
	lea Entry, a1
	jsr store.readEntry
	bne.w finish
	move.w #5678, records.Entry.Target(a1)
	moveq #0, d0
	jsr store.writeEntry
	bne.w finish
	moveq #0, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #5678, records.Entry.Target(a1)
	bne.w finish
	move.l #COUNT-1, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #1234, records.Entry.Target(a1)
	bne.w finish
	move.l #COUNT, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #1234, records.Entry.Target(a1)
	bne.w finish
	; The numeric post-binding frontier retires names while entries remain valid.
	jsr store.retireNames
	tst.l store.State.Names+pager.State.Reserved(a0)
	bne.w finish
	move.l #COUNT-1, d0
	lea Entry, a1
	jsr store.readEntry
	bne.w finish
	cmpi.w #1234, records.Entry.Target(a1)
	bne.w finish
	move.l records.Entry.Name(a1), d0
	move.l #NAME_LENGTH, d1
	lea Copy, a1
	jsr store.copyName
	beq.w finish
	jsr store.check
	beq.w finish
	; Count is exclusive; invalid numeric access cannot expose storage.
	move.l #COUNT+1, d0
	lea Entry, a1
	jsr store.readEntry
	beq.w finish
	moveq #0, d7
finish
	lea State, a0
	jsr store.release
	move.w #store.STATE_BYTES/4-1, d0
cleaned
	tst.l (a0)+
	bne.w cleanupFailed
	dbra d0, cleaned
	bra.w closeLibrary
cleanupFailed
	moveq #89, d7
closeLibrary
	movea.l 4.w, a6
	movea.l DosBase, a1
	jsr CLOSE_LIBRARY(a6)
done
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
Scratch	.byte "Work:", 0
	.endsection
	.section bss, kind=bss
	.align 4
DosBase	.res long, 1
State	.res byte, store.STATE_BYTES
Entry	.res byte, records.ENTRY_BYTES
Name	.res byte, records.NAME_BYTES
Copy	.res byte, records.NAME_BYTES
	.endsection
	.endmodule
