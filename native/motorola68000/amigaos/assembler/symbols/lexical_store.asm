; Copied lexical rows with interned name paths and resident entry chunks.
; @opforge-owner: opforge.assembler.symbols.lexical_store
	.module opforge.assembler.symbols.lexical_store
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.platform.paged_store as pager
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.symbols.name_paths as paths
	.pub
Bridge	.struct
Path	.long ?  ; shared folded path for this lexical identity
Spelling	.long ?  ; exact retained source spelling ID
	.endstruct
BRIDGE_BYTES = Bridge.Spelling+4
	.priv
; Resolve an entry's own length and its canonical name together. No values,
; declaration flags, alias routes or borrowed addresses live in this table.
PathSlot	.struct
Path	.long ?  ; zero is empty
Index	.word ?
Length	.word ?
	.endstruct
PATH_SLOTS = 64
PATH_SLOT_BYTES = PathSlot.Length+2
	.pub
State	.struct
Bridge	.res memory.Block.Used+4
Index	.res memory.Block.Used+4  ; two entry ordinals plus one per path ID
Names	.res paths.STATE_BYTES
Entries	.res pager.STATE_BYTES  ; dense semantic rows retain the pager's RAM policy
Count	.long ?
Failure	.long ?  ; sticky: lookup absence must not swallow storage errors
NamesRetired	.long ?
; Last non-root owner used by the scope binder. No borrowed entry or page.
PrefixOwner	.word ?  ; entry ordinal plus one, zero when empty
PrefixLength	.word ?
PrefixPath	.long ?
EntryPaths	.res PATH_SLOTS*PATH_SLOT_BYTES
	.endstruct
STATE_BYTES = State.EntryPaths+PATH_SLOTS*PATH_SLOT_BYTES
LIMIT = 65535
NAME_LIMIT = paths.TEXT_LIMIT
NAME_RESIDENT_BYTES = paths.RESIDENT_BYTES
ENTRY_LIMIT = LIMIT*records.ENTRY_BYTES
INDEX_ROW_BYTES = 4
INDEX_LIMIT = paths.NODE_COUNT_LIMIT*INDEX_ROW_BYTES
NAME_BUDGET = 65536; spelling payload only; entries remain resident through release
; Leave space for configuration's other live owners on small systems. The
; adaptive pager can retain extra pages when there is spare Fast RAM.
CONFIGURATION_NAME_BUDGET = 8*pager.PAGE_BYTES
	.priv
; A0=State,D0=validated ordinal. D1 scratch, A2=direct-mapped slot.
PATH_SLOT	.macro
	move.l d0, d1
	andi.w #PATH_SLOTS-1, d1
	mulu.w #PATH_SLOT_BYTES, d1
	lea State.EntryPaths(a0), a2
	adda.w d1, a2
.endmacro

.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=zero/live RAM State,A1=DOS,A2=scratch parent. D0/CCR=status; others kept.
; Attach text backing without changing prior lexical identities or bytes.
; Entries keep their existing RAM chunks, bounded logically by ENTRY_LIMIT.
configure	.block
	move.l #NAME_BUDGET, d0
	bra.w configureNames
	.bend  ; configure

; Same interface for the configuration session, which binds names across
; modules before releasing its frontend at the publication boundary.
configureConfiguration	.block
	move.l #CONFIGURATION_NAME_BUDGET, d0
	bra.w configureNames
	.bend  ; configureConfiguration

	.priv
; D0=bounded spelling budget. Use extra Fast RAM for either session when available.
configureNames	.block
	movem.l d1/a0-a3, -(sp)
	movea.l a0, a3
	move.l #ENTRY_LIMIT, State.Entries+pager.State.Limit(a3)
	lea State.Names(a3), a0
	jsr paths.configure
	movem.l (sp)+, d1/a0-a3
	bra.w status
	.bend  ; configureNames

	.pub

; A0=State,D0=minimum identity count. D0/CCR=status; others kept.
reserve	.block
	movem.l d1/a0, -(sp)
	cmpi.l #LIMIT, d0
	bhi.w bad
	mulu.w #BRIDGE_BYTES, d0
	lea State.Bridge(a0), a0
	move.l #LIMIT*BRIDGE_BYTES, d1
	jsr memory.reserveBounded
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0
	bra.w status
	.bend  ; reserve

; A0=State,A1=spelling,D0=length,D1=next lexical index.
; D0/CCR=status,D1=lexical identity unchanged; others kept.
; Unindexed origin: retain spelling without making it a name lookup target.
appendName	.block
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w appendBoundName
	movem.l (sp)+, d2
	rts
	.bend  ; appendName

; Same inputs and outputs, D2=prepared path or zero for an unindexed origin.
; For an indexed name, stage the slot and spelling before appending the Entry.
appendBoundName	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d1, d6
	move.l d2, d5
	tst.l State.NamesRetired(a6)
	bne.w bad
	cmp.l State.Count(a6), d6
	bne.w bad
	cmpi.l #1, d0
	blo.w bad
	cmpi.l #records.NAME_BYTES-1, d0
	bhi.w bad
	move.l d0, d7
	move.l d6, d0
	addq.l #1, d0
	bsr.w reserve
	bne.w bad
	lea State.Names(a6), a0
	move.l d7, d0
	jsr paths.remember
	bne.w bad
	movea.l d1, a3
	tst.l d5
	beq.w unindexed
	bsr.w reserveIndex
	bne.w bad
	bra.w saveSpelling
unindexed
	move.l d7, d0
	jsr paths.resolveRetained
	bne.w bad
	move.l d1, d5
saveSpelling
	mulu.w #BRIDGE_BYTES, d6
	movea.l State.Bridge+memory.Block.Pointer(a6), a2
	move.l d5, Bridge.Path(a2, d6.l)
	move.l a3, Bridge.Spelling(a2, d6.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	bra.w status
	.bend  ; appendBoundName

; A6=State,D5=path. Result D0/CCR=status; preserves A1 and D5-D7.
reserveIndex	.block
	cmpi.l #paths.NODE_COUNT_LIMIT, d5
	bhi.w bad
	move.l d5, d4
	lsl.l #2, d4
	lea State.Index(a6), a0
	move.l memory.Block.Used(a0), d3
	cmp.l d3, d4
	bls.w good
	move.l d4, d0
	move.l #INDEX_LIMIT, d1
	jsr memory.reserveBounded
	bne.w done
	movea.l memory.Block.Pointer(a0), a2
	adda.l d3, a2
	move.l d4, memory.Block.Used(a0)
clear
	clr.l (a2)+
	addq.l #INDEX_ROW_BYTES, d3
	cmp.l d4, d3
	blo.w clear
good
	moveq #0, d0
done
	rts
bad
	moveq #1, d0
	rts
	.bend  ; reserveIndex

; A0=State,A1=complete Entry,D0=next lexical index. D0/CCR=status; others kept.
; Unindexed records include import proxies and template origins.
appendEntry	.block
	move.l d1, -(sp)
	moveq #0, d1
	bsr.w appendBinding
	movem.l (sp)+, d1
	rts
	.bend  ; appendEntry

; Same contract with D1=prepared path. Entry and lookup slot publish together.
appendBinding	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d0, d6
	cmp.l State.Count(a6), d6
	bne.w bad
	suba.l a3, a3
	tst.l d1
	beq.w reserveEntry
	move.l d1, d2
	lsl.l #2, d2
	cmp.l State.Index+memory.Block.Used(a6), d2
	bhi.w bad
	movea.l State.Index+memory.Block.Pointer(a6), a3
	adda.l d2, a3
	subq.l #INDEX_ROW_BYTES, a3
	btst #records.ENCODING_NAME_HIGH_BIT, records.Entry.Flags(a1)
	beq.w slot
	addq.l #2, a3
slot
	tst.w (a3)
	bne.w bad
reserveEntry
	addq.l #1, d0
	bsr.w reserve
	bne.w bad
	move.l d6, d0
	mulu.w #records.ENTRY_BYTES, d0
	cmp.l State.Entries+pager.State.LogicalUsed(a6), d0
	bne.w bad
	lea State.Entries(a6), a0
	move.l #ENTRY_LIMIT, pager.State.Limit(a0)
	moveq #records.ENTRY_BYTES, d0
	jsr pager.append
	bne.w bad
	cmp.l records.Entry.Name(a1), d6
	beq.w ownName
	move.l d6, d0
	mulu.w #BRIDGE_BYTES, d0
	movea.l State.Bridge+memory.Block.Pointer(a6), a2
	clr.l Bridge.Path(a2, d0.l)
	clr.l Bridge.Spelling(a2, d0.l)
ownName
	addq.l #1, d6
	cmpa.w #0, a3
	beq.w publish
	move.w d6, (a3)
publish
	move.l d6, State.Count(a6)
	mulu.w #BRIDGE_BYTES, d6
	move.l d6, State.Bridge+memory.Block.Used(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	bra.w status
	.bend  ; appendBinding

; A0=State,A1=caller-owned Entry,D0=lexical index. D0/CCR=status; others kept.
; Dense entries survive name retirement. Check the index independently of
; the spelling bridge. No borrowed page pointer escapes this copied API.
readEntry	.block
	cmp.l State.Count(a0), d0
	bhs.w invalidIndex
	movem.l d1/a0, -(sp)
	move.l d0, d1
	mulu.w #records.ENTRY_BYTES, d1
	lea State.Entries(a0), a0
	moveq #records.ENTRY_BYTES, d0
	jsr pager.copy
	movem.l (sp)+, d1/a0
	bne.w status
	rts
	.bend  ; readEntry

; Same inputs as readEntry. Commit copied bytes before releasing the mutable view.
writeEntry	.block
	cmp.l State.Count(a0), d0
	bhs.w invalidIndex
	movem.l d1-d3/d5-d6/a0-a2/a5-a6, -(sp)
	; Invalidate before acquiring the mutable view, including failed writes.
	.PATH_SLOT
	clr.l PathSlot.Path(a2)
	movea.l a0, a6
	movea.l a1, a5
	move.l d0, d1
	mulu.w #records.ENTRY_BYTES, d1
	lea State.Entries(a6), a0
	jsr pager.acquire
	bne.w done
	move.l d3, d6
	cmpi.l #records.ENTRY_BYTES, d2
	blo.w short
	movea.l a5, a0
	bsr.w copyEntry
	lea State.Entries(a6), a0
	move.l d6, d1
	jsr pager.commitView
	move.l d0, d5
	jsr pager.releaseView
	or.l d5, d0
	bne.w done
	moveq #0, d0
	bra.w done
short
	move.l d6, d1
	jsr pager.releaseView
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/d5-d6/a0-a2/a5-a6
	bra.w status
	.bend  ; writeEntry

; A0=State,A1=spelling,D0=bytes,D1=namespace (0 or 1),D2=allow insertion.
; D0/CCR=status,D2=path ID,D1=matching lexical index plus one or zero.
; Walking the spelling resolves both the path and its existing binding.
findBinding	.block
	move.l d4, -(sp)
	moveq #0, d4
	bsr.w findBindingBelow
	movem.l (sp)+, d4
	rts
	.bend  ; findBinding

; Same inputs and outputs. D4=known parent path for either lookup mode.
findBindingBelow	.block
	movem.l d3-d5/a0, -(sp)
	move.l d1, d5
	tst.l State.NamesRetired(a0)
	bne.w bad
	lea State.Names(a0), a0
	move.l d4, d3
	jsr paths.resolveBelow
	lea -State.Names(a0), a0
	bne.w bad
	move.l d1, d2
	move.l d5, d3
	bsr.w bindingAt
	bra.w done
bad
	moveq #0, d2
	moveq #1, d0
done
	movem.l (sp)+, d3-d5/a0
	bra.w status
	.bend  ; findBindingBelow

	.priv
; A0=State,D0=lexical spelling ID. Return one bridge field in D1/CCR, D0 scratch.
; Restore A0 before either caller checks the value. No text lease is needed.
READ_BRIDGE	.macro fieldArg, badArg
	tst.l State.NamesRetired(a0)
	bne.w .badArg
	cmp.l State.Count(a0), d0
	bhs.w .badArg
	move.l a0, -(sp)
	movea.l State.Bridge+memory.Block.Pointer(a0), a0
	mulu.w #BRIDGE_BYTES, d0
	move.l .fieldArg(a0, d0.l), d1
	movea.l (sp)+, a0
.endmacro

	.pub
; A0=State,D0=lexical spelling ID -> D1=interned path. D0/CCR=status.
; Preserve all other registers.
namePath	.block
	.READ_BRIDGE Bridge.Path, invalidIndex
	beq.w invalidIndex
	moveq #0, d0
	rts
	.bend  ; namePath

; A0=State,D0=entry index. D0/CCR=status,D1=canonical path,D2=entry
; length. Other registers kept. Aliases retain the original spelling ID.
entryPath	.block
	cmp.l State.Count(a0), d0
	bhs.w invalidIndex
	tst.l State.NamesRetired(a0)
	bne.w invalidIndex
	move.l a2, -(sp)
	.PATH_SLOT
	move.l PathSlot.Path(a2), d1
	beq.w load
	cmp.w PathSlot.Index(a2), d0
	bne.w load
	moveq #0, d2
	move.w PathSlot.Length(a2), d2
	moveq #0, d0
	movea.l (sp)+, a2
	rts
load
	clr.l PathSlot.Path(a2)
	move.w d0, PathSlot.Index(a2)
	move.l a1, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	movea.l sp, a1
	bsr.w readEntry
	bne.w done
	moveq #0, d2
	move.w records.Entry.Length(a1), d2
	move.l records.Entry.Name(a1), d0
	bsr.w namePath
	bne.w done
	move.w d2, PathSlot.Length(a2)
	move.l d1, PathSlot.Path(a2)  ; publish only after both checked reads
	moveq #0, d0
done
	adda.w #records.ENTRY_BYTES, sp
	movea.l (sp)+, a1
	movea.l (sp)+, a2
	rts
	.bend  ; entryPath

; Numeric path queries for the current lexical session. Only D0/CCR and
; the documented component outputs change. Calls borrow no text pages.
firstComponent	.block
	move.l a0, -(sp)
	lea State.Names(a0), a0
	jsr paths.firstComponent
	movea.l (sp)+, a0
	rts
	.bend  ; firstComponent

lastComponent	.block
	move.l a0, -(sp)
	lea State.Names(a0), a0
	jsr paths.lastComponent
	movea.l (sp)+, a0
	rts
	.bend  ; lastComponent

hasPrefix	.block
	move.l a0, -(sp)
	lea State.Names(a0), a0
	jsr paths.hasPrefix
	movea.l (sp)+, a0
	rts
	.bend  ; hasPrefix

; A0=State,D0=path. D0/CCR=status,D1=parent,D2=path bytes.
parent	.block
	move.l a0, -(sp)
	lea State.Names(a0), a0
	jsr paths.parent
	movea.l (sp)+, a0
	rts
	.bend  ; parent

; A0=State,D0=path,D2=prefix bytes. D0/CCR=status,D1=prefix ID or zero.
prefixAt	.block
	move.l a0, -(sp)
	lea State.Names(a0), a0
	jsr paths.prefixAt
	movea.l (sp)+, a0
	rts
	.bend  ; prefixAt

; A0=State,D0=path,D1=old parent,D2=new parent. D0/CCR=status,
; D1=existing path or zero. Parent ID zero denotes the root.
rebase	.block
	move.l a0, -(sp)
	lea State.Names(a0), a0
	jsr paths.rebase
	movea.l (sp)+, a0
	rts
	.bend  ; rebase

; A0=State,D0=known path or zero,D1=namespace (0 or 1).
; D0/CCR=status,D1=binding index plus one or zero. Other registers preserved.
lookupPath	.block
	tst.l State.NamesRetired(a0)
	bne.w bad
	movem.l d2-d4, -(sp)
	move.l d0, d2
	move.l d1, d3
	bsr.w bindingAt
	movem.l (sp)+, d2-d4
	rts
bad
	moveq #1, d0
	rts
	.bend  ; lookupPath

; A0=State,D0=spelling ID,D1=ancestor spelling ID or -1 for root,
; D2=suffix bytes. D0/CCR=0 and D1=binding index plus one or zero;
; 1 invalid, 2 suffix has multiple components. Other registers kept.
findAncestor	.block
	movem.l d2-d4/a0, -(sp)
	move.l d1, d3
	bsr.w namePath
	bne.w done
	move.l d1, d4
	moveq #0, d1
	tst.l d3
	bmi.w reparent
	move.l d3, d0
	bsr.w namePath
	bne.w done
reparent
	move.l d4, d0
	lea State.Names(a0), a0
	jsr paths.reparentLeaf
	lea -State.Names(a0), a0
	beq.w bind
	cmpi.l #2, d0
	beq.w fallback
	bra.w done
bind
	move.l d1, d2
	moveq #0, d3
	bsr.w bindingAt
done
	movem.l (sp)+, d2-d4/a0
	bra.w status
fallback
	movem.l (sp)+, d2-d4/a0
	tst.l d0
	rts
	.bend  ; findAncestor

	.priv
; A0=State,D2=path,D3=namespace. D1=entry index plus one. D0/CCR=0.
bindingAt	.block
	moveq #0, d1
	tst.l d2
	beq.w done
	move.l d2, d4
	lsl.l #2, d4
	cmp.l State.Index+memory.Block.Used(a0), d4
	bhi.w done
	move.l a0, -(sp)
	movea.l State.Index+memory.Block.Pointer(a0), a0
	adda.l d4, a0
	add.w d3, d3
	move.w -INDEX_ROW_BYTES(a0, d3.w), d1
	movea.l (sp)+, a0
done
	moveq #0, d0
	rts
	.bend  ; bindingAt
	.pub

; A0=State,A1=buffer,D0=canonical lexical identity,D1=full or prefix length.
; D0/CCR=status; others kept. Includes a newly written zero terminator.
copyName	.block
	cmpi.l #1, d1
	blo.w invalidIndex
	cmpi.l #records.NAME_BYTES-1, d1
	bhi.w invalidIndex
	movem.l d1/d7/a0, -(sp)
	move.l d1, d7
	.READ_BRIDGE Bridge.Spelling, bad
	lea State.Names(a0), a0
	move.l d7, d0
	jsr paths.copy
	movem.l (sp)+, d1/d7/a0
	bne.w status
	rts
bad
	movem.l (sp)+, d1/d7/a0
	bra.w invalidIndex
	.bend  ; copyName

; A0=State -> D0/CCR=sticky storage status; other registers kept.
check	.block
	move.l State.Failure(a0), d0
	tst.l d0
	rts
	.bend  ; check

; A0=State. Release name paths and component text. Semantic entries survive.
; Registers kept; CCR unspecified. Repeated retirement is safe.
retireNames	.block
	movem.l d0/a0-a1, -(sp)
	movea.l a0, a1
	lea State.Names(a1), a0
	jsr paths.release
	lea State.Index(a1), a0
	jsr memory.release
	clr.w State.PrefixOwner(a1)
	move.l #1, State.NamesRetired(a1)
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; retireNames

; A0=State. Release names, entry pages and bridge, then zero the State.
; All registers kept; CCR unspecified. Safe after partial configuration/failure.
release	.block
	movem.l d0/a0-a1, -(sp)
	movea.l a0, a1
	lea State.Names(a1), a0
	jsr paths.release
	lea State.Index(a1), a0
	jsr memory.release
	lea State.Entries(a1), a0
	jsr pager.cleanup
	lea State.Bridge(a1), a0
	jsr memory.release
	movea.l a1, a0
	move.w #STATE_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; release
	.priv
; A0=State,D0=status -> sticky failure and CCR; all other registers kept.
status	.block
	tst.l d0
	beq.w done
	move.l #1, State.Failure(a0)
	tst.l d0
done
	rts
	.bend  ; status

; A0=State. Latch an invalid lexical index or spelling, return D0/CCR=1.
invalidIndex	.block
	moveq #1, d0
	move.l d0, State.Failure(a0)
	rts
	.bend  ; invalidIndex

; A0=complete source Entry,A1=destination Entry. Clobbers A0/A1; CCR unspecified.
; Only writeEntry uses this fixed-size copy while holding its mutable pager lease.
copyEntry	.block
	.for records.ENTRY_BYTES / 4
	move.l (a0)+, (a1)+
	.endfor
	.for records.ENTRY_BYTES % 4
	move.b (a0)+, (a1)+
	.endfor
	rts
	.bend  ; copyEntry
	.endsection
	.endmodule
