; Copied lexical rows with interned name paths and resident entry chunks.
; @opforge-owner: opforge.assembler.symbols.lexical_store
	.module opforge.assembler.symbols.lexical_store
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.platform.paged_store as pager
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.symbols.name_paths as paths
	.include "../../debug/hotspot_telemetry.i"
	.pub
Bridge	.struct
Hash	.word ?  ; folded spelling hash; bucket masks use at most fourteen bits
Next	.word ?  ; resident source-name bucket link, index+1; zero ends a chain
Path	.long ?  ; shared folded path for this lexical identity
Case	.long ?  ; optional original-casing mask ID
	.endstruct
BRIDGE_BYTES = Bridge.Case+4
State	.struct
Bridge	.res memory.Block.Used+4
Names	.res paths.STATE_BYTES
Entries	.res pager.STATE_BYTES  ; dense semantic rows retain the pager's RAM policy
Count	.long ?
Failure	.long ?  ; sticky: lookup absence must not swallow storage errors
NamesRetired	.long ?
	.endstruct
STATE_BYTES = State.NamesRetired+4
LIMIT = 65535
NAME_LIMIT = paths.TEXT_LIMIT
ENTRY_LIMIT = LIMIT*records.ENTRY_BYTES
NAME_BUDGET = 65536; spelling payload only; entries remain resident through release
CONFIGURATION_NAME_BUDGET = 1048576
	.section code, kind=code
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
; D0/CCR=status,D1=canonical lexical identity unchanged; others preserved.
; Only appendEntry publishes Count. Entry.Name may reference another row's name.
appendName	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d1, d6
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
	; Keep the source-name bucket hash independent of the path ID.
	.HOTSPOT_COUNT HOTSPOT_LOOKUP_HASH_BYTES, d7
	movea.l a1, a3
	move.l d7, d2
	moveq #0, d4
hash
	moveq #0, d3
	move.b (a3)+, d3
	cmpi.b #'A', d3
	blo.w folded
	cmpi.b #'Z', d3
	bhi.w folded
	addi.b #32, d3
folded
	move.l d4, d5
	lsl.l #5, d4
	add.l d5, d4
	add.l d3, d4
	subq.l #1, d2
	bne.w hash
	lea State.Names(a6), a0
	move.l d7, d0
	jsr paths.intern
	bne.w bad
	mulu.w #BRIDGE_BYTES, d6
	movea.l State.Bridge+memory.Block.Pointer(a6), a2
	move.l d1, Bridge.Path(a2, d6.l)
	move.l d2, Bridge.Case(a2, d6.l)
	move.w d4, Bridge.Hash(a2, d6.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	bra.w status
	.bend  ; appendName

; A0=State,A1=complete Entry,D0=next lexical index. D0/CCR=status; others kept.
appendEntry	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d0, d6
	cmp.l State.Count(a6), d6
	bne.w bad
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
	move.l d6, d0
	mulu.w #BRIDGE_BYTES, d0
	movea.l State.Bridge+memory.Block.Pointer(a6), a2
	; Shared-name proxies have no private spelling/hash and never join buckets.
	cmp.l records.Entry.Name(a1), d6
	beq.w ownName
	clr.w Bridge.Hash(a2, d0.l)
	clr.l Bridge.Path(a2, d0.l)
	clr.l Bridge.Case(a2, d0.l)
ownName
	clr.w Bridge.Next(a2, d0.l)
	addq.l #1, State.Count(a6)
	move.l State.Count(a6), d0
	mulu.w #BRIDGE_BYTES, d0
	move.l d0, State.Bridge+memory.Block.Used(a6)
	move.l d6, d0
	movea.l a6, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	bra.w status
	.bend  ; appendEntry

; A0=State,A1=caller-owned Entry,D0=lexical index. D0/CCR=status; others kept.
; No borrowed page pointer escapes this copied API.
readEntry	.block
	movem.l d1/a0/a2/a6, -(sp)
	movea.l a0, a6
	move.l d0, d1
	bsr.w row
	bne.w done
	mulu.w #records.ENTRY_BYTES, d1
	lea State.Entries(a6), a0
	moveq #records.ENTRY_BYTES, d0
	jsr pager.copy
done
	movem.l (sp)+, d1/a0/a2/a6
	bra.w status
	.bend  ; readEntry

; Same inputs as readEntry. Commit copied bytes before releasing the mutable view.
writeEntry	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	move.l d0, d1
	bsr.w row
	bne.w done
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
	movem.l (sp)+, d1-d7/a0-a6
	bra.w status
	.bend  ; writeEntry

; A0=State,D0=lexical index. D0/CCR=status,D1=hash,D2=next bucket link.
; Other registers kept. Resident index access never leases entry/name payloads.
bucket	.block
	movem.l a2/a6, -(sp)
	movea.l a0, a6
	bsr.w row
	bne.w done
	moveq #0, d1
	move.w Bridge.Hash(a2), d1
	moveq #0, d2
	move.w Bridge.Next(a2), d2
done
	movem.l (sp)+, a2/a6
	bra.w status
	.bend  ; bucket

; A0=State,D0=lexical index,D1=next bucket link (index+1 or zero).
; D0/CCR=status; others kept. Payload Entry.Next owns unrelated proxy chains.
setBucketNext	.block
	movem.l a2/a6, -(sp)
	movea.l a0, a6
	cmp.l State.Count(a6), d1
	bhi.w bad
	bsr.w row
	bne.w done
	move.w d1, Bridge.Next(a2)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a2/a6
	bra.w status
	.bend  ; setBucketNext

; A0=State,A1=name,D0=bytes. D0/CCR=status,D1=interned path or zero.
; Existing prefixes also have path IDs. A caller finds bindings separately.
findPath	.block
	movem.l a0, -(sp)
	tst.l State.NamesRetired(a0)
	bne.w bad
	lea State.Names(a0), a0
	jsr paths.find
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a0
	bra.w status
	.bend  ; findPath

; A0=State,D0=canonical lexical identity. D0/CCR=status,D1=folded path.
namePath	.block
	movem.l a2/a6, -(sp)
	movea.l a0, a6
	tst.l State.NamesRetired(a6)
	bne.w bad
	bsr.w row
	bne.w done
	move.l Bridge.Path(a2), d1
	bne.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a2/a6
	bra.w status
	.bend  ; namePath

; A0=State,A1=buffer,D0=canonical lexical identity,D1=full or prefix length.
; D0/CCR=status; others kept. Includes a newly written zero terminator.
copyName	.block
	movem.l d1-d2/d7/a0/a2/a6, -(sp)
	movea.l a0, a6
	tst.l State.NamesRetired(a6)
	bne.w bad
	move.l d1, d7
	cmpi.l #1, d7
	blo.w bad
	cmpi.l #records.NAME_BYTES-1, d7
	bhi.w bad
	bsr.w row
	bne.w done
	move.l Bridge.Path(a2), d1
	move.l Bridge.Case(a2), d2
	lea State.Names(a6), a0
	move.l d7, d0
	jsr paths.copy
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/d7/a0/a2/a6
	bra.w status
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
done
	tst.l d0
	rts
	.bend  ; status

; D0=index,A6=State -> A2=Bridge row,D0/CCR=status. No payload lease escapes.
row	.block
	cmp.l State.Count(a6), d0
	bhs.w bad
	mulu.w #BRIDGE_BYTES, d0
	movea.l State.Bridge+memory.Block.Pointer(a6), a2
	adda.l d0, a2
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; row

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
