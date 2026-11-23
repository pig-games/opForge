; Bounded numeric prefix routes. No cached entity/template result or payload pointer.
; The immutable lexical name handle is admitted only after spelling verification.
	.priv
Route	.struct
Name	.long ?
Generation	.long ?
Local	.long ?
Stored	.long ?
Prefix	.long ?
.endstruct
ROUTE_COUNT = 64
ROUTE_BYTES = Route.Prefix+4
ROUTE_TABLE_BYTES = ROUTE_COUNT*ROUTE_BYTES

; A6=State,A4=scope,A5/D7=query,A1=lexical entry,A2=NAME_BYTES scratch.
; D0=OK eligible/NOT_FOUND ineligible,D1=immutable name handle if eligible.
; Others preserved. An alias target whose own spelling differs is never a key.
routeKey	.block
	movem.l d2-d3/a0-a2, -(sp)
	moveq #0, d2
	move.w records.Entry.Length(a1), d2
	cmp.l d7, d2
	bne.w absent
	move.l records.Entry.Name(a1), d3
	lea layout.LEXICAL_STATE(a4), a0
	move.l d3, d0
	move.l d2, d1
	movea.l a2, a1
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_VERIFY_BYTES, d2
	jsr lexical.copyName
	bne.w absent
	movea.l a5, a0
	move.l d7, d0
	bsr.w equal
	bne.w absent
	move.l d3, d1
	moveq #OK, d0
	bra.w done
absent
	moveq #NOT_FOUND, d0
done
	movem.l (sp)+, d2-d3/a0-a2
	tst.l d0
	rts
	.bend  ; routeKey

; A6=State,D1=verified immutable name handle. D0=status; D3/D4=stored/prefix
; on hit, all other registers preserved. Restore every original scan output.
routeFind	.block
	movem.l d2/a0, -(sp)
	movea.l State.Routes+memory.Block.Pointer(a6), a0
	cmpa.w #0, a0
	beq.w absent
	move.l d1, d2
	andi.l #ROUTE_COUNT-1, d2
	mulu.w #ROUTE_BYTES, d2
	adda.l d2, a0
	tst.l Route.Prefix(a0)
	beq.w absent
	cmp.l Route.Name(a0), d1
	bne.w absent
	move.l State.Modules+memory.Block.Used(a6), d2
	cmp.l Route.Generation(a0), d2
	bne.w absent
	move.l Route.Local(a0), State.Demand+scope.DemandFrame.Module(a6)
	move.l Route.Local(a0), State.ResolveModule(a6)
	move.l Route.Local(a0), State.FallbackModule(a6)
	move.l Route.Stored(a0), d3
	move.l Route.Prefix(a0), d4
	moveq #OK, d0
	bra.w done
absent
	moveq #NOT_FOUND, d0
done
	movem.l (sp)+, d2/a0
	tst.l d0
	rts
	.bend  ; routeFind

; A6=State,D1=verified name handle,D3/D4=positive stored/prefix scan result.
; All registers preserved; CCR unspecified. Allocate once per active lifetime;
; allocation failure leaves ordinary prefix scanning available.
routeRemember	.block
	movem.l d0-d2/a0-a1, -(sp)
	tst.l d4
	beq.w done
	movea.l State.Routes+memory.Block.Pointer(a6), a0
	cmpa.w #0, a0
	bne.w slot
	tst.l State.RoutesAttempted(a6)
	bne.w done
	move.l #1, State.RoutesAttempted(a6)
	lea State.Routes(a6), a0
	move.l #ROUTE_TABLE_BYTES, d0
	jsr memory.reserveExact
	bne.w done
	movea.l State.Routes+memory.Block.Pointer(a6), a0
	movea.l a0, a1
	move.w #ROUTE_TABLE_BYTES/4-1, d0
clear
	clr.l (a1)+
	dbra d0, clear
slot
	move.l d1, d2
	andi.l #ROUTE_COUNT-1, d2
	mulu.w #ROUTE_BYTES, d2
	adda.l d2, a0
	move.l d1, Route.Name(a0)
	move.l State.Modules+memory.Block.Used(a6), Route.Generation(a0)
	move.l State.ResolveModule(a6), Route.Local(a0)
	move.l d3, Route.Stored(a0)
	move.l d4, Route.Prefix(a0)
done
	movem.l (sp)+, d0-d2/a0-a1
	rts
	.bend  ; routeRemember
