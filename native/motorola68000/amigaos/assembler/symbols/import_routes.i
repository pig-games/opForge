; Part of opforge.assembler.symbols.imports; not an independent module.
; Bounded qualified import route memoization. Targets/declaration availability are never
; cached: every hit resumes ordinary binding and semantic validation.
	.priv
; A0=import state. Invalidate on release as well as begin, since Count restarts.
; All registers preserved; CCR unspecified.
clearRoutes	.block
	movem.l d0/a0-a1, -(sp)
	lea ROUTES+RouteRow.Owner(a0), a1
	move.w #ROUTE_ROWS-1, d0
row
	clr.w (a1)
	adda.w #ROUTE_ROW_BYTES, a1
	dbra d0, row
	lea FILTERS+LeafFilter.Head(a0), a1
	moveq #FILTER_ROWS-1, d0
filter
	clr.w (a1)
	adda.w #FILTER_BYTES, a1
	dbra d0, filter
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; clearRoutes

; A4=import scratch, D6=immutable selection head. A0=filter, D0/CCR scratch.
locateFilter	.block
	move.l d6, d0
	andi.l #FILTER_ROWS-1, d0
	mulu.w #FILTER_BYTES, d0
	lea FILTERS(a4), a0
	adda.l d0, a0
	rts
	.bend  ; locateFilter

; A3=original proxy,A4=imports. A0=direct-mapped row; D1-D3 scratch.
; Called only with a nonzero Owner. Immutable name handles may be zero.
locateRoute	.block
	move.l records.Entry.Name(a3), d1
	move.l d1, d2
	lsr.l #8, d2
	eor.l d2, d1
	moveq #0, d2
	move.w records.Entry.Owner(a3), d2
	eor.l d2, d1
	moveq #0, d3
	move.w COUNT(a4), d3
	eor.l d3, d1
	andi.l #ROUTE_ROWS-1, d1
	mulu.w #ROUTE_ROW_BYTES, d1
	lea ROUTES(a4), a0
	adda.l d1, a0
	rts
	.bend  ; locateRoute

; A3=original proxy with complete name,A4=imports. Only putRoute publishes
; rows, after checking the first dot offset against the immutable spelling.
; D0/CCR=0 hit,1 miss. D7=alias ordinal+1, zero for no alias or a miss.
; Other registers preserved. No pointer into the cache escapes.
getRoute	.block
	movem.l d1-d3/a0, -(sp)
	tst.w records.Entry.Owner(a3)
	beq.w missing
	bsr.w locateRoute
	cmp.w RouteRow.Owner(a0), d2
	bne.w missing
	cmp.w RouteRow.Count(a0), d3
	bne.w missing
	move.l records.Entry.Name(a3), d1
	cmp.l RouteRow.Name(a0), d1
	bne.w missing
	moveq #0, d7
	move.w RouteRow.Alias(a0), d7
	cmp.w COUNT(a4), d7
	bhi.w missing
	moveq #0, d0
	bra.w done
missing
	moveq #0, d7
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; getRoute

; Same inputs as getRoute; D7=matched alias ordinal+1, or zero after the
; completed full-path scan; D5=first dot offset. All registers preserved.
; No callbacks or Item mutations occur between route lookup and publication.
putRoute	.block
	movem.l d1-d3/a0, -(sp)
	tst.w records.Entry.Owner(a3)
	beq.w done
	tst.w d5
	beq.w done
	cmp.l d6, d5
	bhs.w done
	bsr.w locateRoute
	clr.w RouteRow.Owner(a0)
	move.l records.Entry.Name(a3), RouteRow.Name(a0)
	move.w d3, RouteRow.Count(a0)
	move.w d7, RouteRow.Alias(a0)
	move.w d2, RouteRow.Owner(a0)  ; publish valid key last
done
	movem.l (sp)+, d1-d3/a0
	rts
	.bend  ; putRoute
