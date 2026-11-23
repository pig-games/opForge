; Component proof of registered-prefix selection and the reference route memo.
; Uses real lexical names and provider.add/release; CLI covers hydration.
; @opforge-owner: opforge.tests.assembler.provider_resolution_probe
	.module opforge.tests.assembler.provider_resolution_probe
	.cpu 68020
	.include "../../debug/hotspot_telemetry.i"
	.use opforge.assembler.modules.provider as provider
	.use opforge.assembler.modules.scope as scope
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.memory as memory
State.PrefixIndex = provider.State.PrefixIndex
State.PrefixGeneration = provider.State.PrefixGeneration
State.PrefixAttempt = provider.State.PrefixAttempt
Module.Local = provider.Module.Local
Module.Stored = provider.Module.Stored
MODULE_BYTES = provider.MODULE_BYTES
INVALID = 1
State.Routes = provider.State.Routes
State.RoutesAttempted = provider.State.RoutesAttempted
State.Modules = provider.State.Modules
State.Demand = provider.State.Demand
State.ResolveModule = provider.State.ResolveModule
State.FallbackModule = provider.State.FallbackModule
OK = 0
NOT_FOUND = 2
	.section code, kind=code
	.pub
; D0/CCR=0 only after all component assertions; all other registers preserved.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea Consumer, a6
	lea Scope, a4
	move.l a4, Consumer+provider.State.Scope
	lea Scope+layout.LEXICAL_STATE, a0
	lea Name, a1
	moveq #13, d0
	bsr.w appendSpelling
	bne.w bad
	; The folded original spelling is eligible; an alias target is not.
	lea Folded, a5
	moveq #13, d7
	lea Entry, a1
	lea Scratch, a2
	bsr.w routeKey
	bne.w bad
	move.l d1, Key
	bsr.w routeFind
	cmpi.l #NOT_FOUND, d0
	bne.w bad
	lea Alias, a5
	bsr.w routeKey
	cmpi.l #NOT_FOUND, d0
	bne.w bad
	move.l Key, d1
	moveq #4, d3
	moveq #1, d4
	move.l #1, Consumer+provider.State.ResolveModule
	bsr.w routeRemember
	bsr.w routeFind
	bne.w bad
	cmpi.l #4, d3
	bne.w bad
	cmpi.l #1, d4
	bne.w bad
	; A real appended registration invalidates the old shorter-prefix route.
	lea Consumer, a0
	moveq #2, d1
	moveq #8, d2
	jsr provider.add
	bne.w bad
	move.l Key, d1
	bsr.w routeFind
	cmpi.l #NOT_FOUND, d0
	bne.w bad
	moveq #8, d3
	moveq #7, d4
	move.l #2, Consumer+provider.State.ResolveModule
	bsr.w routeRemember
	; Duplicate registration preserves the generation and its route.
	lea Consumer, a0
	moveq #2, d1
	moveq #8, d2
	jsr provider.add
	bne.w bad
	move.l Key, d1
	bsr.w routeFind
	bne.w bad
	cmpi.l #8, d3
	bne.w bad
	cmpi.l #7, d4
	bne.w bad
	cmpi.l #2, Consumer+provider.State.FallbackModule
	bne.w bad
	cmpi.l #2, Consumer+provider.State.ResolveModule
	bne.w bad
	cmpi.l #2, Consumer+provider.State.Demand+scope.DemandFrame.Module
	bne.w bad
	; Fill beyond capacity with distinct opaque keys, then revisit the latest.
	moveq #0, d5
fill
	move.l d5, d1
	add.l #256, d1
	move.l d5, d3
	moveq #1, d4
	bsr.w routeRemember
	addq.l #1, d5
	cmpi.l #ROUTE_COUNT+1, d5
	blo.w fill
	move.l #256+ROUTE_COUNT, d1
	bsr.w routeFind
	bne.w bad
	cmpi.l #ROUTE_COUNT, d3
	bne.w bad
	move.l #256, d1
	bsr.w routeFind
	cmpi.l #NOT_FOUND, d0
	bne.w bad
	; Add real module spellings after the memo's opaque-key assertions.
	lea Scope+layout.LEXICAL_STATE, a0
	lea Child, a1
	moveq #7, d0
	bsr.w appendSpelling
	bne.w bad
	lea Parent, a1
	moveq #1, d0
	bsr.w appendSpelling
	bne.w bad
	lea Consumer, a0
	moveq #3, d1
	moveq #4, d2
	jsr provider.add
	bne.w bad
	lea Folded, a5
	moveq #13, d7
	bsr.w prefixFind
	bne.w bad
	cmpi.l #7, d4
	bne.w bad
	cmpi.l #8, d3
	bne.w bad
	cmpi.l #2, Consumer+provider.State.ResolveModule
	bne.w bad
	; Rebuild after another registration, retaining the earliest spelling tie.
	lea Scope+layout.LEXICAL_STATE, a0
	lea Child, a1
	moveq #7, d0
	bsr.w appendSpelling
	bne.w bad
	lea Consumer, a0
	moveq #4, d1
	moveq #9, d2
	jsr provider.add
	bne.w bad
	bsr.w prefixFind
	bne.w bad
	cmpi.l #8, d3
	bne.w bad
	cmpi.l #2, Consumer+provider.State.Demand+scope.DemandFrame.Module
	bne.w bad
	; Same folded bucket as p.child: reject unequal spellings before selecting.
	lea Scope+layout.LEXICAL_STATE, a0
	lea Collision, a1
	moveq #7, d0
	bsr.w appendSpelling
	bne.w bad
	lea Consumer, a0
	moveq #5, d1
	moveq #10, d2
	jsr provider.add
	bne.w bad
	lea Collision, a5
	moveq #13, d7
	bsr.w prefixFind
	bne.w bad
	cmpi.l #7, d4
	bne.w bad
	cmpi.l #10, d3
	bne.w bad
	; A dot boundary excludes the longer registration's partial spelling.
	lea Partial, a5
	moveq #16, d7
	bsr.w prefixFind
	bne.w bad
	cmpi.l #1, d4
	bne.w bad
	cmpi.l #4, d3
	bne.w bad
	lea Alias, a5
	moveq #13, d7
	bsr.w prefixFind
	bne.w bad
	tst.l d4
	bne.w bad
	moveq #0, d7
	bra.w cleanup
bad
	moveq #89, d7
cleanup
	lea Consumer, a0
	jsr provider.release
	tst.l Consumer+provider.State.Routes+memory.Block.Pointer
	bne.w releaseBad
	tst.l Consumer+provider.State.RoutesAttempted
	bne.w releaseBad
	tst.l Consumer+provider.State.PrefixIndex+memory.Block.Pointer
	bne.w releaseBad
	tst.l Consumer+provider.State.PrefixAttempt
	bne.w releaseBad
	tst.l Consumer+provider.State.PrefixGeneration
	bne.w releaseBad
	move.l Key, d1
	bsr.w routeFind
	cmpi.l #NOT_FOUND, d0
	bne.w releaseBad
	bra.w finish
releaseBad
	moveq #90, d7
finish
	lea Scope+layout.LEXICAL_STATE, a0
	jsr lexical.release
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.priv
; A0=lexical state,A1/D0=spelling. D0/CCR=status; other registers preserved.
appendSpelling .block
	movem.l d1-d2/a1, -(sp)
	move.l d0, d2
	move.l lexical.State.Count(a0), d1
	jsr lexical.appendName
	bne.w done
	move.l d1, Entry+records.Entry.Name
	move.w d2, Entry+records.Entry.Length
	lea Entry, a1
	move.l lexical.State.Count(a0), d0
	jsr lexical.appendEntry
done
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	rts
	.bend  ; appendSpelling
; Same ASCII-folded comparison used by provider resolution.
equal	.block
	movem.l d1-d3/a0-a1, -(sp)
loop
	moveq #0, d1
	move.b (a0)+, d1
	moveq #0, d2
	move.b (a1)+, d2
	cmpi.b #'A', d1
	blo.w first
	cmpi.b #'Z', d1
	bhi.w first
	addi.b #32, d1
first
	cmpi.b #'A', d2
	blo.w second
	cmpi.b #'Z', d2
	bhi.w second
	addi.b #32, d2
second
	cmp.b d1, d2
	bne.w done
	subq.l #1, d0
	bne.w loop
done
	movem.l (sp)+, d1-d3/a0-a1
	rts
	.bend  ; equal
	.include "../../assembler/modules/provider_routes.i"
	.include "../../assembler/modules/provider_prefix.i"
	.endsection
	.section data, kind=data
Name	.byte "p.child.VALUE"
Folded	.byte "P.CHILD.value"
Alias	.byte "q.child.VALUE"
Child	.byte "p.child"
Parent	.byte "p"
Collision	.byte "dpvxzta.VALUE"
Partial	.byte "p.childish.VALUE"
	.endsection
	.section bss, kind=bss
	.align 4
Consumer	.res byte, provider.STATE_BYTES
Scope	.res byte, layout.BUFFER+records.NAME_BYTES
Entry	.res byte, records.ENTRY_BYTES
Scratch	.res byte, records.NAME_BYTES
Key	.res long, 1
	.endsection
	.endmodule
