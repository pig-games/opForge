; Component proof of numeric registered-prefix selection. CLI covers hydration.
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
Module.Path = provider.Module.Path
Module.Length = provider.Module.Length
MODULE_BYTES = provider.MODULE_BYTES
MODULE_LIMIT = provider.MODULE_LIMIT
INVALID = 1
State.Modules = provider.State.Modules
State.Demand = provider.State.Demand
State.ResolveModule = provider.State.ResolveModule
State.FallbackModule = provider.State.FallbackModule
OK = 0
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
	lea Folded, a1
	moveq #13, d0
	bsr.w path
	bne.w bad
	move.l d1, Key
	move.l d1, d0
	bsr.w prefixFind
	bne.w bad
	cmpi.l #1, d4
	bne.w bad
	cmpi.l #4, d3
	bne.w bad
	; Appending a more specific registration invalidates the old directory.
	lea Consumer, a0
	moveq #2, d1
	moveq #8, d2
	jsr provider.add
	bne.w bad
	move.l Key, d0
	bsr.w prefixFind
	bne.w bad
	cmpi.l #7, d4
	bne.w bad
	cmpi.l #8, d3
	bne.w bad
	; A second local identity with the same folded path keeps the first winner.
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
	move.l Key, d0
	bsr.w prefixFind
	bne.w bad
	cmpi.l #8, d3
	bne.w bad
	cmpi.l #2, Consumer+provider.State.Demand+scope.DemandFrame.Module
	bne.w bad
	cmpi.l #2, Consumer+provider.State.FallbackModule
	bne.w bad
	; Force the numeric scan to use the same precedence as the hash directory.
	clr.l Consumer+provider.State.PrefixGeneration
	move.l Key, d0
	bsr.w prefixFind
	bne.w bad
	cmpi.l #8, d3
	bne.w bad
	; Only component boundaries can contribute a provider.
	lea Scope+layout.LEXICAL_STATE, a0
	lea Partial, a1
	moveq #16, d0
	bsr.w appendSpelling
	bne.w bad
	move.l #4, d0
	jsr lexical.namePath
	bne.w bad
	move.l d1, d0
	bsr.w prefixFind
	bne.w bad
	cmpi.l #1, d4
	bne.w bad
	cmpi.l #4, d3
	bne.w bad
	lea Scope+layout.LEXICAL_STATE, a0
	lea Alias, a1
	moveq #13, d0
	bsr.w appendSpelling
	bne.w bad
	move.l #5, d0
	jsr lexical.namePath
	bne.w bad
	move.l d1, d0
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
	tst.l Consumer+provider.State.PrefixIndex+memory.Block.Pointer
	bne.w releaseBad
	tst.l Consumer+provider.State.PrefixAttempt
	bne.w releaseBad
	tst.l Consumer+provider.State.PrefixGeneration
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
; A1/D0=query spelling. D1=interned path,D0/CCR=status.
path	.block
	lea Scope+layout.LEXICAL_STATE, a0
	moveq #0, d1
	moveq #0, d2
	jsr lexical.findBinding
	move.l d2, d1
	tst.l d0
	rts
	.bend  ; path
	.include "../../assembler/modules/provider_prefix.i"
	.endsection
	.section data, kind=data
Name	.byte "p.child.VALUE"
Folded	.byte "P.CHILD.value"
Alias	.byte "q.child.VALUE"
Child	.byte "p.child"
Parent	.byte "p"
Partial	.byte "p.childish.VALUE"
	.endsection
	.section bss, kind=bss
	.align 4
Consumer	.res byte, provider.STATE_BYTES
Scope	.res byte, layout.BUFFER+records.NAME_BYTES
Entry	.res byte, records.ENTRY_BYTES
Key	.res long, 1
	.endsection
	.endmodule
