; Adapter proof starts at owned TKVM records, not tokenizer source scanning.
	.module main
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.language.statement_facets as adapter
	.use opforge.assembler.language.statement_heads as heads
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_facets as facets
	.priv
CaseHeader	.struct
Fault	.long ?
Budget	.long ?
ViewCapacity	.long ?
NameCapacity	.long ?
ArenaCapacity	.long ?
WorkspaceCapacity	.long ?
Count	.long ?
TokenBytes	.long ?  ; declared input capacity; fixture still carries Count rows
LexemeBytes	.long ?
IdsBytes	.long ?
	.endstruct
CASE_HEADER_BYTES = CaseHeader.IdsBytes+4
Result	.struct
Status	.long ?
Views	.long ?
Arena	.long ?
	.endstruct
RESULT_BYTES = Result.Arena+4
TOKEN_BYTES = 20
VIEW_BYTES = 64*abi.TOKEN_BYTES
NAME_BYTES = 64*2
ARENA_BYTES = 8192
WORKSPACE_BYTES = 16384
SENTINEL = $a5a5a5a5
FAULT_VIEW_WORKSPACE = 1
FAULT_ARENA_INPUT = 2
FAULT_ODD_VIEW = 3
FAULT_NAME_VIEW = 4
FAULT_FRAME_VIEW = 5
FAULT_PARTIAL_OVERLAP = 6
SHARED_IDS = 7
EMPTY_LEXEMES = 8
EMPTY_NAMES = 9
	.pub
	.section entry, kind=code
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l #20, ReturnCode
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	tst.l d0
	beq.w done
	move.l d0, DosBase
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #dos.MODE_NEW_FILE, d2
	jsr dos.OPEN(a6)
	move.l d0, OutputHandle
	beq.w closeLibrary
	jsr cases
	move.l d0, ReturnCode
	movea.l DosBase, a6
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
cases	.block
	move.l #Fixture, Cursor
	moveq #4, d0
	bsr.w take
	bne.w fail
	move.l (a0), d7
	bmi.w fail
	moveq #4, d0
	bsr.w take
	bne.w fail
	move.l (a0), d0
	bsr.w padded
	bne.w fail
	move.l a0, PackagePtr
	lea Cache, a1
	jsr heads.configure
	bne.w fail
	bsr.w checksum
	move.l d0, InputChecksum
next
	tst.l d7
	beq.w exhausted
	moveq #CASE_HEADER_BYTES, d0
	bsr.w take
	bne.w fail
	movea.l a0, a4
	move.l CaseHeader.Count(a4), d0
	cmpi.l #65, d0
	bhi.w fail
	mulu.w #TOKEN_BYTES, d0
	bsr.w take
	bne.w fail
	move.l a0, TokenPtr
	move.l CaseHeader.LexemeBytes(a4), d0
	bsr.w padded
	bne.w fail
	move.l a0, LexemePtr
	move.l CaseHeader.Count(a4), d0
	add.l d0, d0
	bsr.w take
	bne.w fail
	move.l a0, IdsPtr
	cmpi.l #VIEW_BYTES, CaseHeader.ViewCapacity(a4)
	bhi.w fail
	cmpi.l #NAME_BYTES, CaseHeader.NameCapacity(a4)
	bhi.w fail
	cmpi.l #ARENA_BYTES, CaseHeader.ArenaCapacity(a4)
	bhi.w fail
	cmpi.l #WORKSPACE_BYTES, CaseHeader.WorkspaceCapacity(a4)
	bhi.w fail
	lea Views, a0
	move.l #VIEW_BYTES+NAME_BYTES+ARENA_BYTES, d0
	bsr.w fill
	bsr.w invoke
	move.l d0, ResultData+Result.Status
	move.l Request+adapter.Frame.ViewCount, ResultData+Result.Views
	move.l Request+adapter.Frame.ArenaUsed, ResultData+Result.Arena
	moveq #0, d4
	moveq #0, d5
	moveq #0, d6
	tst.l d0
	bne.w rejected
	move.l Request+adapter.Frame.ViewCount, d4
	cmp.l CaseHeader.Count(a4), d4
	bne.w fail
	move.l d4, d5
	add.l d5, d5
	lsl.l #5, d4
	move.l Request+adapter.Frame.ArenaUsed, d6
	cmp.l CaseHeader.ArenaCapacity(a4), d6
	bhi.w fail
	bra.w guarded
rejected
	cmpi.l #SENTINEL, Request+adapter.Frame.ViewCount
	bne.w fail
	cmpi.l #SENTINEL, Request+adapter.Frame.ArenaUsed
	bne.w fail
guarded
	lea Views, a0
	adda.l d4, a0
	move.l #VIEW_BYTES, d0
	sub.l d4, d0
	bsr.w guard
	bne.w fail
	lea Names, a0
	adda.l d5, a0
	move.l #NAME_BYTES, d0
	sub.l d5, d0
	bsr.w guard
	bne.w fail
	lea Arena, a0
	adda.l d6, a0
	move.l #ARENA_BYTES, d0
	sub.l d6, d0
	bsr.w guard
	bne.w fail
	lea ResultData, a0
	moveq #RESULT_BYTES, d0
	bsr.w writeSpan
	bne.w fail
	lea Views, a0
	move.l d4, d0
	bsr.w writeSpan
	bne.w fail
	lea Names, a0
	move.l d5, d0
	bsr.w writeSpan
	bne.w fail
	lea Arena, a0
	move.l d6, d0
	bsr.w writeSpan
	bne.w fail
	subq.l #1, d7
	bra.w next
exhausted
	; Even reconfiguring the same capsule must forget the prior render table.
	lea Cache, a1
	tst.l heads.Cache.RenderOffset(a1)
	beq.w fail
	movea.l PackagePtr, a0
	jsr heads.configure
	bne.w fail
	tst.l heads.Cache.RenderOffset(a1)
	bne.w fail
	; The immutable fixture is checked once after all cases, avoiding repeated
	; scans of the generated capsule. Every output tail is checked per case.
	bsr.w checksum
	cmp.l InputChecksum, d0
	bne.w fail
	movea.l Cursor, a0
	lea FixtureEnd, a1
	cmpa.l a1, a0
	bne.w fail
	moveq #0, d0
	rts
fail
	moveq #20, d0
	rts
	.bend  ; cases

; A4=fixture header. D0=adapter status; other registers preserved.
invoke	.block
	movem.l a0, -(sp)
	lea Request, a0
	move.l PackagePtr, adapter.Frame.Package(a0)
	move.l TokenPtr, adapter.Frame.Tokens(a0)
	move.l CaseHeader.TokenBytes(a4), adapter.Frame.TokenBytes(a0)
	move.l CaseHeader.Count(a4), adapter.Frame.Count(a0)
	move.l LexemePtr, adapter.Frame.Lexemes(a0)
	move.l CaseHeader.LexemeBytes(a4), adapter.Frame.LexemeBytes(a0)
	move.l IdsPtr, adapter.Frame.Ids(a0)
	move.l CaseHeader.IdsBytes(a4), adapter.Frame.IdsBytes(a0)
	move.l #Views, adapter.Frame.Views(a0)
	move.l CaseHeader.ViewCapacity(a4), adapter.Frame.ViewCapacity(a0)
	move.l #Names, adapter.Frame.Names(a0)
	move.l CaseHeader.NameCapacity(a4), adapter.Frame.NameCapacity(a0)
	move.l #Arena, adapter.Frame.Arena(a0)
	move.l CaseHeader.ArenaCapacity(a4), adapter.Frame.ArenaCapacity(a0)
	move.l #Workspace, adapter.Frame.Workspace(a0)
	move.l CaseHeader.WorkspaceCapacity(a4), adapter.Frame.WorkspaceBytes(a0)
	move.l #Budget, adapter.Frame.Budget(a0)
	move.l CaseHeader.Budget(a4), Budget
	move.l #SENTINEL, adapter.Frame.ViewCount(a0)
	move.l #SENTINEL, adapter.Frame.ArenaUsed(a0)
	cmpi.l #FAULT_VIEW_WORKSPACE, CaseHeader.Fault(a4)
	bne.w arenaFault
	move.l #Workspace, adapter.Frame.Views(a0)
arenaFault
	cmpi.l #FAULT_ARENA_INPUT, CaseHeader.Fault(a4)
	bne.w oddFault
	move.l LexemePtr, adapter.Frame.Arena(a0)
oddFault
	cmpi.l #FAULT_ODD_VIEW, CaseHeader.Fault(a4)
	bne.w nameFault
	move.l #Views, adapter.Frame.Views(a0)
	addq.l #1, adapter.Frame.Views(a0)
nameFault
	cmpi.l #FAULT_NAME_VIEW, CaseHeader.Fault(a4)
	bne.w frameFault
	move.l #Views, adapter.Frame.Names(a0)
frameFault
	cmpi.l #FAULT_FRAME_VIEW, CaseHeader.Fault(a4)
	bne.w partial
	move.l #Request, adapter.Frame.Views(a0)
partial
	cmpi.l #FAULT_PARTIAL_OVERLAP, CaseHeader.Fault(a4)
	bne.w sharedIds
	subq.l #2, adapter.Frame.Names(a0)
sharedIds
	cmpi.l #SHARED_IDS, CaseHeader.Fault(a4)
	bne.w emptyLexemes
	move.l LexemePtr, adapter.Frame.Ids(a0)
emptyLexemes
	cmpi.l #EMPTY_LEXEMES, CaseHeader.Fault(a4)
	bne.w emptyNames
	move.l #Views+2, adapter.Frame.Lexemes(a0)
emptyNames
	cmpi.l #EMPTY_NAMES, CaseHeader.Fault(a4)
	bne.w ready
	move.l #Views+2, adapter.Frame.Names(a0)
ready
	; Require identical status and work charge even for short budgets and
	; rejected packets. The live Rust oracle checks the cached output below.
	jsr adapter.prepare
	move.l d0, -(sp)
	move.l Budget, -(sp)
	lea Views, a0
	move.l #VIEW_BYTES+NAME_BYTES+ARENA_BYTES, d0
	bsr.w fill
	lea Request, a0
	move.l CaseHeader.Budget(a4), Budget
	move.l #SENTINEL, adapter.Frame.ViewCount(a0)
	move.l #SENTINEL, adapter.Frame.ArenaUsed(a0)
	move.l a1, -(sp)
	lea Cache, a1
	jsr adapter.prepareCached
	movea.l (sp)+, a1
	cmp.l 4(sp), d0
	bne.w mismatch
	move.l Budget, d0
	cmp.l (sp), d0
	bne.w mismatch
	move.l 4(sp), d0
	bsr.w checkBorrow
	bne.w mismatch
	addq.l #4, sp
	move.l (sp)+, d0
	movem.l (sp)+, a0
	rts
mismatch
	addq.l #8, sp
	moveq #-1, d0
	movem.l (sp)+, a0
	rts
	.bend  ; invoke

; A0=Request, A4=case header, D0=expected status. Repeat every fixture with
; borrowed invocation spans. Compare status, work charge, atomicity and bytes
; against the published path before handing its output to the Rust oracle.
; D0/CCR=zero on agreement. Other registers preserved.
checkBorrow	.block
	movem.l d1-d6/a0-a2, -(sp)
	move.l d0, d6
	move.l Budget, d5
	move.l adapter.Frame.Views(a0), d1
	move.l adapter.Frame.Arena(a0), d2
	move.l adapter.Frame.ViewCount(a0), d3
	move.l adapter.Frame.ArenaUsed(a0), d4
	; Do not let the copied run supply valid scratch bytes or counts.
	lea Workspace, a0
	move.l #WORKSPACE_BYTES, d0
	bsr.w fill
	lea Request, a0
	move.l #SENTINEL, adapter.Frame.ViewCount(a0)
	move.l #SENTINEL, adapter.Frame.ArenaUsed(a0)
	move.l #SENTINEL, adapter.Frame.ValidationSteps(a0)
	move.l CaseHeader.Budget(a4), Budget
	lea Cache, a1
	jsr adapter.borrowInvocation
	cmp.l d6, d0
	bne.w fail
	cmp.l Budget, d5
	bne.w fail
	cmp.l adapter.Frame.ViewCount(a0), d3
	bne.w fail
	cmp.l adapter.Frame.ArenaUsed(a0), d4
	bne.w fail
	tst.l d6
	beq.w accepted
	cmpi.l #SENTINEL, adapter.Frame.ValidationSteps(a0)
	bne.w fail
	cmp.l adapter.Frame.Views(a0), d1
	bne.w fail
	cmp.l adapter.Frame.Arena(a0), d2
	bne.w fail
	bra.w valid
accepted
	; Repeat validation with exactly the published charge. Undercharging
	; must exhaust the cell, overcharging must leave a nonzero remainder.
	move.l adapter.Frame.ValidationSteps(a0), -(sp)
	movea.l sp, a2
	movea.l adapter.Frame.Arena(a0), a1
	movea.l adapter.Frame.Views(a0), a0
	move.l d3, d0
	move.l d4, d1
	jsr facets.validate
	or.l (sp)+, d0
	bne.w fail
	lea Request, a0
	movea.l adapter.Frame.Views(a0), a1
	cmpa.l #Workspace, a1
	bne.w fail
	lea Views, a2
	lsl.l #5, d3
	bra.w checkViews
view
	cmpm.b (a1)+, (a2)+
	bne.w fail
checkViews
	dbra d3, view
	movea.l adapter.Frame.Arena(a0), a1
	lea Arena, a2
	bra.w checkArena
literal
	cmpm.b (a1)+, (a2)+
	bne.w fail
checkArena
	dbra d4, literal
valid
	moveq #0, d0
	bra.w done
fail
	moveq #1, d0
done
	movem.l (sp)+, d1-d6/a0-a2
	rts
	.bend  ; checkBorrow

; A0/D0=buffer/bytes. Clobbers A0/D0/CCR.
fill	.block
next
	move.b #$a5, (a0)+
	subq.l #1, d0
	bne.w next
	rts
	.bend  ; fill
; A0/D0=unused buffer tail. D0/status/CCR; preserves other registers.
guard	.block
	movem.l a0, -(sp)
next
	tst.l d0
	beq.w valid
	cmpi.b #$a5, (a0)+
	bne.w fail
	subq.l #1, d0
	bra.w next
valid
	moveq #0, d0
	bra.w done
fail
	moveq #1, d0
done
	tst.l d0
	movem.l (sp)+, a0
	rts
	.bend  ; guard
; Detect fixture mutation in overlap failures; input is never intentionally written.
; D0=folded checksum; other registers preserved.
checksum	.block
	movem.l d1-d2/a0, -(sp)
	lea Fixture, a0
	move.l #FixtureEnd-Fixture, d2
	moveq #0, d0
next
	rol.l #5, d0
	moveq #0, d1
	move.b (a0)+, d1
	eor.l d1, d0
	subq.l #1, d2
	bne.w next
	movem.l (sp)+, d1-d2/a0
	rts
	.bend  ; checksum
; D0=nonnegative bytes. A0=bounded fixture span,D0=status/CCR; others preserved.
take	.block
	movem.l d1, -(sp)
	tst.l d0
	bmi.w invalid
	move.l #FixtureEnd, d1
	sub.l Cursor, d1
	cmp.l d1, d0
	bhi.w invalid
	movea.l Cursor, a0
	add.l d0, Cursor
	moveq #0, d0
	bra.w done
invalid
	moveq #1, d0
done
	tst.l d0
	movem.l (sp)+, d1
	rts
	.bend  ; take
; D0=raw bytes; consume its even-byte-padded fixture block. Same outputs as take.
padded	.block
	tst.l d0
	bmi.w invalid
	btst #0, d0
	beq.w ready
	addq.l #1, d0
ready
	bsr.w take
	rts
invalid
	moveq #1, d0
	rts
	.bend  ; padded
; A0/D0=output span. D0=status/CCR; others preserved. Exact partial-write loop.
writeSpan	.block
	movem.l d1-d5/a0-a6, -(sp)
	movea.l a0, a3
	move.l d0, d5
next
	tst.l d5
	beq.w valid
	movea.l DosBase, a6
	move.l OutputHandle, d1
	move.l a3, d2
	move.l d5, d3
	jsr dos.WRITE(a6)
	tst.l d0
	ble.w fail
	cmp.l d5, d0
	bhi.w fail
	adda.l d0, a3
	sub.l d0, d5
	bra.w next
valid
	moveq #0, d0
	bra.w done
fail
	moveq #1, d0
done
	tst.l d0
	movem.l (sp)+, d1-d5/a0-a6
	rts
	.bend  ; writeSpan
	.endsection
	.section data, kind=data
DosName
	.dos.libraryName
OutputName	.byte "Work:statement-facets-results.bin", 0
	.align 4
Fixture	.incbin "statement-facets-cases.bin"
FixtureEnd
	.endsection
	.section bss, kind=bss
	.align 4
DosBase	.res long, 1
OutputHandle	.res long, 1
ReturnCode	.res long, 1
Cursor	.res long, 1
PackagePtr	.res long, 1
TokenPtr	.res long, 1
LexemePtr	.res long, 1
IdsPtr	.res long, 1
InputChecksum	.res long, 1
Budget	.res long, 1
Cache	.res byte, heads.CACHE_BYTES
Request	.res byte, adapter.FRAME_BYTES
ResultData	.res byte, RESULT_BYTES
Views	.res byte, VIEW_BYTES
Names	.res byte, NAME_BYTES
Arena	.res byte, ARENA_BYTES
Workspace	.res byte, WORKSPACE_BYTES
	.endsection
	.output "statement-facets.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
