; Package-selected name uniqueness over syntax events, never semantic values.
; @opforge-owner: opforge.assembler.prepare.name_observations
	.module opforge.assembler.prepare.name_observations
	.cpu 68020
	.use opforge.vm.exvm.runtime as syntax
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.operand_binding as binding
	.use opforge.packages.format as package
	.include "../../packages/candidate_tables.i"
	.pub
CHILD_DISCARD = 0
CHILD_KEEP = 1
EVENT_LIMIT = 128
STACK_LIMIT = EVENT_LIMIT
Frame	.struct
Tape	.long ?
TapeBytes	.long ?
SourceBytes	.long ?
Lookup	.long ?
Context	.long ?
Scratch	.long ?
ScratchBytes	.long ?
Duplicate	.word ?
Reserved	.word ?
.endstruct
FRAME_BYTES = Frame.Reserved+2
	.priv
Work	.struct
Top	.word ?
Names	.word ?
Current	.long ?
CurrentBytes	.long ?
Before	.word ?
Keep	.word ?
Base	.long ?
Nodes	.res STACK_LIMIT*2
Spans	.res 2*EVENT_LIMIT*4
.endstruct
	.pub
SCRATCH_BYTES = Work.Spans+2*EVENT_LIMIT*4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=Frame. D0/CCR=status,D1=duplicate(0/1); other registers preserved.
; Lookup: A0=Context,D0/D1=packed start/end; D0=status,A1=borrow,D1=bytes.
; It preserves D2-D7/A0/A2-A6. Spelling borrows last through finish;
; their source owner never consumes or resolves a symbol.
observe	.block
	movem.l d2-d7/a0-a6, -(sp)
	bsr.w begin
	bne.w failed
	moveq #1, d1
	moveq #0, d2
	bsr.w add
	bne.w failed
	bsr.w finish
	bra.w done
failed
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observe

; A0=Frame. Reset one composed operand observation. Other registers preserved.
begin	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	clr.w Frame.Duplicate(a6)
	bsr.w workspace
	bne.w done
	clr.l Work.Top(a5)
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; begin

; A0=Frame,D1=KEEP1/DISCARD0,D2=packed-view base of this expression tape.
; Each child uses a fresh constructor stack. Failure restores accumulated names.
; Only the caller's existing operand owner supplies Tuple/wrapper composition.
add	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	clr.w Frame.Duplicate(a6)
	bsr.w workspace
	bne.w restored
	cmpi.w #EVENT_LIMIT, Work.Names(a5)
	bhi.w invalid
	move.w Work.Names(a5), Work.Before(a5)
	cmpi.l #1, d1
	bhi.w bad
	move.w d1, Work.Keep(a5)
	cmp.l Frame.SourceBytes(a6), d2
	bhi.w bad
	move.l d2, Work.Base(a5)
	clr.w Work.Top(a5)
	move.l Frame.TapeBytes(a6), d0
	beq.w bad
	cmpi.l #EVENT_LIMIT*syntax.SYNTAX_EVENT_BYTES, d0
	bhi.w bad
	movea.l Frame.Tape(a6), a4
	move.l a4, d1
	beq.w bad
	add.l d1, d0
	bcs.w bad
	movea.l d0, a3
next
	cmpa.l a3, a4
	beq.w complete
	move.l a3, d0
	sub.l a4, d0
	cmpi.l #syntax.SYNTAX_EVENT_BYTES, d0
	blo.w bad
	moveq #0, d4
	move.b syntax.SyntaxEvent.Kind(a4), d4
	moveq #0, d3
	move.b syntax.SyntaxEvent.Detail(a4), d3
	moveq #0, d5
	move.w syntax.SyntaxEvent.Arity(a4), d5
	moveq #0, d6
	move.w syntax.SyntaxEvent.Start(a4), d6
	moveq #0, d7
	move.w syntax.SyntaxEvent.End(a4), d7
	add.l Work.Base(a5), d6
	add.l Work.Base(a5), d7
	cmp.l d7, d6
	bhi.w bad
	cmp.l Frame.SourceBytes(a6), d7
	bhi.w bad
	bsr.w constructor
	bne.w bad
	moveq #0, d0
	move.w Work.Top(a5), d0
	cmp.l d0, d5
	bhi.w bad
	sub.l d5, d0
	move.w d0, Work.Top(a5)
	moveq #0, d2
	move.w Work.Names(a5), d2
	tst.l d5
	beq.w startReady
	add.l d0, d0
	lea Work.Nodes(a5), a0
	move.w 0(a0, d0.l), d2
startReady
	cmpi.w #syntax.SYNTAX_LIST, d4
	beq.w keep
	cmpi.w #syntax.SYNTAX_CALL, d4
	beq.w keep
	cmpi.w #syntax.SYNTAX_BINARY, d4
	bne.w discard
	cmpi.w #4, d3  ; package ExvmOperatorKind::Divide
	beq.w keep
discard
	move.w d2, Work.Names(a5)
keep
	cmpi.w #syntax.SYNTAX_REGISTER, d4
	bhi.w push
	cmp.l d7, d6
	beq.w bad
	moveq #0, d0
	move.w Work.Names(a5), d0
	cmpi.w #2*EVENT_LIMIT, d0
	bhs.w bad
	lsl.l #2, d0
	lea Work.Spans(a5), a0
	move.w d6, 0(a0, d0.l)
	move.w d7, 2(a0, d0.l)
	addq.w #1, Work.Names(a5)
push
	moveq #0, d0
	move.w Work.Top(a5), d0
	cmpi.w #STACK_LIMIT, d0
	bhs.w bad
	add.l d0, d0
	lea Work.Nodes(a5), a0
	move.w d2, 0(a0, d0.l)
	addq.w #1, Work.Top(a5)
	adda.w #syntax.SYNTAX_EVENT_BYTES, a4
	bra.w next
complete
	cmpi.w #1, Work.Top(a5)
	bne.w bad
	move.w Work.Before(a5), d0
	cmp.w Work.Nodes(a5), d0
	bne.w bad
	tst.w Work.Keep(a5)
	bne.w retained
	move.w Work.Before(a5), Work.Names(a5)
retained
	cmpi.w #EVENT_LIMIT, Work.Names(a5)
	bhi.w bad
	clr.w Work.Top(a5)
	moveq #0, d0
	bra.w done
bad
	move.w Work.Before(a5), Work.Names(a5)
	clr.w Work.Top(a5)
invalid
	moveq #1, d0
done
restored
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; add

; A0=Frame. Compare the retained names of all successfully added children.
; D0=status,D1=duplicate; other registers preserved. No source ownership escapes.
finish	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	clr.w Frame.Duplicate(a6)
	bsr.w workspace
	bne.w bad
	tst.w Work.Top(a5)
	bne.w bad
	cmpi.w #EVENT_LIMIT, Work.Names(a5)
	bhi.w bad
	moveq #0, d4
outer
	cmp.w Work.Names(a5), d4
	bhs.w unique
	move.l d4, d0
	bsr.w lookup
	bne.w bad
	move.l a1, Work.Current(a5)
	move.l d1, Work.CurrentBytes(a5)
	moveq #0, d5
inner
	cmp.w d4, d5
	bhs.w nextOuter
	move.l d5, d0
	bsr.w lookup
	bne.w bad
	cmp.l Work.CurrentBytes(a5), d1
	bne.w nextInner
	move.l d1, d2
	movea.l a1, a2
	movea.l Work.Current(a5), a0
compare
	moveq #0, d0
	moveq #0, d1
	move.b (a0)+, d0
	move.b (a2)+, d1
	cmpi.b #97, d0
	blo.w leftReady
	cmpi.b #122, d0
	bhi.w leftReady
	subi.b #32, d0
leftReady
	cmpi.b #97, d1
	blo.w rightReady
	cmpi.b #122, d1
	bhi.w rightReady
	subi.b #32, d1
rightReady
	cmp.b d0, d1
	bne.w nextInner
	subq.l #1, d2
	bne.w compare
	move.w #1, Frame.Duplicate(a6)
	bra.w good
nextInner
	addq.w #1, d5
	bra.w inner
nextOuter
	addq.w #1, d4
	bra.w outer
unique
good
	moveq #0, d1
	move.w Frame.Duplicate(a6), d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finish

	.priv
workspace	.block
	tst.w Frame.Reserved(a6)
	bne.w bad
	cmpi.l #65535, Frame.SourceBytes(a6)
	bhi.w bad
	move.l Frame.Scratch(a6), d0
	beq.w bad
	btst #0, d0
	bne.w bad
	cmpi.l #SCRATCH_BYTES, Frame.ScratchBytes(a6)
	blo.w bad
	movea.l d0, a5
	add.l Frame.ScratchBytes(a6), d0
	bcs.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; workspace

; Validate exact constructor arity/detail and metadata ranges, not source grammar.
constructor	.block
	cmpi.w #1, d4
	blo.w bad
	cmpi.w #syntax.SYNTAX_MEMBER, d4
	bhi.w bad
	moveq #0, d0
	moveq #0, d1
	move.w syntax.SyntaxEvent.NameStart(a4), d0
	move.w syntax.SyntaxEvent.NameEnd(a4), d1
	cmpi.w #syntax.SYNTAX_CALL, d4
	blo.w noMetadata
	cmpi.w #syntax.SYNTAX_INDEX, d4
	beq.w noMetadata
	add.l Work.Base(a5), d0
	add.l Work.Base(a5), d1
	cmp.l d1, d0
	bhs.w bad
	cmp.l d6, d0
	blo.w bad
	cmp.l d7, d1
	bhi.w bad
	bra.w shape
noMetadata
	or.l d1, d0
	bne.w bad
shape
	cmpi.w #syntax.SYNTAX_CURRENT, d4
	bhi.w composite
	or.l d5, d3
	bne.w bad
	bra.w good
composite
	cmpi.w #syntax.SYNTAX_UNARY, d4
	bne.w binary
	cmpi.w #1, d5
	bne.w bad
	cmpi.w #1, d3
	beq.w good
	cmpi.w #2, d3
	beq.w good
	cmpi.w #7, d3
	blo.w bad
	cmpi.w #10, d3
	bhi.w bad
	bra.w good
binary
	cmpi.w #syntax.SYNTAX_BINARY, d4
	bne.w range
	cmpi.w #2, d5
	bne.w bad
	cmpi.w #1, d3
	blo.w bad
	cmpi.w #6, d3
	bls.w good
	cmpi.w #9, d3
	blo.w bad
	cmpi.w #22, d3
	bhi.w bad
	bra.w good
range
	cmpi.w #syntax.SYNTAX_RANGE, d4
	bne.w ordinary
	cmpi.w #3, d3
	bhi.w bad
	moveq #2, d0
	btst #1, d3
	beq.w arity
	addq.w #1, d0
	bra.w arity
ordinary
	tst.w d3
	bne.w bad
	moveq #3, d0
	cmpi.w #syntax.SYNTAX_TERNARY, d4
	beq.w arity
	cmpi.w #syntax.SYNTAX_LIST, d4
	beq.w good
	cmpi.w #syntax.SYNTAX_CALL, d4
	beq.w good
	cmpi.w #syntax.SYNTAX_STRUCT, d4
	beq.w good
	moveq #1, d0
	cmpi.w #syntax.SYNTAX_INDEX, d4
	bne.w arity
	moveq #2, d0
arity
	cmp.w d0, d5
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; constructor

; D0=retained name ordinal. Callback views share this invocation lifetime.
lookup	.block
	lsl.l #2, d0
	lea Work.Spans(a5), a1
	moveq #0, d1
	move.w 2(a1, d0.l), d1
	move.w 0(a1, d0.l), d0
	movea.l Frame.Context(a6), a0
	movea.l Frame.Lookup(a6), a2
	move.l a2, d2
	beq.w bad
	jsr (a2)
	tst.l d0
	bne.w bad
	tst.l d1
	beq.w bad
	move.l a1, d0
	beq.w bad
	add.l d1, d0
	bcs.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; lookup

	.priv
DEMAND_PACKAGES = 8
DEMAND_KEYS = 16
DemandTable	.struct
Package	.long ?
Count	.long ?
Entries	.res DEMAND_KEYS*4
	.endstruct
DEMAND_BYTES = DemandTable.Entries+DEMAND_KEYS*4

	.pub
; A0=full validated immutable package. All registers and CCR preserved.
; The driver owns every registered pointer until clearDemand. Oversized or
; invalid tables take the checked scan and preserve its per-head diagnostics.
prepareDemand	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a5
	bsr.w findDemandTable
	beq.w done
	move.l DemandUsed, d0
	cmpi.l #DEMAND_PACKAGES*DEMAND_BYTES, d0
	bhs.w done
	lea DemandTables, a6
	adda.l d0, a6
	clr.l DemandTable.Count(a6)
	bsr.w demandRows
	bne.w done
row
	tst.l d5
	beq.w ready
	bsr.w rowDemand
	bne.w done
	tst.b d4
	beq.w advance
	bsr.w mergeDemand
	bne.w done
advance
	adda.w #package.ROW_BYTES, a3
	subq.l #1, d5
	bra.w row
ready
	move.l a5, DemandTable.Package(a6)
	addi.l #DEMAND_BYTES, DemandUsed
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; prepareDemand

; Retire all registered package borrows. Registers and CCR preserved.
clearDemand	.block
	move.w ccr, -(sp)
	clr.l DemandUsed
	move.w (sp)+, ccr
	rts
	.bend  ; clearDemand

; A0=admitted writer record,A1=validated package. D0/CCR=status,D1=mask.
; Read the union for this head/qualifier across all shape and state variants.
demand	.block
	movem.l a0-a2/a5, -(sp)
	movea.l a1, a5
	moveq #0, d0
	move.b source.RecordHeader.Length(a0), d0
	addq.l #1, d0
	cmpi.l #source.RECORD_HEADER_BYTES, d0
	blo.w bad
	movea.l a0, a1
	adda.l d0, a1
	jsr binding.instructionHead
	cmpi.l #1, d0
	beq.w empty
	tst.l d0
	bne.w bad
	moveq #0, d1
	move.w source.NameToken.Id(a0), d1
	swap d1
	moveq #0, d0
	move.b source.NameToken.Qualifier(a0), d0
	lsl.w #8, d0
	or.l d0, d1
	bsr.w findDemandTable
	bne.w scan
	bsr.w findDemand
	bne.w empty
	moveq #0, d1
	move.b -1(a2), d1
	moveq #0, d0
	bra.w done
scan
	bsr.w scanDemand
	bra.w done
empty
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, a0-a2/a5
	tst.l d0
	rts
	.bend  ; demand

	.priv
; A5=package. D0=0 and A1=registered table, or D0=1. CCR reflects D0.
findDemandTable	.block
	lea DemandTables, a1
	move.l DemandUsed, d0
next
	tst.l d0
	beq.w absent
	cmpa.l DemandTable.Package(a1), a5
	beq.w found
	adda.w #DEMAND_BYTES, a1
	subi.l #DEMAND_BYTES, d0
	bra.w next
found
	moveq #0, d0
	rts
absent
	moveq #1, d0
	rts
	.bend  ; findDemandTable

; A1=table,D1=key (high 24 bits). Success A2 points past the match.
findDemand	.block
	move.l d2, -(sp)
	move.l DemandTable.Count(a1), d2
	lea DemandTable.Entries(a1), a2
next
	tst.l d2
	beq.w absent
	move.l (a2)+, d0
	andi.l #$ffffff00, d0
	cmp.l d1, d0
	beq.w found
	subq.l #1, d2
	bra.w next
found
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d2
	rts
	.bend  ; findDemand

; A3=row,A6=unpublished table,D4=mask. D0/CCR=status. D1/A1/A2 scratch.
mergeDemand	.block
	movea.l a6, a1
	move.l package.Row.Name(a3), d1
	andi.l #$ffffff00, d1
	bsr.w findDemand
	bne.w insert
	or.b d4, -1(a2)
	bra.w good
insert
	cmpi.l #DEMAND_KEYS, DemandTable.Count(a6)
	bhs.w bad
	or.l d4, d1
	move.l d1, (a2)
	addq.l #1, DemandTable.Count(a6)
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; mergeDemand

; D1=checked head key,A5=package. Same result as demand.
scanDemand	.block
	movem.l d2-d7/a3-a4, -(sp)
	move.l d1, d6
	moveq #0, d7
	bsr.w demandRows
	bne.w bad
row
	tst.l d5
	beq.w good
	move.l package.Row.Name(a3), d0
	andi.l #$ffffff00, d0
	cmp.l d6, d0
	bne.w advance
	bsr.w rowDemand
	bne.w bad
	or.l d4, d7
advance
	adda.w #package.ROW_BYTES, a3
	subq.l #1, d5
	bra.w row
good
	move.l d7, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a3-a4
	rts
	.bend  ; scanDemand

; A5=package. A3=checked first row,D5=row count,D0/CCR=status.
demandRows	.block
	move.l package.Header.RowCount(a5), d5
	cmpi.l #65535, d5
	bhi.w bad
	move.l d5, d0
	mulu.w #package.ROW_BYTES, d0
	add.l package.Header.Rows(a5), d0
	bcs.w bad
	cmp.l package.Header.Bytes(a5), d0
	bhi.w bad
	movea.l a5, a3
	adda.l package.Header.Rows(a5), a3
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; demandRows

; A3=row,A5=package. D4=valid role mask,D0/CCR=status. D2/D3/A4 scratch.
rowDemand	.block
	move.l a0, -(sp)
	moveq #0, d4
	moveq #0, d3
	move.w package.Row.Detail(a3), d0
	cmp.w package.Header.DetailCount+2(a5), d0
	bhs.w bad
	.CANDIDATE_DETAIL a5, a3, a4, d0
	move.w package.Detail.RoleCount(a4), d3
	beq.w good
	cmpi.w #16, d3
	bhi.w bad
	move.l d3, d0
	mulu.w #package.LINK_BYTES, d0
	add.l package.Row.RoleInputs(a3), d0
	bcs.w bad
	cmp.l package.Header.Bytes(a5), d0
	bhi.w bad
	movea.l a5, a0
	adda.l package.Row.RoleInputs(a3), a0
role
	move.w (a0), d0
	cmp.w package.Header.ProjectionCount+2(a5), d0
	bhs.w bad
	.LINKED_PROJECTION a5, a0, a4, d0
	cmpi.b #package.PROJECTION_NAME_UNIQUENESS, package.Projection.Kind(a4)
	bne.w nextRole
	tst.w package.Projection.Class(a4)
	bne.w bad
	cmpi.l #1, package.Projection.Literal(a4)
	bhi.w bad
	cmpi.w #$ffff, package.Projection.ValueProgram(a4)
	bne.w bad
	tst.w package.Projection.Reserved(a4)
	bne.w bad
	moveq #0, d2
	move.b package.Projection.Operand(a4), d2
	cmpi.w #3, d2
	bhs.w bad
	bset d2, d4
nextRole
	addq.l #package.LINK_BYTES, a0
	subq.w #1, d3
	bne.w role
good
	moveq #0, d0
	movea.l (sp)+, a0
	rts
bad
	moveq #1, d0
	movea.l (sp)+, a0
	rts
	.bend  ; rowDemand

	.pub
; A0=cooked instruction,A1=NameFacts,D0=capacity. D0=status,D1=record bytes.
; Preflight before mutation; facts carry no identities or expression recipe.
append	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a3
	movea.l a1, a4
	move.l d0, d7
	moveq #0, d1
	moveq #0, d2
	move.b source.NameFacts.Valid(a4), d1
	move.b source.NameFacts.Duplicate(a4), d2
	jsr payloads.nameFactMasks
	bne.w bad
	moveq #0, d6
	move.b source.RecordHeader.Length(a3), d6
	addq.l #1, d6
	cmpi.l #source.RECORD_HEADER_BYTES, d6
	blo.w bad
	cmp.l d7, d6
	bhi.w bad
	tst.l d1
	beq.w unchanged
	movea.l a3, a1
	adda.l d6, a1
	jsr binding.instructionHead
	tst.l d0
	bne.w bad
	move.l d6, d0
	addq.l #source.NAME_FACTS_TOKEN_BYTES, d0
	cmpi.l #source.MAX_LINE, d0
	bhi.w bad
	cmp.l d7, d0
	bhi.w bad
	move.b #source.TOKEN_NAME_FACTS, (a1)+
	move.b source.NameFacts.Valid(a4), (a1)+
	move.b source.NameFacts.Duplicate(a4), (a1)+
	move.b #source.NAME_FACTS_TOKEN_BYTES, (a1)+
	move.l d0, d6
	subq.l #1, d0
	move.b d0, source.RecordHeader.Length(a3)
unchanged
	move.l d6, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; append
	.endsection
	.priv
	.section bss, kind=bss
DemandUsed	.res long, 1
DemandTables	.res byte, DEMAND_PACKAGES*DEMAND_BYTES
	.endsection
	.endmodule
