; Output symbol occurrences collected by the selected assembly traversal.
; @opforge-owner: opforge.assembler.output.symbol_rows
	.module opforge.assembler.output.symbol_rows
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.numbers as numbers
	.use opforge.assembler.source.occurrences as prepared
	.use opforge.assembler.source.records as source
	.use opforge.assembler.values.values as values
	.use opforge.assembler.values.records as records
	.use opforge.assembler.layout.hunk_references as references
	.use opforge.packages.format as pkg
	.use opforge.vm.exprvm.runtime as exprvm
	.pub
SCOPE_NAMED = 0
SCOPE_ANONYMOUS = 1
SCOPE_ITERATION = 2
NAME_LIMIT = 255
PUBLIC_BIT = 0
WRITABLE_BIT = 1
UNPROVEN_FRAGMENT = $ffffffff
OBSERVE_DISPLAY_ADDRESS = 1
AFTER = 0
BEFORE = 1
SKIPPED = 2
Row	.struct
Name	.long ?  ; offset into the owned spelling arena
NameBytes	.long ?
Flags	.long ?  ; public and writable properties of the declaration
Value	.long ?
Fragment	.long ?  ; exact source slot+1, zero absolute
RecordOffset	.long ?  ; declaration selection is independent of Fragment
Id	.long ?
AnchorId	.long ?  ; exact base label ID when Fragment is proved
	.endstruct
ROW_SHIFT = 5
ROW_BYTES = Row.AnchorId+4
	.priv
BLOCK_BYTES = memory.Block.Used+4
OCCURRENCE_SHIFT = 4
Scope	.struct
Prefix	.long ?
Undo	.long ?
Kind	.long ?
	.endstruct
SCOPE_BYTES = Scope.Kind+4
	.pub
State	.struct
Occurrences	.long ?  ; borrowed prepared ordinal records
Spellings	.long ?  ; borrowed prepared spelling arena
ExactAnchors	.long ?  ; collect placement proof for an OFMA producer
Rows	.res BLOCK_BYTES
Names	.res BLOCK_BYTES
Active	.res BLOCK_BYTES  ; numeric ID -> row byte offset plus one
Undo	.res BLOCK_BYTES  ; IDs established inside the current iteration
Scopes	.res BLOCK_BYTES
Iterations	.long ?
Counter	.long ?
PrefixBytes	.long ?
Published	.long ?
Prefix	.res NAME_LIMIT+1
	.endstruct
STATE_BYTES = State.Prefix+NAME_LIMIT+1

	.section code, kind=code
; A0=State. D0/CCR=0. Invalidate published views before a new session.
invalidate	.block
	clr.l State.Published(a0)
	moveq #0, d0
	rts
	.bend  ; invalidate

; A0=State,D0=numeric ID count. D0/CCR=status; others preserved.
; Invalidate previous observations and clear active associations for a sweep.
begin	.block
	movem.l d1/a0-a1, -(sp)
	clr.l State.Published(a0)
	clr.l State.Rows+memory.Block.Used(a0)
	clr.l State.Names+memory.Block.Used(a0)
	clr.l State.Scopes+memory.Block.Used(a0)
	clr.l State.Undo+memory.Block.Used(a0)
	clr.l State.Iterations(a0)
	clr.l State.Counter(a0)
	clr.l State.PrefixBytes(a0)
	cmpi.l #memory.LIMIT/4, d0
	bhi.w bad
	lsl.l #2, d0
	move.l d0, d1
	lea State.Active(a0), a0
	jsr memory.reserve
	bne.w done
	move.l d1, memory.Block.Used(a0)
	lsr.l #2, d1
	beq.w done
	movea.l memory.Block.Pointer(a0), a1
clear
	clr.l (a1)+
	subq.l #1, d1
	bne.w clear
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; begin

; A0=State,A1=named component,D0=SCOPE_NAMED/SCOPE_ANONYMOUS/SCOPE_ITERATION,D1=name bytes.
; Anonymous entries supply their own name. D0/CCR=status; others preserved.
enter	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	move.l d0, d7
	move.l d1, d6
	cmpi.l #SCOPE_ITERATION, d7
	bhi.w bad
	move.l State.Scopes+memory.Block.Used(a5), d4
	lea State.Scopes(a5), a0
	move.l d4, d0
	addi.l #SCOPE_BYTES, d0
	jsr memory.reserve
	bne.w done
	tst.l d7
	beq.w measure
	; Generate the selected traversal's anonymous component.
	lea -32(sp), sp
	lea AnonymousName(pc), a0
	move.l (a0)+, (sp)
	move.w (a0)+, 4(sp)
	move.b (a0), 6(sp)
	lea 7(sp), a0
	moveq #0, d0
	move.l State.Counter(a5), d1
	cmpi.l #-1, d1
	beq.w counterReady
	addq.l #1, d1
counterReady
	move.l d1, State.Counter(a5)
	moveq #numbers.DECIMAL_BYTES, d2
	jsr numbers.decimal
	movea.l sp, a4
	move.l d1, d6
	addq.l #7, d6
measure
	tst.l d6
	beq.w badName
	cmpi.l #NAME_LIMIT, d6
	bhi.w badName
	move.l State.PrefixBytes(a5), d5
	move.l d5, d0
	add.l d6, d0
	addq.l #1, d0
	cmpi.l #NAME_LIMIT, d0
	bhi.w badName
	move.l d0, State.PrefixBytes(a5)
	movea.l State.Scopes+memory.Block.Pointer(a5), a0
	adda.l d4, a0
	move.l d5, Scope.Prefix(a0)
	move.l State.Undo+memory.Block.Used(a5), Scope.Undo(a0)
	move.l d7, Scope.Kind(a0)
	addi.l #SCOPE_BYTES, State.Scopes+memory.Block.Used(a5)
	cmpi.l #SCOPE_ITERATION, d7
	bne.w copyReady
	addq.l #1, State.Iterations(a5)
copyReady
	lea State.Prefix(a5, d5.l), a0
copy
	move.b (a4)+, (a0)+
	subq.l #1, d6
	bne.w copy
	move.b #'.', (a0)
	moveq #0, d0
	bra.w scratchDone
badName
	moveq #1, d0
scratchDone
	tst.l d7
	beq.w done
	lea 32(sp), sp
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; enter

; A0=State,D0=expected frame kind (SCOPE_NAMED also accepts SCOPE_ANONYMOUS).
; D0/CCR=status; others preserved. Rows survive iteration-local association rollback.
leave	.block
	movem.l d1-d4/a1-a3, -(sp)
	move.l State.Scopes+memory.Block.Used(a0), d1
	subi.l #SCOPE_BYTES, d1
	bcs.w bad
	movea.l State.Scopes+memory.Block.Pointer(a0), a1
	adda.l d1, a1
	move.l Scope.Kind(a1), d2
	cmpi.l #SCOPE_ITERATION, d2
	beq.w restore
	cmpi.l #SCOPE_ITERATION, d0
	beq.w bad
	bra.w pop
restore
	cmpi.l #SCOPE_ITERATION, d0
	bne.w bad
	subq.l #1, State.Iterations(a0)
	move.l State.Undo+memory.Block.Used(a0), d2
	move.l Scope.Undo(a1), d3
	move.l d3, State.Undo+memory.Block.Used(a0)
	movea.l State.Undo+memory.Block.Pointer(a0), a2
	movea.l State.Active+memory.Block.Pointer(a0), a3
restoreNext
	cmp.l d3, d2
	beq.w pop
	subq.l #4, d2
	move.l 0(a2, d2.l), d4
	clr.l 0(a3, d4.l)
	bra.w restoreNext
pop
	move.l Scope.Prefix(a1), State.PrefixBytes(a0)
	move.l d1, State.Scopes+memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a1-a3
	tst.l d0
	rts
	.bend  ; leave

; A0=State,A1=display leaf,D0=anchor ID,D1=id,D2=declaration offset,D3=flags,
; D4=value,D5=fragment,D6=name bytes. A zero name extent updates an existing
; association if present. D0/CCR=status; others preserved.
publishValue	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	move.l d0, -(sp)
	move.l d1, d7
	lsl.l #2, d1
	cmpi.l #3, d3
	bhi.w bad
	cmp.l State.Active+memory.Block.Used(a5), d1
	bhs.w bad
	movea.l State.Active+memory.Block.Pointer(a5), a6
	adda.l d1, a6
	move.l (a6), d0
	beq.w new
	subq.l #1, d0
	movea.l State.Rows+memory.Block.Pointer(a5), a0
	adda.l d0, a0
	move.l d4, Row.Value(a0)
	move.l d5, Row.Fragment(a0)
	move.l (sp), Row.AnchorId(a0)
	bra.w good
new
	tst.l d6
	beq.w good
	cmpi.l #NAME_LIMIT, d6
	bhi.w bad
	; A source-defined qualified name bypasses the current display prefix.
	move.l State.PrefixBytes(a5), d0
	movea.l a4, a3
	movea.l d6, a1
checkQualified
	cmpi.b #'.', (a3)+
	beq.w qualified
	subq.l #1, a1
	cmpa.w #0, a1
	bne.w checkQualified
	bra.w measure
qualified
	moveq #0, d0
measure
	movea.l d0, a3
	add.l d6, d0
	bsr.w reserveRow
	bne.w done
	tst.l State.Iterations(a5)
	beq.w appendSource
	lea State.Undo(a5), a0
	move.l memory.Block.Used(a0), d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l d1, (a1)
	addq.l #4, memory.Block.Used(a0)
appendSource
	move.l (sp), d0
	bsr.w appendRow
	move.l d1, (a6)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #4, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; publishValue

; A0=completed State,A1=full linked name,D1=name bytes,D2=visibility,
; D3=placed scalar value. D0/CCR=status; others preserved. Copies the
; borrowed name and appends without changing declaration associations.
appendLinked	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	move.l d1, d6
	move.l d3, d4
	move.l d2, d3
	cmpi.l #1, d3
	bhi.w bad
	tst.l State.Published(a5)
	beq.w bad
	move.l d6, d0
	bsr.w reserveRow
	bne.w done
	suba.l a3, a3
	moveq #-1, d0
	moveq #-1, d2
	moveq #-1, d7
	moveq #0, d5
	bsr.w appendRow
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; appendLinked

	.priv
; D0=total name bytes,A5=State. D0/CCR=status,clobbers A0. No publication.
reserveRow	.block
	tst.l d0
	beq.w bad
	cmpi.l #NAME_LIMIT, d0
	bhi.w bad
	lea State.Names(a5), a0
	add.l memory.Block.Used(a0), d0
	jsr memory.reserve
	bne.w done
	lea State.Rows(a5), a0
	move.l memory.Block.Used(a0), d0
	addi.l #ROW_BYTES, d0
	jsr memory.reserve
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; reserveRow

; Append to reserved rows and names. A3=prefix bytes,A4=leaf,A5=State,
; D0=anchor,D2=source,D3=flags,D4=value,D5=fragment,D6=leaf bytes,D7=id.
; Returns D1=row offset plus one. Clobbers D0/D6/A0-A2/A4 and CCR.
appendRow	.block
	move.l d0, -(sp)
	movea.l State.Names+memory.Block.Pointer(a5), a0
	move.l State.Names+memory.Block.Used(a5), d1
	adda.l d1, a0
	move.l a3, d0
	add.l d6, d0
	add.l d0, State.Names+memory.Block.Used(a5)
	lea State.Prefix(a5), a2
	movea.l a3, a1
	cmpa.w #0, a1
	beq.w copyLeaf
copyPrefix
	move.b (a2)+, (a0)+
	subq.l #1, a1
	cmpa.w #0, a1
	bne.w copyPrefix
copyLeaf
	move.b (a4)+, (a0)+
	subq.l #1, d6
	bne.w copyLeaf
	movea.l State.Rows+memory.Block.Pointer(a5), a0
	adda.l State.Rows+memory.Block.Used(a5), a0
	move.l d1, Row.Name(a0)
	move.l d0, Row.NameBytes(a0)
	move.l d3, Row.Flags(a0)
	move.l d4, Row.Value(a0)
	move.l d5, Row.Fragment(a0)
	move.l d2, Row.RecordOffset(a0)
	move.l d7, Row.Id(a0)
	move.l (sp), Row.AnchorId(a0)
	move.l State.Rows+memory.Block.Used(a5), d1
	addq.l #1, d1
	addi.l #ROW_BYTES, State.Rows+memory.Block.Used(a5)
	addq.l #4, sp
	rts
	.bend  ; appendRow

	.pub
; A0=State. D0/CCR=status; others preserved. Commit completed observations.
finish	.block
	tst.l State.Scopes+memory.Block.Used(a0)
	bne.w bad
	move.l #1, State.Published(a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; finish

; A0=State. D0/CCR=published row count, zero while uncommitted.
count	.block
	moveq #0, d0
	tst.l State.Published(a0)
	beq.w empty
	move.l State.Rows+memory.Block.Used(a0), d0
	lsr.l #ROW_SHIFT, d0
empty
	tst.l d0
	rts
	.bend  ; count

; A0=State,D1=ordinal. D0/CCR=status,A1=borrowed Row,A2=borrowed name.
; A new begin, execution or release invalidates both views.
raw	.block
	bsr.w count
	cmp.l d0, d1
	bhs.w bad
	move.l d1, d0
	lsl.l #ROW_SHIFT, d0
	movea.l State.Rows+memory.Block.Pointer(a0), a1
	adda.l d0, a1
	movea.l State.Names+memory.Block.Pointer(a0), a2
	adda.l Row.Name(a1), a2
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; raw

; A0=State. Release all owned storage. D0/CCR=0; others preserved.
release	.block
	movem.l d1/a0, -(sp)
	clr.l State.Published(a0)
	lea State.Rows(a0), a0
	moveq #4, d1
next
	jsr memory.release
	clr.l memory.Block.Used(a0)
	adda.w #BLOCK_BYTES, a0
	dbra d1, next
	moveq #0, d0
	movem.l (sp)+, d1/a0
	rts
	.bend  ; release
; A0=State. D0/CCR=anonymous entries during the completed traversal.
scopeCount	.block
	moveq #0, d0
	tst.l State.Published(a0)
	beq.w empty
	move.l State.Counter(a0), d0
empty
	tst.l d0
	rts
	.bend  ; scopeCount

; A0=State,D0=iteration 0 enter/1 exit. D0/CCR=status; others preserved.
observeIteration	.block
	tst.l d0
	bne.w exit
	moveq #SCOPE_ITERATION, d0
	bra.w enter
exit
	moveq #SCOPE_ITERATION, d0
	bra.w leave
	.bend  ; observeIteration

; A0=State,D0=record offset,D1=BEFORE/AFTER or SKIPPED.
; Visit lexical namespace carriers even when assembly skips a retained arm.
; D0/CCR=status; others preserved. Runtime iteration uses enter/leave directly.
scopes	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	move.l d1, d7
	bsr.w occurrenceRange
	movea.l a1, a4
	movea.l a2, a3
next
	cmpa.l a3, a4
	beq.w good
	moveq #0, d0
	move.w prepared.Occurrence.Reserved(a4), d0
	cmpi.w #SKIPPED, d7
	beq.w lexical
	andi.w #prepared.OCCURRENCE_BEFORE, d0
	cmp.w d7, d0
	bne.w advance
	bra.w role
lexical
	andi.w #prepared.OCCURRENCE_LEXICAL_SCOPE, d0
	beq.w advance
role
	moveq #0, d0
	move.b prepared.Occurrence.Role(a4), d0
	cmpi.b #prepared.NAMED_SCOPE, d0
	beq.w named
	cmpi.b #prepared.ANONYMOUS_SCOPE, d0
	beq.w anonymous
	cmpi.b #prepared.SCOPE_EXIT, d0
	beq.w exit
	bra.w advance
named
	movea.l a5, a0
	movea.l a4, a1
	bsr.w spelling
	bne.w done
	moveq #SCOPE_NAMED, d0
	bra.w enterScope
anonymous
	moveq #SCOPE_ANONYMOUS, d0
enterScope
	movea.l a5, a0
	bsr.w enter
	bne.w done
	bra.w advance
exit
	movea.l a5, a0
	moveq #SCOPE_NAMED, d0
	bsr.w leave
	bne.w done
advance
	adda.w #prepared.OCCURRENCE_BYTES, a4
	bra.w next
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; scopes

; A0=State,A1=successful declaration name token,A2=Context,A3=bounded token end,
; D0=offset,D1=exact current source slot+1 (zero ambient), D2=nonzero for a producer-proven absolute scalar.
; D0/CCR=status; others preserved. Never publishes synthetic/machinery IDs.
observe	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	movea.l a3, a4
	move.l d2, -(sp)
	move.l a2, -(sp)
	move.l d0, d7
	move.l d1, d5
	bsr.w occurrenceRange
	moveq #0, d6
	move.w source.NameToken.Id(a6), d6
	moveq #0, d3
	moveq #0, d4
next
	cmpa.l a2, a1
	beq.w existingUpdate
	cmpi.b #prepared.DECLARATION, prepared.Occurrence.Role(a1)
	bne.w advance
	cmp.w prepared.Occurrence.Id(a1), d6
	beq.w found
advance
	adda.w #prepared.OCCURRENCE_BYTES, a1
	bra.w next
found
	move.b prepared.Occurrence.Visibility(a1), d3
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, source.NAME_TOKEN_BYTES(a6)
	beq.w writable
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, source.NAME_TOKEN_BYTES(a6)
	bne.w readonly
writable
	bset #WRITABLE_BIT, d3
readonly
	bsr.w spelling
	bne.w done
	move.l d1, d4
	bra.w value
existingUpdate
	; A selected update may carry no new spelling; require an active source
	; row so iterator aliases and synthetic writes cannot create occurrences.
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, source.NAME_TOKEN_BYTES(a6)
	beq.w active
	cmpi.b #source.TOKEN_UPDATE_FIRST, source.NAME_TOKEN_BYTES(a6)
	blo.w good
	cmpi.b #source.TOKEN_UPDATE_LAST, source.NAME_TOKEN_BYTES(a6)
	bhi.w good
active
	move.l d6, d1
	bsr.w activeRow
	beq.w good
	suba.l a1, a1
value
	movea.l a1, a3
	movea.l (sp), a2  ; original assembly Context
	cmpi.l #OBSERVE_DISPLAY_ADDRESS, 4(sp)
	beq.w displayAddress
	movea.l pkg.Context.Values(a2), a0
	move.l d6, d0
	lsl.l #3, d0
	move.l exprvm.Value.Low(a0, d0.l), d2
	move.l d6, d0
	cmpi.b #5, source.NAME_TOKEN_BYTES(a6)
	beq.w publish
	moveq #0, d5
	movea.l pkg.Context.Owner(a2), a0
	cmpa.w #0, a0
	beq.w scalar
	move.l d2, -(sp)
	move.l d6, d1
	jsr values.getKind
	move.l d2, d1
	move.l (sp)+, d2
	tst.l d0
	bne.w done
	cmpi.l #values.STRUCT_TYPE, d1
	beq.w structType
	cmpi.l #values.ADDRESS_RECORD, d1
	beq.w recordBase
	tst.l d1
	beq.w scalar
	moveq #0, d2
	bra.w withoutAnchor
structType
	move.l d2, d1
	move.l d3, -(sp)  ; values.view uses D3 for descriptor bounds
	jsr values.view
	move.l (sp)+, d3
	tst.l d0
	bne.w done
	move.l values.StructRecord.Size(a1), d2
	bra.w withoutAnchor
recordBase
	move.l d3, -(sp)
	move.l d4, -(sp)
	move.l d2, d0
	jsr records.project
	move.l (sp)+, d4
	move.l (sp)+, d3
	tst.l d0
	bne.w done
	tst.l d5
	beq.w withoutAnchor
	moveq #-1, d5
	bra.w withoutAnchor
scalar
	tst.l 4(sp)
	bne.w withoutAnchor
	tst.l State.ExactAnchors(a5)
	beq.w withoutAnchor
	movem.l d2-d4/a3, -(sp)
	lea source.NAME_TOKEN_BYTES+1(a6), a0
	movea.l a4, a1
	bsr.w exactScalar
	movem.l (sp)+, d2-d4/a3
	bra.w publish
withoutAnchor
	moveq #-1, d0
	bra.w publish
displayAddress
	move.l pkg.Context.Pc(a2), d2
	move.l d6, d0
publish
	movea.l a5, a0
	movea.l a3, a1
	move.l d6, d1
	move.l d4, d6
	move.l d2, d4
	move.l d7, d2
	bsr.w publishValue
	bra.w done
good
	moveq #0, d0
done
	addq.l #8, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observe

	.priv
; A0=State,D0=record offset. A1/A2 bound the equal-offset range; other
; registers preserved. Lexical replay may rewind the stream, so seek by offset.
occurrenceRange	.block
	movem.l d1-d5/a0/a3, -(sp)
	suba.l a1, a1
	suba.l a2, a2
	movea.l State.Occurrences(a0), a3
	cmpa.w #0, a3
	beq.w done
	move.l memory.Block.Used(a3), d4
	lsr.l #OCCURRENCE_SHIFT, d4
	beq.w done
	movea.l memory.Block.Pointer(a3), a0
	moveq #0, d1
	move.l d4, d2
search
	cmp.l d2, d1
	beq.w start
	move.l d1, d3
	add.l d2, d3
	lsr.l #1, d3
	move.l d3, d5
	lsl.l #OCCURRENCE_SHIFT, d5
	cmp.l prepared.Occurrence.Offset(a0, d5.l), d0
	bhi.w raise
	move.l d3, d2
	bra.w search
raise
	move.l d3, d1
	addq.l #1, d1
	bra.w search
start
	lsl.l #OCCURRENCE_SHIFT, d1
	lsl.l #OCCURRENCE_SHIFT, d4
	lea 0(a0, d1.l), a1
	movea.l a1, a2
	lea 0(a0, d4.l), a3
finish
	cmpa.l a3, a2
	beq.w done
	cmp.l prepared.Occurrence.Offset(a2), d0
	bne.w done
	adda.w #prepared.OCCURRENCE_BYTES, a2
	bra.w finish
done
	movem.l (sp)+, d1-d5/a0/a3
	rts
	.bend  ; occurrenceRange

; A0=State,A1=Occurrence. D0/CCR=status,A1=borrowed name,D1=length.
spelling	.block
	movem.l d2/a2, -(sp)
	movea.l State.Spellings(a0), a2
	cmpa.w #0, a2
	beq.w bad
	moveq #0, d1
	move.w prepared.Occurrence.Length(a1), d1
	beq.w bad
	move.l prepared.Occurrence.Spelling(a1), d2
	move.l d2, d0
	add.l d1, d0
	bcs.w bad
	cmp.l memory.Block.Used(a2), d0
	bhi.w bad
	movea.l memory.Block.Pointer(a2), a1
	adda.l d2, a1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a2
	tst.l d0
	rts
	.bend  ; spelling

; A0=State,D1=id. D0/CCR=row offset+1 or zero,A1=borrowed Row if nonzero.
activeRow	.block
	move.l d1, d0
	lsl.l #2, d0
	cmp.l State.Active+memory.Block.Used(a0), d0
	bhs.w absent
	movea.l State.Active+memory.Block.Pointer(a0), a1
	move.l 0(a1, d0.l), d0
	beq.w absent
	movea.l State.Rows+memory.Block.Pointer(a0), a1
	adda.l d0, a1
	subq.l #1, a1
	rts
absent
	moveq #0, d0
	rts
	.bend  ; activeRow

; A0/A1/A2=wrapper/end/context, A5=State. D5=exact fragment or sentinel,
; D0=exact label ID when proven, otherwise unused.
; Absolute placement requires no address observations. A single affine base
; can use the already observed declaration. A selected forward alias with
; no published base and typed/compound section-only proofs use shared replay.
exactScalar	.block
	moveq #-1, d5
	move.w pkg.Context.Relocatable(a2), -(sp)
	move.w pkg.Context.ExpressionPolicy(a2), -(sp)
	move.l pkg.Context.Provenance(a2), -(sp)
	move.l pkg.Context.Kind(a2), -(sp)
	move.l pkg.Context.High(a2), -(sp)
	move.l a0, -(sp)
	move.w #1, pkg.Context.Relocatable(a2)
	ori.w #pkg.POSITION_OBSERVATION_POLICY, pkg.Context.ExpressionPolicy(a2)
	jsr references.geometryExpression
	movea.l (sp)+, a0
	tst.l d0
	beq.w absolute
	cmpi.l #references.STATUS_SECTION, d0
	bne.w done
	cmpi.w #1, d1
	bne.w done  ; logical section equality does not prove fragment cancellation
	jsr references.affineTarget
	cmpi.l #references.STATUS_SECTION, d0
	bne.w done
	movea.l a5, a0
	bsr.w activeRow
	beq.w done
	move.l Row.Fragment(a1), d5
	move.l Row.AnchorId(a1), d0
	bra.w done
absolute
	moveq #0, d5
done
	move.l (sp)+, pkg.Context.High(a2)
	move.l (sp)+, pkg.Context.Kind(a2)
	move.l (sp)+, pkg.Context.Provenance(a2)
	move.w (sp)+, pkg.Context.ExpressionPolicy(a2)
	move.w (sp)+, pkg.Context.Relocatable(a2)
	rts
	.bend  ; exactScalar

AnonymousName	.byte "__scope"
	.align 2
	.endsection
	.endmodule
