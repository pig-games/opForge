; Numeric runtime state lowered from the selected package STVM profile.
; @opforge-owner: opforge.assembler.layout.state
	.module opforge.assembler.layout.state
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.vm.prvm.abi as syntax
	.pub
HEADER_BYTES = 24
KEY_LIMIT = 255
DIRECTIVE_BYTES = 12
OPTION_BYTES = 16
RULE_BYTES = 24
WRITE_BYTES = 8
NAMED = 0
NO_OPERANDS = 1
POSITIONAL = 2
KEYED = 3
RULE_ALLOWED_BIT = 0
RULE_RANGE_BIT = 1
WRITE_SCALAR = 1
NO_REQUIRED_KEY = $ffff
GUARD_BYTES = 8
CLAUSE_BYTES = 12
ACTION_BYTES = 20
GUARD_ALLOWED = 0
GUARD_REFUSAL = 1
GUARD_MISMATCH = 2
GUARD_INVALID = 3
Header	.struct
Keys	.word ?
Directives	.word ?
Guards	.word ?
Actions	.word ?
Defaults	.long ?
DirectiveRows	.long ?
GuardRows	.long ?
ActionRows	.long ?
	.endstruct
Directive	.struct
Head	.word ?
Shape	.word ?
Options	.word ?
Reserved	.word ?
Rows	.long ?
	.endstruct
Option	.struct
Names	.word ?
Rules	.word ?
ScalarAtoms	.word ?
Reserved	.word ?
NameRows	.long ?
RuleRows	.long ?
	.endstruct
Rule	.struct
Names	.word ?
Flags	.word ?
RequiredKey	.word ?
Writes	.word ?
Minimum	.long ?
Maximum	.long ?
RequiredValue	.long ?
Payload	.long ?
	.endstruct
Write	.struct
Key	.word ?
Source	.word ?
Value	.long ?
	.endstruct
Guard	.struct
Clauses	.word ?
Reserved	.word ?
Rows	.long ?
	.endstruct
Clause	.struct
Key	.word ?
Values	.word ?
Failure	.word ?  ; zero mismatches; one records a diagnostic refusal
Reserved	.word ?
Rows	.long ?
	.endstruct
Action	.struct
Head	.word ?
Opcode	.byte ?
Length	.byte ?
Offset	.byte ?
Mask	.byte ?
Key	.word ?
Value	.long ?
RequiredKey	.word ?
Reserved	.word ?
RequiredValue	.long ?
	.endstruct
	.section bss, kind=bss
	.priv
Values	.res long, KEY_LIMIT
	.endsection
	.section code, kind=code
	.pub
; A2=readable package with validated outer header. D0/CCR=0 valid, 1 invalid.
; Preserves other registers. Validate every numeric table before execution.
validate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a2, a5
	bsr.w locate
	bne.w bad
	move.l a4, d0
	beq.w rows
	cmpi.w #KEY_LIMIT, Header.Keys(a4)
	bhi.w bad
	moveq #0, d1
	move.w Header.Keys(a4), d1
	lsl.l #2, d1
	move.l Header.Defaults(a4), d0
	bsr.w span
	bne.w bad
	moveq #0, d1
	move.w Header.Directives(a4), d1
	mulu.w #DIRECTIVE_BYTES, d1
	move.l Header.DirectiveRows(a4), d0
	bsr.w span
	bne.w bad
	movea.l a3, a0
	moveq #0, d7
	move.w Header.Directives(a4), d7
directives
	tst.w d7
	beq.w guards
	move.w Directive.Head(a0), d0
	cmp.w package.Header.NameCount(a5), d0
	bhs.w bad
	bsr.w validateDirective
	bne.w bad
	adda.w #DIRECTIVE_BYTES, a0
	subq.w #1, d7
	bra.w directives
guards
	moveq #0, d1
	move.w Header.Guards(a4), d1
	mulu.w #GUARD_BYTES, d1
	move.l Header.GuardRows(a4), d0
	bsr.w span
	bne.w bad
	movea.l a3, a0
	moveq #0, d7
	move.w Header.Guards(a4), d7
guardLoop
	tst.w d7
	beq.w actions
	tst.w Guard.Reserved(a0)
	bne.w bad
	moveq #0, d5
	move.w Guard.Clauses(a0), d5
	beq.w bad
	move.l d5, d1
	mulu.w #CLAUSE_BYTES, d1
	move.l Guard.Rows(a0), d0
	bsr.w span
	bne.w bad
	movea.l a3, a1
clauseLoop
	tst.w Clause.Reserved(a1)
	bne.w bad
	cmpi.w #1, Clause.Failure(a1)
	bhi.w bad
	move.w Clause.Key(a1), d0
	cmp.w Header.Keys(a4), d0
	bhs.w bad
	moveq #0, d1
	move.w Clause.Values(a1), d1
	beq.w bad
	lsl.l #2, d1
	move.l Clause.Rows(a1), d0
	bsr.w span
	bne.w bad
	adda.w #CLAUSE_BYTES, a1
	subq.w #1, d5
	bne.w clauseLoop
	adda.w #GUARD_BYTES, a0
	subq.w #1, d7
	bra.w guardLoop
actions
	moveq #0, d7
	move.w Header.Actions(a4), d7
	move.l d7, d1
	mulu.w #ACTION_BYTES, d1
	move.l Header.ActionRows(a4), d0
	bsr.w span
	bne.w bad
actionLoop
	tst.w d7
	beq.w rows
	move.w Action.Head(a3), d0
	cmp.w package.Header.NameCount(a5), d0
	bhs.w bad
	move.w Action.Key(a3), d0
	cmp.w Header.Keys(a4), d0
	bhs.w bad
	move.b Action.Offset(a3), d0
	cmp.b Action.Length(a3), d0
	bhs.w bad
	tst.b Action.Mask(a3)
	bne.w maskedAction
	tst.b d0
	bne.w bad
	bra.w actionRequirement
maskedAction
	tst.b d0
	beq.w bad
actionRequirement
	tst.w Action.Reserved(a3)
	bne.w bad
	move.w Action.RequiredKey(a3), d0
	cmpi.w #NO_REQUIRED_KEY, d0
	beq.w actionNext
	cmp.w Header.Keys(a4), d0
	bhs.w bad
actionNext
	adda.w #ACTION_BYTES, a3
	subq.w #1, d7
	bra.w actionLoop
rows
	moveq #0, d6
	move.l a4, d0
	beq.w guardCountReady
	move.w Header.Guards(a4), d6
guardCountReady
	move.l package.Header.DetailCount(a5), d7
	cmpi.l #65535, d7
	bhi.w bad
	move.l d7, d1
	mulu.w #package.DETAIL_BYTES, d1
	move.l package.Header.Details(a5), d0
	cmpi.l #package.HEADER_BYTES, d0
	blo.w bad
	add.l d0, d1
	bcs.w bad
	cmp.l package.Header.RuntimeBytes(a5), d1
	bhi.w bad
	lea 0(a5, d0.l), a0
detailLoop
	tst.l d7
	beq.w ok
	cmp.w package.Detail.StateGuard(a0), d6
	blo.w bad
	adda.w #package.DETAIL_BYTES, a0
	subq.l #1, d7
	bra.w detailLoop
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; validate

; A2=validated package. Restore defaults for every ordered record sweep.
; D0/CCR=status; other registers preserved. No source or package string lookup.
reset	.block
	movem.l d1-d2/a0-a6, -(sp)
	bsr.w locate
	bne.w bad
	move.l a4, d0
	beq.w ok
	moveq #0, d1
	move.w Header.Keys(a4), d1
	beq.w ok
	movea.l a4, a0
	adda.l Header.Defaults(a4), a0
	lea Values, a1
copy
	move.l (a0)+, (a1)+
	subq.w #1, d1
	bne.w copy
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a6
	tst.l d0
	rts
	.bend  ; reset

; D0.W=head ID,A2=validated package. D0=0 found,A0=directive row; 2 absent.
; Preserves other registers except A0; CCR=D0.
find	.block
	movem.l d1-d3/a3-a6, -(sp)
	move.w d0, d3
	bsr.w locate
	bne.w bad
	move.l a4, d0
	beq.w absent
	moveq #0, d2
	move.w Header.Directives(a4), d2
	movea.l a4, a0
	adda.l Header.DirectiveRows(a4), a0
next
	tst.w d2
	beq.w absent
	cmp.w Directive.Head(a0), d3
	beq.w found
	adda.w #DIRECTIVE_BYTES, a0
	subq.w #1, d2
	bra.w next
found
	moveq #0, d0
	bra.w done
absent
	moveq #2, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a3-a6
	tst.l d0
	rts
	.bend  ; find

; D0.W=head,A2=validated package. D0/CCR=0 no action,1 action,2 invalid.
; Used before private admission, where the committed encoding is still unknown.
mayChange	.block
	movem.l d1-d3/a0/a3-a6, -(sp)
	move.w d0, d3
	bsr.w locateActions
	bne.w invalid
scan
	tst.w d1
	beq.w absent
	cmp.w Action.Head(a3), d3
	beq.w found
	adda.w #ACTION_BYTES, a3
	subq.w #1, d1
	bra.w scan
found
	moveq #1, d0
	bra.w done
invalid
	moveq #2, d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0/a3-a6
	tst.l d0
	rts
	.bend  ; mayChange

; A0=accepted output bytes,A2=validated package,D0.W=head,D1=length,
; D2.W=unresolved scalar. D0/CCR=0 accepted,1 needs sizing replay,2 invalid.
; An unresolved placeholder must not write state, even if its bits match.
commitInstruction	.block
	movem.l d1-d6/a0-a6, -(sp)
	move.w d0, d3
	move.l d1, d4
	bsr.w locateActions
	bne.w invalid
	lea Values, a4
scan
	tst.w d1
	beq.w done
	cmp.w Action.Head(a3), d3
	bne.w advance
	moveq #0, d5
	move.b Action.Length(a3), d5
	cmp.l d5, d4
	bne.w advance
	move.b (a0), d5
	cmp.b Action.Opcode(a3), d5
	bne.w advance
	moveq #0, d5
	move.w Action.RequiredKey(a3), d5
	cmpi.w #NO_REQUIRED_KEY, d5
	beq.w available
	lsl.w #2, d5
	move.l 0(a4, d5.w), d6
	cmp.l Action.RequiredValue(a3), d6
	bne.w advance
available
	tst.w d2
	bne.w deferred
	tst.b Action.Mask(a3)
	beq.w write
	moveq #0, d5
	move.b Action.Offset(a3), d5
	move.b 0(a0, d5.w), d6
	and.b Action.Mask(a3), d6
	beq.w advance
write
	moveq #0, d5
	move.w Action.Key(a3), d5
	lsl.w #2, d5
	move.l Action.Value(a3), 0(a4, d5.w)
advance
	adda.w #ACTION_BYTES, a3
	subq.w #1, d1
	bra.w scan
deferred
	moveq #1, d0
	bra.w done
invalid
	moveq #2, d0
done
	movem.l (sp)+, d1-d6/a0-a6
	tst.l d0
	rts
	.bend  ; commitInstruction

	.include "state_directive_apply.i"

; D0.W=one-based guard (zero unguarded),A2=validated package.
; D0/CCR=0 allowed,1 diagnostic refusal,2 mismatch,3 invalid; others preserved.
check	.block
	movem.l d1-d4/a0-a6, -(sp)
	moveq #0, d3
	move.w d0, d3
	beq.w ok
	bsr.w locate
	bne.w bad
	move.l a4, d0
	beq.w bad
	cmp.w Header.Guards(a4), d3
	bhi.w bad
	subq.w #1, d3
	mulu.w #GUARD_BYTES, d3
	movea.l a4, a0
	adda.l Header.GuardRows(a4), a0
	adda.l d3, a0
	moveq #0, d4
	move.w Guard.Clauses(a0), d4
	movea.l a4, a5
	adda.l Guard.Rows(a0), a5
checkClause
	moveq #0, d1
	move.w Clause.Key(a5), d1
	lsl.l #2, d1
	lea Values, a1
	move.l 0(a1, d1.l), d3
	moveq #0, d2
	move.w Clause.Values(a5), d2
	movea.l a4, a0
	adda.l Clause.Rows(a5), a0
next
	cmp.l (a0)+, d3
	beq.w matched
	subq.w #1, d2
	bne.w next
	tst.w Clause.Failure(a5)
	bne.w refused
	moveq #GUARD_MISMATCH, d0
	bra.w done
matched
	adda.w #CLAUSE_BYTES, a5
	subq.w #1, d4
	bne.w checkClause
ok
	moveq #GUARD_ALLOWED, d0
	bra.w done
refused
	moveq #GUARD_REFUSAL, d0
	bra.w done
bad
	moveq #GUARD_INVALID, d0
done
	movem.l (sp)+, d1-d4/a0-a6
	tst.l d0
	rts
	.bend  ; check

; D0.W=slot,A2=validated package. D0/CCR=status,D1=active scalar.
; Use the active state owner and the same key bounds as directive writes.
read	.block
	movem.l d2/a0/a3-a4/a6, -(sp)
	moveq #0, d2
	move.w d0, d2
	cmpi.w #KEY_LIMIT, d2
	bhs.w bad
	bsr.w locate
	bne.w bad
	move.l a4, d0
	beq.w bad
	cmp.w Header.Keys(a4), d2
	bhs.w bad
	lea Values, a0
	lsl.w #2, d2
	move.l 0(a0, d2.w), d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a0/a3-a4/a6
	tst.l d0
	rts
	.bend  ; read
	.priv
	.include "state_directives.i"

; A2=validated package. D0/CCR=status,D1=count,A3=rows.
locateActions	.block
	moveq #0, d1
	tst.l package.Header.StatePlan(a2)
	beq.w absent
	bsr.w locate
	bne.w done
	moveq #0, d1
	move.w Header.Actions(a4), d1
	movea.l a4, a3
	adda.l Header.ActionRows(a4), a3
absent
	moveq #0, d0
done
	rts
	.bend  ; locateActions

; A2=outer package. A4=plan or zero,A6=end; D0/CCR=status.
; D1/A3 clobbered. The state block is within the retained runtime region.
locate	.block
	move.l package.Header.RuntimeBytes(a2), d0
	cmp.l package.Header.Bytes(a2), d0
	bhi.w bad
	move.l package.Header.StatePlan(a2), d0
	move.l package.Header.StatePlanBytes(a2), d1
	tst.l d0
	bne.w present
	tst.l d1
	bne.w bad
	suba.l a4, a4
	moveq #0, d0
	rts
present
	cmpi.l #package.HEADER_BYTES, d0
	blo.w bad
	btst #0, d0
	bne.w bad
	cmpi.l #HEADER_BYTES, d1
	blo.w bad
	add.l d0, d1
	bcs.w bad
	cmp.l package.Header.RuntimeBytes(a2), d1
	bhi.w bad
	lea 0(a2, d0.l), a4
	lea 0(a2, d1.l), a6
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; locate

; D0=plan offset,D1=length,A4=plan,A6=end. A3=span, D0/CCR=status.
; Preserves D1; rejects wrapped and out-of-region ranges.
span	.block
	cmpi.l #HEADER_BYTES, d0
	blo.w bad
	movea.l a4, a3
	adda.l d0, a3
	move.l a3, d0
	cmp.l a4, d0
	blo.w bad
	add.l d1, d0
	bcs.w bad
	cmp.l a6, d0
	bhi.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; span
	.endsection
	.endmodule
