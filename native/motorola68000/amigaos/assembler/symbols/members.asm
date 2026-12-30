; Bind lexical members using contextual forms supplied by the CPU package.
; @opforge-owner: opforge.assembler.symbols.members

	.module opforge.assembler.symbols.members
	.cpu 68020
	.use opforge.packages.format as package
	.include "../../packages/candidate_tables.i"
	.use opforge.assembler.source.records as writer
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.vm.tkvm.abi as tokenizer
	.priv
TOKEN_COMMA = tokenizer.KIND_COMMA
TOKEN_OPEN_PAREN = tokenizer.KIND_OPEN_PAREN
TOKEN_CLOSE_PAREN = tokenizer.KIND_CLOSE_PAREN
TOKEN_OPEN_BRACKET = tokenizer.KIND_OPEN_BRACKET
TOKEN_CLOSE_BRACKET = tokenizer.KIND_CLOSE_BRACKET
TOKEN_OPEN_BRACE = tokenizer.KIND_OPEN_BRACE
TOKEN_CLOSE_BRACE = tokenizer.KIND_CLOSE_BRACE
Local	.struct
BaseBytes	.long ?
Field	.word ?
Mnemonic	.word ?
Head	.long ?
Scope	.long ?
.endstruct
LOCAL_BYTES = Local.Scope+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=writer.Frame,A1=current TKVM token,A2=validated package,A3=lookup callback,
; A4=lexical scope.
; Lookup: A0/D0=bounded spelling,A1=writer context; D0=0 found/1 absent,
; D1=name,D2=qualifier,D3=dictionary roles; preserves D4-D7/A2-A6.
; Return D0=0 member/1 ordinary/2 invalid; D1=base ID,D2=field ID on member,
; D3=base qualifier on member,D2=0 otherwise. Preserves D4-D7/A2-A6;
; clobbers A0/A1; CCR=D0.
; Exact package register names retain priority. Capture rows and owned
; lexemes are never changed.
bind	.block
	movem.l d4-d7/a2-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	move.l a4, Local.Scope(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a6
	moveq #0, d5
	move.l writer.Token.Length(a4), d6
	cmpi.l #3, d6
	blo.w absent
	movea.l writer.Frame.Lexemes(a5), a2
	adda.l writer.Token.Offset(a4), a2
	move.l d6, d0
lastDot
	subq.l #1, d0
	beq.w absent
	cmpi.b #'.', 0(a2, d0.l)
	bne.w lastDot
	move.l d0, d5
	addq.l #1, d0
	cmp.l d6, d0
	bhs.w absent
	move.l d5, Local.BaseBytes(sp)
	movea.l a2, a0
	move.l d6, d0
	bsr.w lookup
	tst.l d0
	bne.w field
	btst #package.DICTIONARY_REGISTER_OR_NAMED_BIT, d3
	bne.w absent
field
	lea 1(a2, d5.l), a0
	move.l d6, d0
	sub.l d5, d0
	subq.l #1, d0
	bsr.w lookup
	tst.l d0
	bne.w absent
	btst #package.DICTIONARY_MEMBER_BIT, d3
	beq.w absent
	move.w d1, Local.Field(sp)
	movea.l writer.Frame.Tokens(a5), a0
	move.l writer.Frame.Count(a5), d7
	; Use the selected physical statement head, including after a label.
	; A values-only record or a shared dot head has no instruction roles.
	moveq #0, d0
	move.w writer.Frame.HeadToken(a5), d0
	sub.l d0, d7
	bcs.w absent
	cmpi.l #2, d7
	blo.w absent
	mulu.w #writer.TOKEN_BYTES, d0
	adda.l d0, a0
	cmpi.w #writer.TOKEN_NAME_MAX, writer.Token.Kind(a0)
	bhi.w absent
	tst.w writer.Token.Reserved(a0)
	bne.w absent
	movea.l a0, a1
	move.l writer.Token.Offset(a1), d0
	move.l writer.Frame.LexemeBytes(a5), d1
	sub.l d0, d1
	bcs.w invalid
	move.l writer.Token.Length(a1), d0
	cmp.l d1, d0
	bhi.w invalid
	movea.l writer.Frame.Lexemes(a5), a0
	adda.l writer.Token.Offset(a1), a0
	move.l a1, Local.Head(sp)
	bsr.w lookup
	tst.l d0
	bne.w absent
	move.w d1, Local.Mnemonic(sp)
	moveq #0, d6
	move.b d2, d6
	movea.l Local.Head(sp), a0
	adda.w #writer.TOKEN_BYTES, a0
	subq.l #1, d7
	moveq #0, d5  ; operand index
	moveq #0, d4  ; delimiter depth
	moveq #0, d3  ; tuple arity once the dotted token has been seen
operand
	cmpa.l a4, a0
	beq.w atToken
	tst.l d7
	beq.w absent
	move.w writer.Token.Kind(a0), d0
	cmpi.w #TOKEN_OPEN_PAREN, d0
	beq.w open
	cmpi.w #TOKEN_OPEN_BRACKET, d0
	beq.w open
	cmpi.w #TOKEN_OPEN_BRACE, d0
	beq.w open
	cmpi.w #TOKEN_CLOSE_PAREN, d0
	beq.w close
	cmpi.w #TOKEN_CLOSE_BRACKET, d0
	beq.w close
	cmpi.w #TOKEN_CLOSE_BRACE, d0
	beq.w close
	cmpi.w #TOKEN_COMMA, d0
	bne.w advance
	tst.l d3
	bne.w tupleComma
	tst.l d4
	bne.w advance
	addq.l #1, d5
	bra.w advance
tupleComma
	cmpi.l #1, d4
	bne.w advance
	addq.l #1, d3
	bra.w advance
open
	addq.l #1, d4
	bra.w advance
close
	subq.l #1, d4
	bmi.w absent
	bne.w advance
	tst.l d3
	bne.w tuple
advance
	adda.w #writer.TOKEN_BYTES, a0
	subq.l #1, d7
	bra.w operand
atToken
	; A package member can be a whole operand or the first tuple item,
	; either before the parenthesis or immediately inside it.
	movea.l Local.Head(sp), a1
	adda.w #writer.TOKEN_BYTES, a1
	tst.l d4
	beq.w start
	cmpi.l #1, d4
	bne.w absent
	cmpi.l #2, d7
	blo.w absent
	cmpi.w #TOKEN_COMMA, writer.Token.Kind+writer.TOKEN_BYTES(a0)
	bne.w absent
	suba.w #writer.TOKEN_BYTES, a0
	cmpi.w #TOKEN_OPEN_PAREN, writer.Token.Kind(a0)
	bne.w absent
start
	cmpa.l a1, a0
	beq.w endOperand
	cmpi.w #TOKEN_COMMA, writer.Token.Kind-writer.TOKEN_BYTES(a0)
	bne.w absent
endOperand
	tst.l d4
	bne.w inside
	cmpi.l #1, d7
	beq.w contextual
	cmpi.w #TOKEN_COMMA, writer.Token.Kind+writer.TOKEN_BYTES(a0)
	beq.w contextual
	cmpi.w #TOKEN_OPEN_PAREN, writer.Token.Kind+writer.TOKEN_BYTES(a0)
	bne.w absent
	moveq #2, d3  ; prefix and the first parenthesized item
	bra.w advance
inside
	movea.l a4, a0
	moveq #1, d3  ; first item, followed by a comma
	bra.w advance
tuple
	cmpi.w #TOKEN_CLOSE_PAREN, d0
	bne.w absent
	; Only a projection for this tuple position authorizes the split.
	; A whole-operand field on the same instruction is insufficient.
	move.w Local.Mnemonic(sp), d1
	move.w Local.Field(sp), d2
	bsr.w tupleRole
	bne.w absent
	; A declared field can itself supply a scalar tuple item.
	movea.l a2, a0
	move.l writer.Token.Length(a4), d0
	movea.l Local.Scope(sp), a1
	jsr scopes.probeDeclaration
	beq.w absent
	moveq #1, d4
	bra.w base
contextual
	moveq #0, d4
	move.l package.Header.MemberBindingCount(a6), d7
	movea.l a6, a0
	adda.l package.Header.MemberBindings(a6), a0
nextForm
	tst.l d7
	beq.w absent
	move.w Local.Mnemonic(sp), d0
	cmp.w package.MemberBinding.Name(a0), d0
	bne.w next
	cmp.b package.MemberBinding.Qualifier(a0), d6
	bne.w next
	cmp.b package.MemberBinding.Operand(a0), d5
	bne.w next
	move.w Local.Field(sp), d0
	cmp.w package.MemberBinding.Field(a0), d0
	beq.w base
next
	adda.w #package.MEMBER_BINDING_BYTES, a0
	subq.l #1, d7
	bra.w nextForm
base
	movea.l a2, a0
	move.l Local.BaseBytes(sp), d0
	moveq #0, d2
	movea.l writer.Frame.Context(a5), a1
	movea.l writer.Frame.Binder(a5), a3
	jsr (a3)
	tst.l d0
	bne.w invalid
	tst.l d4
	beq.w selected
	movea.l a2, a0
	move.l writer.Token.Length(a4), d0
	movea.l Local.Scope(sp), a1
	jsr scopes.deferTupleMember
	bne.w invalid
selected
	move.l d2, d3
	moveq #0, d2
	move.w Local.Field(sp), d2
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
	moveq #0, d2
	bra.w done
invalid
	moveq #2, d0
	moveq #0, d2
done
	adda.w #LOCAL_BYTES, sp
	movem.l (sp)+, d4-d7/a2-a6
	tst.l d0
	rts
	.bend  ; bind
	.priv
; A6=validated package, D1/D6=mnemonic/qualifier, D5=operand, D2=field,
; D3=arity. D0/CCR=0 for a matching first-item projection, 1 otherwise.
; Package validation has bounded every row and role span. Clobbers
; D4/D7/A0-A1. No source values or candidate predicates are evaluated.
tupleRole	.block
	move.l a2, -(sp)
	move.l package.Header.RowCount(a6), d7
	movea.l a6, a0
	adda.l package.Header.Rows(a6), a0
row
	tst.l d7
	beq.w absent
	cmp.w package.Row.Name(a0), d1
	bne.w nextRow
	cmp.b package.Row.Qualifier(a0), d6
	bne.w nextRow
	.CANDIDATE_DETAIL a6, a0, a1, d0
	move.w package.Detail.RoleCount(a1), d4
	beq.w nextRow
	movea.l a6, a2
	adda.l package.Row.RoleInputs(a0), a2
role
	.LINKED_PROJECTION a6, a2, a1, d0
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, package.Projection.Kind(a1)
	bne.w nextRole
	cmp.b package.Projection.Operand(a1), d5
	bne.w nextRole
	cmp.w package.Projection.Class(a1), d2
	bne.w nextRole
	tst.b package.Projection.Reserved+1(a1)  ; item index
	bne.w nextRole
	tst.b package.Projection.Reserved(a1)  ; zero permits either arity
	beq.w found
	cmp.b package.Projection.Reserved(a1), d3
	beq.w found
nextRole
	addq.l #package.LINK_BYTES, a2
	subq.w #1, d4
	bne.w role
nextRow
	adda.w #package.ROW_BYTES, a0
	subq.l #1, d7
	bra.w row
absent
	moveq #1, d0
	movea.l (sp)+, a2
	rts
found
	moveq #0, d0
	movea.l (sp)+, a2
	rts
	.bend  ; tupleRole

; A0/D0=spelling; callback preserves the package/token/lexeme owners.
lookup	.block
	movea.l writer.Frame.Context(a5), a1
	jsr (a3)
	rts
	.bend  ; lookup
	.endsection
	.endmodule
