; Immutable template wire validation, independent of active frontend capture.
; @opforge-owner: opforge.assembler.modules.template_format
	.module opforge.assembler.modules.template_format
	.cpu 68020
	.use opforge.assembler.language.templates as templates
	.use opforge.assembler.modules.template_names as names
	.use opforge.assembler.modules.statement_image as statementImage
	.use opforge.platform.memory as memory
	.use opforge.assembler.modules.semantic_exports as semantics
	.pub
	.include "template_format_layout.i"
OK = 0
INVALID = 1
	.section code, kind=code
	.pub
; A0=immutable capsule,D0=exact bytes. D0/CCR=status; others preserved.
; Validate complete tables and each body capsule before installation mutates
; destination names or definitions. Names themselves are checked by their owner.
validate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	jsr semantics.validateHeader
	bne.w bad
	movea.l a6, a5
	adda.l Header.Bindings(a6), a5
	move.l Header.BindingCount(a6), d6
	move.l Header.BindingBase(a6), d5
binding
	tst.l d6
	beq.w bindingsReady
	cmp.l names.Row.Id(a5), d5
	bne.w bad
	cmpi.l #names.MEMBER, names.Row.Namespace(a5)
	bhi.w bad
	movea.l a5, a0
	jsr names.validateEntities
	bne.w bad
	move.l names.Row.ValueDependency(a5), d0
	cmp.l Header.DependencyCount(a6), d0
	bhi.w bad
	move.l names.Row.TemplateDependency(a5), d0
	cmp.l Header.DependencyCount(a6), d0
	bhi.w bad
	move.l names.Row.Bytes(a5), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	move.l names.Row.Leaf(a5), d1
	cmp.l d0, d1
	bhs.w bad
	move.l names.Row.Name(a5), d1
	cmp.l Header.Names(a6), d1
	blo.w bad
	add.l d0, d1
	bcs.w bad
	move.l Header.Names(a6), d2
	add.l Header.NameBytes(a6), d2
	cmp.l d2, d1
	bhi.w bad
	movea.l a6, a0
	adda.l names.Row.Name(a5), a0
spelling
	tst.b (a0)+
	beq.w bad
	subq.l #1, d0
	bne.w spelling
	addq.l #1, d5
	adda.w #names.ROW_BYTES, a5
	subq.l #1, d6
	bra.w binding
bindingsReady
	movea.l a6, a5
	adda.l Header.Templates(a6), a5
	move.l Header.TemplateCount(a6), d6
	moveq #0, d5
row
	tst.l d6
	beq.w good
	cmpi.l #1, Row.Visibility(a5)
	bhi.w bad
	cmpi.l #65535, Row.Entity(a5)
	bhi.w bad
	cmp.l Row.Offset(a5), d5
	bne.w bad
	move.l Row.Bytes(a5), d0
	add.l d5, d0
	bcs.w bad
	cmp.l Header.DataBytes(a6), d0
	bhi.w bad
	move.l d0, d5
	movea.l a6, a0
	adda.l Header.Data(a6), a0
	adda.l Row.Offset(a5), a0
	move.l Row.Bytes(a5), d0
	jsr templates.validateClosed
	bne.w bad
	movea.l a0, a1
	adda.l templates.ClosedHeader.Definition(a0), a1
	moveq #0, d1
	move.w templates.Def.Name(a1), d1
	cmp.l Row.Name(a5), d1
	bne.w bad
	tst.l Row.StatementBytes(a5)
	bne.w statement
	tst.l Row.Statement(a5)
	bne.w bad
	cmpi.w #templates.KIND_MACRO, templates.Def.Kind(a1)
	bhi.w bad
	bra.w nextRow
statement
	cmpi.w #templates.KIND_EXTERNAL, templates.Def.Kind(a1)
	bne.w bad
	cmp.l Row.Statement(a5), d5
	bne.w bad
	add.l Row.StatementBytes(a5), d5
	bcs.w bad
	cmp.l Header.DataBytes(a6), d5
	bhi.w bad
	movea.l a6, a0
	adda.l Header.Data(a6), a0
	adda.l Row.Statement(a5), a0
	move.l Row.StatementBytes(a5), d0
	jsr statementImage.validate
	bne.w bad
nextRow
	adda.w #ROW_BYTES, a5
	subq.l #1, d6
	bra.w row
good
	cmp.l Header.DataBytes(a6), d5
	bne.w bad
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; validate
	.priv
	.endsection
	.endmodule
