; Exercise the union of complete operand proofs and individual call arguments.
; @opforge-owner: opforge.tests.assembler.operand_policy
	.module opforge.tests.assembler.operand_policy
	.cpu 68020
	.use opforge.assembler.prepare.operand_binding as binder
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.packages.format as pkg
	.use opforge.packages.candidate_ranges as ranges
	.priv
RECORD_BYTES = 29
NEXT_ROW = pkg.HEADER_BYTES+pkg.ROW_BYTES
DETAILS = pkg.HEADER_BYTES+2*pkg.ROW_BYTES
REGISTERS = DETAILS+2*pkg.DETAIL_BYTES
PROJECTIONS = REGISTERS+3*pkg.REGISTER_BYTES
LINKS = PROJECTIONS+4*pkg.PROJECTION_BYTES
POOL = LINKS+4*pkg.LINK_BYTES
	.pub
	.section code, kind=code
; D0/CCR=0 on success, 1 on failure. Preserve other registers.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea Package, a1
	move.l #pkg.MAGIC, pkg.Header.Magic(a1)
	move.l #POOL, pkg.Header.Bytes(a1)
	move.w #16, pkg.Header.NameCount(a1)
	move.l #pkg.HEADER_BYTES, pkg.Header.Rows(a1)
	move.l #2, pkg.Header.RowCount(a1)
	move.l #DETAILS, pkg.Header.Details(a1)
	move.l #2, pkg.Header.DetailCount(a1)
	move.l #REGISTERS, pkg.Header.RegisterRows(a1)
	move.l #3, pkg.Header.RegisterCount(a1)
	move.l #PROJECTIONS, pkg.Header.Projections(a1)
	move.l #4, pkg.Header.ProjectionCount(a1)
	move.l #LINKS, pkg.Header.ProjectionLinks(a1)
	lea Record, a0
	lea Packed, a5
	movea.l a0, a6
	moveq #RECORD_BYTES-1, d1
seed
	move.b (a5)+, (a6)+
	dbra d1, seed
	suba.l a2, a2  ; only package name IDs occur
	lea Policy, a3
	lea Vectors, a4
next
	move.w (a4)+, d0
	beq.w good
	move.w d0, First+pkg.Detail.RoleCount
	move.w (a4)+, Second+pkg.Detail.RoleCount
	move.l (a4)+, Roles
	move.l (a4)+, Roles+4
	move.b #$a5, Limit
	move.w #$5a5a, Fence
	jsr binder.lineWithReferences
	bne.w bad
	; Already numeric names must survive every proof intact.
	lea Packed, a5
	movea.l a0, a6
	moveq #RECORD_BYTES-1, d1
unchanged
	cmpm.b (a5)+, (a6)+
	bne.w bad
	dbra d1, unchanged
	cmpi.b #$a5, Limit
	bne.w bad
	cmpi.w #$5a5a, Fence
	bne.w bad
	cmpi.w #1, scopes.ReferencePolicy.Valid(a3)
	bne.w bad
	cmpi.w #21, scopes.ReferencePolicy.TailBytes(a3)
	bne.w bad
	cmpi.w #10, scopes.ReferencePolicy.Opcode(a3)
	bne.w bad
	lea scopes.ReferencePolicy.Used(a3), a5
	move.l (a5)+, d0
	cmp.l (a4)+, d0
	bne.w bad
	moveq #scopes.REFERENCE_MASK_BYTES/4-2, d1
clearTail
	tst.l (a5)+
	bne.w bad
	dbra d1, clearTail
	bra.w next
good
	bsr.w flat
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.priv

; A single numeric register can still encounter a malformed role path
; or a diagnostic in another owner. Keep the earlier call cases intact.
flat	.block
	lea Package, a0
	lea Scratch, a5
	movea.l a5, a1
	move.w #POOL-1, d0
copy
	move.b (a0)+, (a1)+
	dbra d0, copy
	clr.w (a1)
	move.l #POOL+2, pkg.Header.Bytes(a5)
	move.l #POOL, pkg.Header.DiagnosticPool(a5)
	move.b #pkg.SHAPE_REGISTER, pkg.HEADER_BYTES+pkg.Row.Shape(a5)
	move.b #1, NEXT_ROW+pkg.Row.Owner(a5)
	move.w #1, DETAILS+pkg.Detail.RoleCount(a5)
	clr.w LINKS(a5)
	move.b #pkg.PROJECTION_PATH, PROJECTIONS+pkg.Projection.Kind(a5)
	move.w #2*pkg.PATH_STEP_BYTES, PROJECTIONS+pkg.Projection.Class(a5)
	move.l #POOL+4, PROJECTIONS+pkg.Projection.Literal(a5)
	bsr.w bind
	beq.w bad
	cmpi.l #1, d0
	bne.w bad
	tst.l d1
	bne.w bad
	tst.w scopes.ReferencePolicy.Valid(a3)
	bne.w bad
	; The matching ordinary role cannot publish a call policy.
	move.b #pkg.PROJECTION_REGISTER, PROJECTIONS+pkg.Projection.Kind(a5)
	move.w #1, PROJECTIONS+pkg.Projection.Class(a5)
	clr.l PROJECTIONS+pkg.Projection.Literal(a5)
	bsr.w bind
	bne.w bad
	tst.l d1
	bne.w bad
	tst.w scopes.ReferencePolicy.Valid(a3)
	bne.w bad
	; Fail the class test. Inverted arity zero in owner 1 must consume.
	move.w #2, PROJECTIONS+pkg.Projection.Class(a5)
	move.b #pkg.DIAGNOSTIC_SHAPE, NEXT_ROW+pkg.Row.Shape(a5)
	move.b #pkg.RECIPE_DIAGNOSTIC, NEXT_ROW+pkg.Row.Recipe(a5)
	move.w #$0100, DETAILS+pkg.DETAIL_BYTES+pkg.Detail.Program(a5)
	bsr.w bind
	bne.w bad
	tst.l d1
	bne.w bad
	cmpi.w #1, scopes.ReferencePolicy.Valid(a3)
	bne.w bad
	cmpi.w #4, scopes.ReferencePolicy.TailBytes(a3)
	bne.w bad
	cmpi.l #$01000100, Plain+8
	bne.w bad
	cmpi.w #$5a5a, Fence
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
bind
	movea.l a5, a0
	lea Owners, a1
	jsr ranges.indexOwners
	lea Plain, a0
	movea.l a5, a1
	suba.l a2, a2
	lea Policy, a3
	suba.l a4, a4
	moveq #12, d0
	move.l #Owners, d1
	jmp binder.lineWithIndex
	.bend  ; flat
	.endsection
	.section data, kind=data
	.align 2
Plain	.byte 11, 0, 0, 1, 0, 0, 10, 0, 1, 0, 1, 0
; Two matching rows. Each takes a separate pair of role links.
Package	.fill byte, pkg.HEADER_BYTES, 0
	.word 10
	.byte 0, pkg.SHAPE_VALUE_REGISTER, 0, 0
	.word 0
	.long 0, LINKS
	.word 10
	.byte 0, pkg.SHAPE_VALUE_REGISTER, 0, 0
	.word 1
	.long 0, LINKS+2*pkg.LINK_BYTES
First	.fill byte, pkg.DETAIL_BYTES, 0
Second	.fill byte, pkg.DETAIL_BYTES, 0
	.word 1, 1, 0, 2, 1, 1, 3, 1, 2
; Projections 0 and 1 select arguments of the first operand.
	.byte pkg.PROJECTION_CALL_REGISTER, 0
	.word 1
	.long 0
	.word $ffff, 0
	.byte pkg.PROJECTION_CALL_REGISTER, 0
	.word 1
	.long 0
	.word $ffff, 1
; Projection 2 accepts the second operand. Projection 3 fails its class.
	.byte pkg.PROJECTION_REGISTER, 1
	.word 1
	.long 0
	.word $ffff, 0
	.byte pkg.PROJECTION_REGISTER, 1
	.word 2
	.long 0
	.word $ffff, 0
Roles	.word 0, 0, 0, 0
; Packed instruction 10 with .call(r1,r2),r3. Argument bytes are
; [6,10) and [11,15). The full second operand occupies [17,21).
Packed	.byte RECORD_BYTES-1, 0, 0, 1, 0, 0, 10, 0
	.byte 7, 0, 0, 12, 0, 14, 1, 0, 1, 0, 4, 1, 0, 2, 0, 15, 4, 1, 0, 3, 0
	.align 2
; Counts, two links per row, then the expected first four mask bytes.
Vectors	.word 1, 1, 2, 0, 0, 0
	.long $c0031e00
	.word 1, 1, 1, 0, 2, 0
	.long $00781e00
	.word 2, 1, 0, 3, 1, 0  ; neither the failed argument nor r3 may leak
	.long $00780000
	.word 2, 2, 2, 1, 0, 3
	.long $00781e00
	.word 2, 1, 0, 1, 2, 0
	.long $c07b1e00
	.word 1, 1, 0, 0, 0, 0
	.long $c0030000
	.word 0
	.endsection
	.section bss, kind=bss
	.align 2
Record	.res byte, RECORD_BYTES
Limit	.res byte, 1
Policy	.res byte, scopes.REFERENCE_POLICY_BYTES
Fence	.res word, 1
Scratch	.res byte, POOL+2
Owners	.res byte, ranges.OWNER_BYTES
	.endsection
	.endmodule
