; Bind VM-selected captured call fragments without rescanning marker grammar.
; @opforge-owner: opforge.assembler.language.macro_fragments
	.module opforge.assembler.language.macro_fragments
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.platform.memory as memory
	.use opforge.assembler.language.macro_plans as plans
	.include "../../debug/telemetry_macros.i"
	.pub
; A lexical binding borrows a name in the plan arena and a current value
; in the call text. Both are offsets so nested calls may move the arena.
Iterator	.struct
NameOffset	.long ?
NameBytes	.word ?  ; zero between lexical loops
TextOffset	.word ?
TextBytes	.word ?
	.endstruct
ITERATOR_BYTES = Iterator.TextBytes+2
Frame	.struct
Arena	.long ?
Plan	.long ?
Header	.long ?
FormalCount	.long ?
Text	.long ?
TextEnds	.long ?
TextBytes	.long ?
Full	.long ?
FullBytes	.long ?
Output	.long ?
Capacity	.long ?
Used	.long ?
Iterator	.long ?
Invocation	.long ?
UniqueText	.res 28  ; prefix, up to 10 unsigned decimal digits and trailing underscore
	.endstruct
FRAME_BYTES = Frame.UniqueText+28
; Internal recipe annotations produced only for matching code tokens.
UNIQUE_MARK = $8000
Fragment	.struct
Pointer	.long ?
Bytes	.long ?
	.endstruct
FRAGMENT_BYTES = Fragment.Bytes+4
LINE_LIMIT = 1024
MODE_FRAGMENTS = 1
MODE_LAST_NAMED = 2
FRAGMENTS_BIT = 0
LAST_NAMED_BIT = 1
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=Frame. D0/CCR=status, Frame.Used=payload bytes on success.
; Preserves other registers. All arena spans must belong to their selected plan.
run	.block
	moveq #0, d0
	bra.w bind
	.bend  ; run
; A0=Frame. Output/Capacity select an array of pointer,long-byte-length pairs.
; D0/CCR=status; D1=logical bytes, D2=nonempty fragment count on success.
; Frame.Used=descriptor bytes; preserves other registers. On failure D1/D2=0.
; Pointers borrow arena/call buffers and are valid only while those stay alive.
runFragments	.block
	moveq #MODE_FRAGMENTS, d0
	bra.w bind
	.bend  ; runFragments
; Same output contracts as run/runFragments. Shared statement signatures permit
; repeated capture names: named substitution selects the last capture, while
; positional substitution retains source order. Ordinary macro callers keep
; their first-name policy through the existing entry points.
runLastNamed	.block
	moveq #MODE_LAST_NAMED, d0
	bra.w bind
	.bend  ; runLastNamed
runFragmentsLastNamed	.block
	moveq #MODE_FRAGMENTS+MODE_LAST_NAMED, d0
	bra.w bind
	.bend  ; runFragmentsLastNamed
; A0=fragment Frame,A1=validated owned NAMED recipe row,D0=first0/last2
; policy. D0/status,D1=zero-based formal index or -1 when absent; all other
; registers preserved. Uses the same bound header and spelling comparison as
; substitution; unresolved directive-like names remain literal.
resolveNamed	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a2
	move.l d0, d2
	cmpi.w #abi.PRVM_RESULT_MACRO_NAMED, plans.Row.Kind(a2)
	bne.w bad
	move.l plans.Row.Aux0(a2), d0
	move.l plans.Row.Aux1(a2), d1
	cmp.l plans.Row.SpellingStart(a2), d0
	blo.w bad
	cmp.l d0, d1
	bls.w bad
	cmp.l plans.Row.SpellingEnd(a2), d1
	bhi.w bad
	sub.l d0, d1
	move.l d1, d3
	movea.l Frame.Arena(a6), a1
	movea.l memory.Block.Pointer(a1), a1
	adda.l d0, a1
	move.l d3, d0
	move.l d2, d1
	movea.l a6, a0
	bsr.w resolveName
	bra.w done
bad
	moveq #-1, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolveNamed

; A0=fragment Frame,A1=borrowed name,D0=bytes,D1=first0/last2 policy.
; Same result/preservation as resolveNamed. Only this owner compares header
; formal spellings, shared by owned substitution and prospective raw capture.
resolveName	.block
	movem.l d2-d7/a0-a6, -(sp)
	move.l d1, -(sp)
	move.l d1, d2
	andi.l #$fffffffd, d2
	bne.w bad
	movea.l a0, a6
	move.l d0, d3
	beq.w bad
	movea.l a1, a3
	move.l a1, d2
	beq.w bad
	add.l d3, d2
	bcs.w bad
	movea.l Frame.Arena(a6), a0
	move.l Frame.Header(a6), d1
	jsr plans.resolve
	bne.w bad
	move.l Frame.FormalCount(a6), d0
	cmpi.l #9, d0
	bhi.w bad
	addq.l #1, d0
	cmp.l plans.Plan.Count(a1), d0
	bhi.w bad
	lea plans.HEADER_BYTES+plans.ROW_BYTES(a1), a4
	moveq #0, d2
	btst #LAST_NAMED_BIT, 3(sp)  ; low byte of the BE32 mode
	beq.w formal
	move.l Frame.FormalCount(a6), d2
	beq.w absent
	subq.l #1, d2
	move.l d2, d0
	mulu.w #plans.ROW_BYTES, d0
	adda.l d0, a4
formal
	cmp.l Frame.FormalCount(a6), d2
	bhs.w absent
	cmpi.w #10, plans.Row.Kind(a4)
	bne.w bad
	move.l plans.Row.SpellingStart(a4), d0
	move.l plans.Row.SpellingEnd(a4), d1
	cmp.l d0, d1
	blo.w bad
	cmp.l plans.Plan.Bytes(a1), d1
	bhi.w bad
	move.l plans.Plan.Count(a1), d7
	lsl.l #5, d7
	addi.l #plans.HEADER_BYTES, d7
	add.l Frame.Header(a6), d7
	subq.l #1, d7
	cmp.l d7, d0
	blo.w bad
	sub.l d0, d1
	cmp.l d3, d1
	bne.w nextFormal
	movea.l Frame.Arena(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	adda.l d0, a0
	bsr.w compareName
	beq.w found
nextFormal
	btst #LAST_NAMED_BIT, 3(sp)
	beq.w nextFirst
	subq.l #1, d2
	bmi.w absent
	suba.w #plans.ROW_BYTES, a4
	bra.w formal
nextFirst
	adda.w #plans.ROW_BYTES, a4
	addq.l #1, d2
	bra.w formal
found
	move.l d2, d1
	moveq #0, d0
	bra.w done
absent
	moveq #-1, d1
	moveq #0, d0
	bra.w done
bad
	moveq #-1, d1
	moveq #1, d0
done
	addq.l #4, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolveName

; A0/A3=two equally sized names,D3=bytes. Z=equal ignoring ASCII case.
; Clobbers D0-D1,D7. Both header parameters and lexical bindings use this.
	.priv
compareName	.block
	moveq #0, d7
compare
	cmp.l d3, d7
	bhs.w done
	moveq #0, d0
	move.b 0(a0, d7.l), d0
	moveq #0, d1
	move.b 0(a3, d7.l), d1
	cmpi.b #'A', d0
	blo.w leftReady
	cmpi.b #'Z', d0
	bhi.w leftReady
	addi.b #32, d0
leftReady
	cmpi.b #'A', d1
	blo.w rightReady
	cmpi.b #'Z', d1
	bhi.w rightReady
	addi.b #32, d1
rightReady
	cmp.b d0, d1
	bne.w done
	addq.l #1, d7
	bra.w compare
done
	rts
	.bend  ; compareName
	.priv
Locals	.struct
Mode	.long ?
Bytes	.long ?
Count	.long ?
	.endstruct
LOCAL_BYTES = Locals.Count+4
bind	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	move.l d0, Locals.Mode(sp)
	clr.l Locals.Bytes(sp)
	clr.l Locals.Count(sp)
	movea.l a0, a6
	clr.l Frame.Used(a6)
	movea.l Frame.Arena(a6), a0
	move.l Frame.Plan(a6), d1
	jsr plans.resolve
	bne.w bad
	move.l plans.Plan.Bytes(a1), d7
	lea plans.HEADER_BYTES(a1), a2
	cmpi.w #8, plans.Row.Kind(a2)
	bne.w bad
	move.l plans.Row.SpellingStart(a2), d5
	move.l plans.Row.SpellingEnd(a2), d6
	cmp.l d5, d6
	blo.w bad
	cmp.l d7, d6
	bhi.w bad
	move.l Frame.Plan(a6), d0
	subq.l #1, d0
	move.l plans.Plan.Count(a1), d1
	lsl.l #5, d1
	addi.l #plans.HEADER_BYTES, d1
	add.l d0, d1
	cmp.l d1, d5
	blo.w bad
	move.l plans.Plan.Recipes(a1), d0
	beq.w bad
	cmp.l d1, d0
	blo.w bad
	move.l d5, d1
	sub.l d0, d1
	bcs.w bad
	cmpi.l #4, d1
	blo.w bad
	movea.l memory.Block.Pointer(a0), a2
	adda.l d0, a2
	move.l (a2)+, d4
	move.l d1, d0
	subq.l #4, d0
	lsr.l #5, d0
	cmp.l d0, d4
	bhi.w bad
	movea.l Frame.Output(a6), a5
fragment
	tst.l d4
	beq.w success
	tst.l plans.Row.PackedStart(a2)
	bne.w bad
	tst.l plans.Row.PackedEnd(a2)
	bne.w bad
	move.l plans.Row.SpellingStart(a2), d0
	move.l plans.Row.SpellingEnd(a2), d1
	cmp.l d0, d1
	blo.w bad
	cmp.l d5, d0
	blo.w bad
	cmp.l d6, d1
	bhi.w bad
	move.w plans.Row.Kind(a2), d2
	cmpi.w #abi.PRVM_RESULT_MACRO_LITERAL, d2
	beq.w literal
	cmpi.w #abi.PRVM_RESULT_MACRO_POSITIONAL, d2
	beq.w positional
	cmpi.w #abi.PRVM_RESULT_MACRO_NAMED, d2
	beq.w named
	cmpi.w #abi.PRVM_RESULT_MACRO_SUPPLIED_LIST, d2
	bne.w bad
	movea.l Frame.Full(a6), a3
	move.l Frame.FullBytes(a6), d3
	bra.w copy
literal
	cmpi.w #UNIQUE_MARK, plans.Row.Flags(a2)
	bne.w literalReady
	addq.l #2, d0  ; parentheses following the marked name
	cmp.l d0, d1
	blo.w bad
literalReady
	move.l d1, d3
	sub.l d0, d3
	movea.l Frame.Arena(a6), a0
	movea.l memory.Block.Pointer(a0), a3
	adda.l d0, a3
	bra.w copy
positional
	move.l plans.Row.Aux0(a2), d2
argument
	cmpi.l #9, d2
	bhs.w bad
	add.l d2, d2
	movea.l Frame.TextEnds(a6), a0
	moveq #0, d3
	move.w 0(a0, d2.w), d3
	moveq #0, d0
	tst.w d2
	beq.w first
	move.w -2(a0, d2.w), d0
first
	cmp.l d0, d3
	blo.w bad
	cmp.l Frame.TextBytes(a6), d3
	bhi.w bad
	sub.l d0, d3
	movea.l Frame.Text(a6), a3
	adda.l d0, a3
	bra.w copy
named
	cmpi.w #UNIQUE_MARK, plans.Row.Flags(a2)
	bne.w ordinaryName
	tst.l Frame.Invocation(a6)
	beq.w bad
	bsr.w invocationName
	bra.w copy
ordinaryName
	; A quoted or commented .unique() remains literal even when a formal
	; is called unique. Ordinary .unique still selects that formal.
	move.l d1, d3
	sub.l d0, d3
	cmpi.l #7, d3
	bne.w bindName
	move.l d6, d3
	sub.l d1, d3
	cmpi.l #2, d3
	blo.w bindName
	movea.l Frame.Arena(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	adda.l d0, a0
	lea InvocationMarker(pc), a3
	moveq #9, d3
	movem.l d0-d1/d7, -(sp)
	bsr.w compareName
	movem.l (sp)+, d0-d1/d7
	beq.w literal
bindName
	movea.l a6, a0
	movea.l a2, a1
	move.l Locals.Mode(sp), d0
	andi.l #MODE_LAST_NAMED, d0
	bsr.w resolveNamed
	bne.w bad
	move.l d1, d2
	bmi.w unresolved
	bra.w argument
unresolved
	; resolveNamed already validated the NAMED recipe bounds. A lexical
	; loop variable cannot shadow a formal, so only check unmet names.
	move.l Frame.Iterator(a6), d0
	beq.w unchanged
	movea.l d0, a1
	moveq #0, d3
	move.w Iterator.NameBytes(a1), d3
	beq.w unchanged
	move.l plans.Row.Aux1(a2), d0
	sub.l plans.Row.Aux0(a2), d0
	cmp.l d3, d0
	bne.w unchanged
	movea.l Frame.Arena(a6), a0
	move.l Iterator.NameOffset(a1), d0
	add.l d3, d0
	bcs.w bad
	cmp.l memory.Block.Used(a0), d0
	bhi.w bad
	movea.l memory.Block.Pointer(a0), a0
	movea.l a0, a3
	adda.l plans.Row.Aux0(a2), a3
	adda.l Iterator.NameOffset(a1), a0
	move.l d7, -(sp)
	bsr.w compareName
	movem.l (sp)+, d7
	bne.w unchanged
	moveq #0, d0
	move.w Iterator.TextOffset(a1), d0
	move.w Iterator.TextBytes(a1), d3
	movea.l Frame.Text(a6), a3
	adda.l d0, a3
	add.l d3, d0
	cmp.l Frame.TextBytes(a6), d0
	bhi.w bad
	bra.w copy
unchanged
	move.l plans.Row.SpellingStart(a2), d0
	move.l plans.Row.SpellingEnd(a2), d1
	bra.w literal
copy
	btst #FRAGMENTS_BIT, Locals.Mode+3(sp)
	beq.w copyText
	tst.l d3
	beq.w advance
	move.l Locals.Bytes(sp), d0
	add.l d3, d0
	bcs.w bad
	cmpi.l #LINE_LIMIT, d0
	bhi.w bad
	move.l d0, Locals.Bytes(sp)
	move.l Frame.Used(a6), d0
	addi.l #FRAGMENT_BYTES, d0
	bcs.w bad
	cmp.l Frame.Capacity(a6), d0
	bhi.w bad
	move.l d0, Frame.Used(a6)
	move.l a3, (a5)+
	move.l d3, (a5)+
	addq.l #1, Locals.Count(sp)
	bra.w advance
copyText
	move.l Frame.Used(a6), d0
	add.l d3, d0
	bcs.w bad
	cmp.l Frame.Capacity(a6), d0
	bhi.w bad
	move.l d0, Frame.Used(a6)
	tst.l d3
	beq.w advance
copyByte
	move.b (a3)+, (a5)+
	subq.l #1, d3
	bne.w copyByte
advance
	adda.w #plans.ROW_BYTES, a2
	subq.l #1, d4
	bra.w fragment
success
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	btst #FRAGMENTS_BIT, Locals.Mode+3(sp)
	beq.w restore
	moveq #0, d1
	moveq #0, d2
	tst.l d0
	bne.w outputs
	move.l Locals.Bytes(sp), d1
	move.l Locals.Count(sp), d2
outputs
	move.l d1, LOCAL_BYTES(sp)
	move.l d2, LOCAL_BYTES+4(sp)
restore
	adda.w #LOCAL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; bind

; A6=Frame with nonzero Invocation. A3=borrowed identifier, D3=byte count.
; Clobbers D0-D2, A0-A1 and CCR. Repeated occurrences borrow the same bytes,
; valid through consumption of all fragment descriptors for this line.
invocationName	.block
	lea Frame.UniqueText+28(a6), a3
	move.b #'_', -(a3)
	move.l Frame.Invocation(a6), d0
	moveq #10, d2
digit
	move.l d0, d1
	divu.l d2, d0
	move.l d0, d3
	mulu.l d2, d3
	sub.l d3, d1
	addi.b #'0', d1
	move.b d1, -(a3)
	tst.l d0
	bne.w digit
	lea UniqueEnd(pc), a0
	moveq #UniqueEnd-UniquePrefix-1, d0
prefix
	move.b -(a0), -(a3)
	dbra d0, prefix
	lea Frame.UniqueText+28(a6), a0
	suba.l a3, a0
	move.l a0, d3
	rts
	.bend  ; invocationName
InvocationMarker	.byte ".unique()"
UniquePrefix	.byte "__opforge_unique_"
UniqueEnd
	.endsection
	.endmodule
