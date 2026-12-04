; Interned ASCII name components, shared paths and retained source bytes.
; @opforge-owner: opforge.assembler.symbols.name_paths
	.module opforge.assembler.symbols.name_paths
	.cpu 68020
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.memory as memory
	.use opforge.platform.paged_store as pager
	.pub
State	.struct
Text	.res pager.STATE_BYTES
Nodes	.res memory.Block.Used+4
Buckets	.res memory.Block.Used+4
Mask	.long ?
	.endstruct
STATE_BYTES = State.Mask+4
NAME_MAX = records.NAME_BYTES-1
NODE_COUNT_LIMIT = 65535*(2*records.NAME_BYTES+1)
RESIDENT_BYTES = memory.LIMIT
; Bound spellings and distinct component fragments share the text owner.
TEXT_LIMIT = 65535*2*NAME_MAX
	.priv
Node	.struct
Hash	.long ?  ; path hash keeps its byte length in the high byte
Next	.long ?
Key	.long ?  ; parent path ID, or tagged blob length
Value	.long ?  ; component ID, or text offset with an optional folding bit
	.endstruct
NODE_BYTES = Node.Value+4
NODE_SHIFT = 4
NODE_LIMIT = NODE_COUNT_LIMIT*NODE_BYTES
TEXT_TAG = $80000000
SPELLING_TAG = $c0000000
UNFOLDED_BIT = 31
BLOB_TAGS = $c0000000
BUCKET_MIN = 64
BUCKET_MAX = 16384
ParseFrame	.struct
Folded	.res records.NAME_BYTES
Source	.long ?
Part	.long ?
Extent	.long ?  ; logical offset plus one when the raw source already has backing
Length	.long ?
Fold	.long ?
	.endstruct
PARSE_BYTES = ParseFrame.Fold+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=State,A1=DOS,A2=parent,D0=bounded text budget. D0/CCR=status.
; Names interned before attachment keep their IDs and text offsets.
configure	.block
	movem.l d1-d2, -(sp)
	move.l #TEXT_LIMIT, State.Text+pager.State.Limit(a0)
	move.l #RESIDENT_BYTES, d1
	moveq #0, d2
	jsr pager.configureAdaptive
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; configure

; A0=State,A1=name,D0=bytes,D3=owner path or zero. D1=path,D0/CCR=status.
; Add missing components and edges. Other registers kept.
resolveBelow	.block
	movem.l d2/d4, -(sp)
	moveq #1, d2
	moveq #0, d4
	bsr.w parse
	movem.l (sp)+, d2/d4
	rts
	.bend  ; resolveBelow

; A0=State,A1=source name,D0=bytes,D2=retained offset. D1=path,D0/CCR=status.
; New components can refer directly to this complete source name.
resolveRetained	.block
	movem.l d2-d4, -(sp)
	move.l d2, d4
	addq.l #1, d4
	moveq #1, d2
	moveq #0, d3
	bsr.w parse
	movem.l (sp)+, d2-d4
	rts
	.bend  ; resolveRetained

; A0=State,A1=name,D0=bytes. D0/CCR=status,D1=path or zero. No insertion.
find	.block
	movem.l d2-d4, -(sp)
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
	bsr.w parse
	movem.l (sp)+, d2-d4
	rts
	.bend  ; find

; A0=State,D0=path. D0/CCR=status,D1=first component,D2=its byte length.
firstComponent	.block
	movem.l a2/a6, -(sp)
	movea.l a0, a6
ancestor
	bsr.w nodeAt
	bne.w done
	move.l Node.Key(a2), d0
	bmi.w bad
	tst.l d0
	bne.w ancestor
	move.l Node.Value(a2), d1
	move.l Node.Hash(a2), d2
	rol.l #8, d2
	andi.l #$ff, d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a2/a6
	rts
	.bend  ; firstComponent

; A0=State,D0=path. D0/CCR=status,D1=final component. Other registers kept.
lastComponent	.block
	movem.l a2/a6, -(sp)
	movea.l a0, a6
	bsr.w nodeAt
	bne.w done
	tst.l Node.Key(a2)
	bmi.w bad
	move.l Node.Value(a2), d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a2/a6
	rts
	.bend  ; lastComponent

; A0=State,D0=path. D0/CCR=status, D1=parent, D2=path bytes.
parent	.block
	movem.l a2/a6, -(sp)
	movea.l a0, a6
	bsr.w nodeAt
	bne.w done
	move.l Node.Key(a2), d1
	bmi.w bad
	moveq #0, d2
	move.b Node.Hash(a2), d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a2/a6
	rts
	.bend  ; parent

; A0=State,D0=path,D2=prefix bytes. D0/CCR=status,D1=path at that
; component boundary or zero. A caller may request the whole path.
prefixAt	.block
	movem.l d3/a2/a6, -(sp)
	movea.l a0, a6
ancestor
	move.l d0, d1
	bsr.w nodeAt
	bne.w done
	moveq #0, d3
	move.b Node.Hash(a2), d3
	move.l Node.Key(a2), d0
	bmi.w bad
	cmp.l d2, d3
	beq.w good
	blo.w absent
	tst.l d0
	bne.w ancestor
absent
	moveq #0, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3/a2/a6
	rts
	.bend  ; prefixAt

; A0=State,D0=path,D1=old parent,D2=new parent. Zero denotes the root.
; Look up the same suffix under the new parent without changing the directory.
; D0/CCR=status,D1=existing path or zero. Both parents are checked path IDs.
rebase	.block
	movem.l d2-d7/a2-a6, -(sp)
	movea.l sp, a5
	movea.l a0, a6
	move.l d0, d7
	move.l d1, d6
	move.l d2, d5
	moveq #0, d4
	move.l d5, d0
	beq.w oldParent
	bsr.w nodeAt
	bne.w done
	tst.l Node.Key(a2)
	bmi.w bad
	move.b Node.Hash(a2), d4
	addq.l #1, d4
oldParent
	move.l d6, d0
	beq.w suffix
	bsr.w nodeAt
	bne.w done
	tst.l Node.Key(a2)
	bmi.w bad
	moveq #0, d3
	move.b Node.Hash(a2), d3
	addq.l #1, d3
	sub.l d3, d4
suffix
	move.l d7, d0
save
	cmp.l d6, d0
	beq.w lookup
	bsr.w nodeAt
	bne.w done
	moveq #0, d3
	move.b Node.Hash(a2), d3
	add.l d4, d3
	cmpi.l #NAME_MAX, d3
	bhi.w absent
	move.l d3, -(sp)
	move.l Node.Value(a2), -(sp)
	move.l Node.Key(a2), d0
	bpl.w save
	bra.w bad
lookup
	move.l d5, d1
edge
	cmpa.l sp, a5
	beq.w good
	move.l d1, d0
	move.l (sp)+, d1
	move.l (sp)+, d3
	moveq #0, d2
	bsr.w pair
	bne.w done
	tst.l d1
	bne.w edge
absent
	moveq #0, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movea.l a5, sp
	movem.l (sp)+, d2-d7/a2-a6
	rts
	.bend  ; rebase

; A0=State,D0=path,D1=prefix path,D2=prefix bytes. D0/CCR=0 on a match,
; 1 on absence, 2 on invalid backing. The caller checks its spelling bound.
hasPrefix	.block
	movem.l d3/a2/a6, -(sp)
	movea.l a0, a6
ancestor
	move.l d0, d3
	bsr.w nodeAt
	bne.w bad
	tst.l Node.Key(a2)
	bmi.w bad
	move.l Node.Hash(a2), d0
	rol.l #8, d0
	andi.l #$ff, d0
	cmp.l d2, d0
	blo.w absent
	beq.w compare
	move.l Node.Key(a2), d0
	bne.w ancestor
	bra.w absent
compare
	cmp.l d1, d3
	bne.w absent
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
	bra.w done
bad
	moveq #2, d0
done
	movem.l (sp)+, d3/a2/a6
	rts
	.bend  ; hasPrefix

; A0=State,D0=path,D1=new parent (zero for root),D2=expected leaf bytes.
; D0/CCR=0 with D1=matched path or zero, 1 invalid, 2 if suffix has dots.
; Reuse the resolved leaf component during an ancestor lookup.
reparentLeaf	.block
	movem.l d2-d6/a2/a6, -(sp)
	movea.l a0, a6
	move.l d1, d5
	bsr.w nodeAt
	bne.w done
	move.l Node.Value(a2), d6
	move.l d6, d0
	bsr.w nodeAt
	bne.w done
	move.l Node.Key(a2), d4
	bclr #31, d4
	beq.w bad
	cmp.l d2, d4
	bne.w multi
	move.l d4, d3
	tst.l d5
	beq.w edge
	move.l d5, d0
	bsr.w nodeAt
	bne.w done
	move.l Node.Hash(a2), d0
	rol.l #8, d0
	andi.l #$ff, d0
	add.l d0, d3
	addq.l #1, d3
	cmpi.l #NAME_MAX, d3
	bls.w edge
	moveq #0, d0
	moveq #0, d1
	bra.w done
edge
	move.l d5, d0
	move.l d6, d1
	moveq #0, d2
	bsr.w pair
	bra.w done
multi
	moveq #2, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d6/a2/a6
	tst.l d0
	rts
	.bend  ; reparentLeaf

; A0=State,A1=source name,D0=checked positive length. D0/CCR=status,
; D1=exact spelling ID,D2=contiguous pager offset. Other registers kept.
; Identical source spellings share the bytes, including across namespaces.
remember	.block
	movem.l d3-d7/a0-a2/a6, -(sp)
	movea.l a0, a6
	move.l d0, d7
	movea.l a1, a2
	moveq #0, d5
hash
	moveq #0, d1
	move.b (a2)+, d1
	move.l d5, d3
	lsl.l #5, d5
	add.l d3, d5
	add.l d1, d5
	subq.l #1, d0
	bne.w hash
	move.l d7, d0
	move.l #SPELLING_TAG, d3
	bsr.w searchText
	bne.w done
	tst.l d1
	beq.w append
	move.l d1, d0
	bsr.w nodeAt
	bne.w done
	move.l Node.Value(a2), d2
	bra.w done
append
	movea.l a6, a0
	move.l #TEXT_LIMIT, State.Text+pager.State.Limit(a6)
	move.l d7, d0
	jsr pager.append
	bne.w done
	move.l d1, d2
	move.l d7, d0
	bsr.w insertText
done
	movem.l (sp)+, d3-d7/a0-a2/a6
	tst.l d0
	rts
	.bend  ; remember

; A0=State,A1=destination,D0=length,D1=exact spelling ID. D0/CCR=status.
; Copy retained source bytes verbatim. Requests can end at a spelling prefix.
copy	.block
	movem.l d1-d3/a0/a2/a6, -(sp)
	movea.l a0, a6
	move.l d0, d3
	move.l d1, d0
	bsr.w nodeAt
	bne.w done
	move.l Node.Key(a2), d2
	move.l d2, d0
	andi.l #BLOB_TAGS, d0
	cmpi.l #SPELLING_TAG, d0
	bne.w bad
	andi.l #$3fffffff, d2
	cmp.l d2, d3
	bhi.w bad
	move.l Node.Value(a2), d1
	move.l d3, d0
	jsr pager.copy
	bne.w done
	clr.b 0(a1, d3.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0/a2/a6
	tst.l d0
	rts
	.bend  ; copy

; A0=State. Release all name owners and clear the state. Registers preserved.
release	.block
	movem.l d0/a0-a1, -(sp)
	movea.l a0, a1
	jsr pager.cleanup
	lea State.Nodes(a1), a0
	jsr memory.release
	lea State.Buckets(a1), a0
	jsr memory.release
	movea.l a1, a0
	move.w #STATE_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; release

	.priv
; A0=State,A1=name,D0=length,D2=allow insertion,D3=parent path. Fold each
; component as its bytes are consumed, then advance exactly one path edge.
parse	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #PARSE_BYTES, sp
	move.l a1, ParseFrame.Source(sp)
	move.l d4, ParseFrame.Extent(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l a1, a5
	adda.l d0, a5
	move.l a1, d6
	move.l d2, d7
	move.l d3, d4
	tst.l d0
	beq.w bad
	cmpi.l #NAME_MAX, d0
	bhi.w bad
	tst.l d4
	beq.w start
	move.l d0, d5
	move.l d4, d0
	bsr.w nodeAt
	bne.w bad
	move.l Node.Hash(a2), d0
	rol.l #8, d0
	andi.l #$ff, d0
	addq.l #1, d0
	sub.l d0, d6
	add.l d5, d0
	cmpi.l #NAME_MAX, d0
	bhi.w bad
start
	lea ParseFrame.Folded(sp), a2
	move.l a4, ParseFrame.Part(sp)
	clr.l ParseFrame.Fold(sp)
	moveq #0, d5
scan
	cmpa.l a5, a4
	beq.w part
	moveq #0, d0
	move.b (a4), d0
	cmpi.b #'.', d0
	beq.w part
	addq.l #1, a4
	cmpi.b #'A', d0
	blo.w folded
	cmpi.b #'Z', d0
	bhi.w folded
	addi.b #32, d0
	move.l #1<<UNFOLDED_BIT, ParseFrame.Fold(sp)
folded
	move.b d0, (a2)+
	move.l d5, d3
	lsl.l #5, d5
	add.l d3, d5
	add.l d0, d5
	bra.w scan
part
	move.l a2, d0
	sub.l sp, d0
	move.l d0, ParseFrame.Length(sp)
	lea ParseFrame.Folded(sp), a1
	move.l #TEXT_TAG, d3
	bsr.w searchText
	bne.w bad
	tst.l d1
	bne.w edge
	tst.l d7
	beq.w good
	tst.l ParseFrame.Length(sp)
	beq.w empty
	tst.l ParseFrame.Extent(sp)
	bne.w backed
	; A speculative lookup retains just its new component. Full spellings
	; are recorded when binding publishes an identity.
	movea.l ParseFrame.Part(sp), a1
	move.l ParseFrame.Length(sp), d0
	movea.l a6, a0
	bsr.w remember
	bne.w bad
	move.l d2, d1
	bra.w foldOffset
backed
	move.l ParseFrame.Extent(sp), d1
	subq.l #1, d1
	move.l ParseFrame.Part(sp), d0
	sub.l ParseFrame.Source(sp), d0
	add.l d0, d1
foldOffset
	or.l ParseFrame.Fold(sp), d1
	bra.w insert
empty
	moveq #0, d1
insert
	move.l ParseFrame.Length(sp), d0
	move.l #TEXT_TAG, d3
	bsr.w insertText
	bne.w bad
edge
	move.l d7, d2
	move.l a4, d3
	sub.l d6, d3
	move.l d4, d0
	bsr.w pair
	bne.w bad
	tst.l d1
	beq.w good
	move.l d1, d4
	cmpa.l a5, a4
	beq.w good
	addq.l #1, a4
	bra.w start
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #PARSE_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; parse

; A6=State,A1=bytes,D0=length,D3=text tag,D5=byte hash. D0/CCR=status,
; D1=interned ID or zero. Component queries are already folded.
searchText	.block
	movem.l d2-d7/a0-a5, -(sp)
	movea.l a1, a4
	move.l d0, d6
	move.l d3, d4
	or.l d6, d4
	eor.l d4, d5
	eori.l #$9e3779b9, d5
	bsr.w head
chain
	tst.l d1
	beq.w good
	move.l d1, d0
	bsr.w nodeAt
	bne.w bad
	cmp.l Node.Hash(a2), d5
	bne.w next
	cmp.l Node.Key(a2), d4
	bne.w next
	tst.l d6
	beq.w good
	movea.l d1, a5
	move.l Node.Value(a2), d1
	move.l d1, d7
	bclr #UNFOLDED_BIT, d1
	movea.l a6, a0
	jsr pager.acquire
	bne.w bad
	cmp.l d6, d2
	blo.w short
	movea.l a4, a0
	move.l d6, d0
	tst.l d7
	bmi.w foldedByte
compare
	cmpm.b (a0)+, (a1)+
	bne.w mismatch
	subq.l #1, d0
	bne.w compare
	bra.w matched
foldedByte
	move.b (a1)+, d2
	cmp.b (a0)+, d2
	beq.w nextByte
	cmpi.b #'A', d2
	blo.w mismatch
	cmpi.b #'Z', d2
	bhi.w mismatch
	addi.b #32, d2
	cmp.b -1(a0), d2
	bne.w mismatch
nextByte
	subq.l #1, d0
	bne.w foldedByte
matched
	movea.l a6, a0
	move.l d3, d1
	jsr pager.releaseView
	bne.w bad
	move.l a5, d1
	bra.w good
mismatch
	movea.l a6, a0
	move.l d3, d1
	jsr pager.releaseView
	bne.w bad
	bra.w next
short
	movea.l a6, a0
	move.l d3, d1
	jsr pager.releaseView
	bra.w bad
next
	move.l Node.Next(a2), d1
	bra.w chain
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; searchText

; A6=State,D0=length,D1=text offset,D3=tag,D5=byte hash. D0/CCR=status,
; D1=inserted ID. The backing bytes are already committed.
insertText	.block
	movem.l d4-d6, -(sp)
	move.l d3, d4
	or.l d0, d4
	eor.l d4, d5
	eori.l #$9e3779b9, d5
	move.l d1, d6
	bsr.w addNode
	movem.l (sp)+, d4-d6
	rts
	.bend  ; insertText

; A6=State,D0=parent,D1=component,D2=allow insertion,D3=prefix byte length.
; D0/CCR=status,D1=path or zero.
pair	.block
	movem.l d2-d7/a0-a3, -(sp)
	move.l d0, d4
	move.l d1, d6
	move.l d4, d5
	lsl.l #5, d5
	add.l d4, d5
	eor.l d6, d5
	andi.l #$00ffffff, d5
	ror.l #8, d3
	or.l d3, d5
	bsr.w head
chain
	tst.l d1
	beq.w absent
	move.l d1, d0
	bsr.w nodeAt
	bne.w done
	cmp.l Node.Key(a2), d4
	bne.w next
	cmp.l Node.Value(a2), d6
	beq.w good
next
	move.l Node.Next(a2), d1
	bra.w chain
absent
	tst.l d2
	beq.w good
	bsr.w addNode
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d2-d7/a0-a3
	tst.l d0
	rts
	.bend  ; pair

; A6=State,D0=node ID. A2=resident row,D0/CCR=status.
nodeAt	.block
	subq.l #1, d0
	bcs.w bad
	cmpi.l #NODE_LIMIT/NODE_BYTES, d0
	bhs.w bad
	lsl.l #NODE_SHIFT, d0
	cmp.l State.Nodes+memory.Block.Used(a6), d0
	bhs.w bad
	movea.l State.Nodes+memory.Block.Pointer(a6), a2
	adda.l d0, a2
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; nodeAt

; A6=State,D5=hash. D1=head ID. A3=bucket pointer when allocated.
head	.block
	movea.l State.Buckets+memory.Block.Pointer(a6), a3
	moveq #0, d1
	cmpa.w #0, a3
	beq.w done
	move.l d5, d0
	and.l State.Mask(a6), d0
	lsl.l #2, d0
	adda.l d0, a3
	move.l (a3), d1
done
	rts
	.bend  ; head

; A6=State,D4=key,D5=hash,D6=value. D1=new ID,D0/CCR=status.
; Both allocations precede linking. Rehashing never changes a node ID.
addNode	.block
	movem.l d2-d3/d7/a0-a3, -(sp)
	move.l State.Nodes+memory.Block.Used(a6), d7
	lea State.Nodes(a6), a0
	move.l d7, d0
	addi.l #NODE_BYTES, d0
	move.l #NODE_LIMIT, d1
	jsr memory.reserveBounded
	bne.w done
	bsr.w growBuckets
	bne.w done
	bsr.w head
	movea.l State.Nodes+memory.Block.Pointer(a6), a2
	adda.l d7, a2
	move.l d5, Node.Hash(a2)
	move.l d1, Node.Next(a2)
	move.l d4, Node.Key(a2)
	move.l d6, Node.Value(a2)
	addi.l #NODE_BYTES, State.Nodes+memory.Block.Used(a6)
	move.l d7, d1
	lsr.l #NODE_SHIFT, d1
	addq.l #1, d1
	move.l d1, (a3)
	moveq #0, d0
done
	movem.l (sp)+, d2-d3/d7/a0-a3
	tst.l d0
	rts
	.bend  ; addNode

; A6=State,D7=current node bytes. D0/CCR=status. Clobbers D1-D3/A0-A3.
growBuckets	.block
	move.l State.Mask(a6), d3
	beq.w initial
	cmpi.l #BUCKET_MAX-1, d3
	beq.w good
	move.l d7, d0
	lsr.l #NODE_SHIFT, d0
	cmp.l d3, d0
	bls.w good
	addq.l #1, d3
	add.l d3, d3
	bra.w allocate
initial
	moveq #BUCKET_MIN, d3
allocate
	move.l d3, d0
	lsl.l #2, d0
	move.l #BUCKET_MAX*4, d1
	lea State.Buckets(a6), a0
	; Only the rebuilt index needs to be retained on success.
	jsr memory.reserveBounded
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	movea.l a1, a3
	subq.l #1, d3
	move.l d3, State.Mask(a6)
	move.l d3, d0
clear
	clr.l (a1)+
	dbra d0, clear
	move.l d7, d2
	beq.w good
	movea.l State.Nodes+memory.Block.Pointer(a6), a2
	moveq #1, d1
rehash
	move.l Node.Hash(a2), d0
	and.l d3, d0
	lsl.l #2, d0
	move.l 0(a3, d0.l), Node.Next(a2)
	move.l d1, 0(a3, d0.l)
	addq.l #1, d1
	adda.w #NODE_BYTES, a2
	subi.l #NODE_BYTES, d2
	bne.w rehash
good
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; growBuckets
	.endsection
	.endmodule
