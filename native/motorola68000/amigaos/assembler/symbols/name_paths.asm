; Interned ASCII name components, shared paths and original casing.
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
CASE_BYTES = (NAME_MAX+7)/8
TEXT_LIMIT = 65535*(NAME_MAX+CASE_BYTES)
	.priv
Node	.struct
Hash	.long ?  ; path hash keeps its byte length in the high byte
Next	.long ?
Key	.long ?  ; parent path ID, or tagged blob length
Value	.long ?  ; component ID, or text offset
	.endstruct
NODE_BYTES = Node.Value+4
NODE_SHIFT = 4
NODE_LIMIT = 65535*(2*records.NAME_BYTES+1)*NODE_BYTES
TEXT_TAG = $80000000
CASE_TAG = $c0000000
BLOB_TAGS = $c0000000
BUCKET_MIN = 64
BUCKET_MAX = 16384
Input	.struct
Folded	.res records.NAME_BYTES
Casing	.res CASE_BYTES
Mixed	.long ?
	.endstruct
INPUT_BYTES = Input.Mixed+4
	.section code, kind=code
	.pub
; A0=State,A1=DOS,A2=parent,D0=bounded text budget. D0/CCR=status.
; Names interned before attachment keep their IDs and text offsets.
configure	.block
	move.l #TEXT_LIMIT, State.Text+pager.State.Limit(a0)
	jmp pager.configureAdaptive
	.bend  ; configure

; A0=State,A1=name,D0=bytes. D0/CCR=status,D1=path,D2=casing ID or zero.
; A path or casing ID remains valid until release. Other registers preserved.
intern	.block
	moveq #1, d2
	bra.w parse
	.bend  ; intern

; Same input as intern. D0/CCR=status,D1=path or zero. No insertion.
find	.block
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w parse
	movem.l (sp)+, d2
	rts
	.bend  ; find

; A0=State,A1=destination,D0=length,D1=path,D2=casing or zero.
; Reconstruct the requested prefix in its original case. D0/CCR=status.
copy	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #CASE_BYTES+4, sp
	movea.l a0, a6
	movea.l a1, a5
	move.l d0, d7
	move.l d0, CASE_BYTES(sp)
	move.l d1, d6
	move.l d2, d5
	tst.l d7
	beq.w bad
	cmpi.l #NAME_MAX, d7
	bhi.w bad
	move.l d6, d0
	bsr.w nodeAt
	bne.w bad
	move.l Node.Hash(a2), d4
	rol.l #8, d4
	andi.l #$ff, d4
	cmp.l d4, d7
	bhi.w bad
	lea 0(a5, d7.l), a4
	clr.b (a4)
component
	move.l d6, d0
	bsr.w nodeAt
	bne.w bad
	move.l Node.Key(a2), d6
	bmi.w bad
	move.l Node.Value(a2), d0
	bsr.w nodeAt
	bne.w bad
	move.l Node.Key(a2), d0
	tst.l d0
	bpl.w bad
	bclr #31, d0
	cmpi.l #NAME_MAX, d0
	bhi.w bad
	cmp.l d4, d0
	bhi.w bad
	sub.l d0, d4
	move.l d7, d0
	sub.l d4, d0
	bls.w separator
	move.l d4, d7
	suba.l d0, a4
	move.l Node.Value(a2), d1
	movea.l a4, a1
	jsr pager.copy
	bne.w bad
separator
	tst.l d6
	beq.w textReady
	tst.l d4
	beq.w bad
	subq.l #1, d4
	cmp.l d4, d7
	bls.w component
	subq.l #1, d7
	move.b #'.', -(a4)
	bra.w component
textReady
	tst.l d4
	bne.w bad
	tst.l d7
	bne.w bad
	tst.l d5
	beq.w good
	move.l d5, d0
	bsr.w nodeAt
	bne.w bad
	move.l Node.Key(a2), d0
	move.l d0, d3
	andi.l #BLOB_TAGS, d3
	cmpi.l #CASE_TAG, d3
	bne.w bad
	andi.l #$3fffffff, d0
	move.l CASE_BYTES(sp), d7
	move.l d7, d4
	addq.l #7, d4
	lsr.w #3, d4
	cmp.l d4, d0
	blo.w bad
	move.l d4, d0
	move.l Node.Value(a2), d1
	movea.l sp, a1
	jsr pager.copy
	bne.w bad
	movea.l sp, a3
applyCase
	moveq #0, d4
	move.b (a3)+, d4
	moveq #7, d3
caseBit
	lsr.b #1, d4
	bcc.w nextByte
	andi.b #$df, (a5)
nextByte
	addq.l #1, a5
	subq.l #1, d7
	beq.w good
	dbra d3, caseBit
	bra.w applyCase
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #CASE_BYTES+4, sp
	movem.l (sp)+, d1-d7/a0-a6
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
; A0=State,A1=name,D0=length,D2=allow insertion. Equal folded text always
; traverses the same path, including empty components between literal dots.
parse	.block
	movem.l d3-d7/a0-a6, -(sp)
	suba.w #INPUT_BYTES, sp
	movea.l a0, a6
	move.l d0, d6
	move.l d2, d7
	tst.l d6
	beq.w bad
	cmpi.l #NAME_MAX, d6
	bhi.w bad
	lea Input.Casing(sp), a3
	.for CASE_BYTES/4
	clr.l (a3)+
	.endfor
	lea Input.Casing(sp), a3
	clr.l Input.Mixed(sp)
	lea Input.Folded(sp), a2
	moveq #0, d4
fold
	move.b (a1)+, d0
	cmpi.b #'A', d0
	blo.w folded
	cmpi.b #'Z', d0
	bhi.w folded
	addi.b #32, d0
	tst.l d7
	beq.w folded
	move.l d4, d3
	lsr.w #3, d3
	bset d4, 0(a3, d3.w)
	st Input.Mixed(sp)
folded
	move.b d0, (a2)+
	addq.l #1, d4
	cmp.l d6, d4
	blo.w fold
	lea Input.Folded(sp), a4
	movea.l a2, a5
	moveq #0, d4
start
	movea.l a4, a3
scan
	cmpa.l a5, a4
	beq.w part
	cmpi.b #'.', (a4)
	beq.w part
	addq.l #1, a4
	bra.w scan
part
	move.l a4, d0
	sub.l a3, d0
	movea.l a3, a1
	move.l d7, d2
	move.l #TEXT_TAG, d3
	bsr.w blob
	bne.w bad
	tst.l d1
	beq.w missing
	lea Input.Folded(sp), a0
	move.l a4, d3
	sub.l a0, d3
	move.l d4, d0
	bsr.w pair
	bne.w bad
	tst.l d1
	beq.w missing
	move.l d1, d4
	cmpa.l a5, a4
	beq.w pathReady
	addq.l #1, a4
	bra.w start
pathReady
	moveq #0, d2
	tst.l Input.Mixed(sp)
	beq.w good
	lea Input.Casing(sp), a1
	move.l d6, d0
	addq.l #7, d0
	lsr.w #3, d0
	moveq #1, d2
	move.l #CASE_TAG, d3
	bsr.w blob
	bne.w bad
	move.l d1, d2
good
	move.l d4, d1
	moveq #0, d0
	bra.w done
missing
	moveq #0, d1
	moveq #0, d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #INPUT_BYTES, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; parse

; A6=State,A1=bytes,D0=length,D2=allow insertion,D3=blob tag.
; D0/CCR=status,D1=interned ID or zero. Other registers preserved.
blob	.block
	movem.l d2-d7/a0-a5, -(sp)
	suba.w #records.NAME_BYTES, sp
	movea.l a1, a4
	move.l d2, d7
	move.l d0, d6
	move.l d3, d4
	or.l d6, d4
	move.l d4, d5
	move.l d6, d0
	beq.w hashed
	movea.l a4, a0
hash
	moveq #0, d1
	move.b (a0)+, d1
	move.l d5, d2
	lsl.l #5, d5
	add.l d2, d5
	add.l d1, d5
	subq.l #1, d0
	bne.w hash
hashed
	eori.l #$9e3779b9, d5
	bsr.w head
chain
	tst.l d1
	beq.w absent
	move.l d1, d0
	bsr.w nodeAt
	bne.w bad
	cmp.l Node.Hash(a2), d5
	bne.w next
	cmp.l Node.Key(a2), d4
	bne.w next
	tst.l d6
	beq.w good
	move.l d1, d3
	move.l Node.Value(a2), d1
	move.l d6, d0
	movea.l sp, a1
	movea.l a6, a0
	jsr pager.copy
	bne.w bad
	move.l d3, d1
	movea.l a4, a0
	move.l d6, d0
compare
	cmpm.b (a0)+, (a1)+
	bne.w next
	subq.l #1, d0
	bne.w compare
	bra.w good
next
	move.l Node.Next(a2), d1
	bra.w chain
absent
	tst.l d7
	beq.w good
	tst.l d6
	beq.w insert
	movea.l a6, a0
	move.l #TEXT_LIMIT, State.Text+pager.State.Limit(a6)
	movea.l a4, a1
	move.l d6, d0
	jsr pager.append
	bne.w bad
	move.l d1, d6
insert
	bsr.w addNode
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #records.NAME_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; blob

; A6=State,D0=parent,D1=component,D2=allow insertion,D3=prefix byte length.
; Same outputs as blob.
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
