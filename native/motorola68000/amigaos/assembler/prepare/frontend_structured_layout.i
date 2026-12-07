; Structured capture slots use ordinary scalar records during layout replay.
; Identities are allocated by the template owner before these builders run.
	.use opforge.vm.prvm.packed_branch as structuredBranches
	.pub
STRUCTURED_EQUAL = 0
STRUCTURED_PRESENT = 1
STRUCTURED_END = 2
STRUCTURED_IF_PRESENT = 3
STRUCTURED_BRANCH_COUNT = 4
STRUCTURED_VALUE_LOCAL_BIT = 31
STRUCTURED_RECORD_MAX = writer.RECORD_HEADER_BYTES+parser_abi.PRVM_PACKED_DOT_BYTES+writer.NAME_TOKEN_BYTES+1+writer.NUMBER_BYTES

; A0=Frame. Allocate private layout capture cells for handle, count and text.
; D0/CCR=status,D1=handle slot; other registers preserved.
structuredNewSlot	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #SCOPE_STATE, a0
	jsr templates.newLayoutSlot
	movea.l (sp)+, a0
	rts
	.bend  ; structuredNewSlot

; A0=Frame,D0=destination slot,D1=capture or bit31|source slot.
; D0/CCR=status. Other registers preserved. Retain the list count with identity.
structuredSet	.block
	movem.l d1-d4/a0-a2/a5, -(sp)
	movea.l a0, a5
	move.l d0, d4
	move.l d1, d3
	moveq #writer.CAPTURE_SET, d2
	moveq #writer.CAPTURE_LENGTH_UNAVAILABLE, d1
	tst.l d3
	beq.w record
	bmi.w copy
	movea.l Frame.QueryBody(a5), a2
	cmpa.w #0, a2
	beq.w record
	move.l d3, d1
	moveq #BODY_COUNT, d0
	jsr (a2)
	moveq #writer.CAPTURE_SET, d2
	tst.l d0
	beq.w record
	moveq #writer.CAPTURE_LENGTH_UNAVAILABLE, d1
	bra.w record
copy
	bclr #STRUCTURED_VALUE_LOCAL_BIT, d3
	moveq #writer.CAPTURE_COPY, d2
record
	bsr.w packedCaptureLocal
	movem.l (sp)+, d1-d4/a0-a2/a5
	tst.l d0
	rts
	.bend  ; structuredSet

; A0=Frame,D0=handle slot. D0/CCR=status; other registers preserved.
; A layout-selected .for checks the selected value before any candidate executes.
structuredCheckList	.block
	movem.l d1-d4/a0/a5, -(sp)
	movea.l a0, a5
	move.l d0, d4
	moveq #0, d3
	moveq #writer.CAPTURE_REQUIRE_LIST, d2
	moveq #writer.CAPTURE_LENGTH_UNAVAILABLE, d1
	bsr.w packedCaptureLocal
	movem.l (sp)+, d1-d4/a0/a5
	tst.l d0
	rts
	.bend  ; structuredCheckList

; A0=Frame,D0=handle slot. Check a direct text read at its authored row.
; D0/CCR=status; other registers preserved.
structuredCheckText	.block
	movem.l d1-d4/a0/a5, -(sp)
	movea.l a0, a5
	move.l d0, d4
	moveq #0, d3
	moveq #writer.CAPTURE_REQUIRE_TEXT, d2
	moveq #0, d1
	bsr.w packedCaptureLocal
	movem.l (sp)+, d1-d4/a0/a5
	tst.l d0
	rts
	.bend  ; structuredCheckText

; A0=Frame,A1=borrowed node text,D0=handle slot,D1=full length,D2=offset.
; Write one bounded row. D0/CCR=status,D2=next offset, other registers kept.
structuredTextChunk	.block
	movem.l d1/d3-d4/a0-a1/a5, -(sp)
	movea.l a0, a5
	clr.l Frame.Used(a5)
	move.l d0, d4
	cmpi.l #writer.MAX_SOURCE_LINE_BYTES, d1
	bhi.w bad
	move.l d1, d3
	sub.l d2, d3
	bcs.w bad
	cmpi.l #writer.CAPTURE_TEXT_CHUNK_BYTES, d3
	bls.w sizeReady
	move.l #writer.CAPTURE_TEXT_CHUNK_BYTES, d3
sizeReady
	move.l d3, d0
	addi.l #writer.CAPTURE_TEXT_PREFIX_BYTES, d0
	cmp.l Frame.Capacity(a5), d0
	bhi.w bad
	move.l d0, Frame.Used(a5)
	movea.l Frame.Output(a5), a0
	subq.l #1, d0
	move.b d0, writer.RecordHeader.Length(a0)
	move.b #writer.FLAG_LAYOUT, writer.RecordHeader.Flags(a0)
	move.b #writer.LAYOUT_CAPTURE_LOCAL, writer.CaptureLocal.Opcode(a0)
	move.w d4, writer.CaptureLocal.Slot(a0)
	tst.l d2
	bne.w continuation
	move.b #writer.CAPTURE_SET_TEXT, writer.CaptureLocal.Action(a0)
	move.l d1, writer.CaptureLocal.Value(a0)
	bra.w payload
continuation
	move.b #writer.CAPTURE_TEXT_CONTINUE, writer.CaptureLocal.Action(a0)
	move.l d2, writer.CaptureLocal.Value(a0)
payload
	lea writer.CAPTURE_TEXT_PREFIX_BYTES(a0), a0
	adda.l d2, a1
	add.l d3, d2
	bra.w copyReady
copy
	move.b (a1)+, (a0)+
	subq.l #1, d3
copyReady
	tst.l d3
	bne.w copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/d3-d4/a0-a1/a5
	tst.l d0
	rts
	.bend  ; structuredTextChunk

	.priv
; A5=Frame,D4=destination,D3=source or handle,D2=action,D1=list count.
packedCaptureLocal	.block
	cmpi.l #writer.CAPTURE_LOCAL_BYTES, Frame.Capacity(a5)
	blo.w bad
	cmpi.l #$fffd, d4
	bhi.w bad
	movea.l Frame.Output(a5), a0
	move.b #writer.CAPTURE_LOCAL_BYTES-1, writer.RecordHeader.Length(a0)
	move.b #writer.FLAG_LAYOUT, writer.RecordHeader.Flags(a0)
	move.b #writer.LAYOUT_CAPTURE_LOCAL, writer.CaptureLocal.Opcode(a0)
	move.b d2, writer.CaptureLocal.Action(a0)
	move.w d4, writer.CaptureLocal.Slot(a0)
	move.l d3, writer.CaptureLocal.Value(a0)
	move.l d1, writer.CaptureLocal.Length(a0)
	move.l #writer.CAPTURE_LOCAL_BYTES, Frame.Used(a5)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; packedCaptureLocal
	.pub

; A0=Frame,D0=STRUCTURED_* kind,D1=slot ID,D2=literal capture handle.
; D0/CCR=status. Other registers preserved. Publish a prepared branch record.
structuredBranch	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	bsr.w writeStructuredBranch
	bne.w done
	bsr.w prepareStructuredRecord
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; structuredBranch

; Same inputs as structuredBranch. Write a raw numeric branch into Output and
; set Used, preserving the original source line for normal conditional handling.
; D0/CCR=status; all other registers preserved. No branch selection occurs here.
writeStructuredBranch	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	move.l d0, d7
	cmpi.l #STRUCTURED_BRANCH_COUNT, d7
	bhs.w bad
	cmpi.l #STRUCTURED_RECORD_MAX, Frame.Capacity(a5)
	blo.w bad
	cmpi.l #STRUCTURED_END, d7
	beq.w identityReady
	cmpi.l #$ffff, d1
	bhi.w bad
identityReady
	lea StructuredBranchRoles, a0
	moveq #0, d6
	move.b 0(a0, d7.l), d6
	movea.l Frame.Package(a5), a0
	move.l package.Header.BranchPlan(a0), d0
	beq.w bad
	adda.l d0, a0
	moveq #0, d5
	move.b structuredBranches.Program.Count(a0), d5
	beq.w bad
	lea structuredBranches.Program.Rows(a0), a0
find
	cmp.b structuredBranches.Row.Role(a0), d6
	beq.w found
	adda.w #structuredBranches.ROW_BYTES, a0
	subq.w #1, d5
	bne.w find
	bra.w bad
found
	move.w structuredBranches.Row.Head(a0), d6
	movea.l Frame.Output(a5), a0
	move.b #writer.FLAG_INDENT, writer.RecordHeader.Flags(a0)
	lea writer.RECORD_HEADER_BYTES(a0), a1
	move.b #parser_abi.PRVM_TOKEN_KIND_DOT, (a1)+
	clr.b (a1)+
	move.w d6, (a1)+
	clr.b (a1)+
	cmpi.l #STRUCTURED_END, d7
	beq.w sized
	clr.b (a1)+
	move.w d1, (a1)+
	clr.b (a1)+
	tst.l d7
	bne.w sized
	move.b #parser_abi.PRVM_TOKEN_KIND_OP_EQ, (a1)+
	move.b #parser_abi.PRVM_TOKEN_KIND_NUMBER, (a1)+
	move.l d2, (a1)+
sized
	move.l a1, d0
	sub.l a0, d0
	move.l d0, Frame.Used(a5)
	subq.l #1, d0
	move.b d0, writer.RecordHeader.Length(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; writeStructuredBranch

; A0=Frame. Publish the ordinary source error for an unset splice target.
; D0/CCR=status; other registers preserved. The original source line survives.
structuredError	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	cmpi.l #writer.RECORD_HEADER_BYTES+parser_abi.PRVM_PACKED_DOT_BYTES+2+StructuredUnsetEnd-StructuredUnset, Frame.Capacity(a5)
	blo.w bad
	movea.l Frame.Package(a5), a0
	move.w package.Header.ErrorDirective(a0), d1
	movea.l Frame.Output(a5), a0
	move.b #writer.FLAG_INDENT, writer.RecordHeader.Flags(a0)
	lea writer.RECORD_HEADER_BYTES(a0), a1
	move.b #parser_abi.PRVM_TOKEN_KIND_DOT, (a1)+
	clr.b (a1)+
	move.w d1, (a1)+
	clr.b (a1)+
	move.b #parser_abi.PRVM_TOKEN_KIND_STRING, (a1)+
	move.b #StructuredUnsetEnd-StructuredUnset, (a1)+
	lea StructuredUnset, a2
	moveq #StructuredUnsetEnd-StructuredUnset-1, d1
copy
	move.b (a2)+, (a1)+
	dbra d1, copy
	move.l a1, d0
	sub.l a0, d0
	subq.l #1, d0
	move.b d0, writer.RecordHeader.Length(a0)
	bsr.w prepareStructuredRecord
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; structuredError

	.priv
; A5=Frame. The bounded raw record is in Output. D0/CCR=status.
; D1/A0-A2/A6 scratch. Preparation and data copying retain normal ownership.
prepareStructuredRecord	.block
	movea.l Frame.Scratch(a5), a6
	movea.l Frame.Output(a5), a0
	lea PREPARED_LINE(a6), a1
	movea.l Frame.Package(a5), a2
	jsr prepare.line
	bne.w done
	move.l d1, d0
	movea.l a5, a0
	lea PREPARED_LINE(a6), a1
	bsr.w data
done
	tst.l d0
	rts
	.bend  ; prepareStructuredRecord

StructuredUnset	.byte "Structured macro local is unset"
StructuredUnsetEnd
StructuredBranchRoles
	.byte structuredBranches.IF, structuredBranches.GUARD, structuredBranches.ENDIF, structuredBranches.IF
	.align 2
