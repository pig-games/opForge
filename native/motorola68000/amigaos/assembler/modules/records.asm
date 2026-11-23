; Internal prepared controls for saved-image fragments and outgoing identities.
; @opforge-owner: opforge.assembler.modules.records
; No source-language syntax, target semantics, payload bytes or process pointers.
	.module opforge.assembler.modules.records
	.cpu 68020
	.use opforge.assembler.source.records as source
	.use opforge.platform.memory as memory
	.pub
Object	.struct
Header	.res source.RECORD_HEADER_BYTES
Opcode	.byte ?
Module	.word ?
	.endstruct
OBJECT_BYTES = Object.Module+2
OP_OBJECT = 26
OK = 0
INVALID = 1
	.section code, kind=code
; A0=bounded occurrence,D0=exact bytes. D1=registry module on success.
; D0/CCR=status; other registers preserved.
objectView	.block
	movem.l d2, -(sp)
	cmpi.l #OBJECT_BYTES, d0
	bne.w bad
	moveq #0, d2
	move.b source.RecordHeader.Length(a0), d2
	addq.l #1, d2
	cmp.l d0, d2
	bne.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	beq.w bad
	cmpi.b #OP_OBJECT, Object.Opcode(a0)
	bne.w bad
	moveq #0, d1
	move.w Object.Module(a0), d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; objectView
	.endsection
	.endmodule
