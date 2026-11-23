; Typed semantic rows over the single finalized assembly interface.
; @opforge-owner: opforge.assembler.modules.semantic_exports
	.module opforge.assembler.modules.semantic_exports
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.values.values as values
	.pub
	.include "assembly_interface_layout.i"
NAME_LIMIT = 255
Frame	.struct
Owner	.long ?  ; borrowed compact canonical values.Owner
Exports	.long ?  ; borrowed finalized rows, pointer-valued spellings
ExportCount	.long ?
Members	.long ?
MemberCount	.long ?
	.endstruct
FRAME_BYTES = Frame.MemberCount+4
OK = 0
INVALID = 1
NOT_FOUND = 2
FRAGMENT_ADDRESS = $100
FORWARDED_ENTITY = $101
	.section code, kind=code
	.pub
; A0=readable fixed Header,D0=complete extent. Canonical bounded geometry only.
; D0/CCR=status; all other registers preserved. No payload is read.
validateHeader	.block
	movem.l d1-d3/a0, -(sp)
	move.l a0, d1
	beq.w bad
	btst #0, d1
	bne.w bad
	add.l d0, d1
	bcs.w bad
	cmpi.l #HEADER_BYTES, d0
	blo.w bad
	cmpi.l #memory.LIMIT, d0
	bhi.w bad
	cmpi.l #MAGIC, Header.Magic(a0)
	bne.w bad
	cmp.l Header.Bytes(a0), d0
	bne.w bad
	move.l #HEADER_BYTES, d1
	cmp.l Header.Dependencies(a0), d1
	bne.w bad
	move.l Header.DependencyCount(a0), d2
	cmpi.l #65535, d2
	bhi.w bad
	mulu.l #DEPENDENCY_BYTES, d2
	add.l d2, d1
	bcs.w bad
	cmp.l Header.Imports(a0), d1
	bne.w bad
	move.l Header.ImportCount(a0), d2
	cmpi.l #65535, d2
	bhi.w bad
	mulu.l #IMPORT_BYTES, d2
	add.l d2, d1
	bcs.w bad
	cmp.l Header.Exports(a0), d1
	bne.w bad
	move.l Header.ExportCount(a0), d2
	cmpi.l #memory.LIMIT/EXPORT_BYTES, d2
	bhi.w bad
	mulu.l #EXPORT_BYTES, d2
	add.l d2, d1
	bcs.w bad
	cmp.l Header.Members(a0), d1
	bne.w bad
	move.l Header.MemberCount(a0), d2
	cmpi.l #memory.LIMIT/MEMBER_BYTES, d2
	bhi.w bad
	mulu.l #MEMBER_BYTES, d2
	add.l d2, d1
	bcs.w bad
	cmp.l Header.Bindings(a0), d1
	bne.w bad
	move.l Header.BindingCount(a0), d2
	cmpi.l #memory.LIMIT/BINDING_BYTES, d2
	bhi.w bad
	mulu.l #BINDING_BYTES, d2
	add.l d2, d1
	bcs.w bad
	cmp.l Header.Templates(a0), d1
	bne.w bad
	move.l Header.TemplateCount(a0), d2
	cmpi.l #memory.LIMIT/TEMPLATE_BYTES, d2
	bhi.w bad
	mulu.l #TEMPLATE_BYTES, d2
	add.l d2, d1
	bcs.w bad
	tst.l Header.Symbols(a0)
	bne.w symbolDirectory
	tst.l Header.SymbolCount(a0)
	bne.w bad
	bra.w names
symbolDirectory
	cmp.l Header.Symbols(a0), d1
	bne.w bad
	move.l Header.SymbolCount(a0), d2
	cmpi.l #memory.LIMIT/SYMBOL_BYTES, d2
	bhi.w bad
	mulu.l #SYMBOL_BYTES, d2
	add.l d2, d1
	bcs.w bad
names
	cmp.l Header.Names(a0), d1
	bne.w bad
	add.l Header.NameBytes(a0), d1
	bcs.w bad
	addq.l #7, d1
	bcs.w bad
	andi.l #$fffffff8, d1
	cmp.l Header.Arena(a0), d1
	bne.w bad
	add.l Header.ArenaBytes(a0), d1
	bcs.w bad
	addq.l #3, d1
	bcs.w bad
	andi.l #$fffffffc, d1
	cmp.l Header.Data(a0), d1
	bne.w bad
	add.l Header.DataBytes(a0), d1
	bcs.w bad
	cmp.l d0, d1
	bne.w bad
	move.l Header.BindingBase(a0), d1
	cmpi.l #65535, d1
	bhi.w bad
	add.l Header.BindingCount(a0), d1
	cmpi.l #65536, d1
	bhi.w bad
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; validateHeader
	.priv
inputName	.block
	movem.l d1/a0, -(sp)
	tst.l d0
	beq.w bad
	cmpi.l #NAME_LIMIT, d0
	bhi.w bad
	move.l a0, d1
	beq.w bad
	add.l d0, d1
	bcs.w bad
	move.l d0, d1
next
	tst.b (a0)+
	beq.w bad
	subq.l #1, d1
	bne.w next
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; inputName
	.include "interface_read.i"
	.endsection
	.endmodule
