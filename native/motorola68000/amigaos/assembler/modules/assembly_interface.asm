; Final assembly interface. Prepared rows are serialized once into the OFMI tail.
; @opforge-owner: opforge.assembler.modules.assembly_interface
	.module opforge.assembler.modules.assembly_interface
	.cpu 68020
	.use opforge.assembler.modules.semantic_exports as semantics
	.use opforge.assembler.modules.template_format as templates
	.use opforge.assembler.values.values as values
	.use opforge.platform.memory as memory
	.pub
	.include "assembly_interface_layout.i"
Frame	.struct
Owner	.long ?  ; compact canonical values.Owner
Exports	.long ?  ; finalized semantic rows, pointer-valued spellings
ExportCount	.long ?
Members	.long ?
MemberCount	.long ?
Capture	.long ?  ; optional transient templates.Capture, not a wire image
Output	.long ?  ; zero measures; otherwise final OFMI tail
Capacity	.long ?
Used	.long ?
Dependencies	.long ?
DependencyCount	.long ?
Imports	.long ?
ImportCount	.long ?
Symbols	.long ?  ; finalized output rows, pointer-valued spellings
SymbolCount	.long ?
SourceSymbols	.long ?  ; traversal-dependent numbering requires source for symbol maps
	.endstruct
FRAME_BYTES = Frame.SourceSymbols+4
OK = 0
INVALID = 1
NOT_FOUND = 2
	.section code, kind=code
	.pub
; A0=prepared Frame; Output=0 measures. D0/CCR=status; others preserved.
; Rows, names and compact arenas remain borrowed until return. Output is disjoint.
; One canonical directory owns every offset; no intermediate serialized image.
; Failed output is unpublished and must be discarded; Used changes on success.
build	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -HEADER_BYTES(sp), sp
	movea.l a0, a6
	movea.l sp, a4
	movea.l sp, a1
	moveq #HEADER_BYTES/4-1, d0
clearHeader
	clr.l (a1)+
	dbra d0, clearHeader
	move.l #MAGIC, Header.Magic(a4)
	move.l #HEADER_BYTES, d6
	move.l d6, Header.Dependencies(a4)
	move.l Frame.DependencyCount(a6), d0
	cmpi.l #65535, d0
	bhi.w bad
	move.l d0, Header.DependencyCount(a4)
	mulu.l #DEPENDENCY_BYTES, d0
	add.l d0, d6
	bcs.w bad
	move.l d6, Header.Imports(a4)
	move.l Frame.ImportCount(a6), d0
	cmpi.l #65535, d0
	bhi.w bad
	move.l d0, Header.ImportCount(a4)
	mulu.l #IMPORT_BYTES, d0
	add.l d0, d6
	bcs.w bad
	move.l d6, Header.Exports(a4)
	move.l Frame.ExportCount(a6), d0
	cmpi.l #memory.LIMIT/EXPORT_BYTES, d0
	bhi.w bad
	move.l d0, Header.ExportCount(a4)
	mulu.l #EXPORT_BYTES, d0
	add.l d0, d6
	bcs.w bad
	move.l d6, Header.Members(a4)
	move.l Frame.MemberCount(a6), d0
	cmpi.l #memory.LIMIT/MEMBER_BYTES, d0
	bhi.w bad
	move.l d0, Header.MemberCount(a4)
	mulu.l #MEMBER_BYTES, d0
	add.l d0, d6
	bcs.w bad
	movea.l Frame.Capture(a6), a3
	move.l d6, Header.Bindings(a4)
	move.l a3, d0
	beq.w noBindings
	move.l templates.CaptureState.Base(a3), Header.BindingBase(a4)
	move.l templates.CaptureState.Bindings+memory.Block.Used(a3), d0
	add.l d0, d6
	bcs.w bad
	moveq #BINDING_BYTES, d1
	divu.l d1, d0
	move.l d0, Header.BindingCount(a4)
noBindings
	move.l d6, Header.Templates(a4)
	move.l a3, d0
	beq.w noTemplates
	move.l templates.CaptureState.Rows+memory.Block.Used(a3), d0
	add.l d0, d6
	bcs.w bad
	moveq #TEMPLATE_BYTES, d1
	divu.l d1, d0
	move.l d0, Header.TemplateCount(a4)
	move.l templates.CaptureState.Data+memory.Block.Used(a3), Header.DataBytes(a4)
noTemplates
	tst.l Frame.SourceSymbols(a6)
	beq.w symbolDirectory
	tst.l Frame.SymbolCount(a6)
	bne.w bad
	moveq #0, d0
	bra.w symbolSpanReady  ; cleared header, no serialized symbol directory
symbolDirectory
	move.l d6, Header.Symbols(a4)
	move.l Frame.SymbolCount(a6), d0
	cmpi.l #memory.LIMIT/SYMBOL_BYTES, d0
	bhi.w bad
	move.l d0, Header.SymbolCount(a4)
	mulu.l #SYMBOL_BYTES, d0
	beq.w symbolSpanReady
	move.l Frame.Symbols(a6), d1
	beq.w bad
	btst #0, d1
	bne.w bad
	add.l d0, d1
	bcs.w bad
symbolSpanReady
	add.l d0, d6
	bcs.w bad
	move.l d6, Header.Names(a4)
	movea.l Frame.Dependencies(a6), a2
	move.l Frame.DependencyCount(a6), d7
dependencyName
	tst.l d7
	beq.w exportNames
	movea.l Dependency.Name(a2), a0
	move.l Dependency.NameBytes(a2), d0
	bsr.w objectName
	bne.w bad
	add.l Dependency.NameBytes(a2), d6
	bcs.w bad
	adda.w #DEPENDENCY_BYTES, a2
	subq.l #1, d7
	bra.w dependencyName
exportNames
	movea.l Frame.Exports(a6), a2
	move.l Frame.ExportCount(a6), d7
exportName
	tst.l d7
	beq.w memberNames
	add.l Export.NameBytes(a2), d6
	bcs.w bad
	adda.w #EXPORT_BYTES, a2
	subq.l #1, d7
	bra.w exportName
memberNames
	movea.l Frame.Members(a6), a2
	move.l Frame.MemberCount(a6), d7
memberName
	tst.l d7
	beq.w bindingNames
	add.l Member.NameBytes(a2), d6
	bcs.w bad
	adda.w #MEMBER_BYTES, a2
	subq.l #1, d7
	bra.w memberName
bindingNames
	move.l d6, d5  ; first binding spelling in the unified arena
	move.l a3, d0
	beq.w symbolNames
	add.l templates.CaptureState.Names+memory.Block.Used(a3), d6
	bcs.w bad
symbolNames
	movea.l Frame.Symbols(a6), a2
	move.l Frame.SymbolCount(a6), d7
symbolName
	tst.l d7
	beq.w namesReady
	move.l Symbol.NameBytes(a2), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	tst.l Symbol.Name(a2)
	beq.w bad
	add.l d0, d6
	bcs.w bad
	adda.w #SYMBOL_BYTES, a2
	subq.l #1, d7
	bra.w symbolName
namesReady
	move.l d6, d0
	sub.l Header.Names(a4), d0
	move.l d0, Header.NameBytes(a4)
	addq.l #7, d6
	bcs.w bad
	andi.l #$fffffff8, d6
	move.l d6, Header.Arena(a4)
	movea.l Frame.Owner(a6), a0
	move.l a0, d0
	beq.w bad
	move.l values.Owner.Arena+memory.Block.Used(a0), d0
	move.l d0, Header.ArenaBytes(a4)
	add.l d0, d6
	bcs.w bad
	addq.l #3, d6
	bcs.w bad
	andi.l #$fffffffc, d6
	move.l d6, Header.Data(a4)
	add.l Header.DataBytes(a4), d6
	bcs.w bad
	cmpi.l #memory.LIMIT, d6
	bhi.w bad
	move.l d6, Header.Bytes(a4)
	movea.l Frame.Output(a6), a5
	move.l a5, d0
	beq.w measured
	btst #0, d0
	bne.w bad
	add.l d6, d0
	bcs.w bad
	cmp.l Frame.Capacity(a6), d6
	bhi.w bad
	movea.l a5, a1
	move.l d6, d0
zero
	clr.b (a1)+
	subq.l #1, d0
	bne.w zero
	movea.l a4, a0
	movea.l a5, a1
	moveq #HEADER_BYTES, d0
	bsr.w copy
	move.l Header.Names(a4), d4
	movea.l Frame.Dependencies(a6), a2
	move.l Frame.DependencyCount(a6), d7
writeDependency
	tst.l d7
	beq.w writeImports
	move.l d4, (a1)+
	move.l Dependency.NameBytes(a2), (a1)+
	movea.l Dependency.Name(a2), a0
	move.l Dependency.NameBytes(a2), d0
	bsr.w name
	adda.w #DEPENDENCY_BYTES, a2
	subq.l #1, d7
	bra.w writeDependency
writeImports
	movea.l Frame.Imports(a6), a0
	move.l Frame.ImportCount(a6), d0
	mulu.l #IMPORT_BYTES, d0
	bsr.w copy
	movea.l Frame.Exports(a6), a2
	move.l Frame.ExportCount(a6), d7
writeExport
	tst.l d7
	beq.w writeMembers
	move.l Export.Id(a2), (a1)+
	moveq #0, d0
	tst.l Export.NameBytes(a2)
	beq.w privateName
	move.l d4, d0
privateName
	move.l d0, (a1)+
	move.l Export.NameBytes(a2), (a1)+
	move.l Export.Kind(a2), (a1)+
	move.l Export.Low(a2), (a1)+
	move.l Export.High(a2), (a1)+
	move.l Export.Provenance(a2), (a1)+
	movea.l Export.Name(a2), a0
	move.l Export.NameBytes(a2), d0
	bsr.w name
	adda.w #EXPORT_BYTES, a2
	subq.l #1, d7
	bra.w writeExport
writeMembers
	movea.l Frame.Members(a6), a2
	move.l Frame.MemberCount(a6), d7
writeMember
	tst.l d7
	beq.w writeBindings
	move.l Member.Id(a2), (a1)+
	move.l d4, (a1)+
	move.l Member.NameBytes(a2), (a1)+
	movea.l Member.Name(a2), a0
	move.l Member.NameBytes(a2), d0
	bsr.w name
	adda.w #MEMBER_BYTES, a2
	subq.l #1, d7
	bra.w writeMember
writeBindings
	move.l a3, d0
	beq.w writeSymbols
	movea.l templates.CaptureState.Bindings+memory.Block.Pointer(a3), a0
	move.l templates.CaptureState.Bindings+memory.Block.Used(a3), d0
	bsr.w copy
	movea.l a5, a2
	adda.l Header.Bindings(a4), a2
	move.l Header.BindingCount(a4), d7
rebaseBinding
	tst.l d7
	beq.w writeTemplates
	add.l d5, Binding.Name(a2)
	adda.w #BINDING_BYTES, a2
	subq.l #1, d7
	bra.w rebaseBinding
writeTemplates
	movea.l templates.CaptureState.Rows+memory.Block.Pointer(a3), a0
	move.l templates.CaptureState.Rows+memory.Block.Used(a3), d0
	bsr.w copy
	movea.l templates.CaptureState.Names+memory.Block.Pointer(a3), a0
	move.l templates.CaptureState.Names+memory.Block.Used(a3), d0
	bsr.w name
writeSymbols
	movea.l Frame.Symbols(a6), a2
	move.l Frame.SymbolCount(a6), d7
writeSymbol
	tst.l d7
	beq.w writeTemplateData
	move.l d4, (a1)+
	move.l Symbol.NameBytes(a2), (a1)+
	move.l Symbol.Visibility(a2), (a1)+
	move.l Symbol.Owner(a2), (a1)+
	move.l Symbol.Kind(a2), (a1)+
	move.l Symbol.Value(a2), (a1)+
	move.l Symbol.Fragment(a2), (a1)+
	movea.l Symbol.Name(a2), a0
	move.l Symbol.NameBytes(a2), d0
	bsr.w name
	adda.w #SYMBOL_BYTES, a2
	subq.l #1, d7
	bra.w writeSymbol
writeTemplateData
	move.l a3, d0
	beq.w writeArena
	movea.l a5, a1
	adda.l Header.Data(a4), a1
	movea.l templates.CaptureState.Data+memory.Block.Pointer(a3), a0
	move.l Header.DataBytes(a4), d0
	bsr.w copy
writeArena
	movea.l Frame.Owner(a6), a0
	move.l values.Owner.Arena+memory.Block.Pointer(a0), d0
	movea.l d0, a0
	movea.l a5, a1
	adda.l Header.Arena(a4), a1
	move.l Header.ArenaBytes(a4), d0
	bsr.w copy
	movea.l a5, a0
	move.l d6, d0
	bsr.w validate
	bne.w bad
measured
	move.l d6, Frame.Used(a6)
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	lea HEADER_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; build

; A0=readable fixed Header,D0=exact complete interface bytes.
; Validate bounded canonical directory geometry without reading its payload.
; D0/CCR=status; other registers preserved. Safe for the bounded store reader.
validateHeader	.block
	jsr semantics.validateHeader
	rts
	.bend  ; validateHeader

; A0=flat interface,D0=exact bytes. D0/CCR=status; others preserved.
; Semantic descriptors and closed capsules retain their specialized validation.
validate	.block
	bsr.w validateHeader
	bne.w done
	move.l Header.Bytes(a0), d0
	jsr semantics.validate
	bne.w done
	move.l Header.Bytes(a0), d0
	jsr templates.validate
	bne.w done
	movem.l d1-d7/a0-a3, -(sp)
	movea.l a0, a2
	movea.l a2, a0
	adda.l Header.Names(a2), a0
	adda.l Header.NameBytes(a2), a0
	movea.l a2, a1
	adda.l Header.Arena(a2), a1
	bsr.w padding
	bne.w bad
	movea.l a1, a0
	adda.l Header.ArenaBytes(a2), a0
	movea.l a2, a1
	adda.l Header.Data(a2), a1
	bsr.w padding
	bne.w bad
	movea.l a2, a3
	adda.l Header.Dependencies(a2), a3
	move.l Header.DependencyCount(a2), d7
dependency
	tst.l d7
	beq.w imports
	move.l Dependency.Name(a3), d1
	cmp.l Header.Names(a2), d1
	blo.w bad
	move.l Dependency.NameBytes(a3), d0
	add.l d0, d1
	bcs.w bad
	move.l Header.Names(a2), d2
	add.l Header.NameBytes(a2), d2
	cmp.l d2, d1
	bhi.w bad
	movea.l a2, a0
	adda.l Dependency.Name(a3), a0
	bsr.w objectName
	bne.w bad
	adda.w #DEPENDENCY_BYTES, a3
	subq.l #1, d7
	bra.w dependency
imports
	move.l Header.ImportCount(a2), d7
import
	tst.l d7
	beq.w symbols
	move.l Import.Dependency(a3), d0
	cmp.l Header.DependencyCount(a2), d0
	bhs.w bad
	cmpi.l #65535, Import.Entity(a3)
	bhi.w bad
	adda.w #IMPORT_BYTES, a3
	subq.l #1, d7
	bra.w import
symbols
	movea.l a2, a3
	adda.l Header.Symbols(a2), a3
	move.l Header.SymbolCount(a2), d7
symbol
	tst.l d7
	beq.w good
	cmpi.l #SYMBOL_PUBLIC, Symbol.Visibility(a3)
	bhi.w bad
	move.l Symbol.Kind(a3), d0
	beq.w absoluteSymbol
	cmpi.l #SYMBOL_FRAGMENT_RELATIVE, d0
	bne.w bad
	tst.l Symbol.Fragment(a3)
	beq.w bad
	bra.w symbolName
absoluteSymbol
	tst.l Symbol.Fragment(a3)
	bne.w bad
symbolName
	move.l Symbol.NameBytes(a3), d0
	beq.w bad
	cmpi.l #255, d0
	bhi.w bad
	move.l Symbol.Name(a3), d1
	cmp.l Header.Names(a2), d1
	blo.w bad
	add.l d0, d1
	bcs.w bad
	move.l Header.Names(a2), d2
	add.l Header.NameBytes(a2), d2
	cmp.l d2, d1
	bhi.w bad
	movea.l a2, a0
	adda.l Symbol.Name(a3), a0
symbolByte
	tst.b (a0)+
	beq.w bad
	subq.l #1, d0
	bne.w symbolByte
	adda.w #SYMBOL_BYTES, a3
	subq.l #1, d7
	bra.w symbol
good
	moveq #OK, d0
	bra.w checked
bad
	moveq #INVALID, d0
checked
	movem.l (sp)+, d1-d7/a0-a3
done
	tst.l d0
	rts
	.bend  ; validate

; A0=flat interface,D0=bytes. Return the same borrowed image, never a subimage.
; D0/CCR=status,A1=view,D1=bytes; other registers preserved.
valuesView	.block
	move.l d0, d1
	bsr.w validate
	bne.w done
	movea.l a0, a1
done
	tst.l d0
	rts
	.bend  ; valuesView
	.priv
; A0=start,A1=end of a bounded alignment gap. D0/CCR=status; A0 advances.
padding	.block
	cmpa.l a1, a0
	bhs.w good
	tst.b (a0)+
	bne.w bad
	bra.w padding
good
	moveq #OK, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; padding

; A0=source,D0=bytes,A5=image,D4=spelling cursor; A1=table cursor.
; Advances D4; preserves all other registers except D0/A0.
name	.block
	move.l a1, -(sp)
	movea.l a5, a1
	adda.l d4, a1
	add.l d0, d4
	bsr.w copy
	movea.l (sp)+, a1
	rts
	.bend  ; name
objectName	.block
	movem.l d1/a0, -(sp)
	tst.l d0
	beq.w bad
	cmpi.l #30, d0
	bhi.w bad
	move.l a0, d1
	beq.w bad
	add.l d0, d1
	bcs.w bad
next
	move.b (a0)+, d1
	cmpi.b #'.', d1
	beq.w accepted
	cmpi.b #'-', d1
	beq.w accepted
	cmpi.b #'_', d1
	beq.w accepted
	cmpi.b #'0', d1
	blo.w bad
	cmpi.b #'9', d1
	bls.w accepted
	cmpi.b #'A', d1
	blo.w bad
	cmpi.b #'Z', d1
	bls.w accepted
	cmpi.b #'a', d1
	blo.w bad
	cmpi.b #'z', d1
	bhi.w bad
accepted
	subq.l #1, d0
	bne.w next
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; objectName

; A0=source,A1=destination,D0=bytes; advances cursors, D0 becomes zero.
copy	.block
	.include "../../platform/copy_bytes.i"
	.bend  ; copy
	.endsection
	.endmodule
