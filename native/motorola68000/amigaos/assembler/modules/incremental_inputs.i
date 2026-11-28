; Private exact input spelling construction for modules.incremental.
; Match symbols/scope_configuration.i's reads, rather than ambient lexical state.
; A5 is the borrowed configuration scope; A6 is the explicit cache Session.
InputName	.struct
Entry	.res records.ENTRY_BYTES
Name	.res layout.NAME_BYTES
	.endstruct
INPUT_NAME_BYTES = InputName.Name+layout.NAME_BYTES
ProviderRow	.struct
Name	.long ?
Bytes	.long ?
	.endstruct
PROVIDER_ROW_BYTES = ProviderRow.Bytes+4

; D0=source identity. Append the canonical spelling used by configuration remap.
; D0/CCR=status,D2=entry owner index+1 on success; other registers preserved.
_inputId	.block
	cmpi.l #65535, d0
	bhi.w bad
	sub.w layout.State.Base(a5), d0
	bcs.w bad
	andi.l #$ffff, d0
	move.l d1, -(sp)
	moveq #0, d1
	bsr.w _inputName
	move.l (sp)+, d1
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; _inputId

; D0=lexical entry index,D1=nonzero to include its leaf boundary. Append the
; canonical spelling through the same copied lexical API used by seeding.
; D0/CCR=status,D2=entry owner index+1; other registers preserved. Stack-owned
; entry/name copies never borrow pager views or alter semantic scope state.
_inputName	.block
	movem.l d1/d3-d4/a0-a2, -(sp)
	suba.w #INPUT_NAME_BYTES, sp
	move.l d1, d4
	cmp.w layout.State.Count(a5), d0
	bhs.w bad
	lea layout.LEXICAL_STATE(a5), a0
	lea InputName.Entry(sp), a1
	jsr lexical.readEntry
	bne.w done
	move.l records.Entry.Name(a1), d0
	moveq #0, d1
	move.w records.Entry.Length(a1), d1
	moveq #0, d3
	move.w records.Entry.Leaf(a1), d3
	moveq #0, d2
	move.w records.Entry.Owner(a1), d2
	lea InputName.Name(sp), a1
	jsr lexical.copyName
	bne.w done
	movea.l a1, a0
	move.l d1, d0
	bsr.w _keyField
	bne.w done
	tst.l d4
	beq.w good
	; Logical map seeding takes this lexical suffix inside its owner.
	cmp.l d1, d3
	bhs.w bad
	move.l d3, d0
	bsr.w _keyNumber
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #INPUT_NAME_BYTES, sp
	movem.l (sp)+, d1/d3-d4/a0-a2
	tst.l d0
	rts
	.bend  ; _inputName

; Append precisely the names consumed by seedConfigurationRange and its record
; remapper. Raw parameter rows/arena and section state already precede these
; fields in the key. No child descriptor recursion: current transfer supports
; scalar cells inside compound descriptors; only top-level structs carry names.
; A5=scope,A6=Session. D0/CCR=status; other registers preserved.
_configurationInputs	.block
	movem.l d1-d7/a0-a4, -(sp)
	lea layout.VALUE_STATE(a5), a0
	jsr preparationValues.parameterView
	bne.w done
	move.l d1, d7
	movea.l a1, a4
	move.l d7, d0
	bsr.w _keyNumber
	bne.w done
parameter
	tst.l d7
	beq.w maps
	moveq #0, d0
	move.w package.Parameter.Id(a4), d0
	bsr.w _inputId
	bne.w done
	; Owner is a lexical index+1, not a package-based source identity.
	move.l d2, d0
	beq.w bad
	subq.l #1, d0
	moveq #0, d1
	bsr.w _inputName
	bne.w done
	moveq #0, d4
	move.w package.Parameter.Kind(a4), d4
	beq.w nextParameter
	cmpi.l #values.STRING_LIST, d4
	bhi.w bad
	lea layout.VALUE_STATE(a5), a0
	move.l package.Parameter.Low(a4), d1
	jsr preparationValues.parameterRecord
	bne.w done
	cmp.l values.Record.Kind(a1), d4
	bne.w bad
	cmpi.l #values.STRING, d4
	bhs.w nextParameter
	cmpi.l #values.STRUCT_TYPE, d4
	blo.w nextParameter
	bsr.w _structInputs
	bne.w done
nextParameter
	adda.w #package.PARAMETER_BYTES, a4
	subq.l #1, d7
	bra.w parameter
maps
	bsr.w _mapInputs
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; _configurationInputs

; A1=complete struct descriptor already checked by values.view. Its nominal and
; member source IDs are exactly the top-level reads in remapConfigurationRecord.
; D0/CCR=status; other registers preserved. Existing validators own all geometry.
_structInputs	.block
	movem.l d1-d3/d5-d7/a2, -(sp)
	movea.l a1, a2
	move.l values.StructRecord.Nominal(a2), d0
	bsr.w _inputId
	bne.w done
	move.l values.Record.Count(a2), d7
	moveq #values.STRUCT_FIELD_BYTES, d6
	cmpi.l #values.STRUCT_TYPE, values.Record.Kind(a2)
	beq.w fields
	moveq #values.FIELD_BYTES, d6
fields
	lea values.STRUCT_BASE_BYTES(a2), a2
next
	tst.l d7
	beq.w good
	move.l (a2), d0
	bsr.w _inputId
	bne.w done
	adda.l d6, a2
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/d5-d7/a2
	tst.l d0
	rts
	.bend  ; _structInputs

; Four names per map, in seedConfigurationMaps order. Owner/module fields are
; lexical indices+1; logical is a package-based source ID and concrete is
; an exact geometry slot. Hash names, never these build-local numeric keys.
; Concrete map targets hash the exact geometry bank spelling; logical map
; keys retain their ordinary folded lexical identity. Neither hashes slot IDs.
; A5=scope,A6=Session. D0/CCR=status; other registers preserved.
_mapInputs	.block
	movem.l d1-d7/a4, -(sp)
	moveq #0, d7
	move.w scopes.SECTION_STATE+sectionPrepare.State.MapCount(a5), d7
	cmpi.l #sectionPrepare.MAP_CAPACITY, d7
	bhi.w bad
	move.l d7, d0
	bsr.w _keyNumber
	bne.w done
	lea scopes.SECTION_STATE+sectionPrepare.MAPS(a5), a4
next
	tst.l d7
	beq.w good
	moveq #0, d6
field
	moveq #0, d0
	move.w 0(a4, d6.w), d0
	cmpi.w #sectionPrepare.Map.Concrete, d6
	beq.w concreteName
	moveq #0, d1
	cmpi.w #sectionPrepare.Map.Logical, d6
	bhs.w sourceId
	subq.w #1, d0
	bcs.w bad
	bra.w name
sourceId
	sub.w layout.State.Base(a5), d0
	bcs.w bad
name
	andi.l #$ffff, d0
	bsr.w _inputName
	bra.w fieldDone
concreteName
	bsr.w _inputSectionName
fieldDone
	tst.l d0
	bne.w done
	addq.w #2, d6
	cmpi.w #sectionPrepare.MAP_BYTES, d6
	blo.w field
	adda.w #sectionPrepare.MAP_BYTES, a4
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a4
	tst.l d0
	rts
	.bend  ; _mapInputs

; D0=exact geometry slot in A5's configuration scope. Hash its copied name
; through the existing length-framed key owner. No bank borrow escapes reserve.
; D0/CCR=status; others preserved. Stack is the existing bounded name capacity.
_inputSectionName	.block
	movem.l d1/a0-a1, -(sp)
	suba.w #layout.NAME_BYTES, sp
	lea scopes.SECTION_STATE(a5), a0
	movea.l sp, a1
	move.l #layout.NAME_BYTES-1, d1
	jsr sectionPrepare.copySlotName
	bne.w done
	move.l d1, d0
	movea.l sp, a0
	bsr.w _keyField
done
	adda.w #layout.NAME_BYTES, sp
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; _inputSectionName

; Append configured provider spellings in their incoming row order, including
; repeats. Both live borrows have explicit extents; validate before each read.
; A6=Session. D0/CCR=status; other registers preserved.
_providerInputs	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l Session.Current+Request.ProviderBytes(a6), d7
	cmpi.l #memory.LIMIT, d7
	bhi.w bad
	move.l d7, d0
	andi.l #PROVIDER_ROW_BYTES-1, d0
	bne.w bad
	move.l d7, d0
	bsr.w _keyNumber
	bne.w done
	tst.l d7
	beq.w good
	movea.l Session.Current+Request.Providers(a6), a4
	move.l a4, d0
	beq.w bad
	btst #0, d0
	bne.w bad
	add.l d7, d0
	bcs.w bad
	movea.l Session.Current+Request.ProviderNames(a6), a3
	move.l a3, d0
	beq.w bad
	move.l Session.Current+Request.ProviderNameBytes(a6), d6
	cmpi.l #memory.LIMIT, d6
	bhi.w bad
	add.l d6, d0
	bcs.w bad
next
	move.l ProviderRow.Bytes(a4), d5
	beq.w bad
	cmpi.l #PATH_BYTES, d5
	bhs.w bad
	move.l ProviderRow.Name(a4), d4
	cmp.l d6, d4
	bhi.w bad
	move.l d6, d0
	sub.l d4, d0
	cmp.l d0, d5
	bhi.w bad
	movea.l a3, a0
	adda.l d4, a0
	move.l d5, d0
	bsr.w _keyField
	bne.w done
	adda.w #PROVIDER_ROW_BYTES, a4
	subi.l #PROVIDER_ROW_BYTES, d7
	bne.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; _providerInputs
