; Retained header reads require no DOS context; reader validation still owns
; its bounded lease and invalidates it when a later selection fails.
	.priv
	.section code, kind=code
headerChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #FAIL_IMAGE, ReturnCode
	lea HeaderImage, a0
	move.l #HeaderImageEnd-HeaderImage, d0
	jsr image.validate
	bne.w bad
	; These descriptors borrow static bytes and are never released as owners.
	lea HeaderRegistry, a0
	move.l #HeaderModule, registry.State.Modules+memory.Block.Pointer(a0)
	move.l #registry.MODULE_BYTES, registry.State.Modules+memory.Block.Capacity(a0)
	move.l #registry.MODULE_BYTES, registry.State.Modules+memory.Block.Used(a0)
	lea HeaderModule, a4
	move.l #HeaderImage, registry.Module.Metadata+memory.Block.Pointer(a4)
	move.l #image.HEADER_BYTES, registry.Module.Metadata+memory.Block.Capacity(a4)
	move.l #image.HEADER_BYTES, registry.Module.Metadata+memory.Block.Used(a4)
	move.l #HeaderImageEnd-HeaderImage, registry.Module.ImageBytes(a4)
	move.l #1, registry.Module.Stored(a4)
	lea HeaderOutput, a1
	moveq #0, d1
	moveq #0, d2
	moveq #image.HEADER_BYTES, d3
	jsr registry.readRange
	bne.w bad
	bsr.w headerOutputMatches
	bne.w bad
	; The final byte is covered, but extending past the retained prefix must
	; use disk storage, which is deliberately unavailable in this fixture.
	moveq #image.HEADER_BYTES-1, d2
	moveq #2, d3
	jsr registry.readRange
	cmpi.l #registry.INVALID, d0
	bne.w bad
	bsr.w headerOutputMatches
	bne.w bad
	moveq #-1, d2
	jsr registry.readRange
	cmpi.l #registry.INVALID, d0
	bne.w bad
	bsr.w headerOutputMatches
	bne.w bad
	; Pending full-image ownership wins even when no metadata pointer exists.
	clr.l registry.Module.Metadata+memory.Block.Pointer(a4)
	move.l #HeaderImage, registry.Module.Image+memory.Block.Pointer(a4)
	move.l #HeaderImageEnd-HeaderImage, registry.Module.Image+memory.Block.Capacity(a4)
	move.l #HeaderImageEnd-HeaderImage, registry.Module.Image+memory.Block.Used(a4)
	moveq #0, d2
	moveq #image.HEADER_BYTES, d3
	jsr registry.readRange
	bne.w bad
	bsr.w headerOutputMatches
	bne.w bad
	clr.l registry.Module.Image+memory.Block.Pointer(a4)
	jsr registry.readRange
	cmpi.l #registry.INVALID, d0
	bne.w bad
	bsr.w headerOutputMatches
	bne.w bad
	; A complete resident image supplies the same bounded read/select path.
	move.l #HeaderImage, registry.Module.Image+memory.Block.Pointer(a4)
	movea.l a0, a1
	lea HeaderReader, a0
	jsr storedInterface.select
	bne.w bad
	cmpi.l #HeaderImageEnd-HeaderInterface, storedInterface.State.Bytes(a0)
	bne.w bad
	cmpi.l #HeaderImageEnd-HeaderInterface, storedInterface.State.Window+memory.Block.Used(a0)
	bne.w bad
	tst.l storedInterface.State.Start(a0)
	bne.w bad
	movea.l storedInterface.State.Window+memory.Block.Pointer(a0), a5
	cmpi.l #interface.MAGIC, interface.Header.Magic(a5)
	bne.w bad
	jsr storedInterface.select
	bne.w bad
	cmpa.l storedInterface.State.Window+memory.Block.Pointer(a0), a5
	bne.w bad
	; Invalid flat identity, arena and directory fields clear provisional selection.
	moveq #1, d1
	jsr storedInterface.select
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	bsr.w headerReaderInvalid
	bne.w bad
	moveq #0, d1
	clr.l HeaderInterface+interface.Header.Magic
	jsr storedInterface.select
	move.l #interface.MAGIC, HeaderInterface+interface.Header.Magic
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	bsr.w headerReaderInvalid
	bne.w bad
	clr.l HeaderInterface+interface.Header.Arena
	jsr storedInterface.select
	move.l #HeaderImageEnd-HeaderInterface, HeaderInterface+interface.Header.Arena
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	bsr.w headerReaderInvalid
	bne.w bad
	; Export rows must start at the canonical directory boundary. A pointer
	; four bytes into a row is not a row, even inside the readable image.
	addq.l #4, HeaderInterface+interface.Header.Exports
	jsr storedInterface.select
	subq.l #4, HeaderInterface+interface.Header.Exports
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	bsr.w headerReaderInvalid
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, -(sp)
	lea HeaderReader, a0
	jsr storedInterface.release
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; headerChecks

; Compare the complete copied header and output sentinels. D0/CCR=status;
; other registers preserved, so another registry read retains its arguments.
headerOutputMatches	.block
	movem.l d1/a1-a2, -(sp)
	cmpi.l #GUARD_VALUE, HeaderBefore
	bne.w bad
	cmpi.l #GUARD_VALUE, HeaderAfter
	bne.w bad
	lea HeaderOutput, a1
	lea HeaderImage, a2
	moveq #image.HEADER_BYTES/4-1, d1
next
	move.l (a2)+, d0
	cmp.l (a1)+, d0
	bne.w bad
	dbra d1, next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a1-a2
	tst.l d0
	rts
	.bend  ; headerOutputMatches

; A0=reader. A failed selection clears both validity and readable window;
; a subsequent read rejects with a null lease. D0/CCR=status; others preserved.
headerReaderInvalid	.block
	movem.l d2-d3/a1, -(sp)
	tst.l storedInterface.State.Bytes(a0)
	bne.w bad
	tst.l storedInterface.State.Window+memory.Block.Used(a0)
	bne.w bad
	moveq #0, d2
	moveq #4, d3
	jsr storedInterface.read
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	move.l a1, d0
	bne.w bad
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a1
	tst.l d0
	rts
	.bend  ; headerReaderInvalid
	.endsection
	.section data, kind=data
	.align 4
; Canonical empty OFMI with one flat interface, no typed rows or arena data.
HeaderImage
	.long image.MAGIC, HeaderImageEnd-HeaderImage, 0, image.HEADER_BYTES
	.long 0, image.HEADER_BYTES, image.HEADER_BYTES
	.long HeaderInterface-HeaderImage, HeaderImageEnd-HeaderInterface
	.long image.HEADER_BYTES, 0, 0
HeaderInterface
	.long interface.MAGIC, HeaderImageEnd-HeaderInterface
	.long 0, interface.HEADER_BYTES, 0, interface.HEADER_BYTES
	.long 0, interface.HEADER_BYTES, 0, interface.HEADER_BYTES
	.long 0, 0, interface.HEADER_BYTES, 0, interface.HEADER_BYTES
	.long 0, interface.HEADER_BYTES
	.long interface.HEADER_BYTES, 0, HeaderImageEnd-HeaderInterface, 0
	.long HeaderImageEnd-HeaderInterface, 0
	.long 0  ; align the empty value arena from 92 to 96
HeaderImageEnd
HeaderBefore	.long GUARD_VALUE
HeaderOutput	.fill byte, image.HEADER_BYTES, 0
HeaderAfter	.long GUARD_VALUE
	.endsection
	.section bss, kind=bss
	.align 4
HeaderRegistry	.res byte, registry.STATE_BYTES
HeaderModule	.res byte, registry.MODULE_BYTES
HeaderReader	.res byte, storedInterface.STATE_BYTES
	.endsection

; Acquisition checks use borrowed static registry rows, with no disk or frontend.
; Malformed export rows intentionally bypass publication to exercise the reader.
	.section code, kind=code
valueLeaseChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #FAIL_IMAGE, ReturnCode
	lea ValueRegistry, a0
	move.l #ValueModules, registry.State.Modules+memory.Block.Pointer(a0)
	move.l #2*registry.MODULE_BYTES, registry.State.Modules+memory.Block.Capacity(a0)
	move.l #2*registry.MODULE_BYTES, registry.State.Modules+memory.Block.Used(a0)
	lea ValueModules, a4
	move.l #ValueImage, registry.Module.Image+memory.Block.Pointer(a4)
	move.l #ValueImageEnd-ValueImage, registry.Module.Image+memory.Block.Capacity(a4)
	move.l #ValueImageEnd-ValueImage, registry.Module.Image+memory.Block.Used(a4)
	move.l #ValueImageEnd-ValueImage, registry.Module.ImageBytes(a4)
	move.l #HeaderImage, registry.MODULE_BYTES+registry.Module.Image+memory.Block.Pointer(a4)
	move.l #HeaderImageEnd-HeaderImage, registry.MODULE_BYTES+registry.Module.Image+memory.Block.Capacity(a4)
	move.l #HeaderImageEnd-HeaderImage, registry.MODULE_BYTES+registry.Module.Image+memory.Block.Used(a4)
	move.l #HeaderImageEnd-HeaderImage, registry.MODULE_BYTES+registry.Module.ImageBytes(a4)
	movea.l a0, a1
	lea ValueReader, a0
	moveq #0, d1
	jsr storedInterface.select
	bne.w bad
	; Output rows use the same bounded reader, independently of value lookup.
	moveq #0, d1
	jsr storedInterface.symbolRow
	bne.w bad
	cmpi.l #interface.SYMBOL_PRIVATE, interface.Symbol.Visibility(a1)
	bne.w bad
	lea SymbolSnapshot, a2
	moveq #interface.SYMBOL_BYTES/4-1, d0
copySymbol
	move.l (a1)+, (a2)+
	dbra d0, copySymbol
	; Force a refill across the current 64KiB window, then acquire its name.
	move.l #65530, d2
	moveq #16, d3
	jsr storedInterface.read
	bne.w bad
	moveq #0, d1
	jsr storedInterface.symbolName
	bne.w bad
	cmpi.l #12, d1
	bne.w bad
	lea ValueNames, a2
	moveq #11, d0
symbolSpelling
	move.b (a1)+, d1
	cmp.b (a2)+, d1
	bne.w bad
	dbra d0, symbolSpelling
	cmpi.l #9, SymbolSnapshot+interface.Symbol.Owner
	bne.w bad
	moveq #1, d1
	jsr storedInterface.symbolRow
	bne.w bad
	cmpi.l #7, interface.Symbol.Value(a1)
	bne.w bad
	cmpi.l #9, interface.Symbol.Owner(a1)
	bne.w bad
	moveq #2, d1
	jsr storedInterface.symbolRow
	cmpi.l #storedInterface.NOT_FOUND, d0
	bne.w bad
	lea ValueNames, a1
	moveq #12, d1
	jsr storedInterface.lookupName
	cmpi.l #storedInterface.NOT_FOUND, d0
	bne.w bad
	; Only a bare query can select a leaf. Equal leaves on distinct
	; entities are ambiguous, even when the case differs.
	lea LookupCases, a3
lookupCase
	movea.l (a3)+, a1
	move.l (a3)+, d1
	jsr storedInterface.lookupName
	cmp.l (a3)+, d0
	bne.w bad
	tst.l d0
	bne.w nextCase
	cmp.l (a3), d1
	bne.w bad
nextCase
	addq.l #4, a3
	cmpa.l #LookupCasesEnd, a3
	blo.w lookupCase
	; Member rows have a different stride. Check the last row, then a miss.
	moveq #23, d1
	moveq #2, d2
	moveq #2, d3
	jsr storedInterface.memberRow
	bne.w bad
	cmpi.l #23, semantics.Member.Id(a1)
	bne.w bad
	cmpi.l #11, semantics.Member.NameBytes(a1)
	bne.w bad
	moveq #24, d1
	jsr storedInterface.memberRow
	cmpi.l #storedInterface.NOT_FOUND, d0
	bne.w bad
	move.l a1, d0
	bne.w bad
	; The two final template bytes are readable, but even a one-byte
	; overlap into them from the value arena must fail.
	jsr storedInterface.templateData
	bne.w bad
	cmpi.w #$7654, (a1)
	bne.w bad
	cmpi.l #2, d2
	bne.w bad
	cmpi.l #2, d3
	bne.w bad
	move.l #ValueData-ValueArena-1, d2
	jsr storedInterface.valueRecord
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	move.l a1, d0
	bne.w bad
	moveq #-1, d2
	jsr storedInterface.templateData
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	move.l a1, d0
	bne.w bad
	moveq #0, d1
	; Entity zero is legal. Scalars and fragment addresses have no descriptor.
	lea ValueSnapshot, a2
	jsr storedInterface.acquireValue
	bne.w bad
	tst.l d2
	bne.w bad
	move.l a1, d0
	bne.w bad
	cmpi.l #$12345678, semantics.Export.Low(a2)
	bne.w bad
	moveq #1, d1
	jsr storedInterface.acquireValue
	bne.w bad
	tst.l d2
	bne.w bad
	move.l a1, d0
	bne.w bad
	cmpi.l #semantics.FRAGMENT_ADDRESS, semantics.Export.Kind(a2)
	bne.w bad
	; Every current descriptor kind, a record crossing the 64 KiB page, and
	; exactly WINDOW_BYTES are accepted without synthetic-image overhead.
	moveq #2, d7
	lea ValueExpectedBytes, a3
compound
	move.l d7, d1
	jsr storedInterface.acquireValue
	bne.w bad
	cmp.l (a3)+, d2
	bne.w bad
	move.l semantics.Export.Kind(a2), d0
	cmp.l values.Record.Kind(a1), d0
	bne.w bad
	cmp.l semantics.Export.Id(a2), d7
	bne.w bad
	addq.l #1, d7
	cmpi.l #10, d7
	bne.w compound
	; Borrow A, select B, and return to A. The caller's row survives while
	; the sole reader window is reused. No old leased pointer is dereferenced.
	moveq #8, d1
	jsr storedInterface.acquireValue
	bne.w bad
	movea.l a1, a5
	lea ValueRegistry, a1
	moveq #1, d1
	jsr storedInterface.select
	bne.w bad
	cmpi.l #8, semantics.Export.Id(a2)
	bne.w bad
	cmpi.l #values.LIST, semantics.Export.Kind(a2)
	bne.w bad
	moveq #0, d1
	jsr storedInterface.select
	bne.w bad
	moveq #8, d1
	jsr storedInterface.acquireValue
	bne.w bad
	cmpi.l #24, d2
	bne.w bad
	cmpi.l #$11223344, values.HEADER_BYTES(a1)
	bne.w bad
	; Missing entities and malformed data must remain distinct and both clear
	; all outputs. There is no negative cache: a valid request follows each.
	moveq #31, d1
	jsr storedInterface.acquireValue
	cmpi.l #storedInterface.NOT_FOUND, d0
	bne.w bad
	bsr.w valueOutputsClear
	bne.w bad
	; Entity11 retains the unaligned descriptor-offset rejection formerly
	; exercised through the retired whole-interface remap facade.
	moveq #10, d7
invalid
	move.l d7, d1
	jsr storedInterface.acquireValue
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	bsr.w valueOutputsClear
	bne.w bad
	moveq #0, d1
	jsr storedInterface.acquireValue
	bne.w bad
	addq.l #1, d7
	cmpi.l #16, d7
	bne.w invalid
	; Releasing before changing fixture ownership honors reader immutability.
	; A truncated resident backing serves the directory page but cannot refill
	; the cross-page record. That failure is INVALID, never NOT_FOUND.
	jsr storedInterface.release
	clr.l ValueModules+registry.Module.Image+memory.Block.Pointer
	move.l #ValueImage, ValueModules+registry.Module.Metadata+memory.Block.Pointer
	move.l #65536+ValueInterface-ValueImage, ValueModules+registry.Module.Metadata+memory.Block.Used
	move.l #1, ValueModules+registry.Module.Stored
	lea ValueRegistry, a1
	moveq #0, d1
	jsr storedInterface.select
	bne.w bad
	moveq #8, d1
	jsr storedInterface.acquireValue
	cmpi.l #storedInterface.INVALID, d0
	bne.w bad
	bsr.w valueOutputsClear
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, -(sp)
	lea ValueReader, a0
	jsr storedInterface.release
	move.l #ValueImage, ValueModules+registry.Module.Image+memory.Block.Pointer
	clr.l ValueModules+registry.Module.Metadata+memory.Block.Pointer
	clr.l ValueModules+registry.Module.Metadata+memory.Block.Used
	clr.l ValueModules+registry.Module.Stored
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; valueLeaseChecks

; A1/D2 and caller snapshot are cleared; snapshot guards remain intact.
; D0/CCR=status; other registers preserved.
valueOutputsClear	.block
	movem.l d1/a3, -(sp)
	move.l a1, d0
	or.l d2, d0
	bne.w bad
	cmpi.l #GUARD_VALUE, ValueBefore
	bne.w bad
	cmpi.l #GUARD_VALUE, ValueAfter
	bne.w bad
	movea.l a2, a3
	moveq #semantics.EXPORT_BYTES/4-1, d1
row
	tst.l (a3)+
	bne.w bad
	dbra d1, row
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a3
	tst.l d0
	rts
	.bend  ; valueOutputsClear
	.endsection
	.section data, kind=data
	.align 4
LookupCases
	; Query, length, expected status and successful entity ID.
	.long BareName, 10, storedInterface.OK, 16
	.long BareName+6, 4, storedInterface.NOT_FOUND, 0
	.long FalseCase, 10, storedInterface.NOT_FOUND, 0
	.long FullName, 17, storedInterface.OK, 17
	.long FullName+6, 11, storedInterface.NOT_FOUND, 0
	.long FullName+12, 5, storedInterface.INVALID, 0
LookupCasesEnd
BareName	.byte "local_nAME"
FalseCase	.byte "Local", $7f, "Name"  ; '_' with bit 5 set is not a letter
FullName	.byte "GROUP.outer.ALIAS"
	.align 4
ValueExpectedBytes	.long 16, 32, 24, 24, 16, 16, 24, storedInterface.WINDOW_BYTES
ValueImage
	.long image.MAGIC, ValueImageEnd-ValueImage, 0, image.HEADER_BYTES
	.long 0, image.HEADER_BYTES, image.HEADER_BYTES
	.long ValueInterface-ValueImage, ValueImageEnd-ValueInterface
	.long image.HEADER_BYTES, 0, 0
ValueInterface
	.long interface.MAGIC, ValueImageEnd-ValueInterface
	.long 0, interface.HEADER_BYTES, 0, interface.HEADER_BYTES
	.long 19, ValueExports-ValueInterface, 2, ValueMembers-ValueInterface
	.long 0, 0, ValueSymbols-ValueInterface, 0, ValueSymbols-ValueInterface
	.long 2, ValueSymbols-ValueInterface
	.long ValueNames-ValueInterface, ValueNamesEnd-ValueNames, ValueArena-ValueInterface, ValueData-ValueArena
	.long ValueData-ValueInterface, ValueImageEnd-ValueData
ValueExports
	.long 0, 0, 0, values.SCALAR, $12345678, $9abcdef0, 0
	.long 1, 0, 0, semantics.FRAGMENT_ADDRESS, 12, 3, 0
	.long 2, 0, 0, values.LIST, ValueList-ValueArena, 0, 0
	.long 3, 0, 0, values.RANGE, ValueRange-ValueArena, 0, 0
	.long 4, 0, 0, values.TYPED_LIST, ValueTyped-ValueArena, 0, 0
	.long 5, 0, 0, values.ADDRESS_RECORD, ValueRecord-ValueArena, 0, 0
	.long 6, 0, 0, values.STRUCT_TYPE, ValueType-ValueArena, 0, 0
	.long 7, 0, 0, values.STRUCT_LITERAL, ValueLiteral-ValueArena, 0, 0
	.long 8, 0, 0, values.LIST, ValueCross-ValueArena, 0, 0
	.long 9, 0, 0, values.LIST, ValueLimit-ValueArena, 0, 0
	.long 10, 0, 0, values.RANGE, ValueList-ValueArena, 0, 0
	.long 11, 0, 0, values.LIST, 1, 0, 0
	.long 12, 0, 0, values.LIST, memory.LIMIT, 0, 0
	.long 13, 0, 0, semantics.FORWARDED_ENTITY, 0, 0, 0
	.long 14, 0, 0, values.LIST, ValueOversize-ValueArena, 0, 0
	.long 15, 0, 0, values.SCALAR, 0, 0, values.MAX_SECTION_ID+1
	.long 16, FieldName-ValueInterface, 17, values.SCALAR, 1, 0, 0
	.long 17, OuterName-ValueInterface, 17, values.SCALAR, 2, 0, 0
	.long 18, InnerName-ValueInterface, 11, values.SCALAR, 3, 0, 0
ValueMembers
	.long 7, FieldName-ValueInterface, 17
	.long 23, InnerName-ValueInterface, 11
ValueSymbols
	.long ValueNames-ValueInterface, 12, interface.SYMBOL_PRIVATE, 9, interface.SYMBOL_ABSOLUTE, $ffffffff, 0
	.long ValueNames+12-ValueInterface, 11, interface.SYMBOL_PUBLIC, 9, interface.SYMBOL_ABSOLUTE, 7, 0
ValueNames	.byte "main.privatemain.public"
FieldName	.byte "Fields.Local_Name"
OuterName	.byte "Group.Outer.Alias"
InnerName	.byte "Inner.alias"
ValueNamesEnd
	.fill byte, (-(ValueNamesEnd-ValueInterface))&7, 0
ValueArena
ValueList	.long values.LIST, 1, 7, 0
ValueRange	.long values.RANGE, 0, 1, 0, 3, 0, 1, 0
ValueTyped	.long values.TYPED_LIST, 1, 9, 0, values.SCALAR, 0
ValueRecord	.long values.ADDRESS_RECORD, 0, 11, 0, values.SCALAR, 0
ValueType	.long values.STRUCT_TYPE, 0, 6, 0
ValueLiteral	.long values.STRUCT_LITERAL, 0, 6, 0
	.fill byte, 65528-(ValueLiteral+16-ValueInterface), 0
ValueCross	.long values.LIST, 2, $11223344, 0, $55667788, 0
ValueLimit	.long values.LIST, 8191
	.fill byte, storedInterface.WINDOW_BYTES-values.HEADER_BYTES, 0
ValueOversize	.long values.LIST, 8192
	.fill byte, storedInterface.WINDOW_BYTES, 0
ValueData	.long $10327654
ValueImageEnd
ValueBefore	.long GUARD_VALUE
ValueSnapshot	.fill byte, semantics.EXPORT_BYTES, 0
ValueAfter	.long GUARD_VALUE
SymbolSnapshot	.fill byte, interface.SYMBOL_BYTES, 0
	.endsection
	.section bss, kind=bss
	.align 4
ValueRegistry	.res byte, registry.STATE_BYTES
ValueModules	.res byte, 2*registry.MODULE_BYTES
ValueReader	.res byte, storedInterface.STATE_BYTES
	.endsection

; Exercise the semantic boundary independently of provider/frontend state.
; Bounded descriptor copying clears outputs on rejection while preserving a
; releasable destination owner, including after a resolver fails post-copy.
	.section code, kind=code
valueRemapChecks	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #FAIL_IMAGE, ReturnCode
	lea RemapImage, a0
	move.l #RemapImageEnd-RemapImage, d0
	jsr semantics.validate
	bne.w bad
	move.l #RemapOwner, RemapFrame+remap.Frame.Owner
	move.l #valueRemapResolve, RemapFrame+remap.Frame.Resolve
	move.l #RemapFail, RemapFrame+remap.Frame.Context
	move.l #ValueExports, RemapFrame+remap.Frame.Export
	; Scalar copying needs no descriptor or interface carrier.
	lea RemapFrame, a0
	suba.l a1, a1
	moveq #0, d0
	jsr remap.copyValue
	bne.w bad
	cmpi.l #$12345678, remap.Frame.Low(a0)
	bne.w bad
	cmpi.l #$9abcdef0, remap.Frame.High(a0)
	bne.w bad
	tst.l remap.Frame.Kind(a0)
	bne.w bad
	tst.l remap.Frame.Provenance(a0)
	bne.w bad
	tst.l RemapOwner+values.Owner.Arena+memory.Block.Used
	bne.w bad
	move.l #RemapRow, remap.Frame.Export(a0)
	lea RemapType, a1
	moveq #16, d0
	jsr remap.copyValue
	bne.w bad
	bsr.w valueRemapNominal
	bne.w bad
	move.l #1, RemapFail
	lea RemapFrame, a0
	lea RemapType, a1
	moveq #16, d0
	jsr remap.copyValue
	cmpi.l #remap.INVALID, d0
	bne.w bad
	bsr.w valueRemapClear
	bne.w bad
	clr.l RemapFail
	; The failed post-copy resolver owns unused bytes, never a poisoned owner.
	lea RemapOwner, a0
	jsr values.release
	bne.w bad
	move.l values.Owner.Arena+memory.Block.Pointer(a0), d0
	or.l values.Owner.Arena+memory.Block.Capacity(a0), d0
	or.l values.Owner.Arena+memory.Block.Used(a0), d0
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, -(sp)
	clr.l RemapFail
	lea RemapOwner, a0
	jsr values.release
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; valueRemapChecks

; Verify the copied descriptor has remapped its nominal identity.
; D0/CCR=status; other registers preserved.
valueRemapNominal	.block
	movem.l d1/d3/a0-a1, -(sp)
	cmpi.l #values.STRUCT_TYPE, RemapFrame+remap.Frame.Kind
	bne.w bad
	lea RemapOwner, a0
	move.l RemapFrame+remap.Frame.Low, d1
	jsr values.view
	bne.w bad
	cmpi.l #23, values.StructRecord.Nominal(a1)
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/d3/a0-a1
	tst.l d0
	rts
	.bend  ; valueRemapNominal

; A0=Frame. D0/CCR=0 only if all publication fields cleared; others preserved.
valueRemapClear	.block
	move.l remap.Frame.Low(a0), d0
	or.l remap.Frame.High(a0), d0
	or.l remap.Frame.Kind(a0), d0
	or.l remap.Frame.Provenance(a0), d0
	rts
	.bend  ; valueRemapClear

; Resolver ABI: fixed identity mapping or failure, without arena mutation.
valueRemapResolve	.block
	tst.l (a0)
	bne.w bad
	addi.l #17, d1
	moveq #remap.OK, d0
	rts
bad
	moveq #remap.INVALID, d0
	rts
	.bend  ; valueRemapResolve
	.endsection
	.section data, kind=data
	.align 4
RemapImage
	.long semantics.MAGIC, RemapImageEnd-RemapImage
	.long 0, semantics.HEADER_BYTES, 0, semantics.HEADER_BYTES
	.long 1, RemapRow-RemapImage, 0, RemapRowEnd-RemapImage
	.long 0, 0, RemapRowEnd-RemapImage, 0, RemapRowEnd-RemapImage
	.long 0, RemapRowEnd-RemapImage
	.long RemapRowEnd-RemapImage, 0, RemapType-RemapImage, RemapImageEnd-RemapType
	.long RemapImageEnd-RemapImage, 0
RemapRow
	.long 6, 0, 0, values.STRUCT_TYPE, 0, 0, 0
RemapRowEnd
RemapType	.long values.STRUCT_TYPE, 0, 6, 0
RemapImageEnd
	.endsection
	.section bss, kind=bss
	.align 4
RemapOwner	.res byte, values.OWNER_BYTES
RemapFrame	.res byte, remap.FRAME_BYTES
RemapFail	.res long, 1
	.endsection
