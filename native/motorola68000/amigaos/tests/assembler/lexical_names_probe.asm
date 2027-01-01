; Copied RAM lexical spellings, aliases and independent name retirement.
; @opforge-owner: opforge.tests.assembler.lexical_names_probe
	.module opforge.tests.assembler.lexical_names_probe
	.cpu 68020
	.use opforge.assembler.symbols.lexical_store as store
	.use opforge.assembler.symbols.name_paths as paths
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.paged_store as pager
	.use opforge.platform.memory as memory
PROBE_FAILED = 88
COUNT = 1400; distinct long components grow the text pager directory
TEXT = store.State.Names+paths.State.Text
	.pub
	.section code, kind=code
; No DOS inputs. D0/CCR=0 success or 88 failure; other registers preserved.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #PROBE_FAILED, d7
	lea State, a0
	jsr store.release
	lea Pattern, a1
	moveq #0, d2
fill
	move.b d2, (a1)+
	addq.l #1, d2
	cmpi.l #255, d2
	blo.w fill
	move.b #',', Pattern+'.'  ; keep the shared suffix in one component
	.ifdef OPFORGE_LEXICAL_NAMES_EXPECT_BRIDGE_FAILURE
	; A fixture-only fail-once at the bridge allocator must publish no row/name.
	lea Pattern, a1
	move.l #255, d0
	moveq #0, d1
	jsr store.appendName
	beq.w finish
	.for offset in {store.State.Count, store.State.Bridge+memory.Block.Used, TEXT+pager.State.LogicalUsed, store.State.Entries+pager.State.LogicalUsed}
	tst.l offset(a0)
	bne.w finish
	.endfor
	jsr store.check
	beq.w finish
	.endif
	; Successful retry remains possible; a prior storage failure stays observable.
	moveq #0, d6
	bsr.w appendPattern
	bne.w finish
	moveq #0, d0
	bsr.w verify
	bne.w finish
	; An alias owns a new entry but references lexical row0's canonical spelling.
	lea State, a0
	lea Entry, a1
	moveq #0, d0
	jsr store.readEntry
	bne.w finish
	move.w #1, records.Entry.Target(a1)
	move.w #4321, records.Entry.Next(a1)
	moveq #1, d0
	jsr store.appendEntry
	bne.w finish
	moveq #1, d0
	bsr.w verify
	bne.w finish
	; The shared spelling resolves to its indexed owner in the value namespace.
	lea State, a0
	lea Pattern, a1
	clr.w (a1)
	move.l #255, d0
	moveq #0, d1
	moveq #0, d2
	jsr store.findBinding
	bne.w finish
	cmpi.l #1, d1
	bne.w finish
	move.l d2, d4
	move.l #255, d0
	moveq #1, d1
	moveq #0, d2
	jsr store.findBinding
	bne.w finish
	tst.l d1
	bne.w finish
	cmp.l d2, d4
	bne.w finish
	moveq #2, d6
append
	bsr.w appendPattern
	bne.w finish
	addq.l #1, d6
	cmpi.l #COUNT, d6
	blo.w append
	lea State, a0
	move.l TEXT+pager.State.LogicalUsed(a0), d5
	cmpi.l #COUNT*records.ENTRY_BYTES, store.State.Entries+pager.State.LogicalUsed(a0)
	bne.w finish
	cmpi.l #8*pager.ROW_BYTES, TEXT+pager.State.Directory+memory.Block.Used(a0)
	bls.w finish
	tst.l TEXT+pager.State.Configured(a0)
	bne.w finish
	; Copies span both sides of page boundaries and directory growth.
	.for index in {0, 1, 127, 128, 129, 255, 256, COUNT-1}
	move.l #index, d0
	bsr.w verify
	bne.w finish
	.endfor
	; Ordinal 1 aliases spelling 0. A collision, a length change and a
	; canonical spelling change must not reuse a stale path or length.
	moveq #0, d0
	jsr store.namePath
	bne.w finish
	move.l d1, d4
	.for index in {1, 1, 65, 1}
	moveq #index, d0
	jsr store.entryPath
	bne.w finish
	cmpi.l #255, d2
	bne.w finish
	.if index == 65
	cmp.l d4, d1
	beq.w finish
	.else
	cmp.l d4, d1
	bne.w finish
	.endif
	.endfor
	lea Entry, a1
	moveq #1, d0
	jsr store.readEntry
	bne.w finish
	move.l #65, records.Entry.Name(a1)
	move.w #9, records.Entry.Length(a1)
	moveq #1, d0
	jsr store.writeEntry
	bne.w finish
	moveq #1, d0
	jsr store.entryPath
	bne.w finish
	cmpi.l #9, d2
	bne.w finish
	cmp.l d4, d1
	beq.w finish
	clr.l records.Entry.Name(a1)
	move.w #255, records.Entry.Length(a1)
	moveq #1, d0
	jsr store.writeEntry
	bne.w finish
	moveq #1, d0
	jsr store.entryPath
	bne.w finish
	cmp.l d4, d1
	bne.w finish
	cmpi.l #255, d2
	bne.w finish
	; Late entry writes preserve another row's canonical spelling identity.
	lea State, a0
	lea Entry, a1
	moveq #1, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #4321, records.Entry.Next(a1)
	bne.w finish
	move.w #4321, records.Entry.Target(a1)
	moveq #1, d0
	jsr store.writeEntry
	bne.w finish
	moveq #1, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #4321, records.Entry.Target(a1)
	bne.w finish
	tst.l records.Entry.Name(a1)
	bne.w finish
	; Bounds failures preserve the published rows and allow a later valid copy.
	.for length in {0, 256, -1}
	lea Pattern, a1
	move.l #length, d0
	move.l #COUNT, d1
	jsr store.appendName
	beq.w finish
	.endfor
	cmpi.l #COUNT, store.State.Count(a0)
	bne.w finish
	cmp.l TEXT+pager.State.LogicalUsed(a0), d5
	bne.w finish
	jsr store.check
	beq.w finish
	moveq #0, d0
	bsr.w verify
	bne.w finish
	; An out-of-range index must never alias the low word of a live row.
	move.l #$10001, d0
	jsr store.entryPath
	beq.w finish
	move.l #$10001, d0
	jsr store.readEntry
	beq.w finish
	move.l #$10001, d0
	jsr store.writeEntry
	beq.w finish
	moveq #1, d0
	jsr store.entryPath
	bne.w finish
	; Retire all names independently, then read/write the remaining numeric rows.
	lea State, a0
	jsr store.retireNames
	jsr store.retireNames
	moveq #1, d0
	jsr store.entryPath
	beq.w finish
	; Retirement drops the path-to-binding index while retaining numeric entries.
	tst.l store.State.Index+memory.Block.Pointer(a0)
	bne.w finish
	.for offset in {pager.State.Reserved, pager.State.Directory+memory.Block.Pointer, pager.State.LogicalUsed}
	tst.l TEXT+offset(a0)
	bne.w finish
	.endfor
	lea Entry, a1
	moveq #1, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #4321, records.Entry.Target(a1)
	bne.w finish
	move.w #5678, records.Entry.Target(a1)
	moveq #1, d0
	jsr store.writeEntry
	bne.w finish
	moveq #1, d0
	jsr store.readEntry
	bne.w finish
	cmpi.w #5678, records.Entry.Target(a1)
	bne.w finish
	moveq #0, d0
	move.l #255, d1
	lea Copy, a1
	jsr store.copyName
	beq.w finish
	bsr.w componentChecks
	bne.w finish
	moveq #0, d7
finish
	lea State, a0
	jsr store.release
	jsr store.release
	move.w #store.STATE_BYTES/4-1, d0
zero
	tst.l (a0)+
	bne.w failed
	dbra d0, zero
	bra.w done
failed
	moveq #PROBE_FAILED, d7
done
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.priv
; Equal hashes still require a byte comparison. The raw names "aa" and
; "b@" share a hash. "AA" has a distinct spelling but the first path.
componentChecks	.block
	lea Components, a0
	lea Lower, a1
	moveq #2, d0
	jsr paths.remember
	bne.w bad
	move.l d1, d5
	move.l d2, d4
	moveq #2, d0
	jsr paths.resolveRetained
	bne.w bad
	move.l d1, d6
	beq.w bad
	lea Collision, a1
	moveq #2, d0
	jsr paths.remember
	bne.w bad
	cmp.l d5, d1
	beq.w bad
	moveq #2, d0
	jsr paths.resolveRetained
	bne.w bad
	cmp.l d6, d1
	beq.w bad
	lea Upper, a1
	moveq #2, d0
	jsr paths.remember
	bne.w bad
	cmp.l d5, d1
	beq.w bad
	moveq #2, d0
	jsr paths.find
	bne.w bad
	cmp.l d6, d1
	bne.w bad
	; A short lease fails, but its pin must not prevent retirement of
	; the first byte. Both spellings refer to the same component.
	lea Components+paths.State.Text, a0
	move.l d4, d1
	addq.l #1, d1
	move.l d1, d2
	addq.l #1, d2
	jsr pager.retire
	bne.w bad
	lea Components, a0
	moveq #2, d0
	jsr paths.find
	beq.w bad
	lea Components+paths.State.Text, a0
	move.l d4, d1
	move.l d1, d2
	addq.l #1, d2
	jsr pager.retire
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #PROBE_FAILED, d0
done
	lea Components, a0
	jsr paths.release
	tst.l d0
	rts
	.bend  ; componentChecks

; D6=next lexical index. D0/CCR=status; other registers kept.
appendPattern	.block
	movem.l d1-d3/a0-a1, -(sp)
	lea State, a0
	lea Pattern, a1
	move.b d6, (a1)
	move.w d6, d0
	lsr.w #8, d0
	move.b d0, 1(a1)
	moveq #0, d3
	tst.l d6
	bne.w spelling
	move.l #255, d0
	moveq #0, d1
	moveq #1, d2
	jsr store.findBinding
	bne.w done
	move.l d2, d3
spelling
	move.l #255, d0
	move.l d6, d1
	move.l d3, d2
	jsr store.appendBoundName
	bne.w done
	cmp.l d6, d1
	bne.w bad
	lea Entry, a1
	move.l d1, records.Entry.Name(a1)
	move.w #255, records.Entry.Length(a1)
	move.w d6, records.Entry.Target(a1)
	move.l d6, d0
	move.l d3, d1
	jsr store.appendBinding
	bra.w done
bad
	moveq #PROBE_FAILED, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; appendPattern

; D0=lexical index. Read the copied entry then resolve its canonical name identity.
; D0/CCR=status; other registers kept. Every copied name includes its terminator.
verify	.block
	movem.l d1-d4/a0-a2, -(sp)
	move.l d0, d4
	lea State, a0
	lea Entry, a1
	jsr store.readEntry
	bne.w done
	cmp.w records.Entry.Target(a1), d4
	bne.w bad
	move.l records.Entry.Name(a1), d0
	move.l d0, d3
	moveq #0, d1
	move.w records.Entry.Length(a1), d1
	lea Copy, a1
	jsr store.copyName
	bne.w done
	cmp.b (a1), d3
	bne.w bad
	lsr.w #8, d3
	cmp.b 1(a1), d3
	bne.w bad
	addq.l #2, a1
	lea Pattern+2, a2
	move.w #252, d2
bytes
	cmpm.b (a1)+, (a2)+
	bne.w bad
	dbra d2, bytes
	tst.b (a1)
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #PROBE_FAILED, d0
done
	movem.l (sp)+, d1-d4/a0-a2
	tst.l d0
	rts
	.bend  ; verify
	.endsection
	.section data, kind=data
Lower	.byte "aa"
Collision	.byte "b@"
Upper	.byte "AA"
	.endsection
	.section bss, kind=bss
	.align 4
Components	.res byte, paths.STATE_BYTES
State	.res byte, store.STATE_BYTES
Entry	.res byte, records.ENTRY_BYTES
Pattern	.res byte, records.NAME_BYTES
Copy	.res byte, records.NAME_BYTES
	.endsection
	.endmodule
