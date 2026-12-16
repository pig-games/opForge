; Borrowed lexical head adapter for acquisition and preparation.
; Only PRVM selects the definition/end grammar; this owner translates the
; already captured TKVM fields and package dictionary identities.
; @opforge-owner: opforge.assembler.language.statement_heads
	.module opforge.assembler.language.statement_heads
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.packages.names as names
	.use opforge.assembler.source.records as source
	.use opforge.vm.tkvm.runtime as tokenizer
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_head as head
	.pub
Frame	.struct
Package	.long ?  ; validated preparation capsule
Names	.long ?  ; session-owned Cache initialized once by configure
Tokens	.long ?  ; readable original TKVM records
Count	.long ?
Lexemes	.long ?  ; owned decoded lexical arena
LexemeBytes	.long ?
	.endstruct
FRAME_BYTES = Frame.LexemeBytes+4
Cache	.struct
Definition	.long ?  ; capsule-relative spelling, never a memory pointer
DefinitionBytes	.long ?
EndMarker	.long ?
EndMarkerBytes	.long ?
; Lazy render policy for the same immutable capsule. No borrowed pointers.
RenderOffset	.long ?  ; zero until the first successful compile
RenderWidth	.long ?
RenderCost	.long ?
	.endstruct
CACHE_BYTES = Cache.RenderCost+4
	.priv
; A8 examines a possible label/colon, dot/name and definition keyword only.
; A bounded prefix is sufficient in CLASSIFY mode; no operand interpretation.
HEAD_LIMIT = 6
TOKEN_LIMIT = 64; current captured-line contract
NO_NAME = $ffff
VIEWS = 0
NAMES = VIEWS+HEAD_LIMIT*abi.TOKEN_BYTES
REQUEST = NAMES+HEAD_LIMIT*abi.IDENTITY_BYTES
LOCAL_BYTES = REQUEST+abi.HEAD_FRAME_BYTES
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=validated capsule,A1=caller-owned Cache. D0/CCR=status; other registers
; preserved. Resolve both package-owned head spellings once, not for every line.
; A failed configure leaves an unusable partial cache; begin must abort on error.
configure	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a0, a4
	movea.l a1, a5
	; Reconfiguration also covers a new CPU package loaded at the same address.
	clr.l Cache.RenderOffset(a5)
	clr.l Cache.Definition(a5)
	clr.l Cache.DefinitionBytes(a5)
	clr.l Cache.EndMarker(a5)
	clr.l Cache.EndMarkerBytes(a5)
	movea.l a4, a0
	adda.l package.Header.StatementHead(a4), a0
	move.l package.Header.StatementHeadBytes(a4), d0
	jsr head.validateProgram
	bne.w invalid
	move.w abi.HeadProgram.Definition(a0), d6
	move.w abi.HeadProgram.EndMarker(a0), d7
	movea.l a4, a0
	jsr names.begin
	move.l package.Header.DictionaryCount(a4), d5
next
	tst.l d5
	beq.w checked
	jsr names.next
	movea.l a2, a3
	moveq #0, d3
	move.w package.DictionaryEntry.Length(a3), d3
	move.w package.DictionaryEntry.Name(a3), d0
	cmp.w d6, d0
	beq.w definition
	cmp.w d7, d0
	bne.w advance
	lea Cache.EndMarker(a5), a2
	bra.w store
definition
	movea.l a5, a2
store
	lea package.DICTIONARY_ENTRY_BYTES(a3), a0
	suba.l a4, a0
	move.l a0, (a2)
	move.l d3, Cache.DefinitionBytes(a2)  ; same pair for definition/end spelling
advance
	subq.l #1, d5
	movea.l a4, a0
	bra.w next
checked
	tst.l Cache.DefinitionBytes(a5)
	beq.w invalid
	tst.l Cache.EndMarkerBytes(a5)
	beq.w invalid
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_PROGRAM, d0
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a5
	rts
	.bend  ; configure

; A0=Frame,A1=caller workspace for Count u16 IDs. D0/CCR=status; others
; preserved. Resolve package head identities only; all other names stay NO_NAME.
; The signature/template owner interns source names separately. Workspace may
; be partially written on failure; it is never a published source-name table.
identities	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	movea.l Frame.Package(a5), a4
	movea.l Frame.Tokens(a5), a3
	move.l Frame.Count(a5), d7
	cmpi.l #TOKEN_LIMIT, d7
	bhi.w invalid
next
	tst.l d7
	beq.w complete
	move.w #NO_NAME, (a6)
	cmpi.w #abi.K_REGISTER, source.Token.Kind(a3)
	bhi.w advance
	bsr.w identity
	bne.w done
	move.w d1, (a6)
advance
	addq.l #abi.IDENTITY_BYTES, a6
	adda.w #tokenizer.TOKEN_RECORD_SIZE, a3
	subq.l #1, d7
	bra.w next
complete
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; identities

; A0=Frame. D0/CCR=status,D1=A8 role (ordinary/definition/end).
; Other registers preserved. Read-only inputs; no binding, allocation or source
; reread. Missing dictionary names use NO_NAME. Tail operands are not examined.
classify	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	movea.l a0, a5
	movea.l sp, a6
	move.l Frame.Count(a5), d7
	cmpi.l #HEAD_LIMIT, d7
	bls.w bounded
	moveq #HEAD_LIMIT, d7
bounded
	; CLASSIFY reads only TokenView.Kind and the parallel identity. Track
	; whether either dictionary identity can occur in the checked prefix.
	moveq #-1, d5
	movea.l Frame.Package(a5), a4
	movea.l Frame.Tokens(a5), a3
	lea VIEWS(a6), a2
	lea NAMES(a6), a1
	moveq #0, d6
next
	cmp.l d7, d6
	bhs.w select
	moveq #0, d0
	move.w source.Token.Kind(a3), d0
	cmpi.l #abi.RENDER_LAST, d0
	bhi.w invalid
	move.b d0, abi.TokenView.Kind(a2)
	move.w #NO_NAME, (a1)
	cmpi.l #abi.K_REGISTER, d0
	bhi.w advance
	bsr.w identity
	bne.w done
	move.w d1, (a1)
	and.w d1, d5
advance
	adda.w #abi.TOKEN_BYTES, a2
	adda.w #abi.IDENTITY_BYTES, a1
	adda.w #tokenizer.TOKEN_RECORD_SIZE, a3
	addq.l #1, d6
	bra.w next
select
	; No definition or end marker can match NO_NAME. Only PRVM decides
	; the role of a prefix containing a possible marker.
	cmpi.w #NO_NAME, d5
	bne.w candidate
	moveq #0, d1
	moveq #abi.OK, d0
	bra.w done
candidate
	lea REQUEST(a6), a0
	move.l a4, d0
	add.l package.Header.StatementHead(a4), d0
	move.l d0, abi.HeadFrame.ProgramPtr(a0)
	move.l package.Header.StatementHeadBytes(a4), abi.HeadFrame.ProgramBytes(a0)
	move.l a6, abi.HeadFrame.TokenPtr(a0)
	move.l d7, abi.HeadFrame.TokenCount(a0)
	lea NAMES(a6), a1
	move.l a1, abi.HeadFrame.NamesPtr(a0)
	move.l d7, abi.HeadFrame.NamesCount(a0)
	move.l #abi.HEAD_CLASSIFY, abi.HeadFrame.Mode(a0)
	move.l #64, abi.HeadFrame.StepBudget(a0)
	moveq #abi.HEAD_FRAME_BYTES, d0
	jsr head.run
	bra.w done
invalid
	moveq #abi.INVALID_TOKEN, d0
done
	adda.w #LOCAL_BYTES, sp
	tst.l d0
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; classify
	.priv
; A3=original token,A4=capsule,A5=Frame. D0/status,D1=package head ID or
; NO_NAME. Other registers preserved. Only the two A8 identities are candidates;
; matching dictionary spelling is representation lookup, not head grammar.
identity	.block
	movem.l d2-d3/a3, -(sp)
	moveq #-1, d1
	move.l source.Token.Offset(a3), d2
	move.l Frame.LexemeBytes(a5), d0
	sub.l d2, d0
	bcs.w invalid
	move.l source.Token.Length(a3), d3
	cmp.l d0, d3
	bhi.w invalid
	movea.l Frame.Names(a5), a3
	cmp.l Cache.DefinitionBytes(a3), d3
	beq.w spelling
	cmp.l Cache.EndMarkerBytes(a3), d3
	bne.w absent
spelling
	movem.l d4-d7/a0-a2, -(sp)
	movea.l Frame.Lexemes(a5), a2
	adda.l d2, a2
	movea.l a4, a0
	adda.l package.Header.StatementHead(a4), a0
	move.w abi.HeadProgram.Definition(a0), d6
	move.w abi.HeadProgram.EndMarker(a0), d7
	moveq #1, d5
candidate
	cmp.l Cache.DefinitionBytes(a3), d3
	bne.w skip
	movea.l a2, a0
	movea.l a4, a1
	adda.l Cache.Definition(a3), a1
	move.l d3, d4
	beq.w skip
compare
	moveq #0, d0
	move.b (a0)+, d0
	bsr.w fold
	move.b d0, d2
	moveq #0, d0
	move.b (a1)+, d0
	bsr.w fold
	cmp.b d0, d2
	bne.w skip
	subq.l #1, d4
	bne.w compare
	moveq #0, d1
	move.w d6, d1
	bra.w restore
skip
	adda.w #Cache.EndMarker, a3
	move.w d7, d6
	dbra d5, candidate
restore
	movem.l (sp)+, d4-d7/a0-a2
absent
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_TOKEN, d0
done
	movem.l (sp)+, d2-d3/a3
	tst.l d0
	rts
	.bend  ; identity

; D0=one dictionary byte, return ASCII-folded byte. Clobbers D0; CCR unspecified.
fold	.block
	cmpi.b #'A', d0
	blo.w done
	cmpi.b #'Z', d0
	bhi.w done
	addi.b #'a'-'A', d0
done
	rts
	.bend  ; fold
	.endsection
	.endmodule
