; @opforge-owner: opforge.assembler.source.acquisition
; A6=State,A0=physical Front with line and origin selected,D2=profile selection.
; D0/CCR=status, other registers preserved. A profile can request each
; static selection once before its first call. Both discovery and replay receive the same
; ordinary .use record. The synthetic line never re-enters source selection.
automaticImport	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a0, a5
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	beq.w candidate
	movea.l State.Settings+Request.Configuration(a6), a1
	tst.l configuration.Frame.IndexModule(a1)
	beq.w good
	tst.w State.Scanner+Scanner.Conditions+conditionals.State.Active(a6)
	beq.w good
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	bne.w good
candidate
	movea.l frontend.Frame.Source(a5), a0
	move.l frontend.Frame.SourceBytes(a5), d0
	beq.w good
	moveq #0, d1
	move.w State.Current+Reader.Syntax(a6), d1
	movea.l frontend.Frame.Package(a5), a1
	jsr profileImport.required
	bne.w done
	tst.l d1
	beq.w good
	movea.l a0, a4
	move.l d1, d4
	move.l d2, d7
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	bne.w inject
	tst.l State.Depth(a6)
	beq.w inject
	; Selected includes acquire after the enclosing module has replayed
	; its imports. Avoid a new graph retry for an already visible provider.
	movea.l a5, a0
	jsr frontend.scopeState
	lea profileImport.ModuleName, a0
	move.l #profileImport.MODULE_BYTES, d0
	lea profileImport.PREFIX_BYTES(a4), a2
	move.l d4, d2
	subi.l #profileImport.PREFIX_BYTES+1, d2
	jsr imports.hasSelection
	bne.w done
	tst.l d1
	bne.w imported
inject
	move.l frontend.Frame.Source(a5), d5
	move.l frontend.Frame.SourceBytes(a5), d6
	move.l a4, frontend.Frame.Source(a5)
	move.l d4, frontend.Frame.SourceBytes(a5)
	lea State.Captures(a6), a0
	movea.l a5, a1
	jsr captures.tokenize
	bne.w restore
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a1
	; As with a hidden include, neither display nor count an extra source row.
	ori.b #capture.LISTING_NO_COUNT+(1<<capture.LISTING_HIDDEN_INCLUDE_BIT), capture.Record.SourceFlags(a1)
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	beq.w appendBody
	bsr.w processCaptured
	bra.w restore
appendBody
	bsr.w appendCaptured
restore
	move.l d5, frontend.Frame.Source(a5)
	move.l d6, frontend.Frame.SourceBytes(a5)
	tst.l d0
	bne.w done
imported
	or.l d7, State.AutoImported(a6)
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; automaticImport

; A1=validated authored capture, A6=State. Registers preserved, CCR scratch.
; A wildcard claim covers the standard names. Selected names and aliases
; retain their normal independent bindings. Never import the provider itself.
observeProfileImport	.block
	movem.l d0-d3/a0-a4, -(sp)
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	beq.w head
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	bne.w done
	tst.w State.Scanner+Scanner.Conditions+conditionals.State.Active(a6)
	beq.w done
head
	moveq #0, d3
	move.b capture.Record.Count(a1), d3
	cmpi.w #3, d3
	beq.w directive
	cmpi.w #6, d3
	bne.w done
directive
	lea capture.Record.Tokens(a1), a2
	cmpi.w #token.KIND_DOT, source.Token.Kind(a2)
	bne.w done
	cmpi.w #token.KIND_REGISTER, source.TOKEN_BYTES+source.Token.Kind(a2)
	bhi.w done
	move.l d3, d0
	mulu.w #source.TOKEN_BYTES, d0
	lea 0(a2, d0.l), a3
	movea.l a3, a0
	adda.l source.TOKEN_BYTES+source.Token.Offset(a2), a0
	move.l source.TOKEN_BYTES+source.Token.Length(a2), d0
	jsr scopes.classifySpelling
	cmpi.l #scopes.KEY_MODULE, d0
	bne.w use
	clr.l State.AutoImported(a6)
	cmpi.w #3, d3
	bne.w done
	bra.w match
use
	cmpi.l #scopes.KEY_USE, d0
	bne.w done
	cmpi.w #6, d3
	bne.w done
	cmpi.w #token.KIND_OPEN_PAREN, 3*source.TOKEN_BYTES+source.Token.Kind(a2)
	bne.w done
	cmpi.w #token.KIND_OP_MULTIPLY, 4*source.TOKEN_BYTES+source.Token.Kind(a2)
	bne.w done
	cmpi.w #token.KIND_CLOSE_PAREN, 5*source.TOKEN_BYTES+source.Token.Kind(a2)
	bne.w done
match
	move.l 2*source.TOKEN_BYTES+source.Token.Length(a2), d2
	cmpi.l #profileImport.MODULE_BYTES, d2
	bne.w done
	adda.l 2*source.TOKEN_BYTES+source.Token.Offset(a2), a3
	lea profileImport.ModuleName, a4
next
	move.b (a3)+, d1
	bsr.w foldSelectionByte
	cmp.b (a4)+, d1
	bne.w done
	subq.l #1, d2
	bne.w next
	move.l #-1, State.AutoImported(a6)
done
	movem.l (sp)+, d0-d3/a0-a4
	rts
	.bend  ; observeProfileImport
