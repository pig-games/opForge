; @opforge-owner: opforge.assembler.source.acquisition
; Capture one physical line without changing semantic replay or source cursors.
; A6=State. D0/CCR=status; other registers preserved.
captureOne	.block
	movem.l d1-d7/a0-a5, -(sp)
	bsr.w selectLine
	tst.l d0
	bmi.w invalidSelection
	beq.w good
	movea.l State.Current+Reader.Front(a6), a0
	move.l State.Current+Reader.Origin(a6), frontend.Frame.Origin(a0)
	move.w State.Current+Reader.RootFile(a6), frontend.Frame.RootFile(a0)
	move.l State.Line(a6), frontend.Frame.Source(a0)
	move.l State.LineUsed(a6), d0
	beq.w trimmed
	movea.l State.Line(a6), a1
	cmpi.b #13, -1(a1,d0.l)
	bne.w trimmed
	subq.l #1, d0
trimmed
	move.l d0, frontend.Frame.SourceBytes(a0)
	tst.w State.Current+Reader.Syntax(a6)
	beq.w ready
	bsr.w adaptLine
	bne.w done
ready
	move.l State.Current+Reader.Line(a6), d0
	jsr frontend.setLine
	bne.w done
	; Fresh CONFIG and BODY reads retain complete recipes for later replay.
	move.l #frontend.CAPTURE_BODY, frontend.Frame.CaptureMode(a0)
	move.l State.Settings+Request.PreserveSource(a6), frontend.Frame.PreserveSource(a0)
	tst.w State.Current+Reader.Syntax(a6)
	beq.w physical
	move.l State.Current+Reader.Profile+translation.SELECTION(a6), d2
	move.l d2, d1
	bne.w selected
	moveq #profileImport.STANDARD_GROUP, d1
selected
	and.l State.AutoImported(a6), d1
	bne.w retainSpelling
	bsr.w automaticImport
	bne.w done
retainSpelling
	; Retain the complete authored line without changing the later replay
	; policy, in particular on returning from a dynamically acquired child.
	move.l #1, frontend.Frame.PreserveSource(a0)
physical
	movea.l a0, a1
	lea State.Captures(a6), a0
	jsr captures.tokenize
	bne.w captureFailed
	tst.l State.ExpandedLine(a6)
	beq.w sourceFlags
	bsr.w expandCapture
	bne.w done
sourceFlags
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a1
	move.l State.Current+Reader.ListingFlags(a6), d0
	or.b d0, capture.Record.SourceFlags(a1)
	tst.w State.Current+Reader.Syntax(a6)
	beq.w provider
	movea.l State.Current+Reader.Front(a6), a0
	move.l State.Settings+Request.PreserveSource(a6), frontend.Frame.PreserveSource(a0)
	bset #capture.SYNTAX_BIT, capture.Record.SourceFlags(a1)
	tst.l State.Current+Reader.Profile+translation.UNIQUE(a6)
	beq.w prior
	bset #capture.UNIQUE_BIT, capture.Record.SourceFlags(a1)
prior
	tst.w State.Current+Reader.Profile+translation.PRIOR(a6)
	beq.w observed
	bset #capture.PRIOR_BIT, capture.Record.SourceFlags(a1)
observed
	bsr.w observeProfileImport
	bra.w captured
provider
	tst.l State.Current+Reader.Review(a6)
	beq.w captured
	bset #capture.PROVIDER_BIT, capture.Record.SourceFlags(a1)
captured
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	beq.w append
	bsr.w processCaptured
	bra.w done
append
	bsr.w appendCaptured
	bne.w done
	tst.l State.Current+Reader.ListingSlice(a6)
	beq.w good
	jsr capture.spellingView
	tst.l d1
	bne.w invalidSelection
	cmp.l capture.Record.SourceBytes(a1), d0
	bne.w invalidSelection
	movea.l a0, a1
	movea.l State.Current+Reader.Listing(a6), a0
	move.l State.Current+Reader.ListingSlice(a6), d1
	jsr listing.appendAcquired
	bra.w done
captureFailed
	; The configuration frontend can retire before the root reports the error.
	move.l frontend.Frame.LexerStatus(a1), State.Result+Result.LexerStatus(a6)
	move.l frontend.Frame.LexerOffset(a1), State.Result+Result.LexerOffset(a6)
	bra.w done
invalidSelection
	moveq #INVALID, d0
	bra.w done
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; captureOne

; Only a selected profile needs a separate destination. The input belongs
; to the current physical reader and is never the saved parent line.
adaptLine	.block
	lea State.ProfileWork(a6), a0
	tst.l memory.Block.Pointer(a0)
	bne.w ready
	move.l #LINE_BYTES, d0
	jsr memory.reserveExact
	bne.w done
ready
	movea.l State.ProfileWork+memory.Block.Pointer(a6), a1
	movea.l State.Current+Reader.Front(a6), a4
	movea.l frontend.Frame.Source(a4), a0
	move.l frontend.Frame.SourceBytes(a4), d0
	move.l #LINE_BYTES, d1
	moveq #0, d2
	move.w State.Settings+Request.Aliases(a6), d2
	lea State.Current+Reader.Profile(a6), a2
	suba.w #translation.DICTIONARY_BYTES, sp
	move.l frontend.Frame.Package(a4), translation.Dictionary.Package(sp)
	move.l frontend.Frame.Scratch(a4), translation.Dictionary.Context(sp)
	move.l #frontend.hasInstruction, translation.Dictionary.Instruction(sp)
	movea.l sp, a3
	jsr translation.translate
	adda.w #translation.DICTIONARY_BYTES, sp
	bne.w done
	movea.l a4, a0
	move.l d1, frontend.Frame.SourceBytes(a0)
	move.l d1, State.LineUsed(a6)
done
	tst.l d0
	rts
	.bend  ; adaptLine

; Reuse the configuration classifier for authored template boundaries and
; preprocessor directives. Re-tokenize only lines with actual replacement.
; A6=State, D0/CCR=status, other registers kept.
expandCapture	.block
	movem.l d1-d3/a0-a5, -(sp)
	suba.w #configuration.ROLE_BYTES, sp
	movea.l sp, a4
	movea.l State.Current+Reader.Front(a6), a5
	movea.l a4, a0
	movea.l a5, a1
	jsr configuration.beginRoles
	move.w State.Current+Reader.DefineDepth+2(a6), d3
	move.w d3, configuration.Frame.TemplateDepth(a4)
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a1
	jsr configuration.outsideTemplateRole
	bne.w done
	move.w configuration.Frame.TemplateDepth(a4), d0
	move.w d0, State.Current+Reader.DefineDepth+2(a6)
	or.w d3, d0
	bne.w good
	cmpi.l #configuration.SOURCE_INCLUDE, d1
	beq.w good
	cmpi.l #scopes.KEY_ELSE, d1
	blo.w expand
	cmpi.l #scopes.KEY_IFNDEF, d1
	bls.w good
expand
	tst.w State.Current+Reader.Policy(a6)
	bne.w expandLine
	lea State.Scanner+Scanner.Conditions(a6), a0
	jsr conditionals.preprocessorActive
	beq.w good
expandLine
	move.l frontend.Frame.SourceBytes(a5), d0
	movea.l frontend.Frame.Source(a5), a0
	movea.l State.ExpandedLine(a6), a1
	move.l #LINE_BYTES, d1
	jsr defines.expand
	bne.w done
	tst.l d2
	beq.w good
	move.l a1, frontend.Frame.Source(a5)
	move.l d1, frontend.Frame.SourceBytes(a5)
	movea.l a5, a1
	lea State.Captures(a6), a0
	jsr captures.tokenize
	bra.w done
good
	moveq #0, d0
done
	adda.w #configuration.ROLE_BYTES, sp
	movem.l (sp)+, d1-d3/a0-a5
	tst.l d0
	rts
	.bend  ; expandCapture


; A6=State, normal scratch contains a freshly tokenized configuration record.
; Selection has already run; static children share the same scanner state.
processCaptured	.block
	movem.l d1-d7/a0-a5, -(sp)
	; The static include scanner and configuration index consume the same
	; immutable token rows. Keep this line's lexical role across both.
	bsr.w capturedRole
	bne.w done
	move.l d1, d7
	bsr.w staticRecord
	bne.w done
	tst.l d1
	bne.w good
	bsr.w appendCaptured
	bra.w done
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; processCaptured

; A6=State. D0/CCR=status,D1=role. The line has passed capture validation.
capturedRole	.block
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a1
	movea.l State.Settings+Request.Configuration(a6), a0
	jmp configuration.captureRole
	.bend  ; capturedRole

; D7=lexical role for configuration records, ignored for body/listing credits.
appendCaptured	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l d7, d2
	lea State.Captures+captures.State.Line(a6), a0
	move.l memory.Block.Used(a0), d7
	movea.l memory.Block.Pointer(a0), a1
	.HOTSPOT_COUNT_IF_EQ_BYTE capture.Record.Count(a1), #0, HOTSPOT_CAPTURE_EMPTY_RECORDS, #1
	.HOTSPOT_COUNT_IF_EQ_BYTE capture.Record.Count(a1), #0, HOTSPOT_CAPTURE_EMPTY_BYTES, d7
	lea State.Captures(a6), a0
	move.l d7, d0
	jsr captures.append
	bne.w done
	lea State.Captures+captures.State.Line(a6), a4
	; Reuse the line address so the call fits the template spelling budget.
	.CAPTURE_APPEND 0(a4), capture.HEADER_BYTES, capture.Record.Count, capture.Record.LexemeBytes, capture.Record.RecipeCount, capture.Record.CopyBytes, capture.Record.HeadBytes, capture.Record.SourceBytes, d7
	.CAPTURE_LIFE_RECORD State.Captures+captures.State.Line+memory.Block.Pointer(a6), #CaptureLifeLayout, State.Captures+captures.State.Current(a6), memory.Block.Capacity(a4), d7
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	beq.w good
	movea.l memory.Block.Pointer(a4), a1
	btst #capture.LISTING_INCLUDE_CREDIT_BIT, capture.Record.SourceFlags(a1)
	bne.w good
	lea State.Captures+captures.State.Line(a6), a1
	movea.l State.Settings+Request.Configuration(a6), a0
	move.l a1, configuration.Frame.Arena(a0)
	clr.l configuration.Frame.Cursor(a0)
	move.l memory.Block.Used(a1), configuration.Frame.End(a0)
	jsr configuration.index
	bra.w done
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; appendCaptured

; D7=lexical role. D0/CCR=status,D1=one when a static include was queued.
staticRecord	.block
	movem.l d2-d7/a0-a5, -(sp)
	cmpi.l #configuration.TEMPLATE_CLOSE, d7
	beq.w closeTemplate
	cmpi.l #scopes.KEY_ENDMACRO, d7
	beq.w closeTemplate
	cmpi.l #scopes.KEY_ENDSEGMENT, d7
	beq.w closeTemplate
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	bne.w templateBody
	cmpi.l #configuration.TEMPLATE_OPEN, d7
	beq.w openTemplate
	cmpi.l #scopes.KEY_MACRO, d7
	beq.w openTemplate
	cmpi.l #scopes.KEY_SEGMENT, d7
	beq.w openTemplate
	cmpi.l #configuration.LOOP_OPEN, d7
	beq.w openLoop
	cmpi.l #configuration.LOOP_CLOSE, d7
	beq.w closeLoop
	cmpi.l #scopes.KEY_IF, d7
	blo.w fileRole
	cmpi.l #scopes.KEY_ENDMATCH, d7
	bhi.w fileRole
	bsr.w bindStatic
	bne.w bad
	movea.l State.Current+Reader.Front(a6), a0
	movea.l frontend.Frame.Output(a0), a0
	movea.l State.Settings+Request.Configuration(a6), a1
	movea.l configuration.Frame.Scope(a1), a1
	lea State.Scanner+Scanner.Conditions(a6), a2
	movea.l State.Current+Reader.Front(a6), a3
	jsr frontend.selectConditional
	bne.w bad
	bra.w ordinary
closeTemplate
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	beq.w ordinary
	subq.w #1, State.Scanner+Scanner.TemplateDepth(a6)
	bra.w ordinary
openTemplate
	addq.w #1, State.Scanner+Scanner.TemplateDepth(a6)
	beq.w bad
	bra.w ordinary
templateBody
	cmpi.l #configuration.TEMPLATE_OPEN, d7
	beq.w openTemplate
	cmpi.l #scopes.KEY_MACRO, d7
	beq.w openTemplate
	cmpi.l #scopes.KEY_SEGMENT, d7
	beq.w openTemplate
	bra.w fileRole
openLoop
	addq.w #1, State.Scanner+Scanner.LoopDepth(a6)
	beq.w bad
	bra.w ordinary
closeLoop
	tst.w State.Scanner+Scanner.LoopDepth(a6)
	beq.w ordinary
	subq.w #1, State.Scanner+Scanner.LoopDepth(a6)
	bra.w ordinary
fileRole
	cmpi.l #configuration.SOURCE_INCLUDE, d7
	bne.w ordinary
	bsr.w listingInclude
	tst.w State.Scanner+Scanner.Conditions+conditionals.State.Active(a6)
	beq.w ordinary
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	bne.w retain
	tst.w State.Scanner+Scanner.LoopDepth(a6)
	bne.w retain
	tst.w State.Scanner+Scanner.Conditions+conditionals.State.Deferred(a6)
	bne.w retain
	tst.w State.Scanner+Scanner.IncludeSeen(a6)
	bne.w ordinary
	bsr.w bindStatic
	bne.w bad
	movea.l State.Current+Reader.Front(a6), a0
	bsr.w parseStaticFile
	bne.w bad
	bsr.w staticLiteral
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a1
	btst #capture.LISTING_HIDDEN_INCLUDE_BIT, capture.Record.SourceFlags(a1)
	beq.w queue
	; Keep the authored site for the listing even when the child is empty.
	; Configuration and replay will consume only the already-spliced child.
	bset #capture.LISTING_INCLUDE_CREDIT_BIT, capture.Record.SourceFlags(a1)
	bsr.w appendCaptured
	bne.w bad
queue
	move.w #1, State.Scanner+Scanner.Pending(a6)
	moveq #1, d1
	moveq #0, d0
	bra.w done
retain
	move.w #1, State.Scanner+Scanner.IncludeSeen(a6)
ordinary
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; staticRecord

; Listing follows Rust's preprocessing boundary while acquisition keeps
; its existing file-selection and configuration policy.
listingInclude	.block
	tst.l State.Settings+Request.PreserveSource(a6)
	beq.w done
	tst.l State.Current+Reader.ListingFlags(a6)
	bne.w mark  ; runtime children defer includes without affecting this latch
	lea State.Scanner+Scanner.Conditions(a6), a0
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	bne.w latch
	tst.w State.Scanner+Scanner.LoopDepth(a6)
	bne.w latch
	tst.w conditionals.State.Deferred(a0)
	bne.w latch
	moveq #0, d0
	move.w conditionals.State.Depth(a0), d0
	lea conditionals.SLOTS(a0), a1
next
	tst.w d0
	beq.w preprocessActivity
	cmpi.b #conditionals.EXPRESSION, conditionals.Slot.Kind(a1)
	beq.w latch
	cmpi.b #conditionals.MATCH_KIND, conditionals.Slot.Kind(a1)
	beq.w latch
	adda.w #conditionals.SLOT_BYTES, a1
	subq.w #1, d0
	bra.w next
preprocessActivity
	tst.w conditionals.State.Active(a0)
	beq.w done  ; only preprocessing guards remain
	bra.w seen
latch
	move.w #1, State.Scanner+Scanner.ListingIncludeSeen(a6)
	tst.w State.Scanner+Scanner.TemplateDepth(a6)
	bne.w done  ; definitions affect preprocessing but are omitted from listings
seen
	tst.w State.Scanner+Scanner.ListingIncludeSeen(a6)
	beq.w done
mark
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a0
	bset #capture.LISTING_HIDDEN_INCLUDE_BIT, capture.Record.SourceFlags(a0)
done
	rts
	.bend  ; listingInclude

; Bind the selected token copy under its indexed module. Binding may intern
; names but never executes declarations, instructions or include body records.
bindStatic	.block
	movem.l d1/a0-a2, -(sp)
	movea.l State.Settings+Request.Configuration(a6), a0
	movea.l configuration.Frame.Scope(a0), a2
	move.w layout.State.Current(a2), -(sp)
	move.w configuration.Frame.IndexModule+2(a0), layout.State.Current(a2)
	movea.l State.Current+Reader.Front(a6), a0
	lea State.Captures+captures.State.Line(a6), a1
	moveq #1, d1
	jsr frontend.bindCapture
	move.w (sp)+, layout.State.Current(a2)
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; bindStatic

; Parse the complete already-bound file action through the existing package VM.
; No frontend callback or SourceContext reinterpretation is needed for capture.
; A0=actual Front,A6=State. D0/CCR=status; other registers preserved.
parseStaticFile	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a0, a4
	lea State.ParseRequest(a6), a0
	movea.l a0, a1
	move.w #abi.PRVM_REQUEST_FRAME_SIZE-1, d0
clear
	clr.b (a1)+
	dbra d0, clear
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a0)
	move.w #abi.PRVM_REQUEST_FRAME_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a0)
	move.w #abi.PRVM_ENTRY_KIND_PACKED_FILE, abi.PRVM_FRAME_ENTRY_KIND(a0)
	move.l frontend.Frame.Output(a4), abi.PRVM_FRAME_SOURCE_PTR(a0)
	movea.l frontend.Frame.Output(a4), a1
	moveq #0, d0
	move.b (a1), d0
	addq.l #1, d0
	lea State.ParseRequest(a6), a0
	move.l d0, abi.PRVM_FRAME_SOURCE_LEN(a0)
	movea.l frontend.Frame.Package(a4), a1
	move.l package.Header.FilePlanBytes(a1), abi.PRVM_FRAME_PROGRAM_LEN(a0)
	adda.l package.Header.FilePlan(a1), a1
	move.l a1, abi.PRVM_FRAME_PROGRAM_PTR(a0)
	lea State.ParseResult(a6), a1
	move.l a1, abi.PRVM_FRAME_RESULT_PTR(a0)
	move.l #abi.PRVM_RESULT_RECORD_SIZE, abi.PRVM_FRAME_RESULT_CAPACITY(a0)
	move.l #1024, abi.PRVM_FRAME_STEP_BUDGET(a0)
	moveq #abi.PRVM_REQUEST_FRAME_SIZE, d0
	jsr parser.run
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	lea State.ParseResult(a6), a1
	cmpi.l #abi.FILE_ACTION_SOURCE, abi.PRVM_FILE_ACTION(a1)
	bne.w bad
	movea.l a4, a0
	bsr.w nameFromPlan
	bne.w bad
	lea State.Name(a6), a0
	lea State.PendingName(a6), a1
	bsr.w copyPath
	bne.w bad
	move.l State.Current+Reader.Origin(a6), State.PendingAuthor(a6)
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; parseStaticFile

; Inspect the consumed file action's owned token metadata, never filename text.
; A recipe anywhere in this bounded action conservatively forbids static reuse.
; A6=State. All registers and original CCR/status preserved.
staticLiteral	.block
	move.w ccr, -(sp)
	movem.l d0-d1/a0, -(sp)
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a0
	moveq #0, d1
	move.b capture.Record.Count(a0), d1
	lea capture.HEADER_BYTES(a0), a0
next
	tst.l d1
	beq.w done
	move.w source.Token.Reserved(a0), d0
	andi.w #ownedToken.TOKEN_RECIPE_VALID+ownedToken.TOKEN_RECIPE_INVALID, d0
	bne.w unsafe
	adda.w #source.TOKEN_BYTES, a0
	subq.l #1, d1
	bra.w next
unsafe
	bsr.w unsafeConfiguration
done
	movem.l (sp)+, d0-d1/a0
	move.w (sp)+, ccr
	rts
	.bend  ; staticLiteral
