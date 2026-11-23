; Two live frontend sessions restore their own package expression grammar.
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent

	.module main
	.cpu 68020
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.prepare.prepare as prepare
	.use opforge.packages.format as package
	.use opforge.packages.validation as validation
	.use opforge.vm.tkvm.abi as tokens
	.use opforge.vm.tkvm.state as tokenizerState
	.use opforge.assembler.prepare.tokenizer_capsule as tokenizerCapsule
	.use opforge.vm.exprvm.runtime as runtime
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.platform.memory as memory

SYS_BASE = 4
OPEN_LIBRARY = -552
CLOSE_LIBRARY = -414
OPEN = -30
CLOSE = -36
WRITE = -48
MODE_NEWFILE = 1006
RETURN_FAIL = 20

	.section entry, kind=code
	.pub
start	.block
	move.l #RETURN_FAIL, ReturnCode
	lea DosName, a1
	moveq #36, d0
	movea.l SYS_BASE.w, a6
	jsr OPEN_LIBRARY(a6)
	tst.l d0
	beq.w done
	move.l d0, DosBase
	bsr.w evaluateSessions
	bne.w closeDos
	bsr.w writeOutput
	bne.w closeDos
	clr.l ReturnCode
closeDos
	movea.l DosBase, a1
	movea.l SYS_BASE.w, a6
	jsr CLOSE_LIBRARY(a6)
done
	move.l ReturnCode, d0
	rts
	.bend  ; start

evaluateSessions	.block
	lea PackageA, a0
	move.l #PackageAEnd-PackageA, d0
	suba.l a1, a1
	jsr validation.validate
	bne.w failed
	lea PackageB, a0
	move.l #PackageBEnd-PackageB, d0
	suba.l a1, a1
	jsr validation.validate
	bne.w failed
	lea PackageB, a0
	bsr.w tokenizerAbi
	bne.w failed
	lea ResultBuffer, a5
	lea PackageA, a0
	jsr frontend.scratchSize
	bne.w failed
	cmpi.l #262144, d1
	bhi.w failed
	move.l #PackageA, SessionA+frontend.Frame.Package
	move.l #ScratchA, SessionA+frontend.Frame.Scratch
	move.l #PackageB, SessionB+frontend.Frame.Package
	move.l #ScratchB, SessionB+frontend.Frame.Scratch
	lea SessionA, a0
	jsr frontend.begin
	move.l d0, (a5)+
	lea PackageA, a0
	bsr.w tokenizerControls
	bne.w failed
	bsr.w compileScalar
	move.l d0, (a5)+
	bsr.w prepareScalar
	move.l d0, (a5)+
	lea SessionB, a0
	jsr frontend.begin
	move.l d0, (a5)+
	lea PackageB, a0
	bsr.w tokenizerControls
	bne.w failed
	bsr.w compileScalar
	move.l d0, (a5)+
	lea SessionB, a0
	jsr frontend.finish
	move.l d0, (a5)+
	bsr.w compileLeaf
	move.l d0, (a5)+
	lea SessionA, a0
	jsr frontend.activate
	move.l d0, (a5)+
	lea PackageA, a0
	bsr.w tokenizerControls
	bne.w failed
	bsr.w compileScalar
	move.l d0, (a5)+
	bsr.w previewPolicy
	move.l d0, (a5)+
	lea SessionA, a0
	jsr frontend.finish
	move.l d0, (a5)+
	bsr.w compileLeaf
	move.l d0, (a5)+
	move.l #48, OutputLength
	moveq #0, d0
	rts
failed
	moveq #1, d0
	rts
	.bend  ; evaluateSessions
; Check the frontend installed the exact selected capsule's TKVM controls.
; D0/CCR=status; other registers preserved.
tokenizerControls .block
 movem.l d1-d3/a0-a2, -(sp)
 movea.l a0, a2
 adda.l package.Header.Tokenizer(a0), a2
 move.w package.Tokenizer.CaseRule(a2), d0
 cmp.w tokenizerState.TkvmCaseRule, d0
 bne.w bad
 move.l package.Tokenizer.StepBudget(a2), d0
 cmp.l tokenizerState.TkvmStepBudget, d0
 bne.w bad
 moveq #0, d0
 move.w package.Tokenizer.States(a2), d0
 cmp.l tokenizerState.TkvmProgramStateCount, d0
 bne.w bad
 move.w package.Tokenizer.Start(a2), d0
 cmp.w tokenizerState.TkvmProgramStartState, d0
 bne.w bad
 lea package.TOKENIZER_BYTES(a2), a1
 cmpa.l tokenizerState.TkvmProgramStateTablePtr, a1
 bne.w bad
 moveq #0, d0
 bra.w done
bad
 moveq #1, d0
done
 movem.l (sp)+, d1-d3/a0-a2
 tst.l d0
 rts
 .bend ; tokenizerControls
; Public helper returns exact bytecode, preserves its non-output registers and
; reports success through both D0 and CCR before a frontend owns the controls.
tokenizerAbi .block
 movem.l d1-d7/a0-a6, -(sp)
 move.l a0, AbiPackage
 move.l #$23456789, d2
 move.l #$3456789a, d7
 lea ScratchA, a4
 jsr tokenizerCapsule.activate
 bne.w bad
 tst.l d0
 bne.w bad
 cmpi.l #$23456789, d2
 bne.w bad
 cmpi.l #$3456789a, d7
 bne.w bad
 cmpa.l #ScratchA, a4
 bne.w bad
 cmpa.l AbiPackage, a0
 bne.w bad
 movea.l a0, a2
 adda.l package.Header.Tokenizer(a0), a2
 moveq #0, d2
 move.w package.Tokenizer.States(a2), d2
 lsl.l #2, d2
 addi.l #package.TOKENIZER_BYTES, d2
 move.l package.Header.TokenizerBytes(a0), d3
 sub.l d2, d3
 cmp.l d3, d1
 bne.w bad
 adda.l d2, a2
 cmpa.l a2, a1
 bne.w bad
 bsr.w tokenizerControls
 bra.w done
bad
 moveq #1, d0
done
 movem.l (sp)+, d1-d7/a0-a6
 tst.l d0
 rts
 .bend ; tokenizerAbi
; Nested identity previews restore the caller's policy on success and failure.
; A previously declared dotted-value prefix makes reference publication visible;
; ordinary binding of that same owned capture must still publish after restoration.
; D0/CCR=status; other registers kept. The capture owner always releases here.
previewPolicy	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea SessionA, a0
	jsr frontend.scopeState
	movea.l a1, a4
	; Hot longword fields and consecutive caller-owned frames stay long-aligned.
	.for offset in {frontend.Frame.SourceControl, frontend.Frame.SourceCursor, frontend.Frame.SourcePeek, frontend.Frame.CaptureMode, frontend.Frame.LexerStatus, frontend.Frame.LexerOffset, frontend.Frame.SourceContext, frontend.Frame.SourceControlContext, frontend.FRAME_BYTES}
	moveq #(offset&3), d0
	bne.w bad
	.endfor
	move.l #Prepared, frontend.Frame.Output(a0)
	move.l #256, frontend.Frame.Capacity(a0)
	move.l #PreviewDeclaration, frontend.Frame.Source(a0)
	move.l #PreviewDeclarationEnd-PreviewDeclaration, frontend.Frame.SourceBytes(a0)
	jsr frontend.line
	bne.w bad
	lea PreviewName, a0
	move.l #PreviewNameEnd-PreviewName, d0
	movea.l a4, a1
	jsr scopes.bind
	bne.w bad
	sub.w layout.State.Base(a4), d1
	andi.l #$ffff, d1
	move.l d1, d7
	bsr.w prefixEntry
	bne.w bad
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a1)
	beq.w bad
	bsr.w unreferenced
	bne.w bad
	lea SessionA, a0
	move.l #PreviewSource, frontend.Frame.Source(a0)
	move.l #PreviewSourceEnd-PreviewSource, frontend.Frame.SourceBytes(a0)
	move.l #PreviewCapture, PreviewFrame+capture.Frame.Arena
	lea PreviewFrame, a1
	jsr frontend.captureLine
	bne.w bad
	move.l d1, d5
	move.w #1, layout.State.PreviewBinding(a4)
	lea PreviewCapture, a1
	lea Compiled, a2
	jsr frontend.previewCapture
	bne.w bad
	cmpi.w #1, layout.State.PreviewBinding(a4)
	bne.w bad
	bsr.w unreferenced
	bne.w bad
	lea SessionA, a0
	lea PreviewCapture, a1
	moveq #0, d1
	lea Compiled, a2
	jsr frontend.previewCapture
	beq.w bad
	cmpi.w #1, layout.State.PreviewBinding(a4)
	bne.w bad
	bsr.w unreferenced
	bne.w bad
	clr.w layout.State.PreviewBinding(a4)
	lea SessionA, a0
	lea PreviewCapture, a1
	move.l d5, d1
	jsr frontend.bindCapture
	bne.w bad
	bsr.w prefixEntry
	bne.w bad
	btst #records.REFERENCED_BIT, records.Entry.Flags+1(a1)
	beq.w bad
	bsr.w registerPreview
	bne.w done
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, -(sp)
	clr.w layout.State.PreviewBinding(a4)
	lea PreviewCapture, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	move.l (sp)+, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; previewPolicy

; Rebinding a register-named loop header must preserve its source identity
; and register facet through read-only preview. Use the existing capture owner.
registerPreview	.block
	movem.l d1-d7/a0-a4, -(sp)
	lea SessionA, a0
	move.l #RegisterHeader, frontend.Frame.Source(a0)
	move.l #RegisterHeaderEnd-RegisterHeader, frontend.Frame.SourceBytes(a0)
	lea PreviewFrame, a1
	jsr frontend.captureLine
	bne.w bad
	move.l d1, d5
	lea PreviewCapture, a1
	jsr frontend.bindCapture
	bne.w bad
	move.l d5, d1
	jsr frontend.bindCapture
	bne.w bad
	move.l d5, d1
	lea Compiled, a2
	jsr frontend.previewCapture
	bne.w bad
	lea Compiled, a0
	lea Prepared, a1
	moveq #0, d2
	move.b (a1), d2
compare
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w bad
	dbra d2, compare
	lea SessionA, a0
	move.l d5, d1
	lea PreviewCapture, a1
	jsr frontend.bindCapture
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; registerPreview

; A4=live scope,D7=prefix local index. D0/CCR=status,A1=caller-owned Entry.
prefixEntry	.block
	lea layout.LEXICAL_STATE(a4), a0
	lea PreviewEntry, a1
	move.l d7, d0
	jsr lexical.readEntry
	rts
	.bend  ; prefixEntry

; Preview may intern names but must not publish either reference availability bit.
unreferenced	.block
	bsr.w prefixEntry
	bne.w done
	move.w records.Entry.Flags(a1), d0
	andi.w #records.REFERENCED|records.OPTIONAL_REFERENCED, d0
	beq.w done
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; unreferenced

compileScalar	.block
	lea Scalar, a0
	lea ScalarEnd, a1
	lea Compiled, a3
	lea Compiled+256, a4
	jsr expression.compile
	tst.l d0
	bne.w done
	cmpa.l a1, a0
	bne.w failed
	lea Compiled, a0
	lea ExpectedCompiled, a1
	moveq #ExpectedCompiledEnd-ExpectedCompiled-1, d2
compare
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w failed
	dbra d2, compare
	moveq #0, d0
	bra.w done
failed
	moveq #1, d0
done
	rts
	.bend  ; compileScalar
; Exercise statement preparation with a live package and a larger symbol ID.
; D0/CCR=status; other registers preserved. Compare the entire prepared record.
prepareScalar	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea PackageA, a0
	move.w package.Header.WordDirective(a0), d0
	lea StatementDirective, a1
	move.w d0, (a1)
	lea ExpectedDirective, a1
	move.w d0, (a1)
	lea Statement, a0
	lea Prepared, a1
	lea PackageA, a2
	jsr prepare.line
	tst.l d0
	bne.w done
	cmpi.l #ExpectedPreparedEnd-ExpectedPrepared, d1
	bne.w failed
	lea Prepared, a0
	lea ExpectedPrepared, a1
	moveq #ExpectedPreparedEnd-ExpectedPrepared-1, d2
compare
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w failed
	dbra d2, compare
	moveq #0, d0
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareScalar
compileLeaf	.block
	lea Leaf, a0
	lea LeafEnd, a1
	lea Compiled, a3
	lea Compiled+256, a4
	jsr expression.compile
	rts
	.bend  ; compileLeaf
writeOutput	.block
	move.l #OutputPath, d1
	move.l #MODE_NEWFILE, d2
	movea.l DosBase, a6
	jsr OPEN(a6)
	tst.l d0
	beq.s fail
	move.l d0, d4
	move.l d0, d1
	move.l #ResultBuffer, d2
	move.l OutputLength, d3
	jsr WRITE(a6)
	move.l d0, -(sp)
	move.l d4, d1
	jsr CLOSE(a6)
	move.l (sp)+, d0
	cmp.l OutputLength, d0
	bne.s fail
	moveq #0, d0
	rts
fail
	moveq #1, d0
	rts
	.bend  ; writeOutput
	.endsection
	.section data, kind=data
AbiPackage .long 0
DosName	.byte "dos.library", 0
OutputPath	.byte "Work:expression-session.bin", 0
PreviewDeclaration	.byte "previewbase=7"
PreviewDeclarationEnd
PreviewSource	.byte ".byte previewbase.member"
PreviewSourceEnd
RegisterHeader	.byte ".for a in {1,2}"
RegisterHeaderEnd
PreviewName	.byte "previewbase"
PreviewNameEnd
	.align 2
Leaf	.byte tokens.KIND_NUMBER
	.long 7
LeafEnd
; Bound symbol7 plus a folded literal subtree. Only the numeric ID is retained.
Scalar	.byte tokens.KIND_IDENTIFIER
	.word 7
	.byte 0, tokens.KIND_OP_PLUS, tokens.KIND_OPEN_PAREN, tokens.KIND_NUMBER
	.long 3
	.byte tokens.KIND_OP_MULTIPLY, tokens.KIND_NUMBER
	.long 2
	.byte tokens.KIND_CLOSE_PAREN
ScalarEnd
ExpectedCompiled	.byte expression.COMPILED_TAG, 7, runtime.EXPRVM_OPCODE_PUSH_SYMBOL, 7, 0
	.byte runtime.COMPACT_I8, 6, runtime.COMPACT_ADD, runtime.EXPRVM_OPCODE_END
ExpectedCompiledEnd
	.align 2
Statement	.byte StatementEnd-Statement-1, 0, 0, 0, 7, tokens.KIND_IDENTIFIER
StatementDirective	.word 0
	.byte 0, tokens.KIND_IDENTIFIER
	.word $0307
	.byte 0, tokens.KIND_OP_PLUS, tokens.KIND_OPEN_PAREN, tokens.KIND_NUMBER
	.long 3
	.byte tokens.KIND_OP_MULTIPLY, tokens.KIND_NUMBER
	.long 2
	.byte tokens.KIND_CLOSE_PAREN
StatementEnd
ExpectedPrepared	.byte ExpectedPreparedEnd-ExpectedPrepared-1, 0, 0, 0, 7, tokens.KIND_IDENTIFIER
ExpectedDirective	.word 0
	.byte 0, expression.COMPILED_TAG, 7, runtime.EXPRVM_OPCODE_PUSH_SYMBOL, 7, 3
	.byte runtime.COMPACT_I8, 6, runtime.COMPACT_ADD, runtime.EXPRVM_OPCODE_END
ExpectedPreparedEnd
	.align 4
PackageA	.incbin "package-a.bin"
PackageAEnd
	.align 4
PackageB	.incbin "package-b.bin"
PackageBEnd
	.endsection
	.section bss, kind=bss
DosBase	.res long, 1
ReturnCode	.res long, 1
OutputLength	.res long, 1
ResultBuffer	.res byte, 48
Compiled	.res byte, 256
Prepared	.res byte, 256
	.align 4
PreviewFrame	.res byte, capture.FRAME_BYTES
PreviewCapture	.res byte, memory.Block.Used+4
PreviewEntry	.res byte, records.ENTRY_BYTES
	.align 4
SessionA	.res byte, frontend.FRAME_BYTES
SessionB	.res byte, frontend.FRAME_BYTES
ScratchA	.res byte, 262144
ScratchB	.res byte, 262144
	.endsection
	.output "expression-session.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
