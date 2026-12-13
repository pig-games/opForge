; Application diagnostics share retained numeric record provenance.
reportFailure	.block
	.BINDING_DIAGNOSTIC_REPORT DosBase
	.MEMORY_PREPARATION_FAILURE DosBase, InAssembly, frontend.PreparationStage, Front+frontend.Frame.Used, Front+frontend.Frame.NameCount, #PROGRESS_PREPARATION_FAILURE
	.MEMORY_PREPARATION_RECORD DosBase, InAssembly, frontend.PreparationStage, Front+frontend.Frame.Output, Front+frontend.Frame.Capacity, frontend.PreparationInput, #PROGRESS_PREPARATION_FAILURE
	.MEMORY_PREPARATION_FAILURE DosBase, InAssembly, statement_execution.FailureStep, #0, #0, #PROGRESS_STATEMENT_FAILURE
	; 317: role / captured line status / captured line handle.
	; 318: captured plan bytes / destination Used before / bind status (-1=not called).
	; 319: returned handle / destination Used after / selected captured handle.
	.MEMORY_PREPARATION_FAILURE DosBase, InAssembly, frontend.CapturedPlanRole, frontend.CapturedPlanLineStatus, frontend.CapturedPlanLineHandle, #PROGRESS_CAPTURED_PLAN_LINE
	.MEMORY_PREPARATION_FAILURE DosBase, InAssembly, frontend.CapturedPlanBytes, frontend.CapturedPlanUsedBefore, frontend.CapturedPlanBindStatus, #PROGRESS_CAPTURED_PLAN_BIND
	.MEMORY_PREPARATION_FAILURE DosBase, InAssembly, frontend.CapturedPlanBoundHandle, frontend.CapturedPlanUsedAfter, frontend.CapturedPlanSelectedHandle, #PROGRESS_CAPTURED_PLAN_RESULT
	tst.l InAssembly
	beq.w located
	bsr.w locateFailure
	.MEMORY_PROGRESS DosBase, #PROGRESS_ASSEMBLY_FAILURE, assembly.FailureStage, SourceOrdinal, SourceLine
	.MEMORY_PROGRESS DosBase, #PROGRESS_ASSEMBLY_NAME, assembly.FailureName, #0, #0
	.MEMORY_ASSEMBLY_RECORD DosBase, #PROGRESS_ASSEMBLY_RECORD_HEAD, Work, assembly.Frame.Records, assembly.Frame.RecordOffset, assembly.Frame.RecordBytes
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_ASSEMBLY_POSITION, assembly.Position, AssemblyPosition.Pass, AssemblyPosition.Sweep, AssemblyPosition.Section
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_ASSEMBLY_RECORDS, Work, assembly.Frame.RecordOffset, assembly.Frame.RecordBytes, assembly.Frame.Used
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_ASSEMBLY_SECTIONS, assembly.Position, AssemblyPosition.Mode, AssemblyPosition.Count, AssemblyPosition.Pass
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_ASSEMBLY_SELECTION, encoding.Selection, SelectionPosition.Priority, SelectionPosition.Recipe, SelectionPosition.Projection
located
	; Immediate preparation errors own authored coordinates independently of
	; the invocation cursor. The packet survives frontend scratch cleanup.
	tst.l InAssembly
	bne.w failureLocationReady
	move.l SourceAcquisition+acquisition.State.Result+acquisition.Result.SyntaxDiagnostic, d0
	beq.w frontendDiagnostic
	move.l d0, Front+frontend.Frame.PreparationDiagnostic
	move.l #-1, Front+frontend.Frame.PreparationTextBytes
	move.l SourceAcquisition+acquisition.State.Result+acquisition.Result.Origin, Front+frontend.Frame.PreparationDiagnosticOrigin
	move.l SourceAcquisition+acquisition.State.Result+acquisition.Result.Line, Front+frontend.Frame.PreparationDiagnosticLine
frontendDiagnostic
	tst.l Front+frontend.Frame.PreparationDiagnostic
	beq.w failureLocationReady
	move.l Front+frontend.Frame.PreparationDiagnosticOrigin, d0
	move.l d0, OriginId
	move.l d0, SourceOrdinal
	move.l Front+frontend.Frame.PreparationDiagnosticLine, SourceLine
failureLocationReady
	movea.l RunResult, a0
	move.l SourceOrdinal, api.Result.Source(a0)
	move.l SourceLine, api.Result.Line(a0)
	movea.l RunRequest, a0
	tst.l api.Request.Diagnostic(a0)
	beq.w done
	move.l SourceOrdinal, d0
	lea FailureFile, a0
	bsr.w hexField
	move.l SourceLine, d0
	lea FailureLine, a0
	bsr.w hexField
	move.l #FailureMessage, d2
	move.l #FailureMessageEnd, d3
	sub.l d2, d3
	bsr.w writeDiagnostic
	tst.l InAssembly
	beq.w packageDiagnostic
	cmpi.w #assembly.FAILURE_ACQUISITION, Work+assembly.Frame.Failure
	bne.w packageDiagnostic
	move.l #AcquisitionDecisionFailure, d2
	move.l #AcquisitionDecisionFailureEnd-AcquisitionDecisionFailure, d3
	bsr.w writeDiagnostic
packageDiagnostic
	tst.l PackageStatus
	beq.w afterPackage
	move.l #PackageFailure, d2
	move.l #PackageFailureEnd-PackageFailure, d3
	bsr.w writeDiagnostic
afterPackage
	bsr.w reportInstructionFailure
	bsr.w reportTokenizerFailure
	tst.l InAssembly
	bne.w preparationDiagnosticReady
	movea.l Front+frontend.Frame.PreparationDiagnostic, a0
	cmpa.w #0, a0
	beq.w preparationDiagnosticReady
	move.l a0, d2
	move.l Front+frontend.Frame.PreparationTextBytes, d3
	bmi.w preparationDiagnosticStatic
	cmpi.l #source.MAX_LINE, d3
	blo.w preparationDiagnosticWrite
	bra.w preparationDiagnosticReady
preparationDiagnosticStatic
	moveq #0, d3
preparationDiagnosticLength
	cmpi.l #source.MAX_LINE, d3
	bhs.w preparationDiagnosticReady
	tst.b (a0)+
	beq.w preparationDiagnosticWrite
	addq.l #1, d3
	bra.w preparationDiagnosticLength
preparationDiagnosticWrite
	bsr.w writeDiagnostic
	bne.w done
	move.l #FailureNewline, d2
	moveq #1, d3
	bsr.w writeDiagnostic
	bne.w done
preparationDiagnosticReady

	tst.l SourceOrdinal
	bne.w sourcePath
	; Preparation state is stale after the assembly owner starts.
	tst.l InAssembly
	bne.w done
	tst.w PrepStep
	beq.w done
	moveq #0, d0
	move.w PrepStep, d0
	lea FailurePrepStepValue, a0
	bsr.w hexField
	move.l #FailurePrepStep, d2
	move.l #FailurePrepStepEnd, d3
	sub.l d2, d3
	bsr.w writeDiagnostic
	bra.w done
sourcePath
	bsr.w sourceOriginPath
	bne.w done
	move.l d3, d5
	move.l a0, d6
	move.l #FailurePath, d2
	moveq #8, d3
	bsr.w writeDiagnostic
	move.l d6, d2
	move.l d5, d3
	bsr.w writeDiagnostic
	move.l #FailureNewline, d2
	moveq #1, d3
	bsr.w writeDiagnostic
	; A raw preview is valid only for this exact failing emitting origin/line.
	tst.l InAssembly
	bne.w done
	lea SourceAcquisition, a0
	move.l OriginId, d1
	bne.w originReady
	move.l SourceOrdinal, d1
originReady
	move.l SourceLine, d2
	jsr acquisition.lineView
	move.l d1, d5
	beq.w done
	move.l a1, d6
	beq.w done
	move.l #FailureSourceLine, d2
	moveq #6, d3
	bsr.w writeDiagnostic
	move.l d6, d2
	move.l d5, d3
	bsr.w writeDiagnostic
	move.l #FailureNewline, d2
	moveq #1, d3
	bsr.w writeDiagnostic
done
	rts
	.bend  ; reportFailure

; Resolve the diagnostic identity without borrowing capture/discovery views.
; Retained origin slots contain owned bytes; zero-filled unused slots permit
; physical candidate fallback before retention. A0=path,D3=bounded length,
; D0/CCR=status; other registers preserved. Missing/invalid paths are omitted.
sourceOriginPath	.block
	movem.l d1-d2/a1, -(sp)
	move.l SourceOrdinal, d1
	beq.w bad
	cmpi.l #ORIGIN_LIMIT, d1
	bhi.w candidate
	lsl.l #8, d1
	move.l d1, d2
	addi.l #PATH_BYTES, d2
	lea SourceAcquisition+acquisition.State.Origins, a1
	cmp.l memory.Block.Used(a1), d2
	bhi.w candidate
	cmp.l memory.Block.Capacity(a1), d2
	bhi.w candidate
	move.l memory.Block.Pointer(a1), d0
	beq.w candidate
	add.l d1, d0
	bcs.w bad
	movea.l d0, a0
	tst.b (a0)
	bne.w measure
candidate
	tst.l DiscoverMode
	beq.w working
	move.l SourceOrdinal, d2
	lea SourceProgram, a0
	jsr program.candidates
	cmp.l d1, d2
	bhi.w bad
	cmpi.l #CANDIDATE_LIMIT, d2
	bhi.w bad
	lsl.l #8, d2
	cmp.l memory.Block.Used(a1), d2
	bhi.w bad
	cmp.l memory.Block.Capacity(a1), d2
	bhi.w bad
	move.l memory.Block.Pointer(a1), d0
	beq.w bad
	subi.l #PATH_BYTES, d2
	add.l d2, d0
	bcs.w bad
	movea.l d0, a0
	bra.w measure
working
	lea SourcePath, a0
measure
	moveq #0, d3
length
	tst.b 0(a0, d3.w)
	beq.w ready
	addq.w #1, d3
	cmpi.w #PATH_BYTES, d3
	blo.w length
bad
	moveq #1, d0
	bra.w done
ready
	tst.l d3
	beq.w bad
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a1
	tst.l d0
	rts
	.bend  ; sourceOriginPath

; Locate the failing record in numeric provenance only; no source strings survive.
; A missing location (e.g. failure before dispatch) reports file/line zero.
locateFailure	.block
	clr.l SourceOrdinal
	clr.l SourceLine
	lea Work, a0
	cmpi.w #assembly.FAILURE_ACQUISITION, assembly.Frame.Failure(a0)
	bne.w recordOrigin
	move.l assembly.Frame.DecisionOrigin(a0), d0
	beq.w recordOrigin
	move.l d0, SourceOrdinal
	moveq #0, d0
	move.w assembly.Frame.Line(a0), d0
	move.l d0, SourceLine
	rts
recordOrigin
	move.l assembly.Frame.RecordOffset(a0), d4
	lea Records, a0
	move.l d4, d0
	addq.l #4, d0
	bcs.w done
	cmp.l memory.Block.Used(a0), d0
	bhi.w done
	movea.l memory.Block.Pointer(a0), a2
	adda.l d4, a2
	move.l RootRecordSink+record_sink.State.OriginCount, d3
	lea OriginSpans, a0
	movea.l memory.Block.Pointer(a0), a0
loop
	tst.l d3
	beq.w done
	cmp.l Span.Start(a0), d4
	blo.w next
	cmp.l Span.End(a0), d4
	bhs.w next
	move.l Span.File(a0), SourceOrdinal
	moveq #0, d0
	move.w 2(a2), d0
	move.l d0, SourceLine
	rts
next
	adda.w #SPAN_BYTES, a0
	subq.l #1, d3
	bra.w loop
done
	rts
	.bend  ; locateFailure

; Render a fixed-width hexadecimal diagnostic field. D0=value,A0=8 byte field.
; Clobbers D0-D2/A0/CCR; normal failure formatting, not instrumentation.
hexField	.block
	moveq #7, d2
loop
	rol.l #4, d0
	move.l d0, d1
	andi.l #15, d1
	cmpi.b #9, d1
	bls.w digit
	addq.b #7, d1
digit
	addi.b #'0', d1
	move.b d1, (a0)+
	dbra d2, loop
	rts
	.bend  ; hexField

; Assembly warning callback; Work.RecordOffset identifies the emitted record.
; A0=assembly.Frame,A1=optional literal,D2=literal bytes (null means byte
; truncation). D0/CCR=0 success, 1 diagnostic IO failure.
; Other registers and the application's current source identity are preserved.
reportWarning	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l SourceOrdinal, -(sp)
	move.l SourceLine, -(sp)
	move.l a1, d7
	move.l d2, d6
	bsr.w locateFailure
	move.l SourceOrdinal, d0
	lea WarningFile, a0
	bsr.w hexField
	move.l SourceLine, d0
	lea WarningLine, a0
	bsr.w hexField
	tst.l d7
	beq.w byteMessage
	move.l #WarningPrefix, d2
	moveq #WarningPrefixEnd-WarningPrefix, d3
	bsr.w writeDiagnostic
	bne.w done
	move.l d7, d2
	move.l d6, d3
	bsr.w writeDiagnostic
	bne.w done
	move.l #WarningLocation, d2
	move.l #WarningMessageEnd-WarningLocation, d3
	bra.w message
byteMessage
	move.l #WarningMessage, d2
	move.l #WarningMessageEnd-WarningMessage, d3
message
	bsr.w writeDiagnostic
	bne.w done
	bsr.w sourceOriginPath
	bne.w good
	move.l a0, d6
	move.l d3, d5
	move.l #FailurePath, d2
	moveq #8, d3
	bsr.w writeDiagnostic
	bne.w done
	move.l d6, d2
	move.l d5, d3
	bsr.w writeDiagnostic
	bne.w done
	move.l #FailureNewline, d2
	moveq #1, d3
	bsr.w writeDiagnostic
	bra.w done
good
	moveq #0, d0
	bra.w done
done
	move.l (sp)+, d1
	move.l d1, SourceLine
	move.l (sp)+, d1
	move.l d1, SourceOrdinal
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; reportWarning

; D2=NUL diagnostic. The optional sink borrows it for the duration of a call.
reportMessage	.block
	movea.l d2, a1
	moveq #0, d3
measure
	tst.b 0(a1, d3.l)
	beq.w ready
	addq.l #1, d3
	bra.w measure
ready
	bra.w writeDiagnostic
	.bend  ; reportMessage

; D2=bytes,D3=length. D0/CCR=0 on success; other registers preserved.
writeDiagnostic	.block
	movem.l d1/a0-a3, -(sp)
	movea.l RunRequest, a0
	movea.l api.Request.Diagnostic(a0), a3
	cmpa.w #0, a3
	beq.w ignored
	movea.l api.Request.Context(a0), a0
	movea.l d2, a1
	movea.l DosBase, a2
	move.l d3, d0
	jsr (a3)
	bra.w done
ignored
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a3
	tst.l d0
	rts
	.bend  ; writeDiagnostic

; Render the package's bounded decimal template before the package lease ends.
; This is the same decimal formatter used for artifacts.
reportInstructionFailure	.block
	tst.l InAssembly
	beq.w done
	move.l Work+assembly.Frame.InstructionFailurePackage, d0
	beq.w done
	lea RootRecordSink, a0
	move.l Work+assembly.Frame.RecordOffset, d0
	jsr record_sink.findDiagnosticSpelling
	beq.w spelling
selectedTemplate
	lea Work+assembly.Frame.InstructionDiagnostic, a2
	move.l package.DiagnosticResult.Text(a2), d7
	beq.w done
	moveq #0, d6
	move.w package.DiagnosticResult.Prefix(a2), d6
	btst #package.DIAGNOSTIC_LITERAL_BIT, d6
	beq.w prefixReady
literal
	bclr #package.DIAGNOSTIC_LITERAL_BIT, d6
	move.l d7, d2
	move.l d6, d3
	bsr.w writeDiagnostic
	bra.w newline
prefixReady
	tst.l d6
	beq.w decimal
	move.l d7, d2
	move.l d6, d3
	bsr.w writeDiagnostic
decimal
	lea -22(sp), sp
	movea.l sp, a0
	move.l package.DiagnosticResult.High(a2), d0
	move.l package.DiagnosticResult.Low(a2), d1
	tst.l d0
	bpl.w positive
	move.b #'-', (a0)+
	neg.l d1
	negx.l d0
positive
	moveq #numbers.DECIMAL_BYTES, d2
	jsr numbers.decimal
	bne.w release
	move.l d1, d3
	move.l a0, d2
	sub.l sp, d2
	add.l d2, d3
	move.l sp, d2
	bsr.w writeDiagnostic
release
	lea 22(sp), sp
	moveq #0, d3
	move.w package.DiagnosticResult.Suffix(a2), d3
	beq.w newline
	move.l d7, d2
	add.l d6, d2
	bsr.w writeDiagnostic
	bra.w newline
spelling
	movea.l a1, a3
	movea.l Work+assembly.Frame.InstructionFailurePackage, a2
	move.w record_sink.DiagnosticSpelling.Cpu(a3), d0
	cmp.w package.Header.CpuName(a2), d0
	bne.w selectedTemplate
	move.l package.Header.DiagnosticPool(a2), d1
	beq.w selectedTemplate
	moveq #0, d0
	move.w record_sink.DiagnosticSpelling.Template(a3), d0
	cmpi.w #3, d0
	blo.w selectedTemplate
	subq.l #1, d0
	add.l d1, d0
	bcs.w selectedTemplate
	move.l package.Header.RuntimeBytes(a2), d2
	sub.l d0, d2
	bcs.w selectedTemplate
	subq.l #package.DIAGNOSTIC_LENGTHS, d2
	bcs.w selectedTemplate
	adda.l d0, a2
	moveq #0, d0
	move.b (a2), d0
	moveq #0, d1
	move.b 1(a2), d1
	add.l d1, d0
	cmp.l d2, d0
	bhi.w selectedTemplate
	lea package.DIAGNOSTIC_LENGTHS(a2), a0
	move.l a0, d7
	moveq #0, d6
	move.b (a2), d6
	beq.w writeSpelling
	move.l d7, d2
	move.l d6, d3
	bsr.w writeDiagnostic
writeSpelling
	lea record_sink.DiagnosticSpelling.Token(a3), a0
	move.l a0, d2
	moveq #0, d3
	move.w record_sink.DiagnosticSpelling.Length(a3), d3
	bsr.w writeDiagnostic
	moveq #0, d3
	move.b 1(a2), d3
	beq.w newline
	move.l d7, d2
	add.l d6, d2
	bsr.w writeDiagnostic
newline
	move.l #FailureNewline, d2
	moveq #1, d3
	bsr.w writeDiagnostic
done
	rts
	.bend  ; reportInstructionFailure

; Preparation's active Frame retains the physical lexer reason through cleanup.
; The public line/capture ABI remains boolean. All registers kept.
reportTokenizerFailure	.block
	movem.l d0-d3/a0/a6, -(sp)
	tst.l InAssembly
	bne.w done
	move.l Front+frontend.Frame.LexerStatus, d0
	beq.w done
	lea TokenizerStatusValue, a0
	bsr.w hexField
	move.l Front+frontend.Frame.LexerOffset, d0
	addq.l #1, d0  ; present one-based columns
	lea TokenizerColumnValue, a0
	bsr.w hexField
	move.l #TokenizerFailure, d2
	move.l #TokenizerFailureEnd-TokenizerFailure, d3
	bsr.w writeDiagnostic
done
	movem.l (sp)+, d0-d3/a0/a6
	rts
	.bend  ; reportTokenizerFailure
	.endsection
	.section data, kind=data
TokenizerFailure	.byte "tokenizer: status $"
TokenizerStatusValue	.byte "00000000, column $"
TokenizerColumnValue	.byte "00000000", 10
TokenizerFailureEnd
	.endsection
	.section code, kind=code
