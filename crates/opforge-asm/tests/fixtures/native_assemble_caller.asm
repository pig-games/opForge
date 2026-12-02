; Standalone consumer of the Native assembly contract.
	.module caller
	.cpu 68020
	.use opforge.assembler.api as api
	.use opforge.assembler.driver as libopforge
	.section entry, kind=code
	.pub
start	.block
	lea Request, a0
	lea Result, a1
	move.l #MissingPackage, api.Request.PackagePath(a0)
	move.l #Source, api.Request.SourcePath(a0)
	move.l #FirstOutput, api.Request.OutputPath(a0)
	move.l #Catalog, api.Request.Catalog(a0)
	move.l (Catalog), api.Request.CatalogBytes(a0)
	move.l #PackageRoot, api.Request.PackageRoot(a0)
	move.w #api.MODE_DISCOVERY, api.Request.Mode(a0)
	move.w #api.OUTPUT_HUNK, api.Request.OutputKind(a0)
	move.l #DiagnosticBytes, api.Request.Context(a0)
	move.l #diagnostic, api.Request.Diagnostic(a0)
	move.l #progress, api.Request.Progress(a0)
	jsr libopforge.assemble
	cmpi.l #api.FAILED, d0
	bne.w fail
	cmpi.l #api.FAILED, api.Result.Status(a1)
	bne.w fail
	cmpi.l #api.FAILURE_PACKAGE, api.Result.Reason(a1)
	bne.w fail
	tst.l DiagnosticBytes
	beq.w fail
	tst.w NestedSeen
	beq.w fail
	cmpi.l #api.BUSY, api.Result.Status+NestedResult
	bne.w fail

	clr.l api.Request.PackagePath(a0)
	move.l #Target, api.Request.Cpu(a0)
	clr.l DiagnosticBytes
	jsr libopforge.assemble
	bne.w firstStatus
	tst.l api.Result.Status(a1)
	bne.w firstResult
	tst.l api.Result.Reason(a1)
	bne.w firstResult
	tst.l DiagnosticBytes
	bne.w firstDiagnostic

	move.l #SecondOutput, api.Request.OutputPath(a0)
	jsr libopforge.assemble
	bne.w secondStatus
	tst.l api.Result.Status(a1)
	bne.w secondResult
	tst.l api.Result.Reason(a1)
	bne.w secondResult
	moveq #0, d0
	rts
firstStatus
	moveq #32, d0
	add.l api.Result.Reason(a1), d0
	rts
firstResult
	moveq #41, d0
	rts
firstDiagnostic
	moveq #42, d0
	rts
secondStatus
	moveq #48, d0
	add.l api.Result.Reason(a1), d0
	rts
secondResult
	moveq #57, d0
	rts
fail
	moveq #20, d0
	rts
	.bend  ; start
	.endsection
	.section code, kind=code
	.priv
diagnostic	.block
	add.l d0, (a0)
	moveq #0, d0
	rts
	.bend  ; diagnostic

; Re-enter once from an observer. The active call owns all its original state.
progress	.block
	tst.w NestedSeen
	bne.w done
	move.w #1, NestedSeen
	lea Request, a0
	lea NestedResult, a1
	jsr libopforge.assemble
done
	rts
	.bend  ; progress
	.endsection
	.section data, kind=data
	.align 4
	.include "packages/catalog.i"
Source	.byte "Work:sample.asm", 0
MissingPackage	.byte "Work:missing-package.bin", 0
FirstOutput	.byte "Work:api-first.hunk", 0
SecondOutput	.byte "Work:api-second.hunk", 0
Target	.byte "m68020", 0
PackageRoot	.byte "Work:cpu-support", 0
	.endsection
	.section bss, kind=bss
	.align 4
Request	.res byte, api.REQUEST_BYTES
Result	.res byte, api.RESULT_BYTES
NestedResult	.res byte, api.RESULT_BYTES
DiagnosticBytes	.res long, 1
NestedSeen	.res word, 1
	.endsection
	.output "caller.hunk", format=hunk, sections=entry,code,data,bss
	.endmodule
