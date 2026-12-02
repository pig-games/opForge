; Manifest-backed test entry for the shared compact binary-source engine.
	.module main
	.cpu 68020
	.use opforge.assembler.driver as app
	.use opforge.assembler.api as api
	.use opforge.cli.progress as progress
	.section entry, kind=code
	.pub
start	.block
	lea Config, a0
	move.l #InputPath, api.Request.PackagePath(a0)
	clr.l api.Request.SourcePath(a0)
	move.l #OutputPath, api.Request.OutputPath(a0)
	move.l #progress.emitText, api.Request.Diagnostic(a0)
	lea Result, a1
	jsr app.assemble
	beq.w done
	moveq #20, d0
done
	rts
	.bend  ; start
	.endsection
	.section data, kind=data
InputPath	.byte "Work:input.bin", 0
OutputPath	.byte "Work:output.bin", 0
	.endsection
	.section bss, kind=bss
	.align 4
Config	.res byte, api.REQUEST_BYTES
Result	.res byte, api.RESULT_BYTES
	.endsection
	.output "build/binary_source_harness", format=hunk, sections=entry, code, data, bss
	.endmodule
