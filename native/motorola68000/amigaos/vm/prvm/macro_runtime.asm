; @opforge-owner: opforge.vm.prvm.macro_runtime
; Thin shared invocation boundary for package-selected macro PRVM services.
	.module opforge.vm.prvm.macro_runtime
	.cpu 68020
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.macro_descriptors as macro_descriptors
	.use opforge.vm.prvm.packed_file as file
	.use opforge.vm.prvm.packed_declaration as declaration
	.use opforge.vm.prvm.packed_data as data
	.use opforge.vm.prvm.packed_text as text
	.use opforge.vm.prvm.packed_metadata as metadata
	.use opforge.vm.prvm.target_bootstrap as bootstrap
	.use opforge.vm.prvm.macro_fragments as fragments
	.include "../../debug/telemetry_macros.i"
	.section code, kind=code
	.pub

; Capture-only entry, same package-selected execution and profiling.
capture	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	jsr fragments.capture
	.TELEMETRY_VM_LEAVE
	tst.l d0
	rts
	.bend  ; capture

; Execute package-selected macro and packed grammar entries; each executor owns request/program validation.
; Inputs: A0 request frame, D0 available frame bytes.
; Outputs: D0 status, D1 record count, D2 error offset, D3 published bytes.
; Clobbers: A0-A3; preserves D4-D7/A4-A6. Executors stage atomic publication.
; CCR: reflects D0. One profiling invocation surrounds each service call.
run	.block
	movem.l d4-d7/a4-a6, -(sp)
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	move.l a0, d1
	beq invalidArgument
	cmpi.l #abi.PRVM_REQUEST_FRAME_SIZE, d0
	blt invalidArgument
	cmpi.w #abi.PRVM_ENTRY_KIND_PACKED_TEXT, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq textEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_PACKED_DECLARATION, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq declarationEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_TARGET_BOOTSTRAP, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq bootstrapEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_PACKED_METADATA, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq metadataEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_PACKED_DATA, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq dataEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_PACKED_FILE, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq fileEntry
	cmpi.w #abi.PRVM_ENTRY_KIND_MACRO_DESCRIPTORS, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq descriptors
	cmpi.w #abi.PRVM_ENTRY_KIND_MACRO_FRAGMENTS, abi.PRVM_FRAME_ENTRY_KIND(a0)
	beq fragmentEntry
	bra invalidArgument
declarationEntry
	jsr declaration.run
	bra done
textEntry
	jsr text.run
	bra done
bootstrapEntry
	jsr bootstrap.run
	bra done
metadataEntry
	jsr metadata.run
	bra done
dataEntry
	jsr data.run
	bra done
fileEntry
	jsr file.run
	bra done
fragmentEntry
	jsr fragments.run
	bra done
descriptors
	jsr macro_descriptors.run
	bra done
invalidArgument
	clr.l d1
	clr.l d2
	clr.l d3
	moveq #abi.PRVM_STATUS_INVALID_ARGUMENT, d0
done
	.TELEMETRY_VM_LEAVE
	movem.l (sp)+, d4-d7/a4-a6
	tst.l d0
	rts
	.bend  ; run
	.endsection
	.endmodule
