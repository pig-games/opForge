; Canonical immutable template directory shared with capture.
	.include "assembly_interface_layout.i"
Row	.struct
Offset	.long ?  ; Data-relative closed template capsule
Bytes	.long ?
Name	.long ?  ; capsule-local name ID, not a runtime handle
Statement	.long ?  ; optional Data-relative closed statement metadata
StatementBytes	.long ?
Entity	.long ?  ; provider-local lexical template identity
Visibility	.long ?  ; one public root, zero private closure
	.endstruct
ROW_BYTES = Row.Visibility+4

; Transient capture owner, never a wire image. Rows/names are offset-only;
; the final interface writer consumes these blocks before discardCapture.
CaptureState	.struct
Bindings	.res memory.Block.Used+4
Names	.res memory.Block.Used+4
Rows	.res memory.Block.Used+4
Data	.res memory.Block.Used+4
Base	.long ?
	.endstruct
CAPTURE_STATE_BYTES = CaptureState.Base+4
