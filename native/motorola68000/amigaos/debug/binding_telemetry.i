; Completion failure observation is independently owned and imported only when
; all progress gates are present. No release code, data or import is emitted.
; Select definitions before macro capture; every missing gate keeps only no-ops.
.ifndef OPFORGE_DEBUG_CONTRACTS
.include "binding_telemetry_noop.i"
.else
.ifndef OPFORGE_MEMORY_TELEMETRY
.include "binding_telemetry_noop.i"
.else
.ifndef OPFORGE_PREPARATION_PROGRESS
.include "binding_telemetry_noop.i"
.else
.include "binding_telemetry_enabled.i"
.endif
.endif
.endif

; Keep the remap convenience wrapper callable in every build mode.
BINDING_REMAP_FAILURE	.macro cursor, limit, savedBaseOffset
	.BINDING_RECORD_FAILURE #binding_diagnostic.REMAP, .cursor, .limit, .savedBaseOffset
.endmacro
