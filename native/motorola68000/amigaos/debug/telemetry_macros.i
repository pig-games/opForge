; Optional runtime telemetry call-site macros.
;
; Telemetry exists only when both the debug-contract and runtime-counter build
; gates are enabled. Enabled expansions preserve every caller register and the
; original CCR. Disabled expansions emit no bytes and import no runtime module.

; Select definitions before macro capture; every missing gate keeps only no-ops.
.ifndef OPFORGE_DEBUG_CONTRACTS
.include "telemetry_macros_noop.i"
.else
.ifndef OPFORGE_PROGRESS_RUNTIME_COUNTERS
.include "telemetry_macros_noop.i"
.else
.include "telemetry_macros_enabled.i"
.endif
.endif
