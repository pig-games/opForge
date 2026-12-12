; Reusable memory accounting. Both gates are required; release emits nothing.
; Select definitions before macro capture; every missing gate keeps only no-ops.
.ifndef OPFORGE_DEBUG_CONTRACTS
.include "memory_telemetry_noop.i"
.else
.ifndef OPFORGE_MEMORY_TELEMETRY
.include "memory_telemetry_noop.i"
.else
.include "memory_telemetry_enabled.i"
.endif
.endif
