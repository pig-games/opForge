; Capture-store progress schema (source / line / records fields):
; READ: completed exact read calls / bytes read / zero.
; WRITE: completed exact write calls / bytes written / zero.
; CACHE: fault attempts / completed evictions / peak resident payload capacity.
CAPTURE_STORE_READ = 360
CAPTURE_STORE_WRITE = 361
CAPTURE_STORE_CACHE = 362
; Fixed-size capture accounting. Missing any gate emits no import or calls.
; Call-site identities remain available when the observer alias is gated out.
CAPTURE_ACQUISITION = 0
CAPTURE_REPLAY = 1
CAPTURE_RELEASE = 2
; Select definitions before macro capture; every missing gate keeps only no-ops.
.ifndef OPFORGE_DEBUG_CONTRACTS
.include "capture_telemetry_noop.i"
.else
.ifndef OPFORGE_MEMORY_TELEMETRY
.include "capture_telemetry_noop.i"
.else
.ifndef OPFORGE_CAPTURE_TELEMETRY
.include "capture_telemetry_noop.i"
.else
.include "capture_telemetry_enabled.i"
.endif
.endif
.endif
