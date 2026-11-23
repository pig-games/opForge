; Disabled telemetry API: keep signatures without capturing implementation bodies.
HOTSPOT_CLEAR	.macro
.endmacro
HOTSPOT_ENTER	.macro slot
.endmacro
HOTSPOT_LEAVE	.macro slot
.endmacro
HOTSPOT_REPORT	.macro dosbase
.endmacro
HOTSPOT_COUNT .macro counterID, amount
.endmacro
HOTSPOT_COUNT_IF_ZERO .macro value, counterID, amount
.endmacro
HOTSPOT_COUNT_IF_EQ_BYTE .macro value, expected, counterID, amount
.endmacro
HOTSPOT_COUNT_IF_EQ .macro value, expected, counterID, amount
.endmacro
HOTSPOT_COUNT_IF_NE_WORD .macro value, expected, counterID, amount
.endmacro
HOTSPOT_PROVIDER_KEY .macro state, name, length, generation
.endmacro
HOTSPOT_PROVIDER_RESET .macro
.endmacro
HOTSPOT_BNE_LEAVE .macro slot, target
 bne.w .target
.endmacro
HOTSPOT_BINDING_ROW .macro kind, expected, ready, pendingID, readyID, wrongID
.endmacro
HOTSPOT_MAX .macro counterID, amount
.endmacro
HOTSPOT_BEQ_LEAVE .macro slot, target
 beq.w .target
.endmacro
