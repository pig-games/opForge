; Included by hotspot_telemetry.i only when all required gates are enabled.
	.use opforge.debug.hotspot_profile as hotspot_profile

 ; Provider opportunity sampler arguments must not depend on SP.
HOTSPOT_PROVIDER_KEY .macro state, name, length, generation
 move.w ccr, -(sp)
 movem.l d0-d1/a0-a1, -(sp)
 movea.l .name, a1
 movea.l .state, a0
 move.l .length, d0
 move.l .generation, d1
 jsr hotspot_profile.providerKey
 movem.l (sp)+, d0-d1/a0-a1
 move.w (sp)+, ccr
.endmacro
HOTSPOT_BNE_LEAVE .macro slot, target
 beq.w done
 .HOTSPOT_LEAVE .slot
 bra.w .target
done
.endmacro
HOTSPOT_BEQ_LEAVE .macro slot, target
 bne.w done
 .HOTSPOT_LEAVE .slot
 bra.w .target
done
.endmacro
HOTSPOT_PROVIDER_RESET .macro
 jsr hotspot_profile.providerReset
.endmacro

HOTSPOT_CLEAR	.macro
	move.w ccr, -(sp)
	jsr hotspot_profile.clear
	move.w (sp)+, ccr
.endmacro

HOTSPOT_ENTER	.macro slot
	move.w ccr, -(sp)
	move.l d0, -(sp)
	move.l .slot, d0
	jsr hotspot_profile.enter
	move.l (sp)+, d0
	move.w (sp)+, ccr
.endmacro

HOTSPOT_LEAVE	.macro slot
	move.w ccr, -(sp)
	move.l d0, -(sp)
	move.l .slot, d0
	jsr hotspot_profile.leave
	move.l (sp)+, d0
	move.w (sp)+, ccr
.endmacro

.ifdef OPFORGE_PREPARATION_PROGRESS
HOTSPOT_REPORT	.macro dosbase
	move.w ccr, -(sp)
	move.l a0, -(sp)
	movea.l .dosbase, a0
	jsr hotspot_profile.report
	movea.l (sp)+, a0
	move.w (sp)+, ccr
.endmacro
.else
HOTSPOT_REPORT	.macro dosbase
.endmacro
.endif

; Static counter identity (without #); amount is a long source operand.
; Dedicated bounded storage, no clock reads/calls; preserve all registers/CCR/SP.
HOTSPOT_COUNT .macro counterID, amount
 move.w ccr, -(sp)
 move.l d0, -(sp)
 move.l .amount, d0
 tst.l hotspot_profile.Stopped
 bne.w done
 add.l d0, hotspot_profile.Counters+4*.counterID
 bcc.w done
 move.l #$ffffffff, hotspot_profile.Counters+4*.counterID
 ori.l #hotspot_profile.ARITHMETIC_OVERFLOW, hotspot_profile.Errors
 move.l #1, hotspot_profile.Stopped
done
 move.l (sp)+, d0
 move.w (sp)+, ccr
.endmacro

; Partition each visited row without affecting the production decision flags.
HOTSPOT_BINDING_ROW .macro kind, expected, ready, pendingID, readyID, wrongID
 move.w ccr, -(sp)
 cmpi.l .expected, .kind
 bne.w wrong
 tst.l .ready
 bne.w ready
 .HOTSPOT_COUNT .pendingID, #1
 bra.w done
ready
 .HOTSPOT_COUNT .readyID, #1
 bra.w done
wrong
 .HOTSPOT_COUNT .wrongID, #1
done
 move.w (sp)+, ccr
.endmacro

; Maximum observed bounded table payload; amount must not depend on SP.
HOTSPOT_MAX .macro counterID, amount
 move.w ccr, -(sp)
 move.l d0, -(sp)
 move.l .amount, d0
 tst.l hotspot_profile.Stopped
 bne.w done
 cmp.l hotspot_profile.Counters+4*.counterID, d0
 bls.w done
 move.l d0, hotspot_profile.Counters+4*.counterID
done
 move.l (sp)+, d0
 move.w (sp)+, ccr
.endmacro

; Long-valued predicates remain wholly within the telemetry gate.
HOTSPOT_COUNT_IF_ZERO .macro value, counterID, amount
 move.w ccr, -(sp)
 tst.l .value
 bne.w done
 .HOTSPOT_COUNT .counterID,.amount
done
 move.w (sp)+, ccr
.endmacro

; Explicit byte predicate for retained record kind fields.
HOTSPOT_COUNT_IF_EQ_BYTE .macro value, expected, counterID, amount
 move.w ccr, -(sp)
 cmpi.b .expected,.value
 bne.w done
 .HOTSPOT_COUNT .counterID,.amount
done
 move.w (sp)+, ccr
.endmacro

HOTSPOT_COUNT_IF_EQ .macro value, expected, counterID, amount
 move.w ccr, -(sp)
 cmpi.l .expected,.value
 bne.w done
 .HOTSPOT_COUNT .counterID,.amount
done
 move.w (sp)+, ccr
.endmacro

; Expected may be an immediate, memory or register operand except D1.
HOTSPOT_COUNT_IF_NE_WORD .macro value, expected, counterID, amount
 move.w ccr, -(sp)
 move.l d1, -(sp)
 move.w .value, d1
 cmp.w .expected,d1
 beq.w done
 .HOTSPOT_COUNT .counterID,.amount
done
 move.l (sp)+, d1
 move.w (sp)+, ccr
.endmacro
