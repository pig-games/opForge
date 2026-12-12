; Included by telemetry_macros.i only when all required gates are enabled.
	.use opforge.debug.runtime_profile as runtime_profile

TELEMETRY_VM_ENTER	.macro vm_id, program_id
	move.w ccr, -(sp)
	movem.l d0-d1, -(sp)
	moveq #.vm_id, d0
	moveq #.program_id, d1
	jsr runtime_profile.opforgeRuntimeProfileEnterVmV1
	movem.l (sp)+, d0-d1
	move.w (sp)+, ccr
.endmacro

TELEMETRY_VM_OPCODE	.macro vm_id, program_id
	move.w ccr, -(sp)
	movem.l d0-d1, -(sp)
	moveq #.vm_id, d0
	moveq #.program_id, d1
	jsr runtime_profile.opforgeRuntimeProfileRecordOpcodeV1
	movem.l (sp)+, d0-d1
	move.w (sp)+, ccr
.endmacro

TELEMETRY_VM_LEAVE	.macro
	move.w ccr, -(sp)
	jsr runtime_profile.opforgeRuntimeProfileLeaveVmV1
	move.w (sp)+, ccr
.endmacro

TELEMETRY_SERVICE_ENTER	.macro service_id
	move.w ccr, -(sp)
	move.l d0, -(sp)
	moveq #.service_id, d0
	jsr runtime_profile.opforgeRuntimeProfileEnterServiceV1
	move.l (sp)+, d0
	move.w (sp)+, ccr
.endmacro

TELEMETRY_SERVICE_LEAVE	.macro
	move.w ccr, -(sp)
	jsr runtime_profile.opforgeRuntimeProfileLeaveServiceV1
	move.w (sp)+, ccr
.endmacro

TELEMETRY_CANDIDATE	.macro candidate_kind
	move.w ccr, -(sp)
	move.l d0, -(sp)
	moveq #.candidate_kind, d0
	jsr runtime_profile.opforgeRuntimeProfileRecordCandidateV1
	move.l (sp)+, d0
	move.w (sp)+, ccr
.endmacro

TELEMETRY_COMPACT	.macro kind, amount
	move.w ccr, -(sp)
	movem.l d0-d1, -(sp)
	move.l .amount, d1
	moveq #.kind, d0
	jsr runtime_profile.recordCompact
	movem.l (sp)+, d0-d1
	move.w (sp)+, ccr
.endmacro

; Widen a word counter inside the gates; disabled callers emit no setup code.
TELEMETRY_COMPACT_WORD	.macro kind, amount
	move.w ccr, -(sp)
	movem.l d0-d1, -(sp)
	move.w .amount, d1
	andi.l #$ffff, d1
	moveq #.kind, d0
	jsr runtime_profile.recordCompact
	movem.l (sp)+, d0-d1
	move.w (sp)+, ccr
.endmacro
