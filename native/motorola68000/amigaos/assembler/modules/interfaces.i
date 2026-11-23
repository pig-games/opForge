; Driver adapters supply the session/attempt selected by CLI orchestration.

; Existing driver input/output registers; D0/CCR=status, A0 preserved.
storedInterfaceModuleId	.block
	move.l a0, -(sp)
	lea InterfaceSession, a0
	jsr moduleInterfaces.moduleId
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; storedInterfaceModuleId

; Begin only while the shared semantic frontend is active. D0/CCR=status.
beginStoredInterfaces	.block
	movem.l a0-a2, -(sp)
	lea InterfaceSession, a0
	lea Front, a1
	lea PrivateRegistry, a2
	jsr moduleInterfaces.beginRoot
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; beginStoredInterfaces
