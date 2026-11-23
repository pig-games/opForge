; Seal the accepted root interface before frontend.finish releases the session.
privateRetainKnown	.block
	movem.l a0, -(sp)
	lea InterfaceSession, a0
	jsr moduleInterfaces.sealRoot
	movem.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; privateRetainKnown

privateGlobalSeed	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	lea InterfaceSession, a0
	jsr moduleInterfaces.seedRoot
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; privateGlobalSeed
