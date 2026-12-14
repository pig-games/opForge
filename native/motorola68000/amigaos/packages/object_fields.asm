; External object fields supported by the active family.
; @opforge-owner: opforge.packages.object_fields
	.module opforge.packages.object_fields
	.cpu 68020
	.use opforge.packages.source_import as profiles
	.section code, kind=code
	.pub
; A0=package, A1/D0=selected bytes/length with one affine external.
; Return D2=field offset, D0/CCR=0 on success. Other registers preserved.
; Only JSR d16(A6) uses this verified Apollo absolute vector convention.
externalWord	.block
	movem.l d1/a0-a1, -(sp)
	cmpi.l #4, d0
	bne.w bad
	cmpi.w #$4eae, (a1)
	bne.w bad
	jsr profiles.family
	bne.w bad
	moveq #2, d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; externalWord
	.endsection
	.endmodule
