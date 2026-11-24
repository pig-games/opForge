; The initial package keeps its existing owners. Other validated packages
; enter the same acquisition/retirement lifecycle only when selected.
PackageLease	.struct
Source	.res loader.FRAME_BYTES
Runtime	.res memory.Block.Used+4
	.endstruct
PACKAGE_LEASE_BYTES = (PackageLease.Runtime+memory.Block.Used+4+3)&$fffffffc

; A0=current full capsule, D0=canonical CPU name. D0/CCR=status,
; A1=validated capsule on success. Preserve other registers.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
activatePackage	.block
	movem.l d1-d2/d7/a0/a2-a4, -(sp)
	move.l d0, d7
	bsr.w findPackage
	beq.w done
	lea PackageLeases, a0
	move.l memory.Block.Used(a0), d2
	move.l d2, d0
	addi.l #PACKAGE_LEASE_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a4
	adda.l d2, a4
	lea PackageSource, a2
	.for field in {loader.Frame.DosBase,loader.Frame.Catalog,loader.Frame.CatalogBytes,loader.Frame.Root}
	move.l field(a2), PackageLease.Source+field(a4)
	.endfor
	lea PackageLease.Source(a4), a0
	movea.l loader.Frame.Data(a2), a1
	move.l d7, d0
	jsr loader.acquireCpu
	bne.w releaseFailed
	addi.l #PACKAGE_LEASE_BYTES, PackageLeases+memory.Block.Used
	movea.l loader.Frame.Data(a0), a1
	movea.l a1, a0
	jsr nameObservations.prepareDemand
	bra.w done
releaseFailed
	jsr loader.release
bad
	moveq #1, d0
done
	tst.l d0
	bne.w returned
	move.l package.Header.StatePlan(a1), d1
	beq.w returned
	tst.w layoutState.Header.Actions(a1, d1.l)
	beq.w returned
	move.w #1, Work+assembly.Frame.ActionPackages
returned
	movem.l (sp)+, d1-d2/d7/a0/a2-a4
	tst.l d0
	rts
	.bend  ; activatePackage

; Layout looks up reached packages. A frozen sizing miss can request a
; package for the driver to admit after the failed session has unwound.
; D0=canonical CPU name. D0/CCR=status, A1=package. Other registers kept.
packageForLayout	.block
	movem.l d1-d2/a0/a2, -(sp)
	bsr.w findPackage
	beq.w done
	tst.l LayoutCpuRequest
	bpl.w done
	cmpi.w #1, Context+package.Context.Pass
	bne.w done
	move.l d2, LayoutCpuRequest
done
	movem.l (sp)+, d1-d2/a0/a2
	tst.l d0
	rts
	.bend  ; packageForLayout

; Handle a sizing miss outside the retired layout session. A successful
; admission lets the caller retry with the same records and numeric inputs.
; D0/CCR=status, other registers preserved.
admitLayoutCpu	.block
	movem.l a0-a1, -(sp)
	move.l LayoutCpuRequest, d0
	ble.w absent
	move.l #-1, LayoutCpuRequest
	movea.l PackageSource+loader.Frame.Data, a0
	bsr.w activatePackage
	bne.w done
	bsr.w retainPackageLeases
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; admitLayoutCpu

; Before retirement return the full capsule; after retirement return its prefix.
; D0=name ID. D0/CCR=status,A1=package. D1-D2/A0/A2 scratch.
findPackage	.block
	move.l d0, d2
	move.l RuntimeBlock+memory.Block.Pointer, d1
	bne.w initial
	move.l PackageSource+loader.Frame.Data, d1
	beq.w missing
initial
	movea.l d1, a1
	cmp.w package.Header.CpuName(a1), d2
	beq.w found
	movea.l PackageLeases+memory.Block.Pointer, a0
	move.l PackageLeases+memory.Block.Used, d1
	lea 0(a0, d1.l), a2
next
	cmpa.l a2, a0
	beq.w missing
	move.l PackageLease.Runtime+memory.Block.Pointer(a0), d1
	bne.w compare
	move.l PackageLease.Source+loader.Frame.Data(a0), d1
compare
	movea.l d1, a1
	cmp.w package.Header.CpuName(a1), d2
	beq.w found
	adda.w #PACKAGE_LEASE_BYTES, a0
	bra.w next
missing
	suba.l a1, a1
	moveq #1, d0
	rts
found
	moveq #0, d0
	rts
	.bend  ; findPackage

retainPackageLeases	.block
	jsr nameObservations.clearDemand
	movem.l a2-a3, -(sp)
	movea.l PackageLeases+memory.Block.Pointer, a2
	move.l PackageLeases+memory.Block.Used, d0
	lea 0(a2, d0.l), a3
next
	cmpa.l a3, a2
	beq.w good
	lea PackageLease.Runtime(a2), a1
	tst.l memory.Block.Pointer(a1)
	bne.w advance
	lea PackageLease.Source(a2), a0
	jsr loader.retainRuntime
	bne.w done
advance
	adda.w #PACKAGE_LEASE_BYTES, a2
	bra.w next
good
	moveq #0, d0
done
	movem.l (sp)+, a2-a3
	tst.l d0
	rts
	.bend  ; retainPackageLeases

releasePackageLeases	.block
	movem.l a2-a3, -(sp)
	movea.l PackageLeases+memory.Block.Pointer, a2
	move.l PackageLeases+memory.Block.Used, d0
	lea 0(a2, d0.l), a3
next
	cmpa.l a3, a2
	beq.w release
	lea PackageLease.Source(a2), a0
	jsr loader.release
	lea PackageLease.Runtime(a2), a0
	jsr memory.release
	adda.w #PACKAGE_LEASE_BYTES, a2
	bra.w next
release
	lea PackageLeases, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, a2-a3
	rts
	.bend  ; releasePackageLeases
