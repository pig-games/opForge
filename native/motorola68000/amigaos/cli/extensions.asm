; Input suffixes are Shell policy. Module and include discovery use their own rules.
; @opforge-owner: opforge.cli.extensions
	.module opforge.cli.extensions
	.cpu 68020
	.pub
LIST_BYTES = 512
Policy	.struct
Assembly	.res LIST_BYTES
Include	.res LIST_BYTES
	.endstruct
POLICY_BYTES = Policy.Include+LIST_BYTES
FILE_INPUT = 0
DRAWER_ENTRY = 1
	.section code, kind=code
; A0=writable decoded option, A1=one zero-initialized policy list.
; D0/CCR=0 appended or duplicate, 1 empty, -1 full. Other registers kept.
; Trim the token in place. Each list is packed NUL strings plus a final NUL.
addSuffix	.block
	movem.l d1-d3/a0-a3, -(sp)
leading
	move.b (a0), d0
	beq.w invalid
	cmpi.b #' ', d0
	bhi.w dots
	addq.l #1, a0
	bra.w leading
dots
	cmpi.b #'.', (a0)
	bne.w length
	addq.l #1, a0
	bra.w dots
length
	movea.l a0, a2
scan
	tst.b (a2)+
	bne.w scan
trim
	subq.l #1, a2
	cmpa.l a0, a2
	beq.w invalid
	cmpi.b #' ', -1(a2)
	bls.w trim
	clr.b (a2)
	move.l a2, d2
	sub.l a0, d2
	move.l a1, d3
	bsr.w contains
	beq.w done
	add.l a1, d2
	sub.l d3, d2
	cmpi.l #LIST_BYTES-2, d2
	bhi.w full
copy
	move.b (a0)+, d0
	bsr.w lower
	move.b d0, (a1)+
	bne.w copy
	clr.b (a1)
	moveq #0, d0
	bra.w done
invalid
	moveq #1, d0
	bra.w done
full
	moveq #-1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; addSuffix

; A0=NUL path, A1=Policy, D1=FILE_INPUT for a source or DRAWER_ENTRY for a directory
; child. D0/CCR=0 accepted, 1 rejected. All other registers preserved.
accept	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l a1, a3
	move.l d1, d3
component
	movea.l a0, a2
	suba.l a1, a1
scan
	move.b (a0)+, d0
	beq.w end
	cmpi.b #':', d0
	beq.w component
	cmpi.b #'/', d0
	beq.w component
	cmpi.b #'.', d0
	bne.w scan
	movea.l a0, a1
	bra.w scan
end
	move.l a1, d2
	beq.w no
	sub.l a2, d2
	cmpi.l #1, d2
	bls.w no
	tst.l d3
	beq.w suffix
	cmpi.l #5, d2
	bne.w no
	move.l (a2), d0
	ori.l #$20202020, d0
	cmpi.l #$6d61696e, d0  ; main
	bne.w no
suffix
	movea.l a1, a0
	lea Policy.Assembly(a3), a1
	tst.b (a1)
	bne.w assembly
	lea DefaultAssembly(pc), a1
assembly
	bsr.w contains
	beq.w done
	tst.l d3
	beq.w no
	lea Policy.Include(a3), a1
	tst.b (a1)
	bne.w include
	lea DefaultInclude(pc), a1
include
	bsr.w contains
	bra.w done
no
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; accept

	.priv
; A0=NUL suffix, A1=packed lower-case list. D0/CCR=0 on match.
; On a miss A1 points at the final NUL. Clobbers A2.
contains	.block
row
	tst.b (a1)
	beq.w missing
	movea.l a0, a2
compare
	move.b (a2)+, d0
	bsr.w lower
	cmp.b (a1), d0
	bne.w skip
	addq.l #1, a1
	tst.b d0
	bne.w compare
	moveq #0, d0
	rts
skip
	tst.b (a1)+
	bne.w skip
	bra.w row
missing
	moveq #1, d0
	rts
	.bend  ; contains

lower	.block
	cmpi.b #'A', d0
	blo.w done
	cmpi.b #'Z', d0
	bhi.w done
	addi.b #32, d0
done
	rts
	.bend  ; lower
DefaultAssembly	.byte "asm", 0, "s", 0, 0
DefaultInclude	.byte "inc", 0, "i", 0, 0
	.endsection
	.endmodule
