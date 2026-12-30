; Exercise the actual selected readers including partial values and CCR.
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent
	.module main
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
.ifdef OPFORGE_NATIVE_68080
	.use opforge.vm.exprvm.readers_68080 as reader
.else
	.use opforge.vm.exprvm.readers as reader
.endif
VALUE_COUNT = 256
SIZES = 7
READERS = 3
SEEDS = 2
ROW_BYTES = 24
OUTPUT_BYTES = VALUE_COUNT*SIZES*READERS*SEEDS*ROW_BYTES

	.section entry, kind=code
; Shell entry. Return 0 after writing the entire capture, otherwise 20.
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	moveq #20, d7
.ifdef OPFORGE_NATIVE_68080
	movea.l exec.BASE_ADDRESS.w, a6
	move.w exec.ATTN_FLAGS(a6), d0
	andi.w #1<<10, d0
	beq.w done
.endif
	jsr observe
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	tst.l d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #dos.MODE_NEW_FILE, d2
	jsr dos.OPEN(a6)
	tst.l d0
	beq.w closeDos
	move.l d0, d4
	move.l d4, d1
	move.l #Output, d2
	move.l #OUTPUT_BYTES, d3
	jsr dos.WRITE(a6)
	move.l d0, d5
	move.l d4, d1
	jsr dos.CLOSE(a6)
	tst.l d0
	beq.w closeDos
	cmpi.l #OUTPUT_BYTES, d5
	bne.w closeDos
	moveq #0, d7
closeDos
	movea.l a6, a1
	.exec.closeLibrary
done
	move.l d7, d0
	movem.l (sp)+, d2-d7/a2-a6
	rts
	.bend  ; start
	.endsection

SAMPLE	.macro target
	movea.l a0, a4
	lea 0(a0, d5.l), a5
	move.l #$9876ba01, d1
	move.l #$3456789a, d2
	move.w d4, -(sp)
	move.w (sp)+, ccr
	jsr .target
	move.w ccr, -(sp)
	move.w (sp)+, d3
	andi.l #$1f, d3
	suba.l a0, a4
	suba.l a0, a5
	move.l d0, (a1)+
	move.l d1, (a1)+
	move.l d2, (a1)+
	move.l d3, (a1)+
	move.l a4, (a1)+
	move.l a5, (a1)+
	.endmacro

	.section code, kind=code
; Vary address and first byte together. Test each width with -1..5
; bytes remaining and both X seeds. Preserve D7, A2-A3 and A6.
observe	.block
	lea Input, a0
	moveq #0, d0
	move.w #VALUE_COUNT+5-1, d1
fill
	move.b d0, (a0)+
	addq.l #1, d0
	dbra d1, fill
	lea Input, a0
	lea Output, a1
	move.w #VALUE_COUNT-1, d6
address
	moveq #-1, d5
length
	moveq #0, d4
seed
	.SAMPLE reader.byte
	.SAMPLE reader.wordLe
	.SAMPLE reader.longLe
	eori.l #$1f, d4
	bne.w seed
	addq.l #1, d5
	cmpi.l #5, d5
	ble.w length
	addq.l #1, a0
	dbra d6, address
	rts
	.bend  ; observe
	.endsection

	.section data, kind=data
DosName
	.dos.libraryName
OutputName	.byte "output.bin", 0
	.endsection
	.section bss, kind=bss
	.align 4
Input	.res byte, VALUE_COUNT+5
	.align 4
Output	.res byte, OUTPUT_BYTES
	.endsection
	.output "build/readers", format=hunk, sections=entry, code, data, bss
	.endmodule
