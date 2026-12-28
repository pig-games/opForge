; AmigaDOS defaults for one Shell invocation. No global variables are written.
; @opforge-owner: opforge.cli.environment
	.module opforge.cli.environment
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.cli.arguments as args
	.use opforge.packages.source_profiles as profiles
	.priv
; One byte for NUL and one to distinguish an exact fit from truncation.
BUFFER_BYTES = args.DEFINE_CAPACITY+2
	.section code, kind=code
	.pub
; A1=parsed args.State, A6=DOS. Apply before preamble selection and before
; input.resolve inserts the source root. D0/CCR=0 or failing variable name.
; All other registers preserved. Partial results are discarded on error.
apply	.block
	movem.l d1-d7/a0-a6, -(sp)
	tst.w args.State.NoEnv(a1)
	bne.w ready
	movea.l a1, a5
	movea.l a6, a4
	.exec.findTask name=#0
	movea.l a4, a6
	movea.l d0, a4
	tst.w args.State.SyntaxSet(a5)
	bne.w cpu
	lea SyntaxName, a3
	bsr.w readValue
	bmi.w bad
	bsr.w trim
	beq.w cpu
	jsr profiles.lookup
	bne.w bad
	move.w d1, args.State.Syntax(a5)
cpu
	tst.b args.State.Cpu(a5)
	bne.w definitions
	tst.b args.State.RuntimePackage(a5)
	bne.w definitions
	lea CpuName, a3
	bsr.w readValue
	bmi.w bad
	bsr.w trim
	beq.w definitions
	cmpi.l #args.PATH_BYTES, d0
	bhs.w bad
	lea args.State.Cpu(a5), a1
copyCpu
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyCpu
	clr.b (a1)
definitions
	lea DefinesName, a3
	bsr.w readValue
	bmi.w bad
	beq.w modules
	moveq #',', d1
	bsr.w pack
	bne.w bad
	; The definition reader uses the last matching ASCII-folded name.
	; Keep the explicit -D rows last, including repeated overrides.
	move.l args.State.DefineBytes(a5), d0
	move.l d0, d2
	add.l d7, d2
	cmpi.l #args.DEFINE_CAPACITY, d2
	bhi.w bad
	move.l d2, args.State.DefineBytes(a5)
	lea args.State.Defines(a5), a0
	move.l d7, d1
	bsr.w makeRoom
	lea Buffer, a1
copyDefines
	tst.l d7
	beq.w modules
	move.b (a1)+, (a0)+
	subq.l #1, d7
	bra.w copyDefines
modules
	lea ModuleName, a3
	bsr.w readValue
	bmi.w bad
	beq.w includes
	lea args.State.ModulePaths(a5), a0
	lea args.State.ModuleCount(a5), a1
	moveq #args.MODULE_LIMIT, d5
	bsr.w roots
	bne.w bad
includes
	lea IncludeName, a3
	bsr.w readValue
	bmi.w bad
	beq.w ready
	lea args.State.IncludePaths(a5), a0
	lea args.State.IncludeCount(a5), a1
	moveq #args.INCLUDE_LIMIT, d5
	bsr.w roots
	bne.w bad
ready
	moveq #0, d0
	bra.w done
bad
	move.l a3, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; apply

	.priv
; A3=name, A4=process, A6=DOS. A0=Buffer, D0/CCR=length (0 if absent)
; or -1 on invalid, truncated or unreadable data. D1-D4/A1 scratch.
readValue	.block
	; Local Shell variables work even without ENV:. Avoid a volume requester
	; for that case and restore the process window before inspecting the result.
	move.l dos.PROCESS_WINDOW_PTR(a4), -(sp)
	move.l #-1, dos.PROCESS_WINDOW_PTR(a4)
	.dos.getVar name=a3, buffer=#Buffer, length=#BUFFER_BYTES, flags=#dos.GVF_BINARY_VAR
	move.l (sp)+, dos.PROCESS_WINDOW_PTR(a4)
	tst.l d0
	bpl.w received
	.dos.ioErr
	cmpi.l #dos.OBJECT_NOT_FOUND, d0
	beq.w missing
	cmpi.l #dos.DEVICE_NOT_MOUNTED, d0
	bne.w invalid
missing
	moveq #0, d0
received
	cmpi.l #BUFFER_BYTES-1, d0
	bhs.w invalid
	lea Buffer, a0
	clr.b 0(a0, d0.l)
	move.l d0, d1
	beq.w done
	movea.l a0, a1
check
	tst.b (a1)+
	beq.w invalid
	subq.l #1, d1
	bne.w check
done
	tst.l d0
	rts
invalid
	moveq #-1, d0
	rts
	.bend  ; readValue

; A0=table, A1=count, D5=entry limit. Prepend the environment roots
; without splitting AmigaDOS device names or reversing the discovery order.
roots	.block
	movem.l a0-a1, -(sp)
	moveq #';', d1
	bsr.w pack
	movem.l (sp)+, a0-a1
	bne.w bad
	tst.l d6
	beq.w ready
	move.l (a1), d0
	add.l d6, (a1)
	cmp.l (a1), d5
	blo.w bad
	mulu.w #args.PATH_BYTES, d0
	move.l d6, d1
	mulu.w #args.PATH_BYTES, d1
	bsr.w makeRoom
	lea Buffer, a1
next
	movea.l a0, a2
copy
	move.b (a1)+, (a2)+
	bne.w copy
	adda.w #args.PATH_BYTES, a0
	subq.l #1, d6
	bne.w next
ready
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; roots

; A0=start, D0=used bytes, D1=prefix size. Counts checked by caller.
; Overlapping move, clobbers D0/A1/A2.
makeRoom	.block
	tst.l d1
	beq.w done
	lea 0(a0, d0.l), a1
	lea 0(a1, d1.l), a2
	tst.l d0
	beq.w done
copy
	move.b -(a1), -(a2)
	subq.l #1, d0
	bne.w copy
done
	rts
	.bend  ; makeRoom

; D1.b=separator. Pack trimmed, nonempty fields as NUL strings in Buffer.
; D6=count, D7=bytes, D0/CCR=status. D2-D4/A0-A2 scratch.
pack	.block
	lea Buffer, a1
	movea.l a1, a2
	moveq #0, d6
next
	movea.l a1, a0
scan
	move.b (a1)+, d3
	beq.w field
	cmp.b d1, d3
	bne.w scan
field
	move.l a1, d0
	sub.l a0, d0
	subq.l #1, d0
	bsr.w trim
	beq.w advance
	cmpi.b #',', d1
	beq.w definition
	cmpi.l #args.PATH_BYTES, d0
	bhs.w bad
	bra.w copy
definition
	cmpi.b #'=', (a0)
	beq.w bad
copy
	move.b (a0)+, (a2)+
	subq.l #1, d0
	bne.w copy
	clr.b (a2)+
	addq.l #1, d6
advance
	tst.b d3
	bne.w next
	move.l a2, d7
	lea Buffer, a0
	sub.l a0, d7
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; pack

; Trim space and TAB..CR around A0/D0. D2 scratch, CCR from new length.
trim	.block
leading
	tst.l d0
	beq.w done
	move.b (a0), d2
	bsr.w whitespace
	bhi.w trailing
	addq.l #1, a0
	subq.l #1, d0
	bra.w leading
trailing
	move.b -1(a0, d0.l), d2
	bsr.w whitespace
	bhi.w done
	subq.l #1, d0
	bne.w trailing
done
	tst.l d0
	rts
	.bend  ; trim

whitespace	.block
	cmpi.b #' ', d2
	beq.w done
	subi.b #9, d2
	cmpi.b #4, d2
done
	rts
	.bend  ; whitespace
	.endsection
	.section data, kind=data
SyntaxName	.byte "OPFORGE_SYNTAX", 0
CpuName	.byte "OPFORGE_CPU", 0
DefinesName	.byte "OPFORGE_DEFINES", 0
ModuleName	.byte "OPFORGE_MODULE_PATHS", 0
IncludeName	.byte "OPFORGE_INCLUDE_PATHS", 0
	.endsection
	.section bss, kind=bss
Buffer	.res byte, BUFFER_BYTES
	.endsection
	.endmodule
