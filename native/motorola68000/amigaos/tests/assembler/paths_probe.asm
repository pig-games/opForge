; Pure source-path normalization and authorization contract probe.
; @opforge-owner: opforge.tests.assembler.paths_probe
	.module opforge.tests.assembler.paths_probe
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.source.paths as paths
	.use opforge.tests.support.result_io as resultIo
UnaryCase	.struct
Routine	.long ?
Input	.long ?
Expected	.long ?
Status	.long ?
	.endstruct
UNARY_BYTES = UnaryCase.Status+4
CompareCase	.struct
Normalized	.long ?
Left	.long ?
Right	.long ?
Status	.long ?
	.endstruct
COMPARE_BYTES = CompareCase.Status+4
ResolveCase	.struct
Name	.long ?
Prefix	.long ?
Author	.long ?
Roots	.long ?
Count	.long ?
Expected	.long ?
Status	.long ?
	.endstruct
RESOLVE_BYTES = ResolveCase.Status+4
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #0, d6
	move.l #20, ExitCode
	lea UnaryCases, a4
	moveq #UNARY_COUNT-1, d7
unary
	movea.l UnaryCase.Input(a4), a0
	lea PathBuffer, a1
	bsr.w copy
	lea PathBuffer, a0
	lea Destination, a1
	movea.l UnaryCase.Routine(a4), a3
	jsr (a3)
	cmp.l UnaryCase.Status(a4), d0
	bne.w write
	move.l UnaryCase.Expected(a4), d0
	beq.w unaryPassed
	movea.l d0, a0
	lea Destination, a1
	cmpa.l #paths.normalize, a3
	bne.w compareUnary
	lea PathBuffer, a1
compareUnary
	bsr.w exact
	bne.w write
unaryPassed
	addq.l #1, d6
	adda.w #UNARY_BYTES, a4
	dbra d7, unary
	lea CompareCases, a4
	moveq #COMPARE_COUNT-1, d7
comparison
	movea.l CompareCase.Left(a4), a0
	movea.l CompareCase.Right(a4), a1
	tst.l CompareCase.Normalized(a4)
	beq.w simpleCompare
	movea.l a1, a2
	movea.l a0, a1
	lea PathState, a0
	jsr paths.sameNormalized
	bra.w compared
simpleCompare
	jsr paths.same
compared
	cmp.l CompareCase.Status(a4), d0
	bne.w write
	addq.l #1, d6
	adda.w #COMPARE_BYTES, a4
	dbra d7, comparison
	lea ResolveCases, a4
	moveq #RESOLVE_COUNT-1, d7
resolution
	movea.l ResolveCase.Prefix(a4), a0
	lea PathBuffer, a1
	bsr.w copy
	lea Request, a1
	move.l ResolveCase.Name(a4), paths.Request.Name(a1)
	move.l #PathBuffer, paths.Request.Path(a1)
	move.l ResolveCase.Author(a4), paths.Request.Author(a1)
	move.l ResolveCase.Roots(a4), paths.Request.Roots(a1)
	move.l ResolveCase.Count(a4), paths.Request.Count(a1)
	lea PathState, a0
	jsr paths.resolve
	cmp.l ResolveCase.Status(a4), d0
	bne.w write
	move.l ResolveCase.Expected(a4), d0
	beq.w resolvePassed
	movea.l d0, a0
	lea PathBuffer, a1
	bsr.w exact
	bne.w write
resolvePassed
	addq.l #1, d6
	adda.w #RESOLVE_BYTES, a4
	dbra d7, resolution
	clr.l ExitCode
write
	move.l d6, Result+4
	movea.l exec.BASE_ADDRESS.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr exec.OPEN_LIBRARY(a6)
	tst.l d0
	beq.w ioFailed
	movea.l d0, a6
	move.l a6, DosBase
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	tst.l d0
	beq.w closeLibrary
	move.l #21, ExitCode
closeLibrary
	movea.l DosBase, a1
	.exec.closeLibrary
	bra.w done
ioFailed
	move.l #21, ExitCode
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l ExitCode, d0
	rts
	.bend  ; entry
; Bounded fixture copy, including NUL. All strings fit paths.CAPACITY.
copy	.block
	move.w #paths.CAPACITY-1, d0
next
	move.b (a0)+, (a1)+
	beq.w done
	dbra d0, next
done
	rts
	.bend  ; copy
; Independent byte equality for expected strings, without production folding.
exact	.block
next
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w different
	tst.b d0
	bne.w next
	moveq #0, d0
	rts
different
	moveq #1, d0
	rts
	.bend  ; exact
	.endsection
	.section data, kind=data
DosName
	.dos.libraryName
OutputName	.byte "output.bin", 0
	.align 4
Result	.long $50544831, 0  ; PTH1 plus number of independently checked cases
UNARY_COUNT = 15
COMPARE_COUNT = 4
RESOLVE_COUNT = 11
UnaryCases
; normalize dots and repeated slash
	.long paths.normalize, String0, String1, 0
; normalize parent component
	.long paths.normalize, String2, String3, 0
; deny parent past volume
	.long paths.normalize, String4, 0, 1
; deny parent past relative floor
	.long paths.normalize, String5, 0, 1
; relative parent stays in floor
	.long paths.normalize, String6, String7, 0
; relative dots and repeated slash
	.long paths.normalize, String8, String9, 0
; bare filename has no parent
	.long paths.parent, String10, 0, 1
; Its author directory is the current drawer, unlike an invalid empty name.
	.long paths.directory, String10, CurrentDrawer, 0
	.long paths.directory, CurrentDrawer, 0, 1
	.long paths.base, CurrentDrawer, CurrentDrawer, 0
; directory parent
	.long paths.parent, String11, String12, 0
; volume parent
	.long paths.parent, String13, String14, 0
; base appends slash
	.long paths.base, String15, String16, 0
; base preserves slash
	.long paths.base, String16, String16, 0
; base preserves volume colon
	.long paths.base, String14, String14, 0
CompareCases
; ASCII case folding
	.long 0, String17, String18, 0
; component name distinction
	.long 0, String15, String19, 1
; existing normalization before comparison
	.long 1, String20, String0, 0
; invalid existing path differs
	.long 1, String3, String4, 1
ResolveCases
; authorizing directory with no roots
	.long String21, String22, String23, 0, 0, String24, 0
; configured root permits sibling directory
	.long String25, String22, String23, RootProject, 1, String26, 0
; project root does not permit project2
	.long String21, String19, String27, RootProject, 1, String28, 1
; deny parent escaping configured root
	.long String29, String15, String30, RootProject, 1, String31, 1
; invalid parent escaping volume
	.long String32, String15, String30, RootProject, 1, 0, -1
; later root in CAPACITY-byte table
	.long String21, String33, String27, RootPair, 2, String34, 0
; authorizing directory folds case
	.long String21, String35, String23, 0, 0, String36, 0
; A bare author can include a sibling, but cannot authorize a parent or volume.
	.long String21, CurrentDrawer, String10, 0, 0, String21, 0
	.long String29, CurrentDrawer, String10, 0, 0, 0, -1
	.long String21, String22, String10, 0, 0, String24, 1
	.long String21, String22, String10, RootProject, 1, String24, 0
CurrentDrawer	.byte 0
String0	.byte "Work:project/./src//file", 0
String1	.byte "Work:project/src/file", 0
String2	.byte "Work:project/tmp/../file", 0
String3	.byte "Work:project/file", 0
String4	.byte "Work:../file", 0
String5	.byte "a/../../file", 0
String6	.byte "a/../file", 0
String7	.byte "file", 0
String8	.byte "./a///b/", 0
String9	.byte "a/b", 0
String10	.byte "bare.asm", 0
String11	.byte "Work:a/file.asm", 0
String12	.byte "Work:a/", 0
String13	.byte "Work:file.asm", 0
String14	.byte "Work:", 0
String15	.byte "Work:project", 0
String16	.byte "Work:project/", 0
String17	.byte "Work:Project/File", 0
String18	.byte "work:project/file", 0
String19	.byte "Work:project2", 0
String20	.byte "work:project/src/file", 0
String21	.byte "part.asm", 0
String22	.byte "Work:project/src", 0
String23	.byte "Work:project/src/main.asm", 0
String24	.byte "Work:project/src/part.asm", 0
String25	.byte "../inc/part.asm", 0
String26	.byte "Work:project/inc/part.asm", 0
String27	.byte "Work:other/main.asm", 0
String28	.byte "Work:project2/part.asm", 0
String29	.byte "../outside/part.asm", 0
String30	.byte "Work:project/main.asm", 0
String31	.byte "Work:outside/part.asm", 0
String32	.byte "../../part.asm", 0
String33	.byte "Work:allowed", 0
String34	.byte "Work:allowed/part.asm", 0
String35	.byte "Work:PROJECT/src", 0
String36	.byte "Work:PROJECT/src/part.asm", 0
RootProject
	.byte "Work:project", 0
RootProjectEnd
	.for paths.CAPACITY-(RootProjectEnd-RootProject)
	.byte 0
	.endfor
RootPair
	.byte "Work:denied", 0
RootPairFirstEnd
	.for paths.CAPACITY-(RootPairFirstEnd-RootPair)
	.byte 0
	.endfor
RootPairSecond
	.byte "Work:allowed", 0
RootPairSecondEnd
	.for paths.CAPACITY-(RootPairSecondEnd-RootPairSecond)
	.byte 0
	.endfor
	.endsection
	.section bss, kind=bss
	.align 4
PathState	.res byte, paths.STATE_BYTES
Request	.res byte, paths.REQUEST_BYTES
PathBuffer	.res byte, paths.CAPACITY
Destination	.res byte, paths.CAPACITY
ExitCode	.res long, 1
DosBase	.res long, 1
	.endsection
	.output "paths-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
