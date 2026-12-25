; Shell entry and argument policy; assembly belongs to the driver.
; @opforge-owner: opforge.cli.entry
	.module opforge.cli.entry
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.api as api
	.use opforge.cli.progress as progress
	.use opforge.cli.arguments as args
	.use opforge.cli.input as input
	.use opforge.cli.target as target
.ifdef OPFORGE_LINK_OPFORGE_LIBRARY
	.use opforge.library.interface as library
.endif
.ifdef OPFORGE_NATIVE_68080
AFF_68080 = 1<<10
.endif
	.section code, kind=code
	.pub
; A0=checked catalog image. For a linked engine A1=assemble entry point.
; D0=AmigaDOS exit code; preserves D2-D7/A2-A6.
start	.block
	movem.l d2-d7/a2-a6, -(sp)
	move.l a0, CatalogPointer
.ifndef OPFORGE_LINK_OPFORGE_LIBRARY
	move.l a1, AssembleEntry
.endif
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	tst.l d0
	beq.w unavailable
	move.l d0, DosBase
.ifdef OPFORGE_NATIVE_68080
	move.w exec.ATTN_FLAGS(a6), d1
	andi.w #AFF_68080, d1
	bne.s supportedHost
	move.l #HostCpuError, d1
	bra.w error
supportedHost
.endif
	movea.l d0, a6
	.dos.getArgStr
	tst.l d0
	bne.w tail
	move.l #EmptyArgs, d0
tail
	movea.l d0, a0
	lea Arguments, a1
	jsr args.parse
	cmpi.l #args.HELP, d0
	beq.w help
	cmpi.l #args.VERSION, d0
	beq.w version
	tst.l d0
	bne.w badArguments
	bsr.w syntaxDefault
	bne.w badEnvironment
	; Preserve whether the CLI requested a derived output name before the
	; resolver fills State.Output from the input basename.
	tst.w args.State.OutputKind(a1)
	beq.s outputDefaultReady
	tst.b args.State.Output(a1)
	bne.s outputDefaultReady
	move.w #1, args.State.OutputDefault(a1)
outputDefaultReady
	lea Arguments, a0
	lea Root, a1
	jsr input.resolve
	bne.w badInput
	lea Arguments, a0
	jsr target.select
	bne.w missingTarget
	lea Arguments, a2
	lea Config, a0
	lea args.State.Input(a2), a1
	move.l a1, api.Request.SourcePath(a0)
	lea args.State.Output(a2), a1
	move.l a1, api.Request.OutputPath(a0)
	lea args.State.OutputBase(a2), a1
	move.l a1, api.Request.OutputBase(a0)
	move.w args.State.OutputDefault(a2), api.Request.OutputDefault(a0)
	move.w args.State.WarningsAsErrors(a2), api.Request.WarningsAsErrors(a0)
	tst.w args.State.ListSet(a2)
	beq.w listingReady
	lea args.State.ListPath(a2), a1
	move.l a1, api.Request.ListPath(a0)
listingReady
	move.w #api.MODE_DISCOVERY, api.Request.Mode(a0)
	move.w args.State.OutputKind(a2), api.Request.OutputKind(a0)
	bne.w outputConfigured
	move.w #api.OUTPUT_SOURCE, api.Request.OutputKind(a0)
outputConfigured
	move.w args.State.StartSet(a2), api.Request.StartSet(a0)
	move.l args.State.Start(a2), api.Request.Start(a0)
	lea args.State.ModulePaths(a2), a1
	move.l a1, api.Request.ModuleRoots(a0)
	move.l args.State.ModuleCount(a2), api.Request.ModuleCount(a0)
	lea args.State.IncludePaths(a2), a1
	move.l a1, api.Request.IncludeRoots(a0)
	move.l args.State.IncludeCount(a2), api.Request.IncludeCount(a0)
	lea args.State.Defines(a2), a1
	move.l a1, api.Request.Defines(a0)
	move.l args.State.DefineBytes(a2), api.Request.DefineBytes(a0)
	move.l CatalogPointer, api.Request.Catalog(a0)
	movea.l CatalogPointer, a1
	move.l (a1), api.Request.CatalogBytes(a0)
	tst.b args.State.RuntimePackage(a2)
	beq.w namedCpu
	lea args.State.RuntimePackage(a2), a1
	move.l a1, api.Request.PackagePath(a0)
	bra.w optional
namedCpu
	tst.b args.State.Cpu(a2)
	beq.w missingTarget
	lea args.State.Cpu(a2), a1
	move.l a1, api.Request.Cpu(a0)
optional
	tst.b args.State.Dialect(a2)
	beq.w packageRoot
	lea args.State.Dialect(a2), a1
	move.l a1, api.Request.Dialect(a0)
packageRoot
	move.l #DefaultRoot, api.Request.PackageRoot(a0)
	tst.b args.State.PackageRoot(a2)
	beq.w captureDirectory
	lea args.State.PackageRoot(a2), a1
	move.l a1, api.Request.PackageRoot(a0)
captureDirectory
	tst.b args.State.CaptureDirectory(a2)
	beq.w execute
	lea args.State.CaptureDirectory(a2), a1
	move.l a1, api.Request.CaptureDirectory(a0)
execute
	lea args.State.IncrementalDirectory(a2), a1
	move.l a1, api.Request.IncrementalDirectory(a0)
	move.w args.State.Rebuild(a2), api.Request.Rebuild(a0)
	move.w args.State.Syntax(a2), api.Request.Syntax(a0)
	move.w args.State.Aliases(a2), api.Request.Aliases(a0)
	move.l #progress.emitText, api.Request.Diagnostic(a0)
	tst.w args.State.Quiet(a2)
	bne.w callAssembler
	move.l #Progress, api.Request.Context(a0)
	move.l #progress.notify, api.Request.Progress(a0)
callAssembler
	move.w args.State.ReferenceModules(a2), api.Request.ReferenceModules(a0)
.ifdef OPFORGE_LINK_OPFORGE_LIBRARY
	.exec.openLibrary lib="opforge", version=library.VERSION
	tst.l d0
	beq.w missingEngine
	movea.l d0, a3
.endif
	bsr.w closeDos
	lea Config, a0
	lea Result, a1
.ifdef OPFORGE_LINK_OPFORGE_LIBRARY
	movea.l a3, a6
	jsr library.ASSEMBLE(a6)
	move.l d0, d2
	.exec.closeLibrary library=a3
	move.l d2, d0
.else
	movea.l AssembleEntry, a2
	jsr (a2)
.endif
	beq.w done
	bra.w unavailable
help
	move.l #UsageText, d1
	bra.w information
version
	move.l #VersionText, d1
information
	movea.l DosBase, a6
	.dos.putStr
	bsr.w closeDos
	moveq #0, d0
	bra.w done
badArguments
	move.l #ArgumentError, d1
	bra.w error
badEnvironment
	move.l #EnvironmentError, d1
	bra.w error
badInput
	move.l #InputError, d1
	bra.w error
missingTarget
	move.l #TargetError, d1
	bra.w error
.ifdef OPFORGE_LINK_OPFORGE_LIBRARY
missingEngine
	move.l #EngineError, d1
.endif
error
	movea.l DosBase, a6
	.dos.putStr
	bsr.w closeDos
unavailable
	moveq #20, d0
done
	movem.l (sp)+, d2-d7/a2-a6
	rts
	.bend  ; start
	.priv
; A1=parsed args.State, A6=DOS. Apply the default before preamble selection,
; so the same effective syntax also reaches the engine and its cache keys.
; D0/CCR=0 success, other registers preserved. Reuses the parsed token area.
syntaxDefault	.block
	movem.l d1-d4/a0-a3/a6, -(sp)
	tst.w args.State.NoEnv(a1)
	bne.w absent
	tst.w args.State.SyntaxSet(a1)
	bne.w absent
	movea.l a1, a2
	; A Shell may have local variables without any ENV: assignment.
	; Suppress volume requests only for this lookup, then restore the process.
	.exec.findTask name=#0
	movea.l d0, a3
	movea.l DosBase, a6
	move.l dos.PROCESS_WINDOW_PTR(a3), -(sp)
	move.l #-1, dos.PROCESS_WINDOW_PTR(a3)
	lea args.State.Token(a2), a0
	.dos.getVar name=#SyntaxVariable, buffer=a0, length=#args.TOKEN_BYTES, flags=#dos.GVF_BINARY_VAR
	move.l (sp)+, dos.PROCESS_WINDOW_PTR(a3)
	tst.l d0
	bmi.w missing
	movea.l a2, a1
	jsr args.environmentSyntax
	bra.w done
missing
	.dos.ioErr
	cmpi.l #dos.OBJECT_NOT_FOUND, d0
	beq.w absent
	cmpi.l #dos.DEVICE_NOT_MOUNTED, d0
	beq.w absent
	moveq #1, d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d4/a0-a3/a6
	tst.l d0
	rts
	.bend  ; syntaxDefault

closeDos	.block
	.exec.closeLibrary library=DosBase
	rts
	.bend  ; closeDos
	.endsection
	.section data, kind=data
.ifdef OPFORGE_NATIVE_68080
HostCpuError	.byte "This opForge build requires a 68080.", 10, 0
.endif
DosName
	.dos.libraryName
EmptyArgs	.byte 0
DefaultRoot	.byte "PROGDIR:cpu-support", 0
SyntaxVariable	.byte "OPFORGE_SYNTAX", 0
UsageText	.byte "Usage: opforge [OPTIONS] FILE|DIRECTORY", 10
	.byte "  -i, --infile FILE     Input (directory selects main.s or main.asm)", 10
	.byte "      --cpu CPU         Optional initial target; otherwise root .cpu or default", 10
	.byte "      --runtime-package FILE  Explicit BS54 runtime package", 10
	.byte "      --incremental-dir DIR  Module cache directory (default build/ofm)", 10
	.byte "      --rebuild         Rebuild cached modules", 10
	.byte "      --reference-modules  Preserve shared module preparation", 10
	.byte "      --capture-dir DIR  Disk scratch directory (default: build/scratch)", 10
	.byte "  -b, --bin [FILE]      Flat binary output", 10
	.byte "      --hunk [FILE]     Source-configured Hunk output", 10
	.byte "      --hunk-object [FILE]  Linkable Hunk unit. Keep FILE as given", 10
	.byte "                           or use opforge main.s --hunk-object for main.o", 10
	.byte "  -x, --hex [FILE]      Intel HEX output", 10
	.byte "  -s, --srec [FILE]     Motorola S-record output", 10
	.byte "  -g, --go ADDRESS      Record start address (4-8 hex digits)", 10
	.byte "  -M, --module-path DIR Additional module search root (repeatable)", 10
	.byte "  -I, --include-path DIR Additional include search root (repeatable)", 10
	.byte "  -D, --define NAME[=VALUE] Preprocessor definition (repeatable)", 10
	.byte "  -P, --package-path DIR Package directory", 10
	.byte "  -d, --dialect NAME    Package dialect", 10
	.byte "      --syntax NAME     Override OPFORGE_SYNTAX (file .syntax wins)", 10
	.byte "      --no-env          Ignore environment defaults", 10
	.byte "      --syntax-alias A=B  Enable one source profile alias (repeatable)", 10
	.byte "      --syntax-optimizations NAME  Select a preset instead of aliases", 10
	.byte "  -q, --quiet          Suppress module progress and build summaries", 10
	.byte "      --Werror         Return failure if warnings occurred", 10
	.byte "  -h, --help           This help", 10
	.byte "  -l, --list [file]    Write a source listing", 10
	.byte "  -V, --version        Build identity", 10
	.byte "Root-file directory is the default module/include search root.", 10
	.byte "Source .output filenames are literal; no request means validation only.", 10, 0
VersionText	.byte "opForge native 1.0.0-beta.1 | BS54", 10, 0
ArgumentError	.byte "opforge: invalid or unsupported arguments (see --help)", 10, 0
EnvironmentError	.byte "opforge: invalid or unreadable OPFORGE_SYNTAX value", 10, 0
InputError	.byte "opforge: invalid input; expected .s or .asm file or directory with exactly one main.s or main.asm (bounded paths)", 10, 0
TargetError	.byte "opforge: cannot select initial target from root preamble", 10, 0
.ifdef OPFORGE_LINK_OPFORGE_LIBRARY
EngineError	.byte "opforge: cannot open a compatible opforge.library in LIBS:", 10, 0
.endif
	.align 4
	.endsection
	.section bss, kind=bss
	.align 4
DosBase	.res long, 1
CatalogPointer	.res long, 1
.ifndef OPFORGE_LINK_OPFORGE_LIBRARY
AssembleEntry	.res long, 1
.endif
Config	.res byte, api.REQUEST_BYTES
Result	.res byte, api.RESULT_BYTES
Progress	.res byte, progress.SESSION_BYTES
Arguments	.res byte, args.STATE_BYTES
Root	.res byte, args.PATH_BYTES
	.endsection
	.endmodule
