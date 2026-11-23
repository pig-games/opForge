; Incremental object transaction owner. Explicit Session, one writer per directory.
; @opforge-owner: opforge.assembler.modules.incremental
	.module opforge.assembler.modules.incremental
	.cpu 68020
	.use opforge.assembler.modules.configuration_program as cfg
	.use opforge.platform.memory as memory
	.use opforge.platform.digest as digest
	.use opforge.platform.files as files
	.use opforge.assembler.modules.registry as moduleRegistry
	.use opforge.assembler.modules.object_store as moduleObjectStore
	.use opforge.assembler.modules.image as moduleImage
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.assembler.language.templates as templateRecords
	.use opforge.assembler.modules.statement_image as statementImage
	.use opforge.assembler.language.statements as statementRecords
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.preparation_values as preparationValues
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.prepare.sections as sectionPrepare
	.use opforge.assembler.values.values as values
	.use opforge.packages.format as package
	.use opforge.assembler.source.paths as paths
	.pub
PATH_BYTES = paths.CAPACITY
Header	.struct
Magic	.long ?
Bytes	.long ?
Generation	.long ?
KeyBytes	.long ?
SourceCount	.long ?
DependencyCount	.long ?
ImageBytes	.long ?
ImageInfo	.res 16
GuardBytes	.long ?
ConfigurationBytes	.long ?
ContentDigest	.res 8
.endstruct
HEADER_BYTES = Header.ContentDigest+8
MAGIC = $4f494333; OIC3 cache/container integrity, not a VM version
Dependency	.struct
Module	.long ?  ; current build registry ordinal, validated by filename/key
Generation	.long ?
Name	.res moduleObjectStore.NAME_BYTES
.endstruct
DEPENDENCY_BYTES = Dependency.Name+moduleObjectStore.NAME_BYTES
Generation	.struct
Number	.long ?
Changed	.long ?  ; nonzero propagates rebuild even within one clock tick
.endstruct
GENERATION_BYTES = Generation.Changed+4
	.priv
CACHE_DOS_LOCK = -84
CACHE_DOS_UNLOCK = -90
CACHE_DOS_OLD_FILE = 1005
CACHE_TOOL_BUFFER_BYTES = 4096
BLOCK_BYTES = memory.Block.Used+4
CACHE_DOS_OPEN = -30
CACHE_DOS_CLOSE = -36
CACHE_DOS_READ = -42
CACHE_DOS_OUTPUT = -60
CACHE_DOS_WRITE = -48
CACHE_DOS_DELETE = -72
CACHE_DOS_NAME_FROM_LOCK = -402
CACHE_DOS_PROGRAM_NAME = -576
CACHE_DOS_PROGRAM_DIR = -600

	.pub
SOURCE_BYTES = cfg.SOURCE_BYTES

Settings	.struct
Dos	.long ?
Directory	.long ?
Root	.long ?  ; copied at begin; caller may reuse source path storage
Paths	.long ?  ; borrowed paths.State, outlives the cache session
Mode	.word ?
WarningsAsErrors	.word ?
OutputKind	.word ?
StartSet	.word ?
Start	.long ?
Rebuild	.word ?
Quiet	.word ?
Cpu	.long ?
Dialect	.long ?
RootPackage	.long ?
ModuleRoots	.long ?
ModuleCount	.long ?
IncludeRoots	.long ?
IncludeCount	.long ?
Defines	.long ?
DefineBytes	.long ?
	.endstruct
SETTINGS_BYTES = Settings.DefineBytes+4
Request	.struct
Name	.long ?
NameBytes	.long ?
Ordinal	.long ?
Owner	.long ?
Scope	.long ?
Origins	.res memory.Block.Used+4  ; borrowed descriptor; never released
Kind	.long ?
Registry	.long ?
Package	.long ?
Providers	.long ?
ProviderBytes	.long ?
ProviderNames	.long ?
ProviderNameBytes	.long ?
	.endstruct
REQUEST_BYTES = Request.ProviderNameBytes+4
Commit	.struct
Image	.res memory.Block.Used+4
Dependencies	.res memory.Block.Used+4  ; borrowed u32 stored-registry IDs
Configuration	.res memory.Block.Used+4  ; borrowed unbound program; zero means absent
	.endstruct
COMMIT_BYTES = Commit.Configuration+memory.Block.Used+4
Status	.struct
Enabled	.long ?
Hit	.long ?
Saved	.long ?
Generation	.long ?
	.endstruct
STATUS_BYTES = Status.Generation+4
	.priv
; Diagnostic bytes are shared by compile-time geometry and emitted template.
; Native expression values support byte lists; no assembly-address geometry is
; needed while the preparer constructs reusable Session fields.
REPORT_PREFIX = {$69, $6e, $63, $72, $65, $6d, $65, $6e, $74, $61, $6c, $3a, $20, $72, $65, $75, $73, $65, $64, $3d, $30, $78}; 'incremental: reused=0x'
REPORT_MIDDLE = {$20, $72, $65, $62, $75, $69, $6c, $74, $3d, $30, $78}; ' rebuilt=0x'
ZERO_DIGIT = $30; ASCII zero for counter text
COUNTER_DIGITS = 32/4; one hex digit per nibble of the u32 counters
ReportLayout	.struct
Prefix	.res .len(REPORT_PREFIX)
Hits	.res COUNTER_DIGITS
Middle	.res .len(REPORT_MIDDLE)
Misses	.res COUNTER_DIGITS
Newline	.byte ?
	.endstruct
REPORT_BYTES = ReportLayout.Newline+1
REPORT_STORAGE_BYTES = (REPORT_BYTES+3)&$fffffffc
	.pub
Session	.struct
Config	.res SETTINGS_BYTES
Current	.res REQUEST_BYTES
CommitData	.res COMMIT_BYTES
Package	.res 4
SourceOwner	.res 4
Image	.res memory.Block.Used+4
Enabled	.res 4
RootPath	.res PATH_BYTES
CanonicalRoot	.res PATH_BYTES
WorkingPath	.res PATH_BYTES
ToolName	.res PATH_BYTES
ToolPath	.res PATH_BYTES
ToolInfo	.res 8
PackageDigest	.res 8
DigestPackage	.res 4
Zero	.res 4
CurrentInfo	.res 16
ImagePath	.res PATH_BYTES*2
MetaPath	.res PATH_BYTES*2
FileName	.res moduleObjectStore.NAME_BYTES
Hit	.res 4
Saved	.res 4
NextGeneration	.res 4
Hits	.res 4
Misses	.res 4
Sources	.res memory.Block.Used+4
Generations	.res memory.Block.Used+4
Entry	.res memory.Block.Used+4
MetadataLoaded	.res 4
Key	.res memory.Block.Used+4
Invariant	.res memory.Block.Used+4
Shared	.res 4
ConfigurationFiles	.res memory.Block.Used+4
PlanFile	.res memory.Block.Used+4
PlanKey	.res 8
PlanPath	.res PATH_BYTES
PlanPending	.long ?
ConfigurationBorrow	.long ?
Report	.res REPORT_STORAGE_BYTES
	.endstruct
SESSION_BYTES = Session.Report+REPORT_STORAGE_BYTES
	.priv
CACHE_DOS_IOERR = -132
CACHE_OBJECT_NOT_FOUND = 205
DOS_PUT_STR = -948
; A6 is always Session inside this module, including across DOS calls.
cacheDos	.macro vector
	move.l a6, -(sp)
	movea.l Session.Config+Settings.Dos(a6), a6
	jsr .vector(a6)
	movea.l (sp)+, a6
.endmacro
	.section code, kind=code
	.priv
	.include "incremental_configuration.i"
	.include "incremental_read.i"
	.include "incremental_schedule.i"
	.include "incremental_origins.i"
	.include "incremental_key.i"
	.include "incremental_sources.i"
	.include "incremental_objects.i"
	.include "incremental_tool.i"
	.include "incremental_commit.i"
	.priv

copy	.block
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; copy
clear	.block
	movem.l d0/a1, -(sp)
	tst.l d0
	beq.w done
next
	clr.b (a1)+
	subq.l #1, d0
	bne.w next
done
	movem.l (sp)+, d0/a1
	rts
	.bend  ; clear
swapBlocks	.block
	movem.l d0-d2/a0-a1, -(sp)
	moveq #(memory.Block.Used+4)/4-1, d2
next
	move.l (a0), d0
	move.l (a1), d1
	move.l d1, (a0)+
	move.l d0, (a1)+
	dbra d2, next
	movem.l (sp)+, d0-d2/a0-a1
	rts
	.bend  ; swapBlocks
samePath	.block
	movem.l a0-a2, -(sp)
	movea.l a1, a2
	movea.l a0, a1
	movea.l Session.Config+Settings.Paths(a6), a0
	jsr paths.sameNormalized
	movem.l (sp)+, a0-a2
	rts
	.bend  ; samePath

; A1=Request; copy only explicit per-attempt semantic borrows.
setRequest	.block
	movem.l d0/a0-a1, -(sp)
	movea.l a1, a0
	lea Session.Current(a6), a1
	move.l #REQUEST_BYTES, d0
	bsr.w copy
	move.l Session.Current+Request.Package(a6), Session.Package(a6)
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; setRequest

	.pub
; A0=zero Session,A1=Settings; settings strings/search spans/paths State are
; borrowed until finish. Root path is copied before source acquisition mutates it.
; D0/CCR=status; others preserved. Optional cache failures disable reuse.
begin	.block
	movem.l d1/a0-a1/a6, -(sp)
	movea.l a0, a6
	movea.l a1, a0
	lea Session.Config(a6), a1
	move.l #SETTINGS_BYTES, d0
	bsr.w copy
	movea.l Session.Config+Settings.Root(a6), a0
	lea Session.RootPath(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	bsr.w _begin
	movem.l (sp)+, d1/a0-a1/a6
	tst.l d0
	rts
	.bend  ; begin

; A0=Session,A1=Request,A2=Candidate output. Candidate slices borrow Metadata
; until releaseAttempt; Image is owned by Session until takeImage. D0/CCR=status,
; D1=1 available candidate,0 miss. No semantic publication occurs here.
preflight	.block
	movem.l a0-a2/a6, -(sp)
	movea.l a0, a6
	bsr.w setRequest
	bsr.w _try
	movem.l (sp)+, a0-a2/a6
	tst.l d0
	rts
	.bend  ; preflight

; A0=Session,A1=package bytes. Prepare the shared immutable settings identity.
; Advisory allocation failure disables reuse; ordinary acquisition remains valid.
; D0/CCR=status; others preserved. Package remains borrowed until finish.
invariant	.block
	movem.l a0/a6, -(sp)
	movea.l a0, a6
	tst.l Session.Enabled(a6)
	beq.w good
	move.l a1, Session.Package(a6)
	bsr.w _invariantKey
	beq.w good
	clr.l Session.Enabled(a6)
good
	moveq #0, d0
	movem.l (sp)+, a0/a6
	tst.l d0
	rts
	.bend  ; invariant

; A0=Session,A1=configuration Lookup,A2=View. Optional early configuration
; input borrows Entry until releaseConfiguration. D0/CCR=0,D1=hit; others kept.
earlyConfiguration	.block
	movem.l a0/a6, -(sp)
	movea.l a0, a6
	bsr.w _earlyConfiguration
	movem.l (sp)+, a0/a6
	tst.l d0
	rts
	.bend  ; earlyConfiguration
; Release an early view; D0/CCR=status, other registers kept. A source stamp
; mismatch during registration is fatal; ordinary preflight ownership is untouched.
releaseConfiguration	.block
	movem.l a0/a6, -(sp)
	movea.l a0, a6
	bsr.w _releaseConfiguration
	movem.l (sp)+, a0/a6
	tst.l d0
	rts
	.bend  ; releaseConfiguration

; A0=Session,A1=current acquisition origin Block. Refresh only the borrowed
; descriptor after body materialization may have grown the table. Key/configuration
; ownership is unchanged. All registers/CCR preserved.
refreshOrigins	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	lea Session.Current+Request.Origins(a0), a0
	move.l memory.Block.Pointer(a1), memory.Block.Pointer(a0)
	move.l memory.Block.Capacity(a1), memory.Block.Capacity(a0)
	move.l memory.Block.Used(a1), memory.Block.Used(a0)
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; refreshOrigins

; A0=Session,A1=acquired normalized path,D1=physical source owner.
; Advisory recording: unavailable stamp disables optional reuse. Registers kept.
recordSource	.block
	movem.l d0/a0/a6, -(sp)
	movea.l a0, a6
	move.l d1, Session.SourceOwner(a6)
	movea.l a1, a0
	bsr.w _recordSource
	movem.l (sp)+, d0/a0/a6
	rts
	.bend  ; recordSource

; A0=Session,A1=Commit of borrowed image/publication/stored dependency ID spans.
; D0/CCR=0; others preserved. Cache IO failures leave Saved false. Validity
; marker removal precedes image replacement; metadata is committed last.
save	.block
	movem.l a0-a1/a6, -(sp)
	movea.l a0, a6
	movea.l a1, a0
	lea Session.CommitData(a6), a1
	move.l #COMMIT_BYTES, d0
	bsr.w copy
	bsr.w _save
	movem.l (sp)+, a0-a1/a6
	tst.l d0
	rts
	.bend  ; save

; A0=Session after this publication attempt's final cache consumer. Drop
; copied semantic/request and commit borrows before their owners retire.
; Owned cache image/report/metadata state remains. All registers/CCR preserved.
retireRequest	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	lea Session.Current(a0), a1
	move.l #REQUEST_BYTES+COMMIT_BYTES, d0
	bsr.w clear
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; retireRequest

; A0=Session,A1=empty Block. Transfer the validated image's sole ownership.
; D0/CCR=status; others preserved. Publication slices retain Metadata ownership.
takeImage	.block
	movem.l a0/a6, -(sp)
	movea.l a0, a6
	tst.l memory.Block.Pointer(a1)
	bne.w bad
	tst.l memory.Block.Capacity(a1)
	bne.w bad
	tst.l memory.Block.Used(a1)
	bne.w bad
	lea Session.Image(a6), a0
	bsr.w swapBlocks
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a0/a6
	tst.l d0
	rts
	.bend  ; takeImage

; A0=Session; caller has accepted hydrated semantic publication.
; D0/CCR=0; others preserved. Count accepted module reuse exactly once.
accept	.block
	move.l a1, -(sp)
	movea.l Session.Entry+memory.Block.Pointer(a0), a1
	move.l Header.Generation(a1), Session.NextGeneration(a0)
	movea.l (sp)+, a1
	move.l #1, Session.Hit(a0)
	clr.l Session.Saved(a0)
	addq.l #1, Session.Hits(a0)
	moveq #0, d0
	rts
	.bend  ; accept

; A0=Session,A2=Status. Copy cache transaction status; registers kept, CCR unspecified.
inspect	.block
	move.l a6, -(sp)
	movea.l a0, a6
	move.l Session.Enabled(a6), Status.Enabled(a2)
	move.l Session.Hit(a6), Status.Hit(a2)
	move.l Session.Saved(a6), Status.Saved(a2)
	move.l Session.NextGeneration(a6), Status.Generation(a2)
	movea.l (sp)+, a6
	rts
	.bend  ; inspect

; A0=Session; D1=admitted module ordinal. D0/CCR=status; others kept.
published	.block
	movem.l a0-a1/a6, -(sp)
	movea.l a0, a6
	cmp.l Session.Current+Request.Ordinal(a6), d1
	bne.w bad
	bsr.w _published
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a0-a1/a6
	tst.l d0
	rts
	.bend  ; published

; A0=Session; retire current candidate/borrowed request. D0/CCR=status; others kept.
releaseAttempt	.block
	movem.l a0-a1/a6, -(sp)
	movea.l a0, a6
	bsr.w _releaseAttempt
	lea Session.Current(a6), a1
	move.l #REQUEST_BYTES+COMMIT_BYTES, d0
	bsr.w clear
	moveq #0, d0
	movem.l (sp)+, a0-a1/a6
	tst.l d0
	rts
	.bend  ; releaseAttempt

; A0=Session; finish report and release owned buffers. D0/CCR=status; others kept.
finish	.block
	movem.l a0-a1/a6, -(sp)
	movea.l a0, a6
	bsr.w discardSchedule
	clr.b Session.PlanPath(a6)
	bsr.w _releaseConfiguration
	bsr.w _releaseConfigurationFiles
	bsr.w _finish
	lea Session.Current(a6), a1
	move.l #REQUEST_BYTES+COMMIT_BYTES, d0
	bsr.w clear
	lea Session.Config(a6), a1
	move.l #SETTINGS_BYTES, d0
	bsr.w clear
	clr.l Session.Package(a6)
	clr.l Session.DigestPackage(a6)
	moveq #0, d0
	movem.l (sp)+, a0-a1/a6
	tst.l d0
	rts
	.bend  ; finish

; A0=Session; A1=registry,A2=capture parent. D0/CCR=status; others kept.
configureObjects	.block
	movem.l a0-a1/a6, -(sp)
	movea.l a0, a6
	movea.l a1, a0
	movea.l Session.Config+Settings.Dos(a6), a1
	bsr.w _configureModuleObjects
	movem.l (sp)+, a0-a1/a6
	tst.l d0
	rts
	.bend  ; configureObjects

; A0=Session; A1=registry,D1=admitted module ordinal. D0/CCR=status; others kept.
storeObject	.block
	movem.l a0-a1/a6, -(sp)
	movea.l a0, a6
	movea.l a1, a0
	bsr.w _storeModuleObject
	movem.l (sp)+, a0-a1/a6
	tst.l d0
	rts
	.bend  ; storeObject

	.endsection
	.section data, kind=data
	.priv
ScheduleFile	.byte "schedule.ofs", 0
Empty	.byte 0
Unavailable	.byte "incremental: cache unavailable; assembling fresh", 10, 0
Report
	.for reportByte in REPORT_PREFIX
	.byte reportByte
	.endfor
	.for COUNTER_DIGITS
	.byte ZERO_DIGIT
	.endfor
	.for reportByte in REPORT_MIDDLE
	.byte reportByte
	.endfor
	.for COUNTER_DIGITS
	.byte ZERO_DIGIT
	.endfor
	.byte 10
ObjectDirectoryName	.byte "objects", 0
	.endsection
	.endmodule
