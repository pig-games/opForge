; Source program planning, configuration, scheduling and synchronous publication.
; The root and configuration frontends remain stationary, distinct owners.
; @opforge-owner: opforge.assembler.source.program
	.module opforge.assembler.source.program
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.modules.graph as graph
	.use opforge.assembler.modules.configuration as configuration
	.use opforge.assembler.modules.configuration_program as cfg
	.use opforge.assembler.modules.incremental as incremental
	.use opforge.assembler.source.acquisition as acquisition
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.source.declarations as declarations
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.binding_records as records
	.use amigaos.dos.interface as dos
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.source.paths as paths
	.include "../../debug/capture_telemetry.i"
	.include "../../debug/capture_lifetime.i"
	.pub
PATH_BYTES = acquisition.PATH_BYTES
DISCOVERY = 0
MANIFEST = 1
SINGLE = 2
OK = 0
INVALID = 1
STORAGE = 2
PUBLICATION_FAILED = 3
STREAM_SEALED = 0
STREAM_ONE = 1
STREAM_PREFIX = 2
PlanInput	.struct
Dos	.long ?
Entry	.long ?
Roots	.long ?
Count	.long ?
	.endstruct
PLAN_BYTES = PlanInput.Count+4
Request	.struct
Package	.long ?  ; borrowed validated immutable full BS54 capsule for this owner
Acquisition	.long ?
Dos	.long ?
LexicalDirectory	.long ?
Mode	.long ?
Stream	.long ?
Retire	.long ?
RootFront	.long ?
Publish	.long ?
Cache	.long ?  ; borrowed existing object transaction; zero disables early admission
Uses	.long ?  ; acquired import recipes, owned across preparation attempts
ParameterScope	.long ?  ; optional sparse scope of evaluated acquired parameters
	.endstruct
REQUEST_BYTES = Request.ParameterScope+4
Work	.struct
Start	.long ?
End	.long ?
File	.long ?
Name	.long ?
NameBytes	.long ?
DepStart	.long ?
DepEnd	.long ?
Line	.long ?
Binding	.long ?  ; configuration binding index+1, zero for a flat file
.endstruct
WORK_BYTES = Work.Binding+4
Dependency	.struct
Name	.long ?
Bytes	.long ?
.endstruct
DEPENDENCY_BYTES = Dependency.Bytes+4
View	.struct
Row	.long ?
Names	.long ?
NameBytes	.long ?
Rows	.long ?
SeedScope	.long ?
.endstruct
VIEW_BYTES = View.SeedScope+4
State	.struct
Settings	.res REQUEST_BYTES
Directory	.res PATH_BYTES
Traversal	.res memory.Block.Used+4
Paths	.res memory.Block.Used+4
PathCount	.long ?
PathMode	.long ?
Index	.res memory.Block.Used+4
Front	.res frontend.FRAME_BYTES
Scratch	.res memory.Block.Used+4
Graph	.res memory.Block.Used+4
Configuration	.res configuration.FRAME_BYTES
Output	.res acquisition.RECORD_BYTES
Spans	.res memory.Block.Used+4
Schedule	.res memory.Block.Used+4
ScheduleCount	.long ?
ScheduleIndex	.long ?
Restored	.long ?  ; sealed plan passed input and publication-row preflight
PlanOrigin	.res memory.Block.Used+4
PlanEnabled	.long ?
Work	.res WORK_BYTES
View	.res VIEW_BYTES
Names	.res memory.Block.Used+4
Rows	.res memory.Block.Used+4
File	.res acquisition.FILE_SPEC_BYTES
SelectedFile	.long ?
SelectedDerived	.long ?
EarlyLookup	.res cfg.LOOKUP_BYTES
EarlyView	.res cfg.VIEW_BYTES
NextFile	.long ?
Name	.res records.NAME_BYTES
NameBytes	.long ?
Stem	.res (PATH_BYTES+1+3)&$fffffffc  ; keep following scalar fields aligned
Entry	.res records.ENTRY_BYTES
SeededParameters	.long ?
SeededMaps	.long ?
RootBinding	.long ?  ; stable entry binding selected before dependency ordering
Begun	.long ?
ConfigLive	.long ?
Retired	.long ?
Failed	.long ?
Deferred	.long ?  ; unresolved targets existed in this disposable traversal
Diagnostic	.res acquisition.RESULT_BYTES
	.endstruct
STATE_BYTES = State.Diagnostic+acquisition.RESULT_BYTES
	.priv
DEPTH_LIMIT = 8
Traversal	.struct
Dos	.long ?
Context	.long ?
Candidate	.res PATH_BYTES
Frames	.res (PATH_BYTES+dos.FIB_BYTES)*DEPTH_LIMIT
.endstruct
WALK_BYTES = Traversal.Frames+(PATH_BYTES+dos.FIB_BYTES)*DEPTH_LIMIT
Directory	.struct
Path	.res PATH_BYTES
Fib	.res dos.FIB_BYTES
.endstruct
DIRECTORY_BYTES = Directory.Fib+dos.FIB_BYTES
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.include "program_acquired_uses.i"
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
clearBytes	.block
	tst.l d0
	beq.w done
next
	clr.b (a0)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; clearBytes
; A0=State -> A1=fixed configuration.Frame for acquisition construction.
; Other registers/CCR preserved.
	.pub
configurationContext	.block
	lea State.Configuration(a0), a1
	rts
	.bend  ; configurationContext
; A0=State,A1=owned path Block,D1=count,D2=mode. Move allocation on success.
; Discovery canonicalizes rows after entry; explicit modes retain order.
; D0/CCR=status; other registers preserved.
	.pub
adoptPaths	.block
	movem.l d1-d4/a0-a2/a6, -(sp)
	movea.l a0, a6
	tst.l State.Paths+memory.Block.Pointer(a6)
	bne.w bad
	tst.l d1
	beq.w bad
	cmpi.l #acquisition.ORIGIN_LIMIT, d1
	bhi.w bad
	tst.l d2
	bne.w modeBounded
	cmpi.l #graph.LIMIT, d1
	bhi.w bad
modeBounded
	cmpi.l #SINGLE+1, d2
	bhs.w bad
	move.l d1, d3
	mulu.l #PATH_BYTES, d3
	cmp.l memory.Block.Used(a1), d3
	bhi.w bad
	move.l d1, State.PathCount(a6)
	move.l d2, State.PathMode(a6)
	movea.l a1, a0
	lea State.Paths(a6), a1
	moveq #memory.Block.Used+4, d0
	bsr.w copy
	movea.l a0, a1
	suba.w #memory.Block.Used+4, a1
	clr.l memory.Block.Pointer(a1)
	clr.l memory.Block.Capacity(a1)
	clr.l memory.Block.Used(a1)
	tst.l d2
	bne.w good
	movea.l State.Paths+memory.Block.Pointer(a6), a0
	move.l d1, d0
	bsr.w sortPaths
good
	moveq #0, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d4/a0-a2/a6
	tst.l d0
	rts
	.bend  ; adoptPaths
	.priv
collect	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	movea.l a0, a3
	moveq #0, d2
length
	cmpi.l #PATH_BYTES, d2
	bhs.w bad
	tst.b 0(a3, d2.l)
	beq.w find
	addq.l #1, d2
	bra.w length
find
	tst.l d2
	beq.w bad
	moveq #0, d3
next
	cmp.l State.PathCount(a6), d3
	bhs.w append
	move.l d3, d0
	lsl.l #8, d0
	movea.l State.Paths+memory.Block.Pointer(a6), a1
	adda.l d0, a1
	movea.l a3, a0
compare
	move.b (a0)+, d1
	cmp.b (a1)+, d1
	bne.w advance
	tst.b d1
	bne.w compare
	bra.w good
advance
	addq.l #1, d3
	bra.w next
append
	cmpi.l #graph.LIMIT, d3
	bhs.w bad
	move.l d3, d0
	addq.l #1, d0
	lsl.l #8, d0
	move.l #graph.LIMIT*PATH_BYTES, d1
	lea State.Paths(a6), a0
	jsr memory.reserveBounded
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.l d3, d0
	lsl.l #8, d0
	adda.l d0, a1
	movea.l a3, a0
	addq.l #1, d2
copyPath
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w copyPath
	addq.l #1, State.PathCount(a6)
	addi.l #PATH_BYTES, State.Paths+memory.Block.Used(a6)
good
	moveq #0, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; collect
; A0=State -> A1=borrowed path Block,D1=count. Other registers/CCR preserved.
	.pub
candidates	.block
	lea State.Paths(a0), a1
	move.l State.PathCount(a0), d1
	rts
	.bend  ; candidates
	.priv
sortPaths	.block
	movea.l State.Paths+memory.Block.Pointer(a6), a0
	move.l State.PathCount(a6), d0
	bsr.w sortRows
	rts
	.bend  ; sortPaths
	.priv
sortRows	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #PATH_BYTES, sp
	movea.l a0, a6
	move.l d0, d7
	moveq #2, d6
next
	cmp.l d7, d6
	bhs.w good
	move.l d6, d0
	mulu.l #PATH_BYTES, d0
	lea 0(a6, d0.l), a4
	movea.l a4, a0
	movea.l sp, a1
	move.w #PATH_BYTES/4-1, d0
saveRow
	move.l (a0)+, (a1)+
	dbra d0, saveRow
	move.l d6, d5
find
	cmpi.l #1, d5
	bls.w insert
	lea -PATH_BYTES(a4), a2
	movea.l sp, a1
	movea.l a2, a0
compare
	moveq #0, d0
	moveq #0, d1
	move.b (a1)+, d0
	move.b (a0)+, d1
	cmp.l d1, d0
	blo.w shift
	bhi.w insert
	tst.b d0
	bne.w compare
	bra.w insert
shift
	movea.l a2, a0
	movea.l a4, a1
	move.w #PATH_BYTES/4-1, d0
shiftRow
	move.l (a0)+, (a1)+
	dbra d0, shiftRow
	movea.l a2, a4
	subq.l #1, d5
	bra.w find
insert
	movea.l sp, a0
	movea.l a4, a1
	move.w #PATH_BYTES/4-1, d0
insertRow
	move.l (a0)+, (a1)+
	dbra d0, insertRow
	addq.l #1, d6
	bra.w next
good
	adda.w #PATH_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	moveq #0, d0
	rts
	.bend  ; sortRows
	.priv
stem	.block
	movem.l d1-d2/a0/a2-a3, -(sp)
	movea.l State.File+acquisition.FileSpec.Path(a6), a0
	movea.l a0, a2
	suba.l a3, a3
	moveq #0, d1
scanStem
	cmpi.w #PATH_BYTES, d1
	bhs.w stemBad
	moveq #0, d2
	move.b (a0)+, d2
	beq.w stemEnd
	cmpi.b #'/', d2
	beq.w separator
	cmpi.b #':', d2
	beq.w separator
	cmpi.b #'.', d2
	bne.w stemNext
	movea.l a0, a3
	subq.l #1, a3
	bra.w stemNext
separator
	movea.l a0, a2
	suba.l a3, a3
stemNext
	addq.w #1, d1
	bra.w scanStem
stemEnd
	move.l a3, d0
	beq.w stemBad
	move.l a2, d2
	sub.l d2, d0
	ble.w stemBad
	movea.l a2, a1
	cmpi.b #'0', (a1)
	blo.w stemDone
	cmpi.b #'9', (a1)
	bhi.w stemDone
	lea State.Stem(a6), a0
	movea.l a0, a1
	move.b #'_', (a0)+
	move.l d0, d1
copyStem
	move.b (a2)+, (a0)+
	subq.l #1, d1
	bne.w copyStem
	clr.b (a0)
	addq.l #1, d0
	bra.w stemDone
stemBad
	moveq #0, d0
stemDone
	movem.l (sp)+, d1-d2/a0/a2-a3
	tst.l d0
	rts
	.bend  ; stem
; A0=State,A1=NUL entry. Copy the entry anchor before scanning roots.
; D0/CCR=status; other registers preserved.
	.pub
addEntry	.block
	movem.l a0-a2, -(sp)
	tst.l State.Begun(a0)
	bne.w bad
	movea.l a0, a2
	movea.l a1, a0
	movea.l a2, a1
	bsr.w collect
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, a0-a2
	rts
	.bend  ; addEntry
; A0=State,A1=NUL root,A2=DOS. Own bounded traversal scratch and copy paths.
; D0/CCR=status; other registers preserved. Every acquired lock is released.
	.pub
scanRoot	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	movea.l a2, a4
	tst.l State.Begun(a6)
	bne.w bad
	lea State.Traversal(a6), a0
	move.l #WALK_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	movea.l memory.Block.Pointer(a0), a0
	movea.l a5, a1
	movea.l a6, a3
	bsr.w walk
	move.l d0, d7
	lea State.Traversal(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	move.l d7, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; scanRoot
; A0=State -> D0/CCR=status,D1=count. Canonicalize only discovery rows.
; Other registers preserved; entry remains first.
	.pub
sealPaths	.block
	movem.l a0-a6/d2-d7, -(sp)
	movea.l a0, a6
	tst.l State.Begun(a6)
	bne.w bad
	tst.l State.PathCount(a6)
	beq.w bad
	cmpi.l #DISCOVERY, State.PathMode(a6)
	bne.w counted
	bsr.w sortPaths
counted
	move.l State.PathCount(a6), d1
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, a0-a6/d2-d7
	tst.l d0
	rts
	.bend  ; sealPaths
	.priv
walk	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	move.l a3, Traversal.Context(a5)
	move.l a4, Traversal.Dos(a5)
	lea Traversal.Frames(a5), a2
	movea.l a1, a0
	bsr.w walkCopy
	bne.w bad
	moveq #0, d7
	bsr.w walkDirectory
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; walk
	.priv
walkDirectory	.block
	movem.l d1-d7/a0-a6, -(sp)
	cmpi.w #DEPTH_LIMIT, d7
	bhs.w fail
	move.l d7, d0
	mulu.w #DIRECTORY_BYTES, d0
	lea Traversal.Frames(a5), a4
	adda.l d0, a4
	movea.l Traversal.Dos(a5), a6
	lea Directory.Path(a4), a0
	move.l a0, d1
	moveq #dos.READ_LOCK, d2
	.dos.lock
	tst.l d0
	beq.w fail
	move.l d0, d6
	move.l d6, d1
	lea Directory.Fib(a4), a0
	.dos.examine infoBlock=a0
	tst.l d0
	beq.w unlockBad
next
	move.l d6, d1
	lea Directory.Fib(a4), a0
	.dos.exNext infoBlock=a0
	tst.l d0
	beq.w endEntries
	lea Directory.Fib+dos.Fib.Name(a4), a1
	cmpi.b #'.', (a1)
	bne.w candidate
	tst.b 1(a1)
	beq.w next
	cmpi.b #'.', 1(a1)
	bne.w candidate
	tst.b 2(a1)
	beq.w next
candidate
	lea Directory.Path(a4), a0
	lea Traversal.Candidate(a5), a2
	bsr.w walkCopy
	bne.w unlockBad
	lea Directory.Fib+dos.Fib.Name(a4), a0
	bsr.w walkAppend
	bne.w unlockBad
	tst.l Directory.Fib+dos.Fib.EntryType(a4)
	bgt.w descend
	lea Directory.Fib+dos.Fib.Name(a4), a0
	bsr.w walkSuffix
	tst.l d0
	beq.w next
	lea Traversal.Candidate(a5), a0
	movea.l Traversal.Context(a5), a1
	bsr.w collect
	tst.l d0
	bne.w unlockBad
	bra.w next
descend
	move.l d7, d0
	addq.w #1, d0
	cmpi.w #DEPTH_LIMIT, d0
	bhs.w unlockBad
	mulu.w #DIRECTORY_BYTES, d0
	lea Traversal.Frames(a5), a2
	adda.l d0, a2
	lea Traversal.Candidate(a5), a0
	bsr.w walkCopy
	bne.w unlockBad
	addq.w #1, d7
	bsr.w walkDirectory
	subq.w #1, d7
	tst.l d0
	bne.w unlockBad
	bra.w next
endEntries
	.dos.ioErr
	cmpi.l #dos.NO_MORE_ENTRIES, d0
	bne.w unlockBad
	.dos.unLock lock=d6
	moveq #0, d0
	bra.w done
unlockBad
	.dos.unLock lock=d6
fail
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; walkDirectory
	.priv
walkCopy	.block
	move.w #PATH_BYTES-1, d0
copy
	move.b (a0)+, (a2)+
	beq.w good
	dbra d0, copy
	moveq #1, d0
	rts
good
	moveq #0, d0
	rts
	.bend  ; walkCopy
	.priv
walkAppend	.block
	lea Traversal.Candidate(a5), a2
	moveq #0, d1
findEnd
	cmpi.w #PATH_BYTES-1, d1
	bhs.w bad
	tst.b (a2)+
	beq.w join
	addq.w #1, d1
	bra.w findEnd
join
	subq.w #1, a2  ; overwrite the existing terminator
	tst.w d1
	beq.w copy
	move.b -1(a2), d2
	cmpi.b #':', d2
	beq.w copy
	cmpi.b #'/', d2
	beq.w copy
	move.b #'/', (a2)+
	addq.w #1, d1
copy
	move.b (a0)+, d2
	cmpi.w #PATH_BYTES, d1
	bhs.w bad
	move.b d2, (a2)+
	beq.w good
	addq.w #1, d1
	bra.w copy
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; walkAppend
	.priv
walkSuffix	.block
	movea.l a0, a1
	moveq #0, d0
length
	tst.b (a1)+
	beq.w end
	addq.w #1, d0
	cmpi.w #255, d0
	bhi.w no
	bra.w length
end
	cmpi.w #2, d0
	bls.w no
	; A1 is just beyond the terminator.
	cmpi.b #'.', -3(a1)
	bne.w longName
	move.b -2(a1), d1
	bsr.w foldAscii
	cmpi.b #'s', d1
	beq.w yes
	cmpi.b #'i', d1
	beq.w yes
	bra.w no
longName
	cmpi.w #4, d0
	blo.w no
	subq.l #5, a1
	cmpi.b #'.', (a1)+
	bne.w no
	moveq #0, d1
	move.b (a1)+, d1
	bsr.w foldAscii
	cmpi.b #'a', d1
	beq.w asm
	cmpi.b #'i', d1
	bne.w no
	move.b (a1)+, d1
	bsr.w foldAscii
	cmpi.b #'n', d1
	bne.w no
	move.b (a1), d1
	bsr.w foldAscii
	cmpi.b #'c', d1
	beq.w yes
	bra.w no
asm
	move.b (a1)+, d1
	bsr.w foldAscii
	cmpi.b #'s', d1
	bne.w no
	move.b (a1), d1
	bsr.w foldAscii
	cmpi.b #'m', d1
	bne.w no
yes
	moveq #1, d0
	rts
no
	moveq #0, d0
	rts
	.bend  ; walkSuffix
	.priv
foldAscii	.block
	cmpi.b #'A', d1
	blo.w done
	cmpi.b #'Z', d1
	bhi.w done
	addi.b #32, d1
done
	rts
	.bend  ; foldAscii
	.priv
begin	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	tst.l State.Begun(a6)
	bne.w bad
	lea State.Diagnostic(a6), a0
	move.l #acquisition.RESULT_BYTES, d0
	bsr.w clearBytes
	movea.l a1, a0
	lea State.Settings(a6), a1
	move.l #REQUEST_BYTES, d0
	bsr.w copy
	move.l #1, State.Begun(a6)
	move.l State.Settings+Request.Mode(a6), d0
	cmp.l State.PathMode(a6), d0
	bne.w bad
	tst.l State.PathCount(a6)
	beq.w bad
	tst.l State.Settings+Request.Acquisition(a6)
	beq.w bad
	movea.l State.Settings+Request.Package(a6), a0
	jsr frontend.scratchSize
	bne.w bad
	move.l d1, d0
	lea State.Scratch(a6), a0
	jsr memory.reserveExact
	bne.w bad
	lea State.Front(a6), a0
	move.l State.Settings+Request.Package(a6), frontend.Frame.Package(a0)
	move.l State.Scratch+memory.Block.Pointer(a6), frontend.Frame.Scratch(a0)
	lea State.Output(a6), a1
	move.l a1, frontend.Frame.Output(a0)
	move.l #acquisition.RECORD_BYTES, frontend.Frame.Capacity(a0)
	move.l #1, State.ConfigLive(a6)
	jsr frontend.begin
	bne.w bad
	move.l State.Settings+Request.LexicalDirectory(a6), d0
	beq.w graphStorage
	movea.l State.Scratch+memory.Block.Pointer(a6), a0
	adda.l #frontend.SCOPE_STATE+layout.LEXICAL_STATE, a0
	movea.l State.Settings+Request.Dos(a6), a1
	movea.l d0, a2
	jsr lexical.configureConfiguration
	bne.w bad
graphStorage
	lea State.Graph(a6), a0
	move.l #graph.SCRATCH_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	movea.l memory.Block.Pointer(a0), a0
	jsr graph.begin
	bne.w bad
	lea State.Spans(a6), a0
	move.l #graph.MAX_SPANS*graph.SPAN_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	bsr.w setupConfiguration
	cmpi.l #DISCOVERY, State.Settings+Request.Mode(a6)
	bne.w startFiles
	lea State.Index(a6), a0
	move.l #declarations.SCRATCH_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	movea.l memory.Block.Pointer(a0), a0
	jsr declarations.begin
	bne.w bad
	bsr.w readSchedule
	bsr.w scanCandidates
	bne.w bad
startFiles
	move.l #1, State.NextFile(a6)
	moveq #0, d0
	bra.w done
bad
	move.l #1, State.Failed(a6)
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; begin
	.priv
setupConfiguration	.block
	movem.l a0-a1, -(sp)
	lea State.Configuration(a6), a0
	lea State.Front(a6), a1
	jsr configuration.beginRoles
	move.l State.Scratch+memory.Block.Pointer(a6), d0
	addi.l #frontend.SCOPE_STATE, d0
	move.l d0, configuration.Frame.Scope(a0)
	move.l State.Graph+memory.Block.Pointer(a6), configuration.Frame.Graph(a0)
	move.l #frontend.bindCaptureWithSyntax, configuration.Frame.BindCapture(a0)
	move.l frontend.Frame.Output(a1), configuration.Frame.Output(a0)
	move.l frontend.Frame.Capacity(a1), configuration.Frame.Capacity(a0)
	movem.l (sp)+, a0-a1
	rts
	.bend  ; setupConfiguration
	.priv
scanCandidates	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l State.PathCount(a6), d6
	tst.l State.Restored(a6)
	beq.w all
	moveq #1, d6  ; the entry is still physically acquired and indexed
all
	moveq #1, d7
next
	cmp.l d6, d7
	bhi.w good
	move.l d7, State.SelectedFile(a6)
	bsr.w pathForFile
	bne.w bad
	cmpi.l #declarations.LIMIT, d7
	bhi.w bad
	movea.l State.Settings+Request.Acquisition(a6), a0
	lea State.File(a6), a1
	movea.l State.Index+memory.Block.Pointer(a6), a2
	jsr acquisition.scanDeclarations
	bne.w bad
	; An explicit module suppresses the basename. Avoid spending a
	; second index row and arena space on an unreachable fallback.
	movea.l State.Index+memory.Block.Pointer(a6), a0
	move.l d7, d0
	jsr declarations.explicitFile
	tst.l d0
	bne.w advance
	bsr.w stem
	beq.w bad
	move.l d7, d1
	jsr declarations.fileDerived
	bne.w bad
advance
	addq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	bsr.w captureFailureLocation
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; scanCandidates
	.priv
pathForFile	.block
	movem.l d1/a0-a1, -(sp)
	move.l State.SelectedFile(a6), d1
	beq.w bad
	cmp.l State.PathCount(a6), d1
	bhi.w acquiredPath
	subq.l #1, d1
	lsl.l #8, d1
	movea.l State.Paths+memory.Block.Pointer(a6), a0
	adda.l d1, a0
	bra.w found
acquiredPath
	bsr.w acquiredModulePath
	bne.w done
found
	bsr.w setFileSpec
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; pathForFile

; A0=path,A6=program. Borrow path for the selected physical read.
setFileSpec	.block
	move.l a1, -(sp)
	lea State.File(a6), a1
	move.l a0, acquisition.FileSpec.Path(a1)
	move.l State.SelectedFile(a6), acquisition.FileSpec.Owner(a1)
	move.l State.SelectedFile(a6), acquisition.FileSpec.Origin(a1)
	clr.l acquisition.FileSpec.Derived(a1)
	clr.w acquisition.FileSpec.RootFile(a1)
	cmpi.l #1, State.SelectedFile(a6)
	bne.w policy
	move.w #1, acquisition.FileSpec.RootFile(a1)
policy
	move.w #acquisition.CONFIGURE_RECORDS, acquisition.FileSpec.Policy(a1)
	clr.l acquisition.FileSpec.SelectedName(a1)
	clr.l acquisition.FileSpec.SelectedBytes(a1)
	moveq #0, d0
	movea.l (sp)+, a1
	tst.l d0
	rts
	.bend  ; setFileSpec
	.priv
captureFailureLocation	.block
	movem.l d0/a0-a1, -(sp)
	movea.l State.Settings+Request.Acquisition(a6), a0
	jsr acquisition.resultView
	movea.l a1, a0
	lea State.Diagnostic(a6), a1
	move.l #acquisition.RESULT_BYTES, d0
	bsr.w copy
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; captureFailureLocation
	.priv
captureOwner	.block
	movea.l State.Settings+Request.Acquisition(a6), a0
	jsr acquisition.captureOwner
	movea.l a1, a0
	rts
	.bend  ; captureOwner
	.priv
bindingName	.block
	movem.l d1-d3/a0-a2/a5, -(sp)
	move.l d1, d3
	subq.l #1, d3
	bcs.w bad
	movea.l State.Configuration+configuration.Frame.Scope(a6), a5
	cmp.w layout.State.Count(a5), d3
	bhs.w bad
	move.l d3, d0
	lea layout.LEXICAL_STATE(a5), a0
	lea State.Entry(a6), a1
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d1
	move.w State.Entry+records.Entry.Length(a6), d1
	beq.w bad
	cmpi.l #records.NAME_BYTES, d1
	bhi.w bad
	move.l d1, State.NameBytes(a6)
	move.l State.Entry+records.Entry.Name(a6), d0
	lea layout.LEXICAL_STATE(a5), a0
	lea State.Name(a6), a1
	jsr lexical.copyName
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d3/a0-a2/a5
	tst.l d0
	rts
	.bend  ; bindingName
	.priv
; A6=State after indexing the physical entry. Select the first active
; declaration, preferring the canonical implicit stem when it is declared.
; A flat entry has no graph node and retains binding zero.
selectEntryBinding	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l State.Graph+memory.Block.Pointer(a6), a5
	moveq #0, d7
	move.w graph.GraphState.Count(a5), d7
	beq.w good
	adda.l #graph.NODES, a5
	moveq #0, d1
	move.w graph.Node.Binding(a5), d1
	move.l d1, State.RootBinding(a6)
	bsr.w stem
	beq.w good
	move.l d0, d6
	movea.l a1, a4
next
	moveq #0, d1
	move.w graph.Node.Binding(a5), d1
	bsr.w bindingName
	bne.w done
	cmp.l State.NameBytes(a6), d6
	bne.w advance
	lea State.Name(a6), a0
	movea.l a4, a1
	move.l d6, d0
	bsr.w equalEntryName
	bne.w advance
	move.l d1, State.RootBinding(a6)
	bra.w good
advance
	adda.l #graph.NODE_BYTES, a5
	subq.l #1, d7
	bne.w next
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; selectEntryBinding

; A0/A1=equal-length nonempty spans,D0=length. D0/CCR=zero for equal;
; advances A0/A1, preserves other registers.
equalEntryName	.block
	movem.l d1-d2, -(sp)
next
	move.b (a0)+, d1
	bsr.w foldAscii
	move.b d1, d2
	move.b (a1)+, d1
	bsr.w foldAscii
	cmp.b d1, d2
	bne.w different
	subq.l #1, d0
	bne.w next
	bra.w done
different
	moveq #1, d0
done
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; equalEntryName

	.priv
selectFile	.block
	bsr.w bindingName
	bne.w done
	movea.l State.Index+memory.Block.Pointer(a6), a0
	lea State.Name(a6), a1
	move.l State.NameBytes(a6), d0
	jsr declarations.find
	bne.w done
	move.l d1, State.SelectedFile(a6)
	move.l d2, State.SelectedDerived(a6)
	bsr.w pathForFile
	bne.w done
	tst.l State.SelectedDerived(a6)
	bne.w selected
	lea State.Name(a6), a1
	move.l a1, State.File+acquisition.FileSpec.SelectedName(a6)
	move.l State.NameBytes(a6), State.File+acquisition.FileSpec.SelectedBytes(a6)
selected
	moveq #OK, d0
done
	tst.l d0
	rts
	.bend  ; selectFile
	.priv
openConfiguration	.block
	lea State.Front(a6), a0
	jsr frontend.activate
	bne.w done
	bsr.w captureOwner
	move.l captures.State.Bytes(a0), d0
	movea.l State.Graph+memory.Block.Pointer(a6), a1
	move.l d0, graph.GraphState.Cursor(a1)
	move.l State.SelectedFile(a6), graph.GraphState.SourceIndex(a1)
	lea State.Configuration(a6), a0
	clr.w configuration.Frame.Priority(a0)
	cmpi.l #1, State.SelectedFile(a6)
	bne.w beginIndex
	move.w #1, configuration.Frame.Priority(a0)
beginIndex
	jsr configuration.begin
	bne.w done
	tst.l State.SelectedDerived(a6)
	beq.w done
	bsr.w stem
	beq.w bad
	movea.l a1, a0
	movea.l State.Configuration+configuration.Frame.Scope(a6), a1
	jsr scopes.bind
	bne.w done
	movea.l State.Configuration+configuration.Frame.Scope(a6), a1
	sub.w layout.State.Base(a1), d1
	bcs.w bad
	addq.l #1, d1
	move.l d1, State.File+acquisition.FileSpec.Derived(a6)
	lea State.Configuration(a6), a0
	jsr configuration.indexDerived
	bra.w done
bad
	moveq #INVALID, d0
done
	tst.l d0
	rts
	.bend  ; openConfiguration
	.priv
; Index real configuration-only captures on an early dependency hit. The same
; graph and evaluator consume them; late object rejection rereads its body by
; the normal incomplete-region rule. No acquisition failure may become a hit.
acquireConfiguration	.block
	movem.l d3/a0-a3, -(sp)
	cmpi.l #DISCOVERY, State.Settings+Request.Mode(a6)
	bne.w read
	cmpi.l #1, State.SelectedFile(a6)
	beq.w read
	movea.l State.Settings+Request.Cache(a6), a0
	move.l a0, d0
	beq.w read
	lea State.EarlyLookup(a6), a1
	move.l State.File+acquisition.FileSpec.Path(a6), cfg.Lookup.Path(a1)
	lea State.Name(a6), a2
	move.l a2, cfg.Lookup.Name(a1)
	move.l State.NameBytes(a6), cfg.Lookup.NameBytes(a1)
	move.l State.SelectedDerived(a6), cfg.Lookup.Derived(a1)
	lea State.EarlyView(a6), a2
	jsr incremental.earlyConfiguration
	tst.l d1
	beq.w read
	movea.l State.Settings+Request.Acquisition(a6), a0
	lea State.File(a6), a1
	lea State.Front(a6), a2
	lea State.EarlyView(a6), a3
	jsr acquisition.installConfiguration
	move.l d0, d3
	movea.l State.Settings+Request.Cache(a6), a0
	jsr incremental.releaseConfiguration
	or.l d3, d0
	bra.w done
read
	movea.l State.Settings+Request.Acquisition(a6), a0
	lea State.File(a6), a1
	lea State.Front(a6), a2
	.CAPTURE_LIFE_PHASE #capture_life.ACQUISITION
	jsr acquisition.readSelected
done
	movem.l (sp)+, d3/a0-a3
	tst.l d0
	rts
	.bend  ; acquireConfiguration
	.priv
configureBinding	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l d1, State.Configuration+configuration.Frame.Binding(a6)
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	jsr graph.nodeForBinding
	bne.w bad
	move.l graph.Node.Start(a0), d5
	move.l graph.Node.End(a0), d6
	moveq #0, d4
	move.w graph.Node.File(a0), d4
	move.l d4, State.SelectedFile(a6)
	bsr.w pathForFile
	bne.w bad
	bsr.w captureOwner
	move.l d5, d1
	move.l d4, d2
	jsr captures.locate
	bne.w bad
	tst.l capture.Region.Derived(a0)
	beq.w beginScan
	bsr.w stem
	beq.w bad
	movea.l State.Configuration+configuration.Frame.Scope(a6), a0
	jsr scopes.beginFileDerived
	bne.w bad
beginScan
	lea State.Configuration(a6), a0
	jsr configuration.beginConfiguration
	bne.w bad
part
	cmp.l d6, d5
	beq.w endScan
	bsr.w captureOwner
	move.l d5, d1
	move.l d4, d2
	jsr captures.locate
	bne.w bad
	movea.l a0, a3
	bsr.w captureOwner
	movea.l a3, a1
	move.l d5, d1
	jsr captures.acquire
	bne.w bad
	move.l d2, d7
	cmp.l d6, d7
	bls.w bounded
	move.l d6, d7
bounded
	movea.l a0, a1
	subq.l #1, d1
	move.l d7, d2
	sub.l d5, d2
	add.l d1, d2
	lea State.Configuration(a6), a0
	move.l a1, configuration.Frame.Arena(a0)
	move.l d1, configuration.Frame.Cursor(a0)
	move.l d2, configuration.Frame.End(a0)
	jsr configuration.configurePart
	move.l d0, d3
	beq.w releaseLease
	bsr.w configurationFailureLocation
releaseLease
	bsr.w captureOwner
	move.l d5, d1
	jsr captures.releaseView
	clr.l State.Configuration+configuration.Frame.Arena(a6)
	tst.l d3
	bne.w bad
	move.l d7, d5
	bra.w part
endScan
	bsr.w configureAcquiredUses
	bne.w bad
	movea.l State.Configuration+configuration.Frame.Scope(a6), a0
	jsr scopes.endFileDerived
	bne.w bad
	moveq #0, d0
	jsr scopes.endFile
	bne.w bad
	lea State.Configuration(a6), a0
	jsr configuration.endConfiguration
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; configureBinding
	.priv
releaseConfig	.block
	move.l State.Settings+Request.Acquisition(a6), d0
	beq.w frontendOwner
	movea.l d0, a0
	jsr acquisition.endConfiguration
	bne.w done
frontendOwner
	tst.l State.ConfigLive(a6)
	beq.w graphOwner
	lea State.Front(a6), a0
	jsr frontend.finish
	tst.l d0
	beq.w frontendClosed
	move.l #1, State.Failed(a6)
frontendClosed
	clr.l State.ConfigLive(a6)
graphOwner
	lea State.Front(a6), a0
	move.l #frontend.FRAME_BYTES, d0
	bsr.w clearBytes
	lea State.Configuration(a6), a0
	move.l #configuration.FRAME_BYTES, d0
	bsr.w clearBytes
	lea State.File(a6), a0
	moveq #acquisition.FILE_SPEC_BYTES, d0
	bsr.w clearBytes
	clr.l State.Settings+Request.Package(a6)
	clr.l State.Settings+Request.LexicalDirectory(a6)
	move.l State.Graph+memory.Block.Pointer(a6), d0
	beq.w buffers
	movea.l d0, a0
	jsr graph.release
buffers
	lea State.Graph(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Scratch(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Index(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Paths(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l State.PathCount(a6)
	clr.l State.PathMode(a6)  ; the next fresh plan uses DISCOVERY policy
	clr.l State.Configuration+configuration.Frame.Scope(a6)
	clr.l State.Configuration+configuration.Frame.Session(a6)
	clr.l State.Configuration+configuration.Frame.Graph(a6)
	clr.l State.View+View.SeedScope(a6)
	moveq #OK, d0
done
	tst.l d0
	rts
	.bend  ; releaseConfig
	.priv
configurationFailureLocation	.block
	movem.l d0-d3/a0-a2, -(sp)
	bsr.w captureFailureLocation
	movea.l State.Configuration+configuration.Frame.Arena(a6), a0
	move.l State.Configuration+configuration.Frame.Cursor(a6), d1
	addq.l #1, d1
	jsr capture.resolve
	bne.w done
	move.l capture.Record.Origin(a1), d2
	move.l d2, State.Diagnostic+acquisition.Result.Origin(a6)
	move.l State.SelectedFile(a6), State.Diagnostic+acquisition.Result.Owner(a6)
	moveq #0, d0
	move.w capture.Record.Line(a1), d0
	move.l d0, State.Diagnostic+acquisition.Result.Line(a6)
	movea.l State.Settings+Request.Acquisition(a6), a0
	jsr acquisition.originOwner
	move.l d2, d0
	addq.l #1, d0
	lsl.l #8, d0
	cmp.l memory.Block.Used(a1), d0
	bhi.w done
	movea.l memory.Block.Pointer(a1), a0
	lsl.l #8, d2
	adda.l d2, a0
	lea State.Diagnostic+acquisition.Result.Path(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
done
	movem.l (sp)+, d0-d3/a0-a2
	rts
	.bend  ; configurationFailureLocation
	.priv
fillWork	.block
	movem.l d1-d7/a0/a2-a5, -(sp)
	lea State.Work(a6), a1
	moveq #graph.SPAN_BYTES, d0
	bsr.w copy
	clr.l State.Work+Work.Name(a6)
	clr.l State.Work+Work.NameBytes(a6)
	clr.l State.Work+Work.Line(a6)
	clr.l State.Work+Work.Binding(a6)
	move.l State.Rows+memory.Block.Used(a6), State.Work+Work.DepStart(a6)
	move.l State.Rows+memory.Block.Used(a6), State.Work+Work.DepEnd(a6)
	; Capture provenance outlives configuration and is copied before each ack.
	tst.l State.Settings+Request.Acquisition(a6)
	beq.w locationReady
	move.l State.Work+Work.Start(a6), d5
	cmp.l State.Work+Work.End(a6), d5
	beq.w locationReady
	move.l d5, d1
	move.l State.Work+Work.File(a6), d2
	bsr.w captureOwner
	jsr captures.locate
	bne.w bad
	movea.l a0, a3
	bsr.w captureOwner
	movea.l a3, a1
	move.l d5, d1
	jsr captures.acquire
	bne.w bad
	jsr capture.resolve
	bne.w releaseLocation
	moveq #0, d0
	move.w capture.Record.Line(a1), d0
	move.l d0, State.Work+Work.Line(a6)
	moveq #OK, d0
releaseLocation
	move.l d0, d4
	bsr.w captureOwner
	move.l d5, d1
	jsr captures.releaseView
	tst.l d4
	bne.w bad
locationReady
	movea.l State.Graph+memory.Block.Pointer(a6), a2
	tst.w graph.GraphState.Count(a2)
	beq.w good
	moveq #0, d3
	move.w graph.GraphState.Count(a2), d3
	adda.l #graph.NODES, a2
find
	tst.l d3
	beq.w bad
	move.l graph.Node.Start(a2), d0
	cmp.l State.Work+Work.Start(a6), d0
	bne.w advance
	move.l graph.Node.End(a2), d0
	cmp.l State.Work+Work.End(a6), d0
	bne.w advance
	moveq #0, d0
	move.w graph.Node.File(a2), d0
	cmp.l State.Work+Work.File(a6), d0
	beq.w found
advance
	adda.l #graph.NODE_BYTES, a2
	subq.l #1, d3
	bra.w find
found
	moveq #0, d1
	move.w graph.Node.Binding(a2), d1
	move.l d1, State.Work+Work.Binding(a6)
	bsr.w bindingName
	bne.w bad
	bsr.w appendModule
	bne.w bad

good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0/a2-a5
	tst.l d0
	rts
	.bend  ; fillWork
; A0=State -> A1=owned diagnostic snapshot. Other registers/CCR preserved.
	.pub
failureView	.block
	lea State.Diagnostic(a0), a1
	rts
	.bend  ; failureView

; A0=zero State,A1=PlanInput. Entry anchors search; canonical paths do not
; impose execution order. D0/CCR=status,D1=count; remaining registers preserved.
	.pub
plan	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l PlanInput.Entry(a4), a1
	bsr.w addEntry
	bne.w bad
	movea.l PlanInput.Entry(a4), a0
	lea State.Directory(a6), a1
	moveq #0, d2
	moveq #-1, d3
find
	cmpi.l #PATH_BYTES, d2
	bhs.w bad
	moveq #0, d0
	move.b 0(a0, d2.l), d0
	beq.w found
	cmpi.b #'/', d0
	beq.w slash
	cmpi.b #':', d0
	bne.w advance
	move.l d2, d3
	addq.l #1, d3
	bra.w advance
slash
	move.l d2, d3
	bne.w advance
	moveq #1, d3
advance
	addq.l #1, d2
	bra.w find
found
	tst.l d2
	beq.w bad
	tst.l d3
	bmi.w terminate
	move.l d3, d0
	bsr.w copy
terminate
	clr.b (a1)
	movea.l a6, a0
	lea State.Directory(a6), a1
	movea.l PlanInput.Dos(a4), a2
	bsr.w scanRoot
	bne.w bad
	moveq #0, d7
next
	cmp.l PlanInput.Count(a4), d7
	bhs.w sealed
	move.l d7, d0
	lsl.l #8, d0
	movea.l PlanInput.Roots(a4), a1
	adda.l d0, a1
	movea.l a6, a0
	movea.l PlanInput.Dos(a4), a2
	bsr.w scanRoot
	bne.w bad
	addq.l #1, d7
	bra.w next
sealed
	movea.l a6, a0
	bsr.w sealPaths
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; plan

; Append bounded spelling A0/D1. D2=pool offset; D0/CCR=status.
	.priv
appendName	.block
	movem.l d1/d3/a0-a3, -(sp)
	movea.l a0, a3
	move.l d1, d3
	cmpi.l #records.NAME_BYTES, d3
	bhi.w bad
	lea State.Names(a6), a2
	move.l memory.Block.Used(a2), d2
	move.l d2, d0
	add.l d3, d0
	bcs.w bad
	movea.l a2, a0
	jsr memory.reserve
	bne.w bad
	movea.l a3, a0
	movea.l memory.Block.Pointer(a2), a1
	adda.l d2, a1
	move.l d3, d0
	bsr.w copy
	add.l d3, memory.Block.Used(a2)
	moveq #OK, d0
	bra.w done
bad
	moveq #STORAGE, d0
done
	movem.l (sp)+, d1/d3/a0-a3
	tst.l d0
	rts
	.bend  ; appendName

; Copy the selected module and newest-first import chain, including repeated
; aliases, while configuration is live. No lexical pointers enter the schedule.
	.priv
appendModule	.block
	movem.l d1-d7/a0-a5, -(sp)
	lea State.Name(a6), a0
	move.l State.NameBytes(a6), d1
	bsr.w appendName
	bne.w bad
	move.l d2, State.Work+Work.Name(a6)
	move.l d1, State.Work+Work.NameBytes(a6)
	movea.l State.Configuration+configuration.Frame.Scope(a6), a5
	move.l State.Work+Work.Binding(a6), d0
	subq.l #1, d0
	add.l d0, d0
	movea.l scopes.IMPORT_STATE+imports.HEADS_POINTER(a5), a0
	moveq #0, d7
	move.w 0(a0, d0.l), d7
next
	tst.l d7
	beq.w good
	cmp.w scopes.IMPORT_STATE+imports.COUNT(a5), d7
	bhi.w bad
	move.l d7, d0
	subq.l #1, d0
	mulu.w #imports.ITEM_BYTES, d0
	movea.l scopes.IMPORT_STATE+imports.ITEMS_POINTER(a5), a0
	adda.l d0, a0
	moveq #0, d7
	move.w imports.Item.Next(a0), d7
	moveq #0, d0
	move.w imports.Item.Target(a0), d0
	lea layout.LEXICAL_STATE(a5), a0
	lea State.Entry(a6), a1
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d1
	move.w records.Entry.Length(a1), d1
	move.l d1, d5
	cmpi.l #records.NAME_BYTES, d1
	bhi.w bad
	move.l records.Entry.Name(a1), d0
	lea State.Name(a6), a1
	jsr lexical.copyName
	bne.w bad
	lea State.Name(a6), a0
	move.l d5, d1
	bsr.w appendName
	bne.w bad
	move.l d2, d6
	lea State.Rows(a6), a0
	move.l memory.Block.Used(a0), d0
	addq.l #DEPENDENCY_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l d6, Dependency.Name(a1)
	move.l d5, Dependency.Bytes(a1)
	addq.l #DEPENDENCY_BYTES, memory.Block.Used(a0)
	bra.w next
good
	move.l State.Rows+memory.Block.Used(a6), State.Work+Work.DepEnd(a6)
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; appendModule

; Root is the actual stationary frontend. Append only new configuration ranges.
	.priv
seedRoot	.block
	movea.l State.Settings+Request.RootFront(a6), a0
	jsr frontend.activate
	bne.w done
	movea.l frontend.Frame.Scratch(a0), a1
	adda.l #frontend.SCOPE_STATE, a1
	movea.l State.Configuration+configuration.Frame.Scope(a6), a0
	move.l State.SeededParameters(a6), d0
	move.l State.SeededMaps(a6), d1
	jsr scopes.seedConfigurationRange
	bne.w done
	move.l d1, State.SeededParameters(a6)
	move.l d2, State.SeededMaps(a6)
done
	tst.l d0
	rts
	.bend  ; seedRoot

; A0=owned Work row,A1=seed scope. Synchronous callback borrows only this view.
; Publication failure never acknowledges the graph or retires captures.
	.priv
publish	.block
	move.l a0, State.View+View.Row(a6)
	movea.l State.Settings+Request.RootFront(a6), a2
	move.w #frontend.METADATA_FOREIGN, frontend.Frame.MetadataScope(a2)
	move.l Work.Binding(a0), d0
	cmp.l State.RootBinding(a6), d0
	bne.w scopeReady
	move.w #frontend.METADATA_ROOT, frontend.Frame.MetadataScope(a2)
scopeReady
	move.l a1, State.View+View.SeedScope(a6)
	move.l State.Names+memory.Block.Pointer(a6), State.View+View.Names(a6)
	move.l State.Names+memory.Block.Used(a6), State.View+View.NameBytes(a6)
	move.l State.Rows+memory.Block.Pointer(a6), State.View+View.Rows(a6)
	lea State.View(a6), a1
	movea.l State.Settings+Request.Publish(a6), a0
	movem.l d1-d7/a0-a6, -(sp)
	.CAPTURE_REPLAY_BEGIN
	.CAPTURE_LIFE_PHASE #capture_life.REPLAY
	jsr (a0)
	movem.l (sp)+, d1-d7/a0-a6
	movem.l d0, -(sp)
	movea.l State.Settings+Request.RootFront(a6), a0
	clr.w frontend.Frame.MetadataScope(a0)
	lea State.View(a6), a0
	moveq #VIEW_BYTES, d0
	bsr.w clearBytes
	movem.l (sp)+, d0
	tst.l d0
	rts
	.bend  ; publish

; A0=published Work. The callback has released every attempt borrow.
	.priv
retire	.block
	tst.l State.Settings+Request.Retire(a6)
	beq.w good
	move.l Work.Start(a0), d1
	move.l Work.End(a0), d2
	cmp.l d1, d2
	beq.w good
	bsr.w captureOwner
	jsr captures.retire
	rts
good
	moveq #OK, d0
	rts
	.bend  ; retire

; A0=State,A1=Request. Acquire/index/order and synchronously publish every row.
; D0/CCR=status; all other registers preserved. finish owns partial failure cleanup.
	.pub
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	tst.l Request.RootFront(a1)
	beq.w bad
	tst.l Request.Publish(a1)
	beq.w bad
	bsr.w begin
	bne.w bad
next
	.CAPTURE_LIFE_PHASE #capture_life.CONFIGURATION
	move.l State.NextFile(a6), d0
	beq.w order
	move.l d0, State.SelectedFile(a6)
	clr.l State.SelectedDerived(a6)
	bsr.w pathForFile
	bne.w bad
	cmpi.l #DISCOVERY, State.Settings+Request.Mode(a6)
	bne.w read
	movea.l State.Index+memory.Block.Pointer(a6), a0
	moveq #1, d0
	jsr declarations.explicitFile
	tst.l d0
	bne.w read
	move.l #1, State.SelectedDerived(a6)
read
	bsr.w openConfiguration
	bne.w bad
	bsr.w acquireConfiguration
	bne.w physicalBad
	lea State.Configuration(a6), a0
	tst.l State.File+acquisition.FileSpec.Derived(a6)
	beq.w endIndex
	jsr configuration.endDerived
	bne.w bad
endIndex
	jsr configuration.endIndex
	bne.w bad
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	jsr graph.endFile
	bne.w bad
	cmpi.l #1, State.SelectedFile(a6)
	bne.w entryReady
	bsr.w selectEntryBinding
	bne.w bad
	bsr.w indexAcquiredModules
	bne.w physicalBad
	tst.l State.Restored(a6)
	beq.w entryReady
	bsr.w restoreRoot
	beq.w releasePlan
	tst.l State.Failed(a6)
	bne.w bad
	; The entry was read normally. Discard the advisory plan before ordering.
	bsr.w rejectSchedule
	movea.l State.Index+memory.Block.Pointer(a6), a0
	jsr declarations.begin
	bsr.w scanCandidates
	bne.w bad
entryReady
	clr.l State.NextFile(a6)
	cmpi.l #DISCOVERY, State.Settings+Request.Mode(a6)
	beq.w next
	move.l State.SelectedFile(a6), d0
	addq.l #1, d0
	cmp.l State.PathCount(a6), d0
	bhi.w next
	move.l d0, State.NextFile(a6)
	bra.w next
order
	lea State.Front(a6), a0
	jsr frontend.activate
	bne.w bad
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	cmpi.l #SINGLE, State.Settings+Request.Mode(a6)
	bne.w graphOrder
	tst.w graph.GraphState.Count(a0)
	bne.w graphOrder
	bsr.w captureOwner
	move.l captures.State.Bytes(a0), d2
	movea.l State.Spans+memory.Block.Pointer(a6), a0
	clr.l graph.Span.Start(a0)
	move.l d2, graph.Span.End(a0)
	move.l #1, graph.Span.File(a0)
	moveq #1, d1
	bra.w seal
graphOrder
	movea.l State.Configuration+configuration.Frame.Scope(a6), a1
	movea.l State.Spans+memory.Block.Pointer(a6), a2
	move.l State.Spans+memory.Block.Capacity(a6), d0
	cmpi.l #STREAM_ONE, State.Settings+Request.Stream(a6)
	bne.w remaining
	jsr graph.orderNext
	cmpi.l #graph.READY, d0
	beq.w streaming
	bra.w ordered
remaining
	jsr graph.orderRemaining
	tst.l d0
	beq.w ordered
	cmpi.l #STREAM_PREFIX, State.Settings+Request.Stream(a6)
	bne.w ordered
	cmpi.l #1, d0
	beq.w ordered
	move.l State.Spans+memory.Block.Capacity(a6), d0
	jsr graph.orderNext
	cmpi.l #graph.READY, d0
	beq.w streaming
ordered
	tst.l d0
	beq.w seal
	cmpi.l #3, d0
	bne.w missing
	bsr.w configureBinding
	beq.w order
	bra.w bad
missing
	cmpi.l #2, d0
	bne.w bad
	move.l d1, d7
	cmpi.l #DISCOVERY, State.Settings+Request.Mode(a6)
	bne.w deferMissing
	bsr.w selectFile
	beq.w read
deferMissing
	tst.l State.Settings+Request.Uses(a6)
	beq.w bad
	movea.l State.Configuration+configuration.Frame.Scope(a6), a0
	move.l d7, d1
	jsr graph.deferTarget
	bne.w bad
	move.l #1, State.Deferred(a6)
	bra.w order
streaming
	clr.l State.Names+memory.Block.Used(a6)
	clr.l State.Rows+memory.Block.Used(a6)
	movea.l State.Spans+memory.Block.Pointer(a6), a0
	bsr.w fillWork
	bne.w bad
	bsr.w seedRoot
	bne.w bad
	lea State.Work(a6), a0
	movea.l State.Configuration+configuration.Frame.Scope(a6), a1
	bsr.w publish
	bne.w publicationBad
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	jsr graph.acknowledge
	bne.w publicationBad
	lea State.Work(a6), a0
	bsr.w retire
	bne.w publicationBad
	.CAPTURE_CONFIGURATION_BEGIN
	bra.w next
seal
	move.l d1, State.ScheduleCount(a6)
	clr.l State.Names+memory.Block.Used(a6)
	clr.l State.Rows+memory.Block.Used(a6)
	move.l d1, d0
	mulu.l #WORK_BYTES, d0
	lea State.Schedule(a6), a0
	jsr memory.reserveExact
	bne.w bad
	move.l State.ScheduleCount(a6), d0
	mulu.l #WORK_BYTES, d0
	move.l d0, memory.Block.Used(a0)
	moveq #0, d7
build
	cmp.l State.ScheduleCount(a6), d7
	bhs.w seeded
	move.l d7, d0
	mulu.l #graph.SPAN_BYTES, d0
	movea.l State.Spans+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	bsr.w fillWork
	bne.w bad
	move.l d7, d0
	mulu.l #WORK_BYTES, d0
	movea.l State.Schedule+memory.Block.Pointer(a6), a1
	adda.l d0, a1
	lea State.Work(a6), a0
	moveq #WORK_BYTES, d0
	bsr.w copy
	addq.l #1, d7
	bra.w build
seeded
	bsr.w seedRoot
	bne.w bad
	; Check graph completeness before its configuration owner is released.
	tst.l State.PlanEnabled(a6)
	beq.w releasePlan
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	move.l State.ScheduleCount(a6), d0
	cmp.w graph.GraphState.Count(a0), d0
	beq.w releasePlan
	clr.l State.PlanEnabled(a6)
releasePlan
	move.l State.PathCount(a6), -(sp)
	bsr.w releaseConfig
	movea.l (sp)+, a1
	bne.w bad
	tst.l State.Failed(a6)
	bne.w bad
	move.l a1, d3
	bsr.w recordSchedule
	move.l #1, State.Retired(a6)
	movea.l State.Settings+Request.RootFront(a6), a0
	jsr frontend.activate
	bne.w bad
	clr.l State.ScheduleIndex(a6)
residual
	move.l State.ScheduleIndex(a6), d0
	cmp.l State.ScheduleCount(a6), d0
	bhs.w good
	mulu.l #WORK_BYTES, d0
	movea.l State.Schedule+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	movea.l a0, a4
	movea.l State.Settings+Request.RootFront(a6), a1
	movea.l frontend.Frame.Scratch(a1), a1
	adda.l #frontend.SCOPE_STATE, a1
	bsr.w publish
	bne.w publicationBad
	movea.l a4, a0
	bsr.w retire
	bne.w publicationBad
	addq.l #1, State.ScheduleIndex(a6)
	bra.w residual
good
	tst.l State.Deferred(a6)
	bne.w bad
	moveq #OK, d0
	bra.w done
physicalBad
	bsr.w captureFailureLocation
	bra.w bad
publicationBad
	move.l #1, State.Failed(a6)
	moveq #PUBLICATION_FAILED, d0
	bra.w done
bad
	tst.l State.Diagnostic+acquisition.Result.Origin(a6)
	bne.w located
	tst.l State.Diagnostic+acquisition.Result.Owner(a6)
	bne.w located
	tst.l State.Settings+Request.Acquisition(a6)
	beq.w located
	bsr.w captureFailureLocation
located
	move.l #1, State.Failed(a6)
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run

; A0=State,A1=published Work,A2=actual semantic Front. Read only this
; selected module's ordinary body after object rejection. Configuration is not
; repeated. D0/CCR=status,D1/D2=new capture span; other registers preserved.
; Caller retires this independent span after compilation/replay, before ack.
	.pub
materialize	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l a2, a5
	; Discovery/configuration may already be retired. Physical origins and the
	; graph's capture region are the only selection metadata still required.
	movea.l State.Settings+Request.Acquisition(a6), a0
	move.l Work.File(a4), d1
	jsr acquisition.origin
	bne.w done
	move.l a1, State.File+acquisition.FileSpec.Path(a6)
	move.l Work.File(a4), State.File+acquisition.FileSpec.Owner(a6)
	move.l Work.File(a4), State.File+acquisition.FileSpec.Origin(a6)
	clr.w State.File+acquisition.FileSpec.RootFile(a6)
	cmpi.l #1, Work.File(a4)
	bne.w policy
	move.w #1, State.File+acquisition.FileSpec.RootFile(a6)
policy
	move.w #acquisition.BODY, State.File+acquisition.FileSpec.Policy(a6)
	clr.l State.File+acquisition.FileSpec.SelectedName(a6)
	clr.l State.File+acquisition.FileSpec.SelectedBytes(a6)
	tst.l State.Restored(a6)
	bne.w explicit
	bsr.w captureOwner
	move.l Work.Start(a4), d1
	move.l Work.File(a4), d2
	jsr captures.locate
	bne.w done
	move.l capture.Region.Derived(a0), State.File+acquisition.FileSpec.Derived(a6)
	bne.w read
explicit
	move.l Work.NameBytes(a4), State.File+acquisition.FileSpec.SelectedBytes(a6)
	movea.l State.Names+memory.Block.Pointer(a6), a0
	adda.l Work.Name(a4), a0
	move.l a0, State.File+acquisition.FileSpec.SelectedName(a6)
read
	movea.l State.Settings+Request.Acquisition(a6), a0
	lea State.File(a6), a1
	movea.l a5, a2
	jsr acquisition.readSelected
	beq.w done
	bsr.w captureFailureLocation
done
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; materialize

; A0=State. Release all partial owners; safe repeatedly. A failed acquisition
; detach retains configuration storage. D0/CCR=status; others preserved.
	.pub
finish	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	bsr.w releaseConfig
	bne.w done
	move.l State.Failed(a6), d7
	lea State.Schedule(a6), a0
	jsr memory.release
	lea State.Spans(a6), a0
	jsr memory.release
	lea State.PlanOrigin(a6), a0
	jsr memory.release
	lea State.Traversal(a6), a0
	jsr memory.release
	lea State.Names(a6), a0
	jsr memory.release
	lea State.Rows(a6), a0
	jsr memory.release
	movea.l a6, a0
	move.l #State.Diagnostic, d0
	bsr.w clearBytes
	moveq #OK, d0
	tst.l d7
	beq.w done
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; finish
	.include "program_schedule.i"
	.endsection
	.endmodule
