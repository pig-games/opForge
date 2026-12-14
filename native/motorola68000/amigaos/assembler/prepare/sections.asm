; Lower bounded section syntax to numeric packed control records.
; Names are compared only during preparation; execution sees no source strings.
; @opforge-owner: opforge.assembler.prepare.sections
	.module opforge.assembler.prepare.sections
	.cpu 68020
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.binding_records as names
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.output_metadata as outputMetadata
	.use opforge.assembler.output.providers as providers
	.use opforge.assembler.prepare.geometry_names as geometryNames
	.use opforge.assembler.prepare.syntax_view as syntaxView
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.packages.format as pkg
	.use opforge.platform.memory as memory
	.pub
Map	.struct
Owner	.word ?
Module	.word ?
Logical	.word ?
Concrete	.word ?
	.endstruct
MAP_BYTES = Map.Concrete+2
MAP_CAPACITY = source.MAP_CAPACITY
State	.struct
NameBinder	.long ?  ; literal section spelling -> global source identity
OutputLexical	.long ?  ; selected-line borrow, never retained across dispatch
Active	.word ?
MapCount	.word ?
SlotCount	.word ?
Declared	.long ?
LogicalDeclared	.long ?
ConcreteDeclared	.long ?
MapLogical	.word ?
MapConcrete	.word ?
OutputCount	.word ?
OutputSeen	.word ?
Selected	.long ?
Seeded	.word ?  ; maps awaiting their ordinary import replay
RegionCount	.word ?
RegionDeclared	.word ?
RegionReferenced	.word ?
GeometryRequests	.word ?  ; name and symbol views requested by published metadata outputs
LookupOnly	.word ?  ; a preview may borrow existing name rows without extending them
AutoClose	.word ?  ; active opening belongs to a switching profile
Profile	.word ?  ; selected adapter on this source record
ActiveSlot	.word ?  ; one-based slot when Active is nonzero
MemorySeen	.long ?  ; slot masks retained with the output geometry
ChipSlots	.long ?
FastSlots	.long ?
PendingAlign	.long ?
	.endstruct
MAPS = State.PendingAlign+4
SLOT_NAMES = MAPS+MAP_CAPACITY*MAP_BYTES
OUTPUT_SLOTS = SLOT_NAMES+source.SECTION_CAPACITY*2
REGION_NAMES = OUTPUT_SLOTS+source.SECTION_CAPACITY
NAME_ROWS = (REGION_NAMES+source.REGION_CAPACITY*2+3)&$fffffffc
NAME_OWNER = NAME_ROWS+geometryNames.ROW_COUNT*geometryNames.ROW_BYTES
NAME_USED = NAME_OWNER+4
NAME_LENGTH = NAME_USED+4
NAME_TEXT = NAME_LENGTH+4
NAME_BLOCK = NAME_TEXT+256
SNAPSHOT_BYTES = NAME_BLOCK
; A labeled boundary publishes an ordinary label before its existing layout
; record. The frontend clears this per-line result before each dispatch.
PENDING_BOUNDARY = NAME_BLOCK+memory.Block.Used+4
UNIT_NAMES = (PENDING_BOUNDARY+source.LOGICAL_SECTION_BYTES+3)&$fffffffc
SCRATCH_BYTES = UNIT_NAMES+memory.Block.Used+4
GEOMETRY_NAMES = providers.GEOMETRY_NAMES
MAP_SYMBOLS_BIT = providers.MAP_SYMBOLS_BIT
OBJECT_BIT = providers.OBJECT_BIT
HUNK_LINES_BIT = providers.SOURCE_LINES_BIT
HUNK_SYMBOLS_BIT = providers.SYMBOLS_BIT
HUNK_LIBRARY_ROOTS_BIT = providers.EXPORT_ROOTS_BIT
ALL_SYMBOL_ROWS_BIT = providers.ALL_SYMBOL_ROWS_BIT
CONTROL_SECTION = 1
CONTROL_ENDSECTION = 2
CONTROL_REGION = 3
CONTROL_PLACE = 4
CONTROL_PACK = 5
SAVED_OWNER_INPUT = 2; low word of D1 saved first by line
BOUNDARY_LABEL_BYTES = source.RECORD_HEADER_BYTES+source.NAME_TOKEN_BYTES+1
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=State. Clear preparation-only section identities.
begin	.block
	movem.l a0-a1, -(sp)
	clr.l State.NameBinder(a0)
	clr.l State.OutputLexical(a0)
	clr.b PENDING_BOUNDARY(a0)
	clr.l UNIT_NAMES+memory.Block.Used(a0)
	clr.w State.Active(a0)
	clr.w State.AutoClose(a0)
	clr.w State.Profile(a0)
	clr.w State.MapCount(a0)
	clr.w State.SlotCount(a0)
	clr.l State.Declared(a0)
	clr.l State.LogicalDeclared(a0)
	clr.l State.ConcreteDeclared(a0)
	clr.w State.MapLogical(a0)
	clr.w State.MapConcrete(a0)
	clr.w State.OutputCount(a0)
	clr.w State.OutputSeen(a0)
	clr.w State.GeometryRequests(a0)
	clr.l State.MemorySeen(a0)
	clr.l State.ChipSlots(a0)
	clr.l State.FastSlots(a0)
	clr.w State.LookupOnly(a0)
	clr.l State.Selected(a0)
	clr.w State.Seeded(a0)
	clr.w State.RegionCount(a0)
	clr.w State.RegionDeclared(a0)
	clr.w State.RegionReferenced(a0)
	move.l #1, State.PendingAlign(a0)
	lea MAPS(a0), a0
	move.w #(SNAPSHOT_BYTES-MAPS)/2-1, d0
clearMaps
	clr.w (a0)+
	dbra d0, clearMaps
	movem.l (sp)+, a0-a1
	move.l a1, -(sp)
	lea NAME_BLOCK(a0), a1
	move.l a1, NAME_OWNER(a0)
	clr.l memory.Block.Used(a1)
	movea.l (sp)+, a1
	moveq #0, d0
	rts
	.bend  ; begin

; A0=zero/live section state. Free exact-name bytes; other owners untouched.
; All registers and incoming CCR preserved; safe after begin or repeated release.
release	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	move.l a0, -(sp)
	lea UNIT_NAMES(a0), a0
	jsr memory.release
	movea.l (sp)+, a0
	lea NAME_BLOCK(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0/a0
	clr.l NAME_USED(a0)
	clr.l NAME_LENGTH(a0)
	move.w (sp)+, ccr
	rts
	.bend  ; release

; Register a privately compiled section through the same literal-name/slot rules
; as ordinary preparation. A0=scope,A1=its section State,D1=bound source ID,
; A2=exact name bytes,D2=name length. The spelling is borrowed for this call.
; D1=slot on success. D0/CCR=status; other registers preserved. The caller
; supplies the section owner explicitly to avoid a scopes/sections dependency.
bindCompiledSlot	.block
	movem.l d2-d3/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l a2, a0
	move.l d2, d0
	bsr.w stashExact
	bne.w bad
	cmpi.l #65535, d1
	bhi.w bad
	moveq #0, d2
	move.w layout.State.Base(a6), d2
	cmp.l d2, d1
	blo.w bad
	moveq #0, d3
	move.w layout.State.Count(a6), d3
	add.l d2, d3
	cmp.l d3, d1
	bhs.w bad
	bsr.w declareSlot
	bmi.w bad
	move.l d0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a0-a6
	tst.l d0
	rts
	.bend  ; bindCompiledSlot

; A0=packed .place writer record,A1=scope,A2=live section state. Lower in
; place after a proved closing directive; only existing exact names may bind.
; D0/CCR=status; other registers and the live section state are preserved.
previewPlace	.block
	movem.l d1/a0-a3, -(sp)
	suba.w #SNAPSHOT_BYTES, sp
	cmpi.w #2, State.Active(a2)  ; a concrete section is still open in live replay
	bne.w bad
	movea.l a2, a3
	movea.l sp, a2
	move.w #SNAPSHOT_BYTES/4-1, d0
copy
	move.l (a3)+, (a2)+
	dbra d0, copy
	movea.l sp, a2
	clr.w State.Active(a2)
	move.w #1, State.LookupOnly(a2)
	moveq #CONTROL_PLACE, d0
	moveq #0, d1  ; placement has no module owner field
	bsr.w line
	bra.w done
bad
	moveq #1, d0
done
	adda.w #SNAPSHOT_BYTES, sp
	movem.l (sp)+, d1/a0-a3
	tst.l d0
	rts
	.bend  ; previewPlace

; A0=writer record,A1=scope state,A2=section state,D0=1..4,D1=module owner.
; Layouts share source slots across concrete and logical sections; targets
; select geometry independently of artifact format or map declaration order.
; Concrete opens carry [header,opcode,kind,slot,u16 owner,u32 alignment]; mapped
; logical opens append a destination slot before the alignment. Unmapped flat
; logical opens retain a checked unmapped destination sentinel. Region/place controls carry
; canonical numeric slots and literal bounds/alignment (see preparation include).
; A normalized label remains in the writer record. Its section control is
; returned in PENDING_BOUNDARY for the same source-line publication.
; D0/CCR=status; other registers preserved.
line	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	movea.l a2, a4
	move.l d0, d7
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	cmpi.w #9, d0
	blo.w bad
	movea.l a5, a3
	adda.w d0, a3
	lea source.LayoutRecord.Opcode(a5), a2
	cmpi.b #7, (a2)
	beq.w directive
	cmpi.l #CONTROL_ENDSECTION, d7
	bhi.w bad
	cmpi.w #BOUNDARY_LABEL_BYTES+5, d0
	blo.w bad
	cmpi.b #1, (a2)
	bhi.w bad
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.NAME_TOKEN_BYTES(a2)
	bne.w bad
	lea BOUNDARY_LABEL_BYTES(a5), a2
	cmpi.b #7, (a2)
	bne.w bad
	; Parse the original operand view but direct all lowering writes to the
	; bounded side record, including the original line number.
	move.w source.RecordHeader.Line(a5), d0
	move.b #BOUNDARY_LABEL_BYTES-1, source.RecordHeader.Length(a5)
	lea PENDING_BOUNDARY(a4), a5
	move.w d0, source.RecordHeader.Line(a5)
directive
	adda.w #5, a2
	cmpi.l #CONTROL_SECTION, d7
	beq.w section
	cmpi.l #CONTROL_ENDSECTION, d7
	beq.w endsection
	cmpi.l #CONTROL_REGION, d7
	beq.w region
	cmpi.l #CONTROL_PLACE, d7
	beq.w place
	cmpi.l #CONTROL_PACK, d7
	beq.w pack
	bra.w bad
section
	move.l #1, State.PendingAlign(a4)
	bsr.w name
	bne.w bad
	move.w d1, d6
	bsr.w slot
	bmi.w bad
	move.w d0, d7
	moveq #2, d5  ; concrete control opcode
	moveq #1, d4  ; default section kind is code
	moveq #0, d2  ; seen logical/kind options
sectionOption
	cmpa.l a3, a2
	beq.w sectionName
	cmpi.b #4, (a2)+
	bne.w bad
	bsr.w name
	bne.w bad
	lea SwitchWord(pc), a0
	moveq #9, d0
	bsr.w matches
	bne.w logicalOption
	tst.w State.Profile(a4)
	beq.w bad
	cmpa.l a3, a2  ; adapter suffix must be last
	bne.w bad
	cmpi.w #2, d5
	bne.w bad
	bset #6, d2
	bra.w sectionName
logicalOption
	lea LogicalWord(pc), a0
	moveq #7, d0
	bsr.w matches
	bne.w kindOption
	btst #0, d2
	bne.w bad
	bset #0, d2
	moveq #1, d5  ; logical control opcode
	bra.w sectionOption
kindOption
	lea AlignWord(pc), a0
	moveq #5, d0
	bsr.w matches
	bne.w memoryOption
	btst #2, d2
	bne.w bad
	bset #2, d2
	bsr.w alignmentValue
	bne.w bad
	move.l d1, State.PendingAlign(a4)
	bra.w sectionOption
memoryOption
	lea MemoryWord(pc), a0
	moveq #6, d0
	bsr.w matches
	bne.w sectionKindOption
	btst #3, d2
	bne.w bad
	bset #3, d2
	cmpa.l a3, a2
	beq.w bad
	cmpi.b #34, (a2)+
	bne.w bad
	bsr.w name
	bne.w bad
	lea AnyWord(pc), a0
	moveq #3, d0
	bsr.w matches
	beq.w sectionOption
	lea ChipWord(pc), a0
	moveq #4, d0
	bsr.w matches
	bne.w fast
	bset #4, d2
	bra.w sectionOption
fast
	lea FastWord(pc), a0
	moveq #4, d0
	bsr.w matches
	bne.w bad
	bset #5, d2
	bra.w sectionOption
sectionKindOption
	lea KindWord(pc), a0
	moveq #4, d0
	bsr.w matches
	bne.w bad
	btst #1, d2
	bne.w bad
	bset #1, d2
	cmpa.l a3, a2
	beq.w bad
	cmpi.b #34, (a2)+  ; =
	bne.w bad
	bsr.w name
	bne.w bad
	lea CodeWord(pc), a0
	moveq #4, d0
	bsr.w matches
	beq.w sectionOption
	lea DataWord(pc), a0
	moveq #4, d0
	bsr.w matches
	bne.w bssKind
	moveq #2, d4
	bra.w sectionOption
bssKind
	lea BssWord(pc), a0
	moveq #3, d0
	bsr.w matches
	bne.w bad
	moveq #3, d4
	bra.w sectionOption
sectionName
	cmpa.l a3, a2
	bne.w bad
	; Every reopening must agree. Keep the memory policy out of code layout.
	move.l State.MemorySeen(a4), d0
	bset d7, d0
	bne.w compareMemory
	move.l d0, State.MemorySeen(a4)
	btst #4, d2
	beq.w storeFast
	move.l State.ChipSlots(a4), d0
	bset d7, d0
	move.l d0, State.ChipSlots(a4)
storeFast
	btst #5, d2
	beq.w memoryReady
	move.l State.FastSlots(a4), d0
	bset d7, d0
	move.l d0, State.FastSlots(a4)
	bra.w memoryReady
compareMemory
	btst #3, d2  ; omitting memory retains the initial class
	beq.w memoryReady
	move.l State.ChipSlots(a4), d0
	btst d7, d0
	sne d0
	btst #4, d2
	sne d1
	cmp.b d0, d1
	bne.w bad
	move.l State.FastSlots(a4), d0
	btst d7, d0
	sne d0
	btst #5, d2
	sne d1
	cmp.b d0, d1
	bne.w bad
memoryReady
	; Publish an ordinary end followed by an ordinary open. Only an
	; active switch can replace another switch. Explicit blocks stay strict.
	btst #6, d2
	beq.w blockOpen
	tst.b PENDING_BOUNDARY(a4)
	bne.w bad
	tst.w State.Active(a4)
	beq.w switchOpen
	tst.w State.AutoClose(a4)
	beq.w bad
	movea.l a5, a0
	movea.l a4, a1
	bsr.w closeAutomatic
	move.w source.RecordHeader.Line(a5), d0
	lea PENDING_BOUNDARY(a4), a5
	move.w d0, source.RecordHeader.Line(a5)
switchOpen
	move.w #1, State.AutoClose(a4)
	bra.w selected
blockOpen
	tst.w State.Active(a4)
	bne.w bad
selected
	move.w d7, State.ActiveSlot(a4)
	addq.w #1, State.ActiveSlot(a4)
	move.w d5, State.Active(a4)
	cmpi.w #1, d5
	beq.w logicalRecipe
concreteRecipe
	move.b #source.CONCRETE_SECTION_BYTES-1, (a5)
	move.b #source.LAYOUT_PENDING_CONCRETE, source.LayoutRecord.Opcode(a5)
	lea source.ConcreteSection.Alignment(a5), a0
	bra.w recipeAlignment
logicalRecipe
	move.b #source.LOGICAL_SECTION_BYTES-1, source.RecordHeader.Length(a5)
	move.b #source.LAYOUT_PENDING_LOGICAL, source.LayoutRecord.Opcode(a5)
	move.b #source.LAYOUT_UNMAPPED_DESTINATION, source.LogicalSection.Destination(a5)
	lea source.LogicalSection.Alignment(a5), a0
recipeAlignment
	move.w SAVED_OWNER_INPUT(sp), d1
	move.w d1, source.ConcreteSection.Owner(a5)
	move.b #source.FLAG_LAYOUT, 1(a5)
	move.b d4, source.ConcreteSection.Kind(a5)
	move.b d7, source.ConcreteSection.Slot(a5)
	move.l State.PendingAlign(a4), d1
	bsr.w writeLong
	bra.w ok
endsection
	cmpa.l a3, a2
	bne.w bad
	tst.w State.Active(a4)
	beq.w bad
	clr.w State.Active(a4)
	clr.w State.AutoClose(a4)
	moveq #3, d5
	bra.w control
region
	bsr.w prepareRegion
	bra.w done
place
	bsr.w preparePlace
	bra.w done
pack
	bsr.w preparePack
	bra.w done
control
	move.b #4, (a5)
	move.b #source.FLAG_LAYOUT, 1(a5)
	move.b d5, source.LayoutRecord.Opcode(a5)
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; line

; A0=destination with line number set and space for five bytes, A1=State.
; Close only a profile-owned opening. D0=bytes written, others preserved.
closeAutomatic	.block
	moveq #0, d0
	tst.w State.AutoClose(a1)
	beq.w done
	clr.w State.AutoClose(a1)
	clr.w State.Active(a1)
	move.b #4, source.RecordHeader.Length(a0)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a0)
	move.b #source.LAYOUT_SECTION_END, source.LayoutRecord.Opcode(a0)
	moveq #5, d0
done
	rts
	.bend  ; closeAutomatic

; D6=source section ID,D5=logical(1)/concrete(2),D4=kind. A4=section
; state,A5=reserved numeric record,A6=scope. Resolve against complete maps.
; D0/CCR=status; scratch registers follow the enclosing preparation convention.
	.priv
classifySection	.block
	; Record every declaration/map incidence. Selection later decides which
	; reached source claims a target; an unrelated logical source may be unmapped.
	moveq #-1, d2
	moveq #0, d3
mapNameLoop
	cmp.w State.MapCount(a4), d3
	bhs.w matched
	move.l d3, d0
	lsl.l #3, d0
	lea MAPS(a4), a0
	adda.l d0, a0
	moveq #0, d0
	cmpi.w #1, d5
	bne.w mapConcreteName
	move.w Map.Logical(a0), d0
	move.w d6, d1
	bsr.w sameName
	bne.w nextMapName
	bra.w mapCompare
mapConcreteName
	cmp.w Map.Concrete(a0), d7
	bne.w nextMapName
mapCompare
	move.w source.ConcreteSection.Owner(a5), d0
	cmpi.w #1, d5
	bne.w mapConcreteOwner
	cmp.w Map.Module(a0), d0
	bne.w nextMapName
	move.w State.MapLogical(a4), d0
	bset d3, d0
	move.w d0, State.MapLogical(a4)
	cmpi.l #-1, d2
	bne.w nextMapName
	move.l d3, d2
	bra.w nextMapName
mapConcreteOwner
	cmp.w Map.Owner(a0), d0
	bne.w nextMapName
	move.w State.MapConcrete(a4), d0
	bset d3, d0
	move.w d0, State.MapConcrete(a4)
nextMapName
	addq.w #1, d3
	bra.w mapNameLoop
matched
	cmp.w State.SlotCount(a4), d7
	bhs.w bad
	move.l State.Declared(a4), d0
	bset d7, d0
	move.l d0, State.Declared(a4)
	cmpi.w #1, d5
	bne.w concrete
	; Declaration membership survives reopening; the runtime section owner
	; resumes this exact slot and checks consistent kind/alignment/mapping.
	move.l State.LogicalDeclared(a4), d0
	bset d7, d0
	move.l d0, State.LogicalDeclared(a4)
	bra.w writeSection
concrete
	move.l State.ConcreteDeclared(a4), d0
	bset d7, d0
	move.l d0, State.ConcreteDeclared(a4)
writeSection
	move.w d5, State.Active(a4)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a5)
	move.b d5, source.LayoutRecord.Opcode(a5)
	move.b d4, source.ConcreteSection.Kind(a5)
	move.b d7, source.ConcreteSection.Slot(a5)
	cmpi.w #1, d5
	bne.w concreteAlign
	move.b #source.LOGICAL_SECTION_BYTES-1, source.RecordHeader.Length(a5)
	move.b #source.LAYOUT_UNMAPPED_DESTINATION, source.LogicalSection.Destination(a5)
	tst.l d2
	bmi.w logicalAlignment
	move.l d2, d0
	lsl.l #3, d0
	lea MAPS(a4), a0
	adda.l d0, a0
	moveq #0, d0
	move.w Map.Concrete(a0), d0
	cmp.w State.SlotCount(a4), d0
	bhs.w bad
	move.b d0, source.LogicalSection.Destination(a5)
logicalAlignment
	lea source.LogicalSection.Alignment(a5), a0
	bra.w writeAlignment
concreteAlign
	move.b #source.CONCRETE_SECTION_BYTES-1, source.RecordHeader.Length(a5)
	lea source.ConcreteSection.Alignment(a5), a0
writeAlignment
	move.l State.PendingAlign(a4), d1
	bsr.w writeLong
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; classifySection

	.pub
; Selected output syntax borrows the current lexical view. The section owner
; resolves section names and atomically serializes Hunk20, flat21, expression27,
; or labeled28 controls; runtime evaluates expressions at their source position.
; A0=record,A1=scope,A2=section state,A3=member binder,D0=record capacity.
; Stack: staged logical section prefix plus owned Draft and callees.
; D0/CCR=status; other registers preserved.
OUTPUT_PREP_BYTES = SNAPSHOT_BYTES+outputMetadata.DRAFT_BYTES
output	.block
	move.l d1, -(sp)
	moveq #0, d1
	bsr.w prepareOutput
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; output

; Same transaction and record envelope; maps have no section selection.
mapfile	.block
	move.l d1, -(sp)
	moveq #1, d1
	bsr.w prepareOutput
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; mapfile

exportsections	.block
	move.l d1, -(sp)
	moveq #2, d1
	bsr.w prepareOutput
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; exportsections
	.priv
prepareOutput	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #OUTPUT_PREP_BYTES, sp
	move.l d0, d7
	move.l d1, d5
	movea.l a0, a5
	movea.l a1, a6
	move.l a2, d6
	movea.l a2, a0
	movea.l sp, a1
	move.l #SNAPSHOT_BYTES, d0
	bsr.w copyOutputBytes
	movea.l d6, a2
	movea.l State.OutputLexical(a2), a0
	move.l a0, d0
	beq.w bad
	movea.l a6, a1
	lea bindOutputName(pc), a2
	move.l sp, d1
	lea SNAPSHOT_BYTES(sp), a4
	tst.l d5
	beq.w flatSyntax
	cmpi.l #2, d5
	beq.w exportSyntax
	jsr outputMetadata.prepareMap
	bra.w prepared
exportSyntax
	jsr outputMetadata.prepareExportSections
	bra.w prepared
flatSyntax
	jsr outputMetadata.prepare
prepared
	tst.l d0
	bne.w bad
	cmpi.w #source.HUNK_OBJECT_FORMAT, SNAPSHOT_BYTES+outputMetadata.Draft.Mode(sp)
	beq.w writeDraft
	cmpi.w #source.HUNK_LIBRARY_FORMAT, SNAPSHOT_BYTES+outputMetadata.Draft.Mode(sp)
	blo.w writeDraft
	movea.l d6, a0
	movea.l State.OutputLexical(a0), a0
	tst.w outputMetadata.Lexical.ModuleScope(a0)
	bpl.w writeDraft
	move.b #source.RECORD_HEADER_BYTES-1, source.RecordHeader.Length(a5)
	clr.b source.RecordHeader.Flags(a5)
	moveq #0, d0
	bra.w done
writeDraft
	movea.l a5, a0
	movea.l a6, a1
	movea.l sp, a2
	lea SNAPSHOT_BYTES(sp), a3
	move.l d7, d0
	move.l d6, d1
	bsr.w writeOutputDraft
	bra.w done
bad
	moveq #1, d0
done
	adda.l #OUTPUT_PREP_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareOutput

	.include "output_record.i"

	.include "import_maps.i"

; Resolve flat output references after declarations, without allocating layout
; identities. A0=packed records,D0=bytes,A1=scope state,A2=section state.
; Numeric u16 source IDs become u16 runtime slots in place; record size is stable.
; D0/CCR=status; other registers preserved. Hunk records already contain slots.
resolveOutputs	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	movea.l a2, a4
	movea.l a0, a5
	movea.l a0, a3
	adda.l d0, a3
record
	cmpa.l a3, a5
	beq.w ok
	bhi.w bad
	moveq #0, d7
	move.b (a5), d7
	addq.w #1, d7
	cmpi.w #4, d7
	blo.w bad
	move.l a3, d0
	sub.l a5, d0
	cmp.l d0, d7
	bhi.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a5)
	beq.w next
	cmpi.w #5, d7
	blo.w bad
	movea.l a5, a0
	move.l d7, d4
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a5)
	bne.w outputView
	movea.l a5, a1
	adda.l d7, a1
	jsr payloads.outputLabel
	bne.w bad
	movea.l a2, a0
	move.l a1, d4
	sub.l a0, d4
outputView
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a0)
	beq.w selectedOutput
	cmpi.b #21, source.LayoutRecord.Opcode(a0)
	bne.w next
selectedOutput
	moveq #0, d5
	move.b 5(a0), d5
	beq.w bad
	cmpi.w #source.SECTION_CAPACITY, d5
	bhi.w bad
	move.l d5, d0
	add.l d0, d0
	addq.l #8, d0
	cmp.l d4, d0
	bhs.w bad
	lea 6(a0), a2
	moveq #0, d6
selection
	moveq #0, d1
	move.w (a2), d1
	bsr.w flatSlot
	bmi.w bad
	btst d0, d6
	bne.w bad
	bset d0, d6
	move.w d0, (a2)+
	subq.w #1, d5
	bne.w selection
next
	adda.l d7, a5
	bra.w record
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolveOutputs

; A0=section state. Begin one global layout traversal. No record is borrowed.
; D0/CCR=status; other registers preserved.
beginResolution	.block
	move.l a4, -(sp)
	movea.l a0, a4
	clr.w State.Active(a4)
	clr.l State.Declared(a4)
	clr.w State.OutputSeen(a4)
	clr.l State.LogicalDeclared(a4)
	clr.l State.ConcreteDeclared(a4)
	clr.w State.MapLogical(a4)
	clr.w State.MapConcrete(a4)
	movea.l (sp)+, a4
	moveq #0, d0
	rts
	.bend  ; beginResolution

; A0=mutable whole-record batch,D0=bytes,A1=scope,A2=section state.
; Carry open-section/declaration state across batches; retain no batch pointers.
; D0/CCR=status; other registers preserved.
resolveBatch	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	movea.l a2, a4
	movea.l a0, a3
	adda.l d0, a3
record
	cmpa.l a3, a5
	beq.w good
	bhi.w bad
	moveq #0, d7
	move.b (a5), d7
	addq.w #1, d7
	cmpi.w #4, d7
	blo.w bad
	move.l a3, d0
	sub.l a5, d0
	cmp.l d0, d7
	bhi.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a5)
	beq.w next
	cmpi.w #5, d7
	blo.w bad
	moveq #0, d0
	move.b source.LayoutRecord.Opcode(a5), d0
	cmpi.w #source.LAYOUT_LABELED_OUTPUT, d0
	beq.w labeledOutput
	cmpi.w #source.LAYOUT_HUNK_OUTPUT, d0
	beq.w output
	cmpi.w #source.LAYOUT_SECTION_END, d0
	beq.w close
	cmpi.w #source.LAYOUT_PENDING_CONCRETE, d0
	beq.w concrete
	; Module carriers already own normalized geometry. Traverse their opens
	; through the same declaration checks as pending source sections, so the
	; matching end record and following source share one active-section state.
	cmpi.w #source.LAYOUT_CONCRETE_SECTION, d0
	beq.w concrete
	cmpi.w #source.LAYOUT_PENDING_LOGICAL, d0
	beq.w logical
	cmpi.w #source.LAYOUT_PLACE, d0
	beq.w place
	cmpi.w #source.LAYOUT_PACK, d0
	beq.w pack
	bra.w next
labeledOutput
	movea.l a5, a0
	movea.l a5, a1
	adda.l d7, a1
	jsr payloads.outputLabel
	bne.w bad
	cmpi.b #source.LAYOUT_HUNK_OUTPUT, source.LayoutRecord.Opcode(a2)
	bne.w next
output
	move.w #1, State.OutputSeen(a4)
	bra.w next
close
	tst.w State.Active(a4)
	beq.w bad
	clr.w State.Active(a4)
	bra.w next
concrete
	cmpi.w #source.CONCRETE_SECTION_BYTES, d7
	bne.w bad
	moveq #2, d5
	move.l source.ConcreteSection.Alignment(a5), State.PendingAlign(a4)
	bra.w section
logical
	cmpi.w #source.LOGICAL_SECTION_BYTES, d7
	bne.w bad
	moveq #1, d5
	move.l source.LogicalSection.Alignment(a5), State.PendingAlign(a4)
section
	tst.w State.Active(a4)
	bne.w bad
	bsr.w sourceIdentity
	bne.w bad
	moveq #0, d4
	move.b source.ConcreteSection.Kind(a5), d4
	move.l d7, -(sp)
	moveq #0, d7
	move.b source.ConcreteSection.Slot(a5), d7
	bsr.w classifySection
	move.l (sp)+, d7
	tst.l d0
	bne.w bad
	bra.w next
pack
	tst.w State.Active(a4)
	bne.w bad
	cmpi.w #source.PACK_PREFIX_BYTES+1, d7
	blo.w bad
	moveq #0, d3
	move.b source.PackRecord.Count(a5), d3
	beq.w bad
	cmpi.w #source.PLACEMENT_CAPACITY, d3
	bhi.w bad
	move.l d3, d0
	addq.l #source.PACK_PREFIX_BYTES, d0
	cmp.l d7, d0
	bne.w bad
	lea source.PackRecord.Sections(a5), a2
packSlot
	moveq #0, d0
	move.b (a2)+, d0
	bsr.w identityForSlot
	bne.w bad
	subq.w #1, d3
	bne.w packSlot
	bra.w next
place
	cmpi.w #source.PLACE_RECORD_BYTES, d7
	bne.w bad
	tst.w State.Active(a4)
	bne.w bad
	moveq #0, d0
	move.b source.PlaceRecord.Section(a5), d0
	bsr.w identityForSlot
	bne.w bad
next
	adda.l d7, a5
	bra.w record
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; resolveBatch

; A0=section state. Seal after the last batch; a batch boundary is not EOF.
; D0/CCR=status; other registers preserved.
finishResolution	.block
	tst.w State.Active(a0)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; finishResolution
	.priv
; A5=section recipe,A4=section state. D6=owned source ID,D0/CCR=status.
sourceIdentity	.block
	moveq #0, d0
	move.b source.ConcreteSection.Slot(a5), d0
	bra.w identityForSlot
	.bend  ; sourceIdentity
; D0=slot,A4=state,A6=scope. D6=source ID,D0/CCR=status; D1 scratch.
identityForSlot	.block
	cmp.w State.SlotCount(a4), d0
	bhs.w bad
	add.w d0, d0
	moveq #0, d6
	move.l a0, -(sp)
	lea SLOT_NAMES(a4), a0
	move.w 0(a0, d0.w), d6
	movea.l (sp)+, a0
	move.l d6, d1
	sub.w layout.State.Base(a6), d1
	bcs.w bad
	cmp.w layout.State.Count(a6), d1
	bhs.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; identityForSlot
	.pub

; A0=section State,A1=scope,D0=literal identity. D1=matching exact-slot mask.
; Shared folded logical-name comparison; no allocation or retained spelling.
; D0/CCR=status; other registers preserved.
matchingSlots	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a1, a6
	move.l d0, d5
	cmpi.w #source.SECTION_CAPACITY, State.SlotCount(a4)
	bhi.w bad
	moveq #0, d7
	moveq #0, d6
	lea SLOT_NAMES(a4), a2
next
	cmp.w State.SlotCount(a4), d7
	bhs.w good
	moveq #0, d0
	move.w (a2)+, d0
	move.l d5, d1
	bsr.w sameName
	bne.w advance
	bset d7, d6
advance
	addq.l #1, d7
	bra.w next
good
	move.l d6, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; matchingSlots

; A0=section state. Resolve region references after all declarations; a mapped
; case also requires both named sections by completion.
finish	.block
	movem.l d1, -(sp)
	move.w State.RegionReferenced(a0), d1
	and.w State.RegionDeclared(a0), d1
	cmp.w State.RegionReferenced(a0), d1
	bne.w bad
	tst.w State.Seeded(a0)
	bne.w bad
	tst.w State.OutputSeen(a0)
	beq.w maps
	move.l State.Selected(a0), d1
	and.l State.Declared(a0), d1
	cmp.l State.Selected(a0), d1
	bne.w bad
	bra.w good
maps
	move.w State.MapCount(a0), d1
	bne.w mappedDeclarations
	; Standalone logical sections need no concrete alias. Their sentinel
	; destination remains subject to the runtime output-mode checks.
	bra.w good
mappedDeclarations
	moveq #1, d0
	lsl.w d1, d0
	subq.w #1, d0
	move.w State.MapLogical(a0), d1
	and.w State.MapConcrete(a0), d1
	cmp.w d0, d1
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; finish

	.priv
; D1=section name,A4=section state,A6=scope state. Return its shared
; geometry slot or -1. Logical aliases select their concrete destination.
; References never create sections or change declaration order.
flatSlot	.block
	movem.l d1-d5/a0, -(sp)
	moveq #0, d5
	move.w d1, d5
	cmp.w State.SlotCount(a4), d5
	bhs.w missing
	move.l State.LogicalDeclared(a4), d0
	btst d5, d0
	beq.w lookup
	move.l d5, d0
	add.l d0, d0
	lea SLOT_NAMES(a4), a0
	moveq #0, d3
	move.w 0(a0, d0.l), d3
	moveq #0, d4
mapSlot
	cmp.w State.MapCount(a4), d4
	bhs.w lookup
	move.l d4, d0
	lsl.l #3, d0
	lea MAPS(a4), a0
	adda.l d0, a0
	moveq #0, d0
	move.w Map.Logical(a0), d0
	move.w d3, d1
	bsr.w sameName
	bne.w nextMap
	move.w Map.Concrete(a0), d5
	bra.w lookup
nextMap
	addq.l #1, d4
	bra.w mapSlot
lookup
	cmp.w State.SlotCount(a4), d5
	bhs.w missing
	move.l State.Declared(a4), d0
	btst d5, d0
	beq.w missing
	move.l d5, d0
	bra.w done
missing
	moveq #-1, d0
done
	movem.l (sp)+, d1-d5/a0
	tst.l d0
	rts
	.bend  ; flatSlot

; D1=source ID,A4=section state,A6=scope state. D0=slot, or -1 when full.
; Preserve all other registers.
slot	.block
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w internExact
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; slot

; D1=source ID,A4=section state,A6=scope state. Mark one opened section.
; Reopening a section is valid; return its slot or -1 for a full table.
declareSlot	.block
	movem.l d1-d2, -(sp)
	bsr.w slot
	bmi.w declareDone
	move.l State.Declared(a4), d2
	bset d0, d2
	move.l d2, State.Declared(a4)
declareDone
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; declareSlot

	.include "geometry_name_bank.i"
	.include "geometry_name_export.i"

; A2=name token,A3=end,A4=section state,A6=scope. D1=literal source ID;
; A2 advances. Other registers preserved; D0/CCR=status.
; Explicit dotted spellings retain their complete lexical identity; acquisition
; member/field roles are not section names.
name	.block
	movem.l d2-d3/a0-a1/a5, -(sp)
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	blo.w bad
	cmpi.b #1, (a2)
	bhi.w bad
	cmpi.b #source.QUALIFIED_NAME_QUALIFIER, source.NameToken.Qualifier(a2)
	bhi.w bad
	moveq #0, d1
	move.w source.NameToken.Id(a2), d1
	bsr.w literalOccurrence
	bne.w bad
	movea.l a1, a0
	move.l d2, d0
	tst.l State.OutputLexical(a4)
	bne.w bindLiteral
	tst.b source.NameToken.Qualifier(a2)
	bne.w bindLiteral
	; Bare occurrences select their final lexical component even when the
	; identity was first created by an explicit dotted spelling.
	move.l d2, d3
component
	cmpi.b #'.', (a1)+
	bne.w nextByte
	movea.l a1, a0
	move.l d3, d0
	subq.l #1, d0
nextByte
	subq.l #1, d3
	bne.w component
bindLiteral
	bsr.w stashExact
	bne.w bad
	lea NAME_TEXT(a4), a0
	move.l NAME_LENGTH(a4), d0
	tst.l d0
	beq.w bad
	movea.l State.NameBinder(a4), a5
	move.l a5, d3
	beq.w bad
	movea.l a6, a1
	jsr (a5)
	bne.w bad
	addq.l #source.NAME_TOKEN_BYTES, a2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a0-a1/a5
	tst.l d0
	rts
	.bend  ; name

; D1=source ID,A0=lowercase word,D0=length,A6=scope state.
; A2 follows the name token. Grammar words must be bare source spellings,
; even when an explicit dotted occurrence shares an existing lexical identity.
; Compare its normalized literal spelling and preserve inputs except D0.
matches	.block
	movem.l d1-d4/a0-a3, -(sp)
	tst.b source.NameToken.Qualifier-source.NAME_TOKEN_BYTES(a2)
	bne.w no
	move.l d0, d4
	movea.l a0, a3
	bsr.w spelling
	bne.w no
	cmp.l d4, d2
	bne.w no
character
	moveq #0, d3
	move.b (a1)+, d3
	bsr.w fold
	cmp.b (a3)+, d3
	bne.w no
	subq.l #1, d2
	bne.w character
	moveq #0, d0
	bra.w matched
no
	moveq #1, d0
matched
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; matches

; D0,D1=literal source IDs,A6=scope state. D0/CCR=zero for equal names.
sameName	.block
	movem.l d1-d5/a0-a3, -(sp)
	move.l d1, d5
	move.l d0, d1
	bsr.w spelling
	bne.w different
	lea LexicalOtherName, a3
	move.l d2, d4
	move.l d2, d3
copyName
	move.b (a1)+, (a3)+
	subq.l #1, d3
	bne.w copyName
	lea LexicalOtherName, a3
	move.l d5, d1
	bsr.w spelling
	bne.w different
	cmp.l d4, d2
	bne.w different
	movea.l a1, a2
compare
	moveq #0, d3
	move.b (a3)+, d3
	bsr.w fold
	move.l d3, d5
	moveq #0, d3
	move.b (a2)+, d3
	bsr.w fold
	cmp.b d5, d3
	bne.w different
	subq.l #1, d4
	bne.w compare
	moveq #0, d0
	bra.w compared
different
	moveq #1, d0
compared
	movem.l (sp)+, d1-d5/a0-a3
	tst.l d0
	rts
	.bend  ; sameName

; D1=source ID,A6=scope state. A1=complete spelling,D2=length,D0/CCR=status.
spelling	.block
	sub.w layout.State.Base(a6), d1
	bcs.w bad
	cmp.w layout.State.Count(a6), d1
	bhs.w bad
	move.l a0, -(sp)
	move.l d1, d0
	movem.l a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	movem.l (sp)+, a0-a1
	lea LexicalEntry, a1
	movea.l (sp)+, a0
	bne.w bad
	moveq #0, d2
	move.w names.Entry.Length(a1), d2
	tst.l d2
	beq.w bad
	moveq #0, d1
	move.l names.Entry.Name(a1), d1
	move.l a0, -(sp)
	move.l d1, d0
	moveq #0, d1
	move.w names.Entry.Length(a1), d1
	lea layout.LEXICAL_STATE(a6), a0
	lea LexicalName, a1
	jsr lexical.copyName
	movea.l (sp)+, a0
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; spelling

; D3=ASCII byte. Fold A-Z; no other case mapping is part of source names.
fold	.block
	cmpi.b #'A', d3
	blo.w done
	cmpi.b #'Z', d3
	bhi.w done
	addi.b #32, d3
done
	rts
	.bend  ; fold

	.include "placement.i"

SwitchWord	.byte "autoclose"
LogicalWord	.byte "logical"
MemoryWord	.byte "memory"
AnyWord	.byte "any"
ChipWord	.byte "chip"
FastWord	.byte "fast"
AlignWord	.byte "align"
KindWord	.byte "kind"
CodeWord	.byte "code"
DataWord	.byte "data"
BssWord	.byte "bss"
InWord	.byte "in"
MapWord	.byte "map"
	.align 2  ; keep the next module's instructions word-aligned
	.endsection
	.section bss, kind=bss
; Accessor scratch is consumed before any callback; no Entry view escapes.
LexicalEntry	.res byte, names.ENTRY_BYTES
LexicalName	.res byte, names.NAME_BYTES
LexicalOtherName	.res byte, names.NAME_BYTES
	.endsection
	.endmodule
