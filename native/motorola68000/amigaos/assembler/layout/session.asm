; Sizing lifecycle metadata. Persist source cursors as offsets.
; @opforge-owner: opforge.assembler.layout.session
	.module opforge.assembler.layout.session
	.cpu 68020
	.pub
BEGIN = 1
ADVANCE = 2
FINISH = 3
EMIT = 4
RELEASE = 5
BEGIN_GROWING = 6
PUBLISH = 7
IDLE = 0
SIZING = 1
SIZED = 2
EMITTED = 3
ADVANCED = 0
FRONTIER = 1
TERMINATED = 2
GROWING_FLAT = 1
GROWING_SECTION = 2
State	.struct
Frame	.long ?
Base	.long ?
Bytes	.long ?
Context	.long ?
InitialPackage	.long ?
ActivePackage	.long ?
SwitchPackage	.long ?
Count	.long ?
Values	.long ?
Defined	.long ?
SectionIds	.long ?
Owner	.long ?
MemberKeys	.long ?
ModuleStarts	.long ?
ModuleCount	.long ?
OutputRecords	.long ?
PendingSourceSelection	.long ?  ; frozen semantic discovery facet, independent of allocator
DeclarationObserver	.long ?  ; optional frozen source-declaration observation callback
SymbolRows	.long ?  ; optional frozen selected output observer
Listing	.long ?  ; optional frozen listing-row owner
Acquisition	.long ?  ; optional guard transcript owner
AcquisitionPlace	.long ?  ; optional captured placement proof
DecisionCursor	.long ?
AsciiName	.word ?
PetsciiName	.word ?
Cursor	.long ?
Published	.long ?
Budget	.long ?
Unlimited	.word ?
Ended	.word ?
Pass	.word ?
Sweep	.word ?
Selection	.word ?
Operation	.word ?
Phase	.word ?
Result	.word ?
Growing	.word ?
.endstruct
STATE_BYTES = State.Growing+2
	.endmodule
