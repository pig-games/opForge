; Shared Native assembly request, result, and observer contracts.
	.module opforge.assembler.api
	.cpu 68020
	.pub
OK = 0
INVALID_REQUEST = 1
BUSY = 2
FAILED = 3

MODE_MANIFEST = 0
MODE_SOURCE = 1
MODE_DISCOVERY = 2
OUTPUT_AUTO = 0
OUTPUT_BINARY = 1
OUTPUT_HUNK = 2
OUTPUT_SOURCE = 3
OUTPUT_HEX = 4
OUTPUT_SREC = 5
OUTPUT_OBJECT = 6

FAILURE_SYSTEM = 1
FAILURE_PACKAGE = 2
FAILURE_PREPARATION = 3
FAILURE_ASSEMBLY = 4
FAILURE_OUTPUT = 5
FAILURE_WARNINGS = 6
FAILURE_CAPTURE = 7

; A progress callback takes A0=context, A1=NUL label on entry (zero on exit),
; A2=borrowed DOS base, D0=event, D1=scope. It has no result.
BUILD = 0
MODULE = 1
PREPARING = 0
PROCESSING = 1
REUSED = 2
LINKING = 3
FINISHED = 4
PROGRESS_FAILED = 5
ASSEMBLED = 6
DEFERRED = 7
LINKED = 8
PREPARED = 9
; INCREMENTAL is a build event with A1 pointing at the borrowed Result.
INCREMENTAL = 10

; Diagnostic callback: A0=context, A1=borrowed bytes, A2=borrowed DOS base,
; D0=length. Return D0=0 after consuming the bytes, nonzero on sink failure.
; Callbacks preserve D2-D7/A2-A6. Copy borrowed values before retaining them.
Result	.struct
Status	.long ?
Reason	.long ?  ; FAILURE_* for FAILED, zero otherwise
Source	.long ?  ; one-based source ordinal, zero if unknown
Line	.long ?  ; one-based source line, zero if unknown
Reused	.long ?  ; incremental module hits for the final attempt
Rebuilt	.long ?  ; incremental module builds for the final attempt
	.endstruct
RESULT_BYTES = Result.Rebuilt+4
Request	.struct
PackagePath	.long ?
SourcePath	.long ?
OutputPath	.long ?
Mode	.word ?  ; MODE_*
OutputKind	.word ?  ; OUTPUT_*
ModuleRoots	.long ?
ModuleCount	.long ?
IncludeRoots	.long ?
IncludeCount	.long ?
Catalog	.long ?
CatalogBytes	.long ?
Cpu	.long ?
Dialect	.long ?
PackageRoot	.long ?
StartSet	.word ?
Start	.long ?
OutputBase	.long ?  ; input basename, independent of source selection
OutputDefault	.word ?  ; output filename was omitted
WarningsAsErrors	.word ?
CaptureDirectory	.long ?  ; optional disk-backed capture scratch directory
ReferenceModules	.word ?
Syntax	.word ?  ; source profile ID, zero selects the built-in notation
IncrementalDirectory	.long ?
Rebuild	.word ?
Aliases	.word ?  ; explicitly enabled profile aliases
ListPath	.long ?  ; optional name; an empty string selects the default
Defines	.long ?  ; borrowed NUL-terminated argument vector
DefineBytes	.long ?
Context	.long ?
Progress	.long ?
Diagnostic	.long ?
	.endstruct
REQUEST_BYTES = Request.Diagnostic+4
	.endmodule
