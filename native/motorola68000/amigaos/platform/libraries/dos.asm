; DOS library vectors, file modes and public structure layouts.
; @opforge-owner: amigaos.dos
	.module amigaos.dos
	.pub
OPEN = -30
CLOSE = -36
READ = -42
WRITE = -48
OUTPUT = -60
LOCK = -84
UNLOCK = -90
EXAMINE = -102
EX_NEXT = -108
IOERR = -132
DATE_STAMP = -192
PUT_STR = -948
SEEK = -66
DELETE = -72
RENAME = -78
CREATE_DIR = -120
GET_ARG_STR = -534
NAME_FROM_LOCK = -402
GET_PROGRAM_NAME = -576
GET_PROGRAM_DIR = -600
MODE_OLD_FILE = 1005
MODE_NEW_FILE = 1006
READ_LOCK = -2
SEEK_START = -1
SEEK_END = 1
OBJECT_NOT_FOUND = 205
NO_MORE_ENTRIES = 232
FIB_ALIGNMENT = 4
PROCESS_ERROR_OUTPUT = 224
PROCESS_OUTPUT = 160

Fib	.struct
DiskKey	.long ?
EntryType	.long ?
Name	.res 108
Protection	.long ?
Type	.long ?
Bytes	.long ?
Blocks	.long ?
Days	.long ?
Minutes	.long ?
Ticks	.long ?
Comment	.res 80
OwnerUid	.word ?
OwnerGid	.word ?
Reserved	.res 32
	.endstruct
FIB_BYTES = Fib.Reserved+32

DateStamp	.struct
Days	.long ?
Minutes	.long ?
Ticks	.long ?
	.endstruct
DATE_STAMP_BYTES = DateStamp.Ticks+4

libraryName	.segment
	.byte "dos.library", 0
	.endsegment
	.section library_bases, kind=bss
Base	.res long, 1  ; caller stores the open library or device base
	.endsection
	.endmodule
