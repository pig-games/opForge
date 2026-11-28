; Exec library vectors, base fields and inline library calls.
; @opforge-owner: amigaos.exec
	.module amigaos.exec
	.pub
ALLOC_MEM = -198
FREE_MEM = -210
AVAIL_MEM = -216
OPEN_LIBRARY = -552
CLOSE_LIBRARY = -414
OPEN_DEVICE = -444
CLOSE_DEVICE = -450
CREATE_IO_REQUEST = -654
DELETE_IO_REQUEST = -660
CREATE_MSG_PORT = -666
DELETE_MSG_PORT = -672
BASE_ADDRESS = 4
BASE = BASE_ADDRESS; address holding ExecBase
FIND_TASK = -294
FORBID = -132
GET_MSG = -372
REPLY_MSG = -378
WAIT_PORT = -384
MEMF_PUBLIC = 1
MEMF_FAST = 4
MEMF_CLEAR = $10000
ATTN_FLAGS = 296
IO_DEVICE = 20
LIB_VERSION = 20
LIB_REVISION = 22

; D0=bytes, D1=memory flags. Returns D0=allocated address or zero.
allocMem	.segment
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	jsr amigaos.exec.ALLOC_MEM(a6)
	.endsegment

; A1=allocated address, D0=bytes. A6 is set to ExecBase.
freeMem	.segment
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	jsr amigaos.exec.FREE_MEM(a6)
	.endsegment

; Omitted lib/version use A1/D0. Returns D0=library base or zero.
; A6 is set to ExecBase. Scratch registers and CCR follow the Exec ABI.
openLibrary	.segment lib="", version=-1, revision=-1
	.if .len(.lib)
	.block
	lea libraryName(pc), a1
	bra.w nameReady
libraryName
	.if .len(.split(.lib, ".")) == 1 && .len(.split(.lib, ":")) == 1 && .len(.split(.lib, "/")) == 1
	.text .lib
	.null ".library"
	.else
	.null .lib
	.endif
	.align 2
nameReady
	.bend
	.endif
	.if .version != -1
	move.l #.version, d0
	.endif
	.if .revision != -1
	move.l d0, -(sp)
	.endif
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	jsr amigaos.exec.OPEN_LIBRARY(a6)
	.if .revision != -1
	.block
	move.l (sp)+, d1
	tst.l d0
	beq.w verified
	movea.l d0, a0
	cmp.w amigaos.exec.LIB_VERSION(a0), d1
	blo.w verified
	bhi.w tooOld
	cmpi.w #.revision, amigaos.exec.LIB_REVISION(a0)
	bhs.w verified
tooOld
	movea.l d0, a1
	jsr amigaos.exec.CLOSE_LIBRARY(a6)
	moveq #0, d0
verified
	.bend
	.endif
	.endsegment

; A1=previously opened library. A6 is set to ExecBase.
; Scratch registers and CCR follow the Exec ABI.
closeLibrary	.segment
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	jsr amigaos.exec.CLOSE_LIBRARY(a6)
	.endsegment
	.endmodule
