; Exec library vectors, base fields and inline library calls.
; @opforge-owner: amigaos.exec
	.module amigaos.exec
	.pub
ALLOC_MEM = -198
FREE_MEM = -210
AVAIL_MEM = -216
COPY_MEM = -624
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
PERMIT = -138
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

; Argument operands load in signature order, then A6. Omitted arguments use ABI registers.
; Use base=a6 when ExecBase is already in A6. Results and clobbers follow the Exec ABI.

; D0=bytes, D1=memory flags. Returns D0=allocated address or zero.
allocMem	.segment bytes=d0, flags=d1, base=default
	.if ".{bytes}" != "d0"
	move.l .bytes, d0
	.endif
	.if ".{flags}" != "d1"
	move.l .flags, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.ALLOC_MEM(a6)
	.endsegment

; A1=allocated address, D0=bytes. No result.
freeMem	.segment address=a1, bytes=d0, base=default
	.if ".{address}" != "a1"
	movea.l .address, a1
	.endif
	.if ".{bytes}" != "d0"
	move.l .bytes, d0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.FREE_MEM(a6)
	.endsegment

; D1=memory flags. Returns D0=free bytes matching those flags.
availMem	.segment flags=d1, base=default
	.if ".{flags}" != "d1"
	move.l .flags, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.AVAIL_MEM(a6)
	.endsegment

; A0=source, A1=disjoint destination, D0=byte count. No result.
copyMem	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.COPY_MEM(a6)
	.endsegment

; Omitted lib/version use A1/D0. Returns D0=library base or zero.
; Scratch registers and CCR follow the Exec ABI.
openLibrary	.segment lib="", version=-1, revision=-1, base=default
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
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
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

; A1=opened library base. No result.
closeLibrary	.segment library=a1, base=default
	.if ".{library}" != "a1"
	movea.l .library, a1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.CLOSE_LIBRARY(a6)
	.endsegment

; Returns D0=new message port or zero (V36+).
createMsgPort	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.CREATE_MSG_PORT(a6)
	.endsegment

; A0=port created by CreateMsgPort. No result (V36+).
deleteMsgPort	.segment port=a0, base=default
	.if ".{port}" != "a0"
	movea.l .port, a0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.DELETE_MSG_PORT(a6)
	.endsegment

; A0=reply port, D0=request size. Returns D0=new request or zero (V36+).
createIORequest	.segment replyPort=a0, bytes=d0, base=default
	.if ".{replyPort}" != "a0"
	movea.l .replyPort, a0
	.endif
	.if ".{bytes}" != "d0"
	move.l .bytes, d0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.CREATE_IO_REQUEST(a6)
	.endsegment

; A0=request created by CreateIORequest. No result (V36+).
deleteIORequest	.segment request=a0, base=default
	.if ".{request}" != "a0"
	movea.l .request, a0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.DELETE_IO_REQUEST(a6)
	.endsegment

; A0=NUL-terminated name, D0=unit, A1=I/O request, D1=flags. Returns D0=error, zero on success.
openDevice	.segment name=a0, unit=d0, request=a1, flags=d1, base=default
	.if ".{name}" != "a0"
	movea.l .name, a0
	.endif
	.if ".{unit}" != "d0"
	move.l .unit, d0
	.endif
	.if ".{request}" != "a1"
	movea.l .request, a1
	.endif
	.if ".{flags}" != "d1"
	move.l .flags, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.OPEN_DEVICE(a6)
	.endsegment

; A1=I/O request from a successful OpenDevice. No result.
closeDevice	.segment request=a1, base=default
	.if ".{request}" != "a1"
	movea.l .request, a1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.CLOSE_DEVICE(a6)
	.endsegment

; A1=name address or zero for current task. Returns D0=task or zero.
findTask	.segment name=a1, base=default
	.if ".{name}" != "a1"
	movea.l .name, a1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.FIND_TASK(a6)
	.endsegment

; Suspend task rescheduling until a matching Permit or a wait. No result.
forbid	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.FORBID(a6)
	.endsegment

; Balance a preceding Forbid. No result.
permit	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.PERMIT(a6)
	.endsegment

; A0=port. Removes and returns the first message in D0, or zero.
getMsg	.segment port=a0, base=default
	.if ".{port}" != "a0"
	movea.l .port, a0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.GET_MSG(a6)
	.endsegment

; A1=message. Sends it to its reply port. No result.
replyMsg	.segment message=a1, base=default
	.if ".{message}" != "a1"
	movea.l .message, a1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.REPLY_MSG(a6)
	.endsegment

; A0=port. Waits for and returns the first queued message in D0 without removing it.
waitPort	.segment port=a0, base=default
	.if ".{port}" != "a0"
	movea.l .port, a0
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.exec.BASE_ADDRESS.w, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.exec.WAIT_PORT(a6)
	.endsegment
	.endmodule
