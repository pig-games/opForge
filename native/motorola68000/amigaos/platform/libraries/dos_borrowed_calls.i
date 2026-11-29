; DOS vector calls with the base already in A6 and arguments in their ABI registers.
; See dos_calls.i for argument and result conventions.
open	.segment
	jsr amigaos.dos.interface.OPEN(a6)
	.endsegment

close	.segment
	jsr amigaos.dos.interface.CLOSE(a6)
	.endsegment

read	.segment
	jsr amigaos.dos.interface.READ(a6)
	.endsegment

write	.segment
	jsr amigaos.dos.interface.WRITE(a6)
	.endsegment

output	.segment
	jsr amigaos.dos.interface.OUTPUT(a6)
	.endsegment

seek	.segment
	jsr amigaos.dos.interface.SEEK(a6)
	.endsegment

deleteFile	.segment
	jsr amigaos.dos.interface.DELETE(a6)
	.endsegment

rename	.segment oldName=d1, newName=d2
	.if ".{oldName}" != "d1"
	move.l .oldName, d1
	.endif
	.if ".{newName}" != "d2"
	move.l .newName, d2
	.endif
	jsr amigaos.dos.interface.RENAME(a6)
	.endsegment

lock	.segment
	jsr amigaos.dos.interface.LOCK(a6)
	.endsegment

unLock	.segment
	jsr amigaos.dos.interface.UNLOCK(a6)
	.endsegment

examine	.segment
	jsr amigaos.dos.interface.EXAMINE(a6)
	.endsegment

exNext	.segment
	jsr amigaos.dos.interface.EX_NEXT(a6)
	.endsegment

ioErr	.segment
	jsr amigaos.dos.interface.IOERR(a6)
	.endsegment

dateStamp	.segment
	jsr amigaos.dos.interface.DATE_STAMP(a6)
	.endsegment

putStr	.segment
	jsr amigaos.dos.interface.PUT_STR(a6)
	.endsegment

createDir	.segment
	jsr amigaos.dos.interface.CREATE_DIR(a6)
	.endsegment

getArgStr	.segment
	jsr amigaos.dos.interface.GET_ARG_STR(a6)
	.endsegment

nameFromLock	.segment
	jsr amigaos.dos.interface.NAME_FROM_LOCK(a6)
	.endsegment

getProgramName	.segment
	jsr amigaos.dos.interface.GET_PROGRAM_NAME(a6)
	.endsegment

getProgramDir	.segment
	jsr amigaos.dos.interface.GET_PROGRAM_DIR(a6)
	.endsegment
