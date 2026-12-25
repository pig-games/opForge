; Inline DOS function calls through the caller-owned base in A6.
; Arguments are raw source operands, defaulting to their ABI registers.
; Arguments load in ABI order. Callers must avoid destructive operand overlap.
; Each call clobbers D0/D1/A0/A1 per the library ABI and leaves CCR unspecified.
; Explicit argument loads also overwrite their destination registers.
; BPTR handles and locks are passed unchanged; string/buffer parameters are addresses.

; D0=file BPTR, zero on failure.
; Inputs: D1=name, D2=accessMode.
open	.segment name=d1, accessMode=d2
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{accessMode}" != "d2"
	move.l .accessMode, d2
	.endif
	jsr amigaos.dos.interface.OPEN(a6)
	.endsegment

; D0=success boolean (V36+); the handle is consumed even on failure.
; Inputs: D1=file.
close	.segment file=d1
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	jsr amigaos.dos.interface.CLOSE(a6)
	.endsegment

; D0=bytes read, zero at EOF, -1 on error; writes buffer.
; Inputs: D1=file, D2=buffer, D3=length.
read	.segment file=d1, buffer=d2, length=d3
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	jsr amigaos.dos.interface.READ(a6)
	.endsegment

; D0=bytes written (possibly short), -1 on error.
; Inputs: D1=file, D2=buffer, D3=length.
write	.segment file=d1, buffer=d2, length=d3
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	jsr amigaos.dos.interface.WRITE(a6)
	.endsegment

; D0=borrowed output handle BPTR or zero; do not close it.
output	.segment
	jsr amigaos.dos.interface.OUTPUT(a6)
	.endsegment

; D0=old file position, -1 on error.
; Inputs: D1=file, D2=position, D3=mode.
seek	.segment file=d1, position=d2, mode=d3
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{position}" != "d2"
	move.l .position, d2
	.endif
	.if ".{mode}" != "d3"
	move.l .mode, d3
	.endif
	jsr amigaos.dos.interface.SEEK(a6)
	.endsegment

; D0=success boolean, zero on failure.
; Inputs: D1=name.
deleteFile	.segment name=d1
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	jsr amigaos.dos.interface.DELETE(a6)
	.endsegment

; D0=success boolean, zero on failure.
; Inputs: D1=oldName, D2=newName.
rename	.segment oldName=d1, newName=d2
	.if ".{oldName}" != "d1"
	move.l .oldName, d1
	.endif
	.if ".{newName}" != "d2"
	move.l .newName, d2
	.endif
	jsr amigaos.dos.interface.RENAME(a6)
	.endsegment

; D0=lock BPTR, zero on failure.
; Inputs: D1=name, D2=accessMode.
lock	.segment name=d1, accessMode=d2
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{accessMode}" != "d2"
	move.l .accessMode, d2
	.endif
	jsr amigaos.dos.interface.LOCK(a6)
	.endsegment

; D0=LOCK_SAME for two locks on the same object (V36+).
; Inputs: D1=first shared lock, D2=second shared lock.
sameLock	.segment first=d1, second=d2
	.if ".{first}" != "d1"
	move.l .first, d1
	.endif
	.if ".{second}" != "d2"
	move.l .second, d2
	.endif
	jsr amigaos.dos.interface.SAME_LOCK(a6)
	.endsegment

; No result; releases the lock BPTR (zero is harmless).
; Inputs: D1=lock.
unLock	.segment lock=d1
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	jsr amigaos.dos.interface.UNLOCK(a6)
	.endsegment

; D0=success boolean; writes a caller-owned, four-byte-aligned FileInfoBlock.
; Inputs: D1=lock, D2=infoBlock.
examine	.segment lock=d1, infoBlock=d2
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{infoBlock}" != "d2"
	move.l .infoBlock, d2
	.endif
	jsr amigaos.dos.interface.EXAMINE(a6)
	.endsegment

; D0=success boolean; updates the same four-byte-aligned FileInfoBlock.
; Inputs: D1=lock, D2=infoBlock.
exNext	.segment lock=d1, infoBlock=d2
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{infoBlock}" != "d2"
	move.l .infoBlock, d2
	.endif
	jsr amigaos.dos.interface.EX_NEXT(a6)
	.endsegment

; D0=secondary result/error from the preceding DOS operation.
ioErr	.segment
	jsr amigaos.dos.interface.IOERR(a6)
	.endsegment

; D0=ds address; fills the caller-owned DateStamp structure.
; Inputs: D1=ds.
dateStamp	.segment ds=d1
	.if ".{ds}" != "d1"
	move.l .ds, d1
	.endif
	jsr amigaos.dos.interface.DATE_STAMP(a6)
	.endsegment

; D0=0 on success, -1 on error; writes buffered default output (V36+).
; Inputs: D1=str.
putStr	.segment str=d1
	.if ".{str}" != "d1"
	move.l .str, d1
	.endif
	jsr amigaos.dos.interface.PUT_STR(a6)
	.endsegment

; D0=owned exclusive lock BPTR, zero on failure.
; Inputs: D1=name.
createDir	.segment name=d1
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	jsr amigaos.dos.interface.CREATE_DIR(a6)
	.endsegment

; D0=borrowed argument string address (V36+).
getArgStr	.segment
	jsr amigaos.dos.interface.GET_ARG_STR(a6)
	.endsegment

; D0=variable length (V36) or bytes copied (V37+), -1 on failure.
; Inputs: D1=name, D2=buffer, D3=length, D4=flags.
getVar	.segment name=d1, buffer=d2, length=d3, flags=d4
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	.if ".{flags}" != "d4"
	move.l .flags, d4
	.endif
	jsr amigaos.dos.interface.GET_VAR(a6)
	.endsegment

; D0=success boolean; writes at most length bytes to buffer (V36+).
; Inputs: D1=lock, D2=buffer, D3=length.
nameFromLock	.segment lock=d1, buffer=d2, length=d3
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	jsr amigaos.dos.interface.NAME_FROM_LOCK(a6)
	.endsegment

; D0=success boolean; writes the program name to buffer (V36+).
; Inputs: D1=buffer, D2=length.
getProgramName	.segment buffer=d1, length=d2
	.if ".{buffer}" != "d1"
	move.l .buffer, d1
	.endif
	.if ".{length}" != "d2"
	move.l .length, d2
	.endif
	jsr amigaos.dos.interface.GET_PROGRAM_NAME(a6)
	.endsegment

; D0=borrowed program directory lock BPTR or zero; do not unlock it (V36+).
getProgramDir	.segment
	jsr amigaos.dos.interface.GET_PROGRAM_DIR(a6)
	.endsegment
