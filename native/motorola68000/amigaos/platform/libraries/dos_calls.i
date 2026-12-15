; Inline DOS function calls. Register/result conventions follow dos.library autodocs.
; https://developer.amigaos3.net/autodocs/dos.library/
; Arguments are raw source operands, defaulting to their ABI registers.
; Arguments load in ABI order, then A6; callers must avoid destructive operand overlap.
; Each call clobbers D0/D1/A0/A1 per the library ABI and leaves CCR unspecified.
; Explicit argument loads also overwrite their destination registers; A6 receives base.
; BPTR handles and locks are passed unchanged; string/buffer parameters are addresses.

; D0=file BPTR, zero on failure.
; Inputs: D1=name, D2=accessMode.
open	.segment name=d1, accessMode=d2, base=default
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{accessMode}" != "d2"
	move.l .accessMode, d2
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.OPEN(a6)
	.endsegment

; D0=success boolean (V36+); the handle is consumed even on failure.
; Inputs: D1=file.
close	.segment file=d1, base=default
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.CLOSE(a6)
	.endsegment

; D0=bytes read, zero at EOF, -1 on error; writes buffer.
; Inputs: D1=file, D2=buffer, D3=length.
read	.segment file=d1, buffer=d2, length=d3, base=default
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.READ(a6)
	.endsegment

; D0=bytes written (possibly short), -1 on error.
; Inputs: D1=file, D2=buffer, D3=length.
write	.segment file=d1, buffer=d2, length=d3, base=default
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.WRITE(a6)
	.endsegment

; D0=borrowed output handle BPTR or zero; do not close it.
output	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.OUTPUT(a6)
	.endsegment

; D0=old file position, -1 on error.
; Inputs: D1=file, D2=position, D3=mode.
seek	.segment file=d1, position=d2, mode=d3, base=default
	.if ".{file}" != "d1"
	move.l .file, d1
	.endif
	.if ".{position}" != "d2"
	move.l .position, d2
	.endif
	.if ".{mode}" != "d3"
	move.l .mode, d3
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.SEEK(a6)
	.endsegment

; D0=success boolean, zero on failure.
; Inputs: D1=name.
deleteFile	.segment name=d1, base=default
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.DELETE(a6)
	.endsegment

; D0=success boolean, zero on failure.
; Inputs: D1=oldName, D2=newName.
rename	.segment oldName=d1, newName=d2, base=default
	.if ".{oldName}" != "d1"
	move.l .oldName, d1
	.endif
	.if ".{newName}" != "d2"
	move.l .newName, d2
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.RENAME(a6)
	.endsegment

; D0=lock BPTR, zero on failure.
; Inputs: D1=name, D2=accessMode.
lock	.segment name=d1, accessMode=d2, base=default
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{accessMode}" != "d2"
	move.l .accessMode, d2
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.LOCK(a6)
	.endsegment

; No result; releases the lock BPTR (zero is harmless).
; Inputs: D1=lock.
unLock	.segment lock=d1, base=default
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.UNLOCK(a6)
	.endsegment

; D0=success boolean; writes a caller-owned, four-byte-aligned FileInfoBlock.
; Inputs: D1=lock, D2=infoBlock.
examine	.segment lock=d1, infoBlock=d2, base=default
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{infoBlock}" != "d2"
	move.l .infoBlock, d2
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.EXAMINE(a6)
	.endsegment

; D0=success boolean; updates the same four-byte-aligned FileInfoBlock.
; Inputs: D1=lock, D2=infoBlock.
exNext	.segment lock=d1, infoBlock=d2, base=default
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{infoBlock}" != "d2"
	move.l .infoBlock, d2
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.EX_NEXT(a6)
	.endsegment

; D0=secondary result/error from the preceding DOS operation.
ioErr	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.IOERR(a6)
	.endsegment

; D0=ds address; fills the caller-owned DateStamp structure.
; Inputs: D1=ds.
dateStamp	.segment ds=d1, base=default
	.if ".{ds}" != "d1"
	move.l .ds, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.DATE_STAMP(a6)
	.endsegment

; D0=0 on success, -1 on error; writes buffered default output (V36+).
; Inputs: D1=str.
putStr	.segment str=d1, base=default
	.if ".{str}" != "d1"
	move.l .str, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.PUT_STR(a6)
	.endsegment

; D0=owned exclusive lock BPTR, zero on failure.
; Inputs: D1=name.
createDir	.segment name=d1, base=default
	.if ".{name}" != "d1"
	move.l .name, d1
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.CREATE_DIR(a6)
	.endsegment

; D0=borrowed argument string address (V36+).
getArgStr	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.GET_ARG_STR(a6)
	.endsegment

; D0=variable length (V36) or bytes copied (V37+), -1 on failure.
; Inputs: D1=name, D2=buffer, D3=length, D4=flags.
getVar	.segment name=d1, buffer=d2, length=d3, flags=d4, base=default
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
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.GET_VAR(a6)
	.endsegment

; D0=success boolean; writes at most length bytes to buffer (V36+).
; Inputs: D1=lock, D2=buffer, D3=length.
nameFromLock	.segment lock=d1, buffer=d2, length=d3, base=default
	.if ".{lock}" != "d1"
	move.l .lock, d1
	.endif
	.if ".{buffer}" != "d2"
	move.l .buffer, d2
	.endif
	.if ".{length}" != "d3"
	move.l .length, d3
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.NAME_FROM_LOCK(a6)
	.endsegment

; D0=success boolean; writes the program name to buffer (V36+).
; Inputs: D1=buffer, D2=length.
getProgramName	.segment buffer=d1, length=d2, base=default
	.if ".{buffer}" != "d1"
	move.l .buffer, d1
	.endif
	.if ".{length}" != "d2"
	move.l .length, d2
	.endif
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.GET_PROGRAM_NAME(a6)
	.endsegment

; D0=borrowed program directory lock BPTR or zero; do not unlock it (V36+).
getProgramDir	.segment base=default
	.if ".{base}" == "default"
	movea.l amigaos.dos.BaseSlot, a6
	.elseif ".{base}" != "a6"
	movea.l .base, a6
	.endif
	jsr amigaos.dos.GET_PROGRAM_DIR(a6)
	.endsegment
