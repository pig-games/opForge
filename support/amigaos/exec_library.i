; SPDX-License-Identifier: GPL-3.0-or-later
; Classic AmigaOS disk library. Emit at offset zero of the first code hunk,
; append the public function pointers in ABI order, then use exec_library_end.

_ExecLibraryBase	.struct
Links	.res 8
Type	.byte ?
Priority	.byte ?
Name	.long ?
Flags	.byte ?
Padding	.byte ?
NegativeSize	.word ?
PositiveSize	.word ?
Version	.word ?
Revision	.word ?
Identification	.long ?
Checksum	.long ?
OpenCount	.word ?
SegmentList	.long ?
.endstruct

exec_library_header	.segment libname, major, minor
	.if (.major < 0) || (.major > 255)
	.error "Exec library version must fit an unsigned byte"
	.endif
	.if (.minor < 0) || (.minor > 65535)
	.error "Exec library revision must fit an unsigned word"
	.endif
	moveq #-1, d0
	rts

ExecResident
	.word $4afc
	.long ExecResident, _execEnd
	.byte $80, .major, 9, 0  ; RTF_AUTOINIT, version, NT_LIBRARY, priority
	.long ExecName, ExecId, ExecAutoInit

ExecName
	.byte .libname, 0
ExecId
.endsegment

exec_library_init	.segment major, minor
	.align 2
ExecAutoInit
	.long _ExecLibraryBase.SegmentList+4, ExecVectors, 0, _execInit

; Exec supplies D0=library base, A0=segment list, A6=ExecBase.
_execInit	.block
	movea.l d0, a1
	move.l a0, _ExecLibraryBase.SegmentList(a1)
	move.b #9, _ExecLibraryBase.Type(a1)
	move.b #6, _ExecLibraryBase.Flags(a1)  ; LIBF_SUMUSED | LIBF_CHANGED
	move.w #.major, _ExecLibraryBase.Version(a1)
	move.w #.minor, _ExecLibraryBase.Revision(a1)
	lea ExecName(pc), a0
	move.l a0, _ExecLibraryBase.Name(a1)
	lea ExecId(pc), a0
	move.l a0, _ExecLibraryBase.Identification(a1)
	rts
	.bend

; Exec calls the standard vectors with A6=the opened library base.
_execOpen	.block
	addq.w #1, _ExecLibraryBase.OpenCount(a6)
	bclr #3, _ExecLibraryBase.Flags(a6)  ; clear LIBF_DELEXP
	move.l a6, d0
	rts
	.bend

_execClose	.block
	moveq #0, d0
	subq.w #1, _ExecLibraryBase.OpenCount(a6)
	bne.s done
	btst #3, _ExecLibraryBase.Flags(a6)
	bne.w _execExpunge
done
	rts
	.bend

_execExpunge	.block
	tst.w _ExecLibraryBase.OpenCount(a6)
	beq.s release
	bset #3, _ExecLibraryBase.Flags(a6)
	moveq #0, d0
	rts
release
	movem.l d2/a2/a6, -(sp)
	movea.l a6, a2
	movea.l 4.w, a6
	move.l _ExecLibraryBase.SegmentList(a2), d2  ; cache the segment list before freeing the base
	movea.l a2, a1
	jsr -252(a6)  ; Exec Remove
	moveq #0, d0
	move.w _ExecLibraryBase.NegativeSize(a2), d0
	movea.l a2, a1
	suba.l d0, a1
	moveq #0, d1
	move.w _ExecLibraryBase.PositiveSize(a2), d1
	add.l d1, d0
	jsr -210(a6)  ; Exec FreeMem
	move.l d2, d0
	movem.l (sp)+, d2/a2/a6
	rts
	.bend

_execReserved	.block
	moveq #0, d0
	rts
	.bend

ExecVectors
	.long _execOpen, _execClose, _execExpunge, _execReserved
.endsegment

exec_library	.segment libname, major, minor, idtext
	.exec_library_header .libname, .major, .minor
	.byte .idtext, 0
	.exec_library_init .major, .minor
.endsegment

exec_library_end	.segment
	.long -1
_execEnd
.endsegment

; Emit a decimal digit once this value has reached the place's minimum.
exec_library_digit	.segment value, place, minimum
	.if (.value) >= (.minimum)
	.byte 48 + ((.value) / (.place)) % 10
	.endif
.endsegment

exec_library_decimal	.segment value
	.exec_library_digit .value, 10000, 10000
	.exec_library_digit .value, 1000, 1000
	.exec_library_digit .value, 100, 100
	.exec_library_digit .value, 10, 10
	.exec_library_digit .value, 1, 0
.endsegment
