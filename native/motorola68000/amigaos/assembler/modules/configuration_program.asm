; Sparse unbound configuration input, applied by the ordinary configuration owner.
; No typed values, resolved effects, pointers or semantic snapshots are persisted.
; @opforge-owner: opforge.assembler.modules.configuration_program
	.module opforge.assembler.modules.configuration_program
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as sourceRecords
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.modules.configuration as configuration
	.use opforge.assembler.symbols.scopes as scopes
	.pub
MAGIC = $43465032; CFP2, latest sparse configuration input contract
LIMIT = 262144
PATH_BYTES = 256
SOURCE_CONTENT = sourceRecords.SOURCE_CONTENT
ARCHIVE_PRESENCE = sourceRecords.ARCHIVE_PRESENCE
ARCHIVE_CONTENT = sourceRecords.ARCHIVE_CONTENT
Header	.struct
Magic	.long ?
Bytes	.long ?
IdentityBytes	.long ?
NameBytes	.long ?
Derived	.long ?
OriginCount	.long ?
RecordBytes	.long ?
	.endstruct
HEADER_BYTES = Header.RecordBytes+4
; Shared source guard wire. Owner is the emitting physical root's source ID.
Source	.struct
Owner	.long ?
Path	.res PATH_BYTES
Info	.res 16
Guard	.long ?  ; source content or late archive prerequisite
	.endstruct
SOURCE_BYTES = Source.Guard+4
View	.struct
Program	.long ?
Sources	.long ?
SourceCount	.long ?
	.endstruct
VIEW_BYTES = View.SourceCount+4
Lookup	.struct
Path	.long ?
Name	.long ?
NameBytes	.long ?
Derived	.long ?
	.endstruct
LOOKUP_BYTES = Lookup.Derived+4
BuildFrame	.struct
Captures	.long ?
Roles	.long ?
Span	.long ?
Name	.long ?
NameBytes	.long ?
Identity	.long ?
IdentityBytes	.long ?
OriginStart	.long ?
OriginEnd	.long ?
Derived	.long ?
Output	.long ?
	.endstruct
FRAME_BYTES = BuildFrame.Output+4
	.priv
Span	.struct
Start	.long ?
End	.long ?
File	.long ?
	.endstruct
BLOCK_BYTES = memory.Block.Used+4
	.section code, kind=code
	.pub
; A0=BuildFrame. D0/CCR=0 ready,1 advisory miss; other registers preserved.
; Output is caller-owned, disjoint from captures and all borrowed inputs. Used
; becomes zero on any failure; allocation remains owned by the caller. Every
; pinned source view is released before advancing or returning. Root/local
; origins are unbound; the in-memory vector contains current IDs for the writer.
build	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.l -(sp)  ; nonempty ordinary witness already kept in this run
	movea.l a0, a6
	movea.l BuildFrame.Output(a6), a5
	clr.l memory.Block.Used(a5)
	bsr.w initialize
	bne.w bad
	movea.l BuildFrame.Span(a6), a0
	move.l Span.Start(a0), d5
	move.l Span.End(a0), d6
	move.l Span.File(a0), d7
	cmp.l d5, d6
	bls.w bad
	moveq #0, d3  ; lexical template depth
	moveq #0, d2  ; lexical schema depth
next
	cmp.l d6, d5
	beq.w finish
	bhi.w bad
	movea.l BuildFrame.Captures(a6), a0
	move.l d5, d1
	; Schema depth is live across the owner calls; preserve its local register.
	move.l d2, -(sp)
	move.l d7, d2
	jsr captures.locate
	move.l (sp)+, d2
	tst.l d0
	bne.w bad
	cmp.l capture.Region.File(a0), d7
	bne.w bad
	movea.l a0, a1
	movea.l BuildFrame.Captures(a6), a0
	move.l d2, -(sp)
	jsr captures.acquire
	move.l (sp)+, d2
	tst.l d0
	bne.w bad
	jsr capture.resolve
	bne.w releaseBad
	movea.l a1, a4
	move.l capture.Record.Bytes(a4), d4
	move.l d6, d0
	sub.l d5, d0
	cmp.l d0, d4
	bhi.w releaseBad
	movea.l BuildFrame.Roles(a6), a0
	; The compact program walks this span with its own lexical depth.
	move.w d3, configuration.Frame.TemplateDepth(a0)
	jsr configuration.captureRole
	bne.w releaseBad
	tst.l d1
	beq.w roleReady
	clr.l (sp)  ; every control/boundary starts a new ordinary run
roleReady
	tst.l d2
	bne.w schema
	cmpi.l #configuration.TEMPLATE_OPEN, d1
	beq.w templateOpen
	cmpi.l #scopes.KEY_MACRO, d1
	beq.w templateOpen
	cmpi.l #scopes.KEY_SEGMENT, d1
	beq.w templateOpen
	cmpi.l #configuration.TEMPLATE_CLOSE, d1
	beq.w templateClose
	cmpi.l #scopes.KEY_ENDMACRO, d1
	beq.w templateClose
	cmpi.l #scopes.KEY_ENDSEGMENT, d1
	beq.w templateClose
	tst.l d3
	bne.w releaseNext
	cmpi.l #scopes.KEY_STRUCT, d1
	beq.w schemaOpen
	cmpi.l #scopes.KEY_ENDSTRUCT, d1
	beq.w releaseBad
	cmpi.l #configuration.SOURCE_INCLUDE, d1
	beq.w releaseNext
	tst.l d1
	bne.w retain  ; assignments, controls and shared structural roles
	; Retain one nonempty ordinary witness per run, even after module/control
	; records. Changed branch activity must not hide outside-module content.
	tst.b capture.Record.Count(a4)
	bne.w nonemptyWitness
	movea.l memory.Block.Pointer(a5), a0
	tst.l Header.RecordBytes(a0)
	beq.w retain
	bra.w releaseNext
nonemptyWitness
	tst.l (sp)
	bne.w releaseNext
	move.l #1, (sp)
	bra.w retain
templateOpen
	movea.l memory.Block.Pointer(a5), a0
	tst.l Header.RecordBytes(a0)
	beq.w releaseBad  ; keep the original first-record provenance or decline
	addq.l #1, d3
	bcs.w releaseBad
	bra.w releaseNext
templateClose
	tst.l d3
	beq.w releaseBad
	subq.l #1, d3
	bra.w releaseNext
schema
	cmpi.l #scopes.KEY_STRUCT, d1
	beq.w schemaOpen
	cmpi.l #scopes.KEY_ENDSTRUCT, d1
	bne.w retain
	subq.l #1, d2
	bra.w retain
schemaOpen
	addq.l #1, d2
	bcs.w releaseBad
retain
	bsr.w appendRecord
	bne.w releaseBad
releaseNext
	movea.l BuildFrame.Captures(a6), a0
	move.l d5, d1
	jsr captures.releaseView
	add.l d4, d5
	bra.w next
releaseBad
	movea.l BuildFrame.Captures(a6), a0
	move.l d5, d1
	jsr captures.releaseView
	bra.w bad
finish
	tst.l d2
	bne.w bad
	tst.l d3
	bne.w bad
	movea.l memory.Block.Pointer(a5), a0
	tst.l Header.RecordBytes(a0)
	beq.w bad
	move.l memory.Block.Used(a5), d0
	moveq #0, d1
	moveq #0, d2
	bsr.w validate
	bne.w bad
	bra.w done
bad
	clr.l memory.Block.Used(a5)
	moveq #1, d0
done
	addq.w #4, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; build

; A0=program,D0=bounded bytes,D1=source count,D2=vector mode (0 current
; in-memory IDs,1 zero-based source indices on wire). D0/CCR=status; others
; preserved. Validate all offsets and capture rows before exposing a view.
validate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d0, d7
	move.l d1, d6
	move.l d2, d5
	cmpi.l #1, d5
	bhi.w bad
	cmpi.l #HEADER_BYTES, d7
	blo.w bad
	cmpi.l #LIMIT, d7
	bhi.w bad
	cmpi.l #MAGIC, Header.Magic(a6)
	bne.w bad
	cmp.l Header.Bytes(a6), d7
	bne.w bad
	cmpi.l #1, Header.Derived(a6)
	bhi.w bad
	bsr.w layout
	bne.w bad
	cmp.l d7, d4
	bhi.w bad
	move.l d7, d0
	sub.l d4, d0
	beq.w bad
	cmp.l Header.RecordBytes(a6), d0
	bne.w bad
	bsr.w positions
	move.l Header.OriginCount(a6), d3
	tst.l d5
	beq.w records
vector
	move.l (a3)+, d0
	cmp.l d6, d0
	bhs.w bad
	subq.l #1, d3
	bne.w vector
records
	move.l Header.RecordBytes(a6), d7
row
	cmpi.l #capture.HEADER_BYTES, d7
	blo.w bad
	move.l capture.Record.Bytes(a4), d4
	cmp.l d7, d4
	bhi.w bad
	movea.l a4, a1
	move.l d4, d0
	bsr.w validateRecord
	bne.w bad
	move.l capture.Record.Origin(a4), d0
	beq.w bad
	cmp.l Header.OriginCount(a6), d0
	bhi.w bad
	; Retain the source role and declaration-guard semantics. Root and
	; listing flags are local to the current acquisition.
	move.b capture.Record.SourceFlags(a4), d0
	andi.b #$ff-capture.PROFILE_FLAGS, d0
	bne.w bad
	adda.l d4, a4
	sub.l d4, d7
	bne.w row
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; validate

; A0=validated Header. A1=name,A2=identity,A3=origins,A4=records; other
; registers preserved, CCR unspecified. Views expire with the owning block.
positions	.block
	movem.l d0-d1, -(sp)
	lea HEADER_BYTES(a0), a1
	move.l Header.NameBytes(a0), d0
	addq.l #3, d0
	andi.l #$fffffffc, d0
	lea 0(a1, d0.l), a2
	move.l Header.IdentityBytes(a0), d0
	addq.l #3, d0
	andi.l #$fffffffc, d0
	lea 0(a2, d0.l), a3
	move.l Header.OriginCount(a0), d0
	lsl.l #2, d0
	lea 0(a3, d0.l), a4
	movem.l (sp)+, d0-d1
	rts
	.bend  ; positions
	.priv

; A6=BuildFrame,A5=output. D0/CCR=status; preserves loop state D2-D7/A4-A6.
initialize	.block
	movem.l d2-d7/a0-a4, -(sp)
	tst.l BuildFrame.NameBytes(a6)
	beq.w bad
	tst.l BuildFrame.IdentityBytes(a6)
	beq.w bad
	move.l BuildFrame.OriginEnd(a6), d3
	sub.l BuildFrame.OriginStart(a6), d3
	bcs.w bad
	beq.w noChildren
	tst.l BuildFrame.OriginStart(a6)
	beq.w bad
noChildren
	addq.l #1, d3
	bcs.w bad
	cmpi.l #LIMIT/4, d3
	bhi.w bad
	movea.l BuildFrame.Span(a6), a4
	move.l Span.File(a4), d4
	beq.w bad
	cmp.l BuildFrame.OriginStart(a6), d4
	blo.w rootReady
	cmp.l BuildFrame.OriginEnd(a6), d4
	blo.w bad
rootReady
	move.l BuildFrame.NameBytes(a6), d0
	addq.l #3, d0
	bcs.w bad
	andi.l #$fffffffc, d0
	addi.l #HEADER_BYTES, d0
	bcs.w bad
	move.l BuildFrame.IdentityBytes(a6), d1
	addq.l #3, d1
	bcs.w bad
	andi.l #$fffffffc, d1
	add.l d1, d0
	bcs.w bad
	move.l d3, d1
	lsl.l #2, d1
	add.l d1, d0
	bcs.w bad
	cmpi.l #LIMIT-capture.HEADER_BYTES, d0
	bhi.w bad
	move.l d0, d7
	movea.l a5, a0
	move.l #LIMIT, d1
	jsr memory.reserveBounded
	bne.w bad
	move.l d7, memory.Block.Used(a5)
	; Clear only header/key padding: no stale borrowed bytes reach the wire.
	movea.l memory.Block.Pointer(a5), a0
	move.l d7, d0
clear
	clr.b (a0)+
	subq.l #1, d0
	bne.w clear
	movea.l memory.Block.Pointer(a5), a4
	move.l #MAGIC, Header.Magic(a4)
	move.l d7, Header.Bytes(a4)
	move.l BuildFrame.NameBytes(a6), Header.NameBytes(a4)
	move.l BuildFrame.IdentityBytes(a6), Header.IdentityBytes(a4)
	move.l d3, Header.OriginCount(a4)
	tst.l BuildFrame.Derived(a6)
	beq.w derivedReady
	move.l #1, Header.Derived(a4)
derivedReady
	movea.l a4, a0
	bsr.w positions
	movea.l BuildFrame.Name(a6), a0
	move.l BuildFrame.NameBytes(a6), d0
	bsr.w copy
	movea.l BuildFrame.Identity(a6), a0
	movea.l a2, a1
	move.l BuildFrame.IdentityBytes(a6), d0
	bsr.w copy
	movea.l BuildFrame.Span(a6), a0
	move.l Span.File(a0), (a3)+
	move.l BuildFrame.OriginStart(a6), d0
child
	cmp.l BuildFrame.OriginEnd(a6), d0
	bhs.w good
	move.l d0, (a3)+
	addq.l #1, d0
	bra.w child
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a4
	tst.l d0
	rts
	.bend  ; initialize

; A4=validated source row,D1=configuration role,D4=bytes,D7=root file,
; A6=BuildFrame,A5=output. Imports require the original spelling for qualified
; paths and aliases. Other roles retain tokens and lexemes only. D0/CCR=status.
appendRecord	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l capture.Record.Origin(a4), d3
	cmp.l d7, d3
	beq.w root
	cmp.l BuildFrame.OriginStart(a6), d3
	blo.w bad
	cmp.l BuildFrame.OriginEnd(a6), d3
	bhs.w bad
	sub.l BuildFrame.OriginStart(a6), d3
	addq.l #2, d3
	bra.w originReady
root
	moveq #1, d3
originReady
	; Keep D4's original source extent for the caller's capture iteration.
	cmpi.l #scopes.KEY_USE, d1
	bne.w compact
	tst.l capture.Record.CopyBytes(a4)
	beq.w bad
	move.l d4, d5
	bra.w measured
compact
	moveq #0, d5
	move.b capture.Record.Count(a4), d5
	mulu.w #capture.TOKEN_BYTES, d5
	addi.l #capture.HEADER_BYTES, d5
	add.l capture.Record.LexemeBytes(a4), d5
	bcs.w bad
measured
	move.l d5, d7
	addq.l #3, d7
	bcs.w bad
	andi.l #$fffffffc, d7
	move.l memory.Block.Used(a5), d2
	move.l d2, d0
	add.l d7, d0
	bcs.w bad
	cmpi.l #LIMIT, d0
	bhi.w bad
	move.l d0, d6
	movea.l a5, a0
	move.l d1, -(sp)
	move.l #LIMIT, d1
	jsr memory.reserveBounded
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	movea.l memory.Block.Pointer(a5), a2
	lea 0(a2, d2.l), a1
	movea.l a1, a3
	movea.l a4, a0
	move.l d5, d0
	bsr.w copy
	move.l d7, d0
	sub.l d5, d0
padding
	tst.l d0
	beq.w padded
	clr.b (a1)+
	subq.l #1, d0
	bra.w padding
padded
	move.l d7, capture.Record.Bytes(a3)
	move.l d3, capture.Record.Origin(a3)
	cmpi.l #scopes.KEY_USE, d1
	beq.w provenance
	clr.l capture.Record.RecipeCount(a3)
	clr.l capture.Record.CopyStart(a3)
	clr.l capture.Record.CopyBytes(a3)
	clr.l capture.Record.HeadBytes(a3)
	move.l #capture.LINE_ABSENT, capture.Record.LineStatus(a3)
provenance
	andi.b #capture.PROFILE_FLAGS, capture.Record.SourceFlags(a3)
	move.l d6, memory.Block.Used(a5)
	move.l d6, Header.Bytes(a2)
	add.l d7, Header.RecordBytes(a2)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; appendRecord

; A6=bounded Header. D0/CCR=status,D4=record offset; clobbers D0-D3.
; Check every arithmetic operation before positions can derive any pointer.
layout	.block
	move.l Header.NameBytes(a6), d4
	beq.w bad
	addq.l #3, d4
	bcs.w bad
	andi.l #$fffffffc, d4
	addi.l #HEADER_BYTES, d4
	bcs.w bad
	move.l Header.IdentityBytes(a6), d0
	beq.w bad
	addq.l #3, d0
	bcs.w bad
	andi.l #$fffffffc, d0
	add.l d0, d4
	bcs.w bad
	move.l Header.OriginCount(a6), d0
	beq.w bad
	cmpi.l #LIMIT/4, d0
	bhi.w bad
	lsl.l #2, d0
	add.l d0, d4
	bcs.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; layout

; A1=readable row,D0=bounded bytes. D0/CCR=status; others preserved.
validateRecord	.block
	movem.l d1/a0-a1, -(sp)
	lea -BLOCK_BYTES(sp), sp
	move.l a1, memory.Block.Pointer(sp)
	move.l d0, memory.Block.Capacity(sp)
	move.l d0, memory.Block.Used(sp)
	movea.l sp, a0
	moveq #1, d1
	jsr capture.resolve
	lea BLOCK_BYTES(sp), sp
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; validateRecord
copy	.block
	.include "../../platform/copy_bytes.i"
	.bend  ; copy
	.endsection
	.endmodule
