; Direct addressing for an immutable, validated capsule. Table admission
; checks every record ID and span. Result may replace the link cursor.
; Each macro clobbers the supplied scratch data register and CCR.
CANDIDATE_DETAIL	.macro baseArg, rowArg, resultArg, tempArg
	move.w package.Row.Detail(.rowArg), .tempArg
	mulu.w #package.DETAIL_BYTES, .tempArg
	add.l package.Header.Details(.baseArg), .tempArg
	movea.l .baseArg, .resultArg
	adda.l .tempArg, .resultArg
.endmacro

LINKED_PROJECTION	.macro baseArg, linkArg, resultArg, tempArg
	move.w (.linkArg), .tempArg
	mulu.w #package.PROJECTION_BYTES, .tempArg
	add.l package.Header.Projections(.baseArg), .tempArg
	movea.l .baseArg, .resultArg
	adda.l .tempArg, .resultArg
.endmacro
