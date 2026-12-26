; @opforge-owner: opforge.packages.source_translation
; Convert the common DevPac control and assignment subset before tokenization.
; Selection, evaluation, mutable values and loops belong to the shared language.
	.pub
Condition	.struct
Depth	.word ?
Macro	.word ?
Prior	.word ?
Guards	.word ?
Cpu	.word ?
Reserved	.word ?  ; the reader copies and clears profile state in longwords
	.endstruct
CONDITION_BYTES = Condition.Reserved+2
	.priv
C_IF = 1
C_EQ = 2
C_NE = 3
C_ELSE = 4
C_END = 5
C_REPT = 6
C_ENDR = 7
C_IFD = 8
C_IFND = 9
C_IFC = 10
C_IFNC = 11
C_EQU = 12
C_SET = 13
C_CPU = 14
C_GUARD = 15
C_CLOSE = 16
ControlNames
	.byte C_IF, 2, "if"
	.byte C_EQ, 4, "ifeq"
	.byte C_NE, 4, "ifne"
	.byte C_ELSE, 4, "else"
	.byte C_END, 4, "endc"
	.byte C_END, 5, "endif"
	.byte C_REPT, 4, "rept"
	.byte C_ENDR, 4, "endr"
	.byte C_IFD, 3, "ifd"
	.byte C_IFND, 4, "ifnd"
	.byte C_IFC, 3, "ifc"
	.byte C_IFNC, 4, "ifnc"
	.byte C_EQU, 3, "equ"
	.byte C_SET, 3, "set"
	.byte C_CPU, 4, ".cpu"
	.byte C_GUARD, 3, ".if", C_GUARD, 6, ".ifdef", C_GUARD, 7, ".ifndef"
	.byte C_GUARD, 4, ".for", C_GUARD, 6, ".while", C_GUARD, 6, ".macro"
	.byte C_GUARD, 8, ".segment", C_CLOSE, 6, ".endif", C_CLOSE, 7, ".endfor"
	.byte C_CLOSE, 9, ".endwhile", C_CLOSE, 9, ".endmacro", C_CLOSE, 5, ".endm"
	.byte C_CLOSE, 11, ".endsegment", 0
ApolloNames	.byte 1, 5, "68080", 1, 6, "m68080", 0
IfText	.byte " .if ", 0
EqText	.byte ") == 0", 0
NeText	.byte ") != 0", 0
ElseText	.byte " .else", 0
EndText	.byte " .endif", 0
RepeatText	.byte " .for ", 0
CloseText	.byte " .endfor", 0
DefinedText	.byte " .ifdef ", 0
AbsentText	.byte " .ifndef ", 0
SameText	.byte " == ", 0
DifferentText	.byte " != ", 0
AssignText	.byte " EQU ", 0
UpdateText	.byte " SET ", 0
InvocationText	.byte ".unique()"
	.align 2

	.pub
; A0/D0=line and byte length after positional lowering. A1/D1=disjoint
; output/capacity, A2=physical reader's zeroed Condition. D0/CCR=status,
; D1=output length, zero when unchanged. Preserve all remaining registers.
conditionLine	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a2, a4
	clr.w Condition.Prior(a4)
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	movea.l a1, a5
	movea.l a1, a6
	move.l a0, d6
	move.l d1, d7
	sub.l d0, d7
	bsr.w nextWord
	beq.w good
	lea ControlNames(pc), a1
	bsr.w findByTable
	move.l d0, d5
	beq.w second
	cmpi.l #C_CPU, d5
	blo.w control
	bne.w wrapper
	tst.w Condition.Depth(a4)
	bne.w bad
	; Capture precedes CPU replay. Remember only unconditional choices
	; in this reader. The shared frontend still validates each directive.
	tst.w Condition.Macro(a4)
	bne.w good
	tst.w Condition.Guards(a4)
	bne.w good
	bsr.w nextWord
	beq.w good
	lea ApolloNames(pc), a1
	bsr.w findByTable
	move.w #2, Condition.Cpu(a4)
	tst.l d0
	beq.w good
	move.w #1, Condition.Cpu(a4)
	bra.w good
wrapper
	cmpi.l #C_CLOSE, d5
	beq.w closeGuard
	bra.w openGuard
control
	cmpa.l d6, a0
	beq.w bad
	cmpi.l #C_EQU, d5
	bhs.w bad
	cmpi.l #C_END, d5
	beq.w closeGuard
	cmpi.l #C_NE, d5
	bls.w openGuard
	cmpi.l #C_IFD, d5
	blo.w translate
openGuard
	addq.w #1, Condition.Guards(a4)
	beq.w bad
	bra.w guardReady
closeGuard
	tst.w Condition.Guards(a4)
	beq.w guardReady
	subq.w #1, Condition.Guards(a4)
guardReady
	cmpi.l #C_GUARD, d5
	bhs.w good
	bra.w translate
second
	cmpa.l d6, a0
	bne.w good
	bsr.w nextWord
	beq.w good
	lea ControlNames(pc), a1
	bsr.w findByTable
	move.l d0, d5
	beq.w good
	cmpi.l #C_CPU, d5
	bhs.w good
	cmpi.l #C_EQU, d5
	blo.w bad
translate
	; No translation emits more than the input plus the .if (...) == 0
	; wrapper. Reserve that fixed margin before writing any operand.
	cmpi.l #12, d7
	blt.w bad
	bsr.w skip
	cmpi.l #C_EQU, d5
	bhs.w assignment
	cmpi.l #C_IFC, d5
	bhs.w comparison
	cmpi.l #C_IFD, d5
	bhs.w declaration
	cmpi.l #C_ENDR, d5
	beq.w endRepeat
	cmpi.l #C_REPT, d5
	beq.w repetition
	cmpi.l #C_ELSE, d5
	bhs.w terminator
	lea IfText(pc), a0
	bsr.w controlText
	cmpi.l #C_IF, d5
	beq.w scalar
	move.b #'(', (a6)+
	bsr.w controlExpression
	bne.w bad
	lea EqText(pc), a0
	cmpi.l #C_EQ, d5
	beq.w suffix
	lea NeText(pc), a0
	bra.w suffix
repetition
	addq.w #1, Condition.Depth(a4)
	beq.w bad
	lea RepeatText(pc), a0
	bsr.w controlText
	bra.w scalar
endRepeat
	tst.w Condition.Depth(a4)
	beq.w bad
	subq.w #1, Condition.Depth(a4)
	lea CloseText(pc), a0
	bra.w suffix
terminator
	lea ElseText(pc), a0
	cmpi.l #C_ELSE, d5
	beq.w trailing
	lea EndText(pc), a0
trailing
	cmpa.l a3, a2
	bhs.w suffix
	cmpi.b #'*', (a2)
	bne.w suffix
	movea.l a3, a2
suffix
	bsr.w controlText
	bra.w finish
declaration
	tst.l Condition.Depth(a4)  ; neither REPT nor MACRO
	bne.w bad
	move.w #1, Condition.Prior(a4)
	lea DefinedText(pc), a0
	cmpi.l #C_IFD, d5
	beq.w guard
	lea AbsentText(pc), a0
guard
	bsr.w controlText
	bsr.w controlName
	bne.w bad
	bra.w finish
comparison
	; Keep both strings intact until the template arguments materialize.
	lea IfText(pc), a0
	bsr.w controlText
	bsr.w controlString
	bne.w bad
	bsr.w skip
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #',', (a2)+
	bne.w bad
	bsr.w skip
	lea SameText(pc), a0
	cmpi.l #C_IFC, d5
	beq.w compare
	lea DifferentText(pc), a0
compare
	bsr.w controlText
	bsr.w controlString
	bne.w bad
	bra.w finish
assignment
	move.l a2, d7
	movea.l d6, a2
	bsr.w controlName
	bne.w bad
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #' ', (a2)
	bhi.w bad
	movea.l d7, a2
	lea AssignText(pc), a0
	cmpi.l #C_EQU, d5
	beq.w assign
	lea UpdateText(pc), a0
assign
	bsr.w controlText
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #'*', (a2)
	bne.w scalar
	move.b #'$', (a6)+
	addq.l #1, a2
	cmpa.l a3, a2
	bhs.w good
	cmpi.b #'+', (a2)
	beq.w scalar
	cmpi.b #'-', (a2)
	bne.w finish
scalar
	bsr.w controlExpression
	bne.w bad
finish
	movea.l a2, a1
	bsr.w skip
	cmpa.l a3, a2
	bhs.w good
	cmpi.b #';', (a2)
	beq.w good
	cmpi.l #C_EQU, d5
	blo.w bad
	cmpi.b #'*', (a2)
	bne.w bad
	; An assignment's star comment requires a tab or at least two spaces.
	cmpa.l a1, a2
	beq.w bad
	cmpi.b #9, (a1)+
	beq.w good
	cmpa.l a1, a2
	beq.w bad
good
	move.l a6, d1
	sub.l a5, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; conditionLine

	.priv
; A6=Insn. Return Z for a direct 68080 selection or the current package
; when no unconditional .cpu has been read in this file. D0-D1/A0-A1 scratch.
activeSpeedCpu	.block
	movea.l Insn.State(a6), a0
	move.w Condition.Cpu-CONDITION_BYTES(a0), d0
	beq.w current
	cmpi.w #1, d0
	rts
current
	movea.l Insn.Lookup(a6), a0
	movea.l Dictionary.Package(a0), a0
	jmp profileImport.speedCpu
	.bend  ; activeSpeedCpu

; A0=constant, A6=bounded output cursor. Advance both.
controlText	.block
next
	tst.b (a0)
	beq.w done
	move.b (a0)+, (a6)+
	bra.w next
done
	rts
	.bend  ; controlText

; A2/A3=cursor/end, A6=output. Normalize simple ASCII literals to strings.
controlString	.block
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2)+, d2
	cmpi.b #39, d2
	beq.w quoted
	cmpi.b #34, d2
	bne.w reject
quoted
	move.b #34, (a6)+
next
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2)+, d0
	cmp.b d2, d0
	beq.w finish
	cmpi.b #32, d0
	blo.w reject
	cmpi.b #127, d0
	bhs.w reject
	cmpi.b #92, d0
	beq.w reject
	cmpi.b #34, d0
	beq.w reject
	move.b d0, (a6)+
	bra.w next
finish
	move.b #34, (a6)+
	moveq #0, d0
	rts
	.bend  ; controlString

; A2/A3=cursor/end, A4=Condition, A6=output. Plain names or an already
; admitted positional/invocation fragment inside a converted macro.
controlName	.block
	cmpa.l a3, a2
	bhs.w reject
	move.b (a2), d0
	cmpi.b #'.', d0
	beq.w fragment
	cmpi.b #'9', d0
	bls.w reject
	bsr.w nameChar
	bne.w reject
copy
	move.b (a2)+, (a6)+
next
	cmpa.l a3, a2
	bhs.w done
	move.b (a2), d0
	cmpi.b #'.', d0
	beq.w fragment
	bsr.w nameChar
	beq.w copy
done
	moveq #0, d0
	rts
fragment
	tst.w Condition.Macro(a4)
	beq.w reject
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #2, d0
	blo.w reject
	cmpi.b #'1', 1(a2)
	blo.w invocation
	cmpi.b #'9', 1(a2)
	bhi.w invocation
	move.b (a2)+, (a6)+
	bra.w copy
invocation
	cmpi.l #9, d0
	blo.w reject
	lea InvocationText(pc), a0
	moveq #8, d0
marker
	cmpm.b (a0)+, (a2)+
	bne.w reject
	move.b -1(a2), (a6)+
	dbra d0, marker
	bra.w next
	.bend  ; controlName

; A2/A3=cursor/end, A4=Condition, A6=output. Validate compact expressions
; before copying. Different operator families at one parenthesis level have
; conflicting precedences; require explicit grouping. D0/CCR=status.
CONTROL_GROUPS = 32
controlExpression	.block
	suba.w #CONTROL_GROUPS, sp
	moveq #0, d4  ; depth
	moveq #0, d3  ; operator family at this level
operand
	cmpa.l a3, a2
	bhs.w bad
	move.b (a2), d0
	cmpi.b #'+', d0
	beq.w prefix
	cmpi.b #'-', d0
	beq.w prefix
	cmpi.b #'(', d0
	beq.w group
	cmpi.b #'$', d0
	beq.w hex
	cmpi.b #'0', d0
	blo.w other
	cmpi.b #'9', d0
	bls.w decimal
other
	cmpi.b #'~', d0
	beq.w invert
	cmpi.b #39, d0
	beq.w character
	bsr.w controlName
	bne.w bad
	bra.w operator
group
	cmpi.w #CONTROL_GROUPS, d4
	bhs.w bad
	move.b d3, 0(sp, d4.w)
	addq.w #1, d4
	moveq #0, d3
	bra.w prefix
invert
	cmpi.l #C_EQU, d5
	blo.w bad
prefix
	move.b (a2)+, (a6)+
	bra.w operand
character
	cmpi.l #C_EQU, d5
	blo.w bad
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #3, d0
	blo.w bad
	move.b 1(a2), d0
	cmpi.b #'_', d0
	beq.w bad
	bsr.w nameChar
	bne.w bad
	cmpi.b #39, 2(a2)
	bne.w bad
	move.b (a2)+, (a6)+
	move.b (a2)+, (a6)+
	move.b (a2)+, (a6)+
	bra.w operator
hex
	move.b (a2)+, (a6)+
	moveq #16, d2
	bra.w number
decimal
	moveq #10, d2
number
	movea.l a2, a1
digit
	cmpa.l a3, a2
	bhs.w numberEnd
	move.b (a2), d0
	subi.b #'0', d0
	cmpi.b #9, d0
	bls.w copyDigit
	cmpi.w #16, d2
	bne.w numberEnd
	move.b (a2), d0
	ori.b #32, d0
	subi.b #'a', d0
	cmpi.b #5, d0
	bhi.w numberEnd
copyDigit
	move.b (a2)+, (a6)+
	bra.w digit
numberEnd
	cmpa.l a1, a2
	beq.w bad
operator
	cmpa.l a3, a2
	bhs.w end
	move.b (a2), d0
	cmpi.b #')', d0
	beq.w close
	cmpi.b #'+', d0
	beq.w arithmetic
	cmpi.b #'-', d0
	beq.w arithmetic
	cmpi.l #C_EQU, d5
	blo.w end
	cmpi.b #'*', d0
	beq.w arithmetic
	cmpi.b #'!', d0
	beq.w union
	cmpi.b #'&', d0
	beq.w family
	cmpi.b #'<', d0
	bne.w end
	move.b (a2)+, (a6)+
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #'<', (a2)
	bne.w bad
	bra.w family
union
	moveq #'|', d0
	bra.w family
arithmetic
	move.b (a2), d6
	moveq #'+', d0
	bra.w checkFamily
family
	move.b d0, d6
checkFamily
	tst.b d3
	beq.w remember
	cmp.b d3, d0
	bne.w bad
remember
	move.b d0, d3
	move.b d6, (a6)+
	addq.l #1, a2
	bra.w operand
close
	tst.w d4
	beq.w bad
	subq.w #1, d4
	move.b 0(sp, d4.w), d3
	move.b (a2)+, (a6)+
	bra.w operator
end
	tst.w d4
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #CONTROL_GROUPS, sp
	rts
	.bend  ; controlExpression
