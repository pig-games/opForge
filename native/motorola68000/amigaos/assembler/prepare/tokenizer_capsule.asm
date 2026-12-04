; Acquire current tokenizer bytecode/control from a validated source capsule.
; Capsule metadata describes the shared TKVM state table, never source grammar.
; @opforge-owner: opforge.assembler.prepare.tokenizer_capsule
.module opforge.assembler.prepare.tokenizer_capsule
.cpu 68020
.use opforge.packages.format as package
.use opforge.vm.tkvm.control as control
.pub
INVALID_PROGRAM = 6
.ifdef OPFORGE_BUILD_LIBOPFORGE
.section front_code, kind=code
.else
.section code, kind=code
.endif
; A0=validated immutable full BS53 capsule. D0/status,A1=bytecode,
; D1=bytecode bytes on success. The package owner validates before this call.
; CCR reflects D0; others preserved. Installs the same capsule's state table
; and step budget; caller keeps the immutable capsule alive throughout TKVM runs.
activate	.block
	movem.l d2-d7/a0/a2-a4, -(sp)
	movea.l a0, a4
	movea.l a4, a2
	adda.l package.Header.Tokenizer(a4), a2
	moveq #0, d5
	move.w package.Tokenizer.States(a2), d5
	moveq #0, d6
	move.w package.Tokenizer.Start(a2), d6
	move.l d5, d2
	lsl.l #2, d2
	add.l #package.TOKENIZER_BYTES, d2
	move.l package.Header.TokenizerBytes(a4), d4
	sub.l d2, d4
	moveq #0, d0
	move.w package.Tokenizer.CaseRule(a2), d0
	jsr control.setCaseRule
	bne.w invalid
	move.l package.Tokenizer.StepBudget(a2), d0
	jsr control.tkvmSetStepBudget68000
	lea package.TOKENIZER_BYTES(a2), a0
	move.l d5, d0
	move.l d6, d1
	jsr control.tkvmSetProgramStateTable68000
	movea.l a2, a1
	adda.l d2, a1
	move.l d4, d1
	moveq #0, d0
	bra.w done
invalid
	moveq #INVALID_PROGRAM, d0
done
	tst.l d0
	movem.l (sp)+, d2-d7/a0/a2-a4
	rts
	.bend  ; activate
.endsection
.endmodule
