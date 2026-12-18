; Extract a prepared invocation head; compare individual caller-owned exposures.
; @opforge-owner: opforge.vm.prvm.statement_route
	.module opforge.vm.prvm.statement_route
	.cpu 68020
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_inputs as inputs
	.use opforge.vm.prvm.statement_facets as facets
	.use opforge.vm.prvm.statement_policy as policy
	.use opforge.vm.prvm.statement_text as utf8
	.use opforge.vm.prvm.statement_text_match as text
	.use opforge.vm.prvm.statement_invoke_req as request
	.include "../../debug/telemetry_macros.i"
	.pub
	.section code, kind=code
; A0/D0=InvocationInput/bytes,A1=shared budget. D0/status/CCR,D1=found,
; D2=label token,D3=head token,A2=policy; other registers preserved. No output is written.
extract	.block
	moveq #-1, d1
	bra.w extractPrepared
	.bend  ; extract

; Same ABI plus D1=steps from facets.validate on the very same immutable
; spans, or -1 to validate here. The request, policy and shared budget are
; always checked. No validation result survives the invocation.
extractPrepared	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d4-d7/a0-a1/a3-a6, -(sp)
	move.l d1, d7
	movea.l a0, a5
	movea.l a1, a4
	jsr request.headBudget
	bne.w failed
	move.l a4, d0
	beq.w invalid
	movea.l abi.InvocationInput.ProgramPtr(a5), a0
	move.l abi.InvocationInput.ProgramBytes(a5), d0
	movea.l a4, a2
	jsr policy.match
	bne.w failed
	movea.l a1, a6
	tst.l d7
	bmi.w validate
	movea.l a4, a0
	move.l d7, d1
	jsr inputs.charge
	bne.w failed
	bra.w checked
validate
	movea.l abi.InvocationInput.TokenPtr(a5), a0
	move.l abi.InvocationInput.TokenCount(a5), d0
	movea.l abi.InvocationInput.ArenaPtr(a5), a1
	move.l abi.InvocationInput.ArenaBytes(a5), d1
	jsr facets.validate
	bne.w failed
checked
	move.l #abi.NONE, d2
	moveq #0, d3
	tst.l abi.InvocationInput.TokenCount(a5)
	beq.w absent
	movea.l abi.InvocationInput.TokenPtr(a5), a3
	cmpi.b #abi.K_REGISTER, (a3)
	bhi.w absent
	btst #1, abi.InvocationPolicy.Flags(a6)
	beq.w head
	cmpi.l #1, abi.TokenView.ColStart(a3)
	beq.w label
	cmpi.l #2, abi.InvocationInput.TokenCount(a5)
	blo.w head
	cmpi.b #abi.K_COLON, abi.TOKEN_BYTES(a3)
	bne.w head
	move.l abi.TokenView.ColEnd(a3), d4
	cmp.l abi.TOKEN_BYTES+abi.TokenView.ColStart(a3), d4
	bne.w head
label
	moveq #0, d2
	moveq #1, d3
	cmpi.l #1, abi.InvocationInput.TokenCount(a5)
	beq.w absent
	move.l abi.TokenView.ColEnd(a3), d4
	adda.w #abi.TOKEN_BYTES, a3
	cmpi.b #abi.K_COLON, (a3)
	bne.w head
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	cmp.l abi.TokenView.ColStart(a3), d4
	bne.w head
	addq.l #1, d3
	adda.w #abi.TOKEN_BYTES, a3
head
	cmp.l abi.InvocationInput.TokenCount(a5), d3
	bhs.w absent
	cmpi.b #abi.K_REGISTER, (a3)
	bhi.w absent
	movea.l a6, a2
	moveq #1, d1
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w failed
absent
	moveq #abi.OK, d0
failed
	suba.l a2, a2
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
done
	.TELEMETRY_VM_LEAVE
	tst.l d0
	movem.l (sp)+, d4-d7/a0-a1/a3-a6
	rts
	.bend  ; extractPrepared
; A0/D0=validated head,A1/D1=one complete key,A2=validated policy,A3=budget.
; D0/status/CCR,D1=prefix match; others preserved. The budget must be disjoint
; from every readable span; reject aliasing before charging. Every key is validated,
; including keys outside the longest group. Exposure policy stays with caller.
prefix	.block
	movem.l d2-d4/a0-a2/a4-a5, -(sp)
	move.l d0, d2
	move.l d1, d3
	beq.w invalid
	movea.l a0, a4
	movea.l a1, a5
	movea.l a3, a0
	jsr inputs.budget
	bne.w failed
	movea.l a4, a0
	move.l d2, d0
	bsr.w budgetSeparate
	bne.w failed
	movea.l a5, a0
	move.l d3, d0
	bsr.w budgetSeparate
	bne.w failed
	movea.l a2, a0
	moveq #abi.INVOCATION_POLICY_BYTES, d0
	bsr.w budgetSeparate
	bne.w failed
	movea.l a5, a0
	move.l d3, d0
	movea.l a3, a1
	jsr utf8.validate
	bne.w failed
	cmp.l d2, d3
	bhi.w absent
	movea.l a4, a0
	movea.l a5, a1
	move.l d3, d0
	jsr text.equal
	bra.w done
invalid
	moveq #abi.INVALID_TOKEN, d0
	bra.w failed
absent
	moveq #abi.OK, d0
failed
	moveq #0, d1
done
	tst.l d0
	movem.l (sp)+, d2-d4/a0-a2/a4-a5
	rts
	.bend  ; prefix
	.priv
; A0/D0=readable span,A3=validated mutable budget. D0/status/CCR;
; others preserved. Validate the complete extent before checking separation.
budgetSeparate	.block
	movem.l d1-d2/a1, -(sp)
	move.l d0, d2
	jsr inputs.span
	bne.w done
	move.l d2, d0
	movea.l a3, a1
	moveq #4, d1
	jsr inputs.separate
done
	tst.l d0
	movem.l (sp)+, d1-d2/a1
	rts
	.bend  ; budgetSeparate
	.endsection
	.endmodule
