; Native tokenizer VM mutable runtime state.

	.module opforge.vm.tkvm.state
	.cpu 68020
	.pub
	.use opforge.vm.tkvm.demo_program
	.use opforge.vm.tkvm.abi as abi

TKVM_DEFAULT_MAX_STEPS_PER_LINE = 2048

	.section data, kind=data
	.pub

TkvmStepBudget
	.long TKVM_DEFAULT_MAX_STEPS_PER_LINE

TkvmProgramStateTablePtr
	.long demo_program.DemoStateEntryOffsets

TkvmProgramStateCount
	.long 1

TkvmProgramStartState
	.word 0

TkvmCaseRule
	.word abi.CASE_LOWER

TkvmLastFailureKind
	.word 0

TkvmLastFailureOperand
	.word 0

	.endsection
	.endmodule
