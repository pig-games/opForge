; Build-time host selection shared by the evaluator and its direct probe.
.ifdef OPFORGE_NATIVE_68080
	.use opforge.vm.exprvm.readers_68080 as reader
.else
	.use opforge.vm.exprvm.readers as reader
.endif
