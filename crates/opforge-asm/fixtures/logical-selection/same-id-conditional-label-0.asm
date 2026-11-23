.module main
.cpu 68020
.region rom,$1000,$10ff
.use dep (entry) as d map { code -> app }
.section app
.word d.entry
.endsection
.place app in rom
.output "logical-result",format=bin,sections=app
.endmodule
.module dep
.cpu 68020
.pub
gate .const 0
.section code,logical
.if gate
entry: .byte $11
.endif
.endsection
.section Code,logical
.if !gate
entry: .byte $22
.endif
.endsection
.endmodule
