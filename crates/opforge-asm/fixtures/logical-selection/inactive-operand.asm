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
gate .var 0
.section code,logical
entry .block
.if gate
.word upper
.else
.byte $11
.endif
.bend
.endsection
.section Code,logical
upper .block
.byte $22
.bend
.endsection
.endmodule
