.module main
.cpu 68020
.region rom,$1000,$10ff
.use dep (outer) as d map { code -> app }
.section app
.word d.outer.saved1.value
.endsection
.place app in rom
.output "logical-result",format=bin,sections=app
.endmodule
.module dep
.cpu 68020
.pub
.section code,logical
outer .block
Info .struct
value .byte ?
.endstruct
saved1 .const Info {value:7}
.byte $11
.endsection
.section Code,logical
gate .var 0
.if gate
dep.outer.saved1.value: .byte $22
.endif
.bend
.endsection
.endmodule
