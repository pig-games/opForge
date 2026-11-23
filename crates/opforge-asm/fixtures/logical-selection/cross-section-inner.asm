.module main
.cpu 68020
.region rom,$1000,$10ff
.use dep (outer) as d map { code -> app }
.section app
.word d.outer.inner
.endsection
.place app in rom
.output "logical-result",format=bin,sections=app
.endmodule
.module dep
.cpu 68020
.pub
.section code,logical
outer .block
.byte $11
.endsection
.section Code,logical
inner: .byte $22
.bend
.endsection
.endmodule
