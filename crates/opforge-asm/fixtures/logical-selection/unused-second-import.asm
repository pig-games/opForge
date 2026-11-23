.module main
.cpu 68020
.region rom,$1000,$10ff
.use dep (lower,upper) as d map { code -> app }
.use dep (lower,upper) as e map { code -> other }
.section app
.word d.lower
.endsection
.section other
.endsection
.place app in rom
.place other in rom
.output "logical-result",format=bin,sections=app
.endmodule
.module dep
.cpu 68020
.pub
.section code,logical
lower .block
.byte $11
.bend
.endsection
.section Code,logical
upper .block
k .const 7
.byte $22
.bend
.endsection
.endmodule
