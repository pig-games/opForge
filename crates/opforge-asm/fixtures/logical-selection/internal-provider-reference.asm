.module main
.cpu 68020
.region rom,$1000,$10ff
.use a (run) as a
.use b (run) as b
.section root
.word a.run
.endsection
.place root in rom
.place app in rom
.output "logical-result",format=bin,sections=root,app
.endmodule
.module a
.cpu 68020
.pub
.use dep (lower) as p map { code -> app }
.section app
run .block
.word p.lower
.bend
.endsection
.endmodule
.module b
.cpu 68020
.pub
.use dep (lower) as q map { code -> other }
.section other
run .block
.word q.lower
.bend
.endsection
.endmodule
.module dep
.cpu 68020
.pub
.section code,logical
lower .block
.word upper
.bend
.endsection
.section code,logical
upper .block
.byte $22
.bend
.endsection
.endmodule
