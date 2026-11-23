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
.place other in rom
.output "logical-result",format=bin,sections=root,app,other
.endmodule
.module b
.cpu 68020
.pub
.use dep (lower) as q map { code -> other }
.section other
run .word q.lower
.endsection
.endmodule
.module a
.cpu 68020
.pub
.use dep (lower) as p map { code -> app }
.section app
run .word p.lower
.endsection
.endmodule
.module dep
.cpu 68020
.pub
.section code,logical
lower .block
.byte $11
.bend
.endsection
.endmodule
