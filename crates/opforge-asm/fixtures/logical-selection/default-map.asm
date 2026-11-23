.module main
.cpu 68020
.use dep (entry) as d
.region rom,$1000,$10ff
.section code
.word d.entry
.endsection
.place code in rom
.output "logical-result",format=bin,sections=code
.endmodule
.module dep
.cpu 68020
.pub
.section code,logical
entry .block
.byte $11
.bend
.endsection
.endmodule
