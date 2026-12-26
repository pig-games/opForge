 XDEF _Answer
 XREF _External
_Answer:
 move.l #_External+4,d0
 lea local,a0
 rts
local:
 DC.L _Answer
