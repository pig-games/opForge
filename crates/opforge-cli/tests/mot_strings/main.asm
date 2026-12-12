*************
* Byte table
*************
msg:  DC.B "A,B;C * D",0,'x;*',",",$ff
      EVEN ; odd address
base: DC.B 1,2
      EVEN ; already aligned
last: DC.B "Z"
      EVEN ; trailing padding
