      FUNCTION IPRZAK(IZ,I1,I2,I3)
      J=IZ
      J=J-J/64*64
      J=7-J
      I1=0
      I2=0
      I3=0
      IF(J.EQ.0)RETURN
      GOTO(10,2,10,2,10,2,10),J
   10 I1=1
    2 CONTINUE
      GOTO(3,20,20,3,3,20,20),J
   20 I2=1
    3 CONTINUE
      GOTO(4,4,4,30,30,30,30),J
   30 I3=1
    4 CONTINUE
      IPRZAK=0
      RETURN
      END
