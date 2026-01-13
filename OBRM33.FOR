      SUBROUTINE OBRM33(A,B)
C
C     OÅPAôEHàE MATPàñõ 3-ÉO èOPüÑKA
C
      DOUBLE PRECISION A,B,D,P1,P2,P3,
     ,P4,P5,P6,P7,P8,P9
      COMMON/DET/D
      DIMENSION A(1),B(1)
      P1=A(1)
      P2=A(2)
      P3=A(3)
      P4=A(4)
      P5=A(5)
      P6=A(6)
      P7=A(7)
      P8=A(8)
      P9=A(9)
      D=P1*P5*P9+P2*P6*P7+P4*P8*P3-
     -P3*P5*P7-P2*P4*P9-P6*P8*P1
      B(1)=(P5*P9-P6*P8)/D
      B(4)=(P6*P7-P4*P9)/D
      B(7)=(P4*P8-P5*P7)/D
      B(2)=(P3*P8-P2*P9)/D
      B(5)=(P1*P9-P3*P7)/D
      B(8)=(P2*P7-P1*P8)/D
      B(3)=(P2*P6-P3*P5)/D
      B(6)=(P3*P4-P1*P6)/D
      B(9)=(P1*P5-P2*P4)/D
      RETURN
      END
