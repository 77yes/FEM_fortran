      SUBROUTINE GKNG(GK,GN,C)
      DOUBLE PRECISION GK,GN,C,P1,P2,P3,P4,P5,P6
      DIMENSION C(1),GK(1),GN(1)
      P1=C(1)
      P2=C(2)
      P3=C(3)
      P4=C(4)
      P5=C(5)
      P6=C(6)
      GK(1)=P1*P1+P2*P2+P3*P3
      GK(4)=P4*P4+P5*P5+P6*P6
      GK(2)=P1*P4+P2*P5+P3*P6
      GK(3)=GK(2)
      CALL OBRM22(GK,GN)
      RETURN
      END
