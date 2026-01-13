      SUBROUTINE GKN(GK,GN,CK)
      DOUBLE PRECISION GK,GN,CK,C1,C2,C3,C4,
     ,C5,C6,C7,C8,C9
      DIMENSION GN(1)
      DIMENSION GK(1),CK(1)
      C1=CK(1)
      C2=CK(2)
      C3=CK(3)
      C4=CK(4)
      C5=CK(5)
      C6=CK(6)
      C7=CK(7)
      C8=CK(8)
      C9=CK(9)
      GK(1)=C1*C1+C2*C2+C3*C3
      GK(5)=C4*C4+C5*C5+C6*C6
      GK(9)=C7*C7+C8*C8+C9*C9
      GK(4)=C1*C4+C2*C5+C3*C6
      GK(7)=C1*C7+C2*C8+C3*C9
      GK(8)=C4*C7+C5*C8+C6*C9
      GK(2)=GK(4)
      GK(3)=GK(7)
      GK(6)=GK(8)
      CALL OBRM33(GK,GN)
      RETURN
      END
