      SUBROUTINE QTEP3(V,MNL)
      DOUBLE PRECISION V,C,W1,W2,W3
      DIMENSION V(1),C(9)
      COMMON/JN64/NN(64)
      COMMON/PRCILC/PREO,SVER,IPRI
      LOGICAL PREO,SVER
      DO 1 I=1,MNL
      NU=NN(I)
      CALL GRPRCK(NU,C)
      IF(.NOT.SVER)GOTO 1
      N1=I
      N2=I+MNL
      N3=I+2*MNL
      W1=V(N1)*C(1)+V(N2)*C(4)+V(N3)*C(7)
      W2=V(N1)*C(2)+V(N2)*C(5)+V(N3)*C(8)
      W3=V(N1)*C(3)+V(N2)*C(6)+V(N3)*C(9)
      V(N1)=W1
      V(N2)=W2
      V(N3)=W3
    1 CONTINUE
      RETURN
      END
