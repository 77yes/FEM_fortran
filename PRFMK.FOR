      SUBROUTINE PRFMK(PFU,MN,W,O1,O2,O3)
      DOUBLE PRECISION PFU,W,O1,O2,O3,X1,X2,X3,
     ,STX,C
      DIMENSION PFU(1),W(1)
      COMMON/KSO/M,N,L,LO(5)
      DOUBLE PRECISION A
      A=0.D0
      DO 1 K=1,L
      KK=K-1
      X3=STX(KK,O3)
      DO 1 J=1,N
      JJ=J-1
      X2=STX(JJ,O2)
      DO 1 I=2,M
      II=I-1
      IS=I-2
      X1=STX(IS,O1)
      NU=I+M*(J-1)+MN*(K-1)
      C=II*X1*X2*X3*W(NU)
    1 A=A+C
      PFU(1)=A
      A=0.D0
      DO 3 K=1,L
      KK=K-1
      X3=STX(KK,O3)
      DO 3 J=2,N
      JJ=J-1
      JS=J-2
      X2=STX(JS,O2)
      DO 3 I=1,M
      II=I-1
      X1=STX(II,O1)
      NU=I+M*(J-1)+MN*(K-1)
      C=JJ*X1*X2*X3*W(NU)
    3 A=A+C
      PFU(2)=A
      A=0.D0
      DO 5 K=2,L
      KK=K-1
      KS=K-2
      X3=STX(KS,O3)
      DO 5 J=1,N
      JJ=J-1
      X2=STX(JJ,O2)
      DO 5 I=1,M
      II=I-1
      X1=STX(II,O1)
      NU=I+M*(J-1)+MN*(K-1)
      C=KK*X1*X2*X3*W(NU)
    5 A=A+C
      PFU(3)=A
      RETURN
      END
