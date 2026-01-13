      SUBROUTINE ALPRO(AL,JN,LA,MA)
      DOUBLE PRECISION AL,O1,O2,O3,X1,X2,X3,
     ,STX,DET,A3,A2,A1
      DIMENSION AL(JN,JN),LA(JN),MA(JN)
      COMMON/KSO/MM,NN,LL,LO(5)
      MMH=MM-1
      NNH=NN-1
      LLH=LL-1
      MN=MM*NN
      DO 1 K=1,LL
      A3=K
      GOTO(11,12,13),LLH
   11 O3=2.D0*A3-3.D0
      GOTO 14
   12 O3=A3-2.D0
      GOTO 14
   13 O3=(2.D0*A3-5.D0)/3.D0
   14 DO 1 J=1,NN
      A2=J
      GOTO(21,22,23),NNH
   21 O2=2.D0*A2-3.D0
      GOTO 24
   22 O2=A2-2.D0
      GOTO 24
   23 O2=(2.D0*A2-5.D0)/3.D0
   24 DO 1 I=1,MM
      A1=I
      GOTO(31,32,33),MMH
   31 O1=2.D0*A1-3.D0
      GOTO 34
   32 O1=A1-2.D0
      GOTO 34
   33 O1=(2.D0*A1-5.D0)/3.D0
   34 N=I+MM*(J-1)+MN*(K-1)
      DO 1 KK=1,LL
      LT3=KK-1
      DO 1 JJ=1,NN
      LT2=JJ-1
      DO 1 II=1,MM
      LT1=II-1
      M=II+MM*(JJ-1)+MN*(KK-1)
      X1=STX(LT1,O1)
      X2=STX(LT2,O2)
      X3=STX(LT3,O3)
    1 AL(N,M)=X1*X2*X3
      CALL OBRATM(AL,JN,DET,LA,MA)
      RETURN
      END
