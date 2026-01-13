      SUBROUTINE ALPROS(AL,JN,LA,MA)
      DOUBLE PRECISION AL,O1,O2,A,B,DET,STX,X1,X2
      DIMENSION AL(JN,JN),LA(JN),MA(JN)
      COMMON/KSOS/MM,NN
      MMH=MM-1
      NNH=NN-1
      DO 1 J=1,NN
      A=J
      GOTO(21,22,23),NNH
   21 O2=2.D0*A-3.D0
      GOTO 24
   22 O2=A-2.D0
      GOTO 24
   23 O2=(2.D0*A-5.D0)/3.D0
   24 DO 1 I=1,MM
      B=I
      GOTO(31,32,33),MMH
   31 O1=2.D0*B-3.D0
      GOTO 34
   32 O1=B-2.D0
      GOTO 34
   33 O1=(2.D0*B-5.D0)/3.D0
   34 N=I+MM*(J-1)
      DO 1 JJ=1,NN
      LT2=JJ-1
      DO 1 II=1,MM
      LT1=II-1
      M=II+MM*(JJ-1)
      X1=STX(LT1,O1)
      X2=STX(LT2,O2)
    1 AL(N,M)=X1*X2
      CALL OBRATM(AL,JN,DET,LA,MA)
      RETURN
      END
