      DOUBLE PRECISION FUNCTION FUN(W,O1,O2,O3)
      COMMON/KSO/M,N,L,LO(5)
      DOUBLE PRECISION W,O1,O2,O3,STX,X1,X2,X3
      DIMENSION W(1)
      DOUBLE PRECISION A
      MN=M*N
      A=0.D0
      DO 1 K=1,L
      LL=K-1
      X3=STX(LL,O3)
      DO 1 J=1,N
      NN=J-1
      X2=STX(NN,O2)
      DO 1 I=1,M
      MM=I-1
      X1=STX(MM,O1)
      NU=I+M*(J-1)+MN*(K-1)
      C=W(NU)*X1*X2*X3
    1 A=A+C
      FUN=A
      RETURN
      END
