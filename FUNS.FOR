      DOUBLE PRECISION FUNCTION FUNS(W,O1,O2)
      DOUBLE PRECISION W,O1,O2,X1,X2,STX,C
      COMMON/KSOS/M,N
      DIMENSION W(1)
      DOUBLE PRECISION A
      A=0.D0
      DO 1 J=1,N
      NN=J-1
      X2=STX(NN,O2)
      DO 1 I=1,M
      MM=I-1
      X1=STX(MM,O1)
      NU=I+M*(J-1)
      C=W(NU)*X1*X2
    1 A=A+C
      FUNS=A
      RETURN
      END
