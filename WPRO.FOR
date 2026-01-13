      SUBROUTINE WPRO(W,MNL,X,AL)
      DOUBLE PRECISION W,X,AL,C
      DIMENSION W(1),X(1),AL(1)
      DOUBLE PRECISION AP
      DO 10 I=1,MNL
      AP=0.D0
      DO 20 J=1,MNL
      K=I+MNL*(J-1)
      C=AL(K)*X(J)
   20 AP=AP+C
   10 W(I)=AP
      RETURN
      END
