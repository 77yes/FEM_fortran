      SUBROUTINE ISPMAT(AR,NBL,NSTR)
      DOUBLE PRECISION AR,A
      DIMENSION AR(1)
      DO 1 I=1,NBL
      NU=1+NSTR*(I-1)
      A=AR(NU)
      A=DABS(A)
      IF(A.EQ.0.D0)AR(NU)=1.D0
    1 CONTINUE
      RETURN
      END
