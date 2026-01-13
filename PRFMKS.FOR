      SUBROUTINE PRFMKS(PFU,W,O1,O2)
      DOUBLE PRECISION PFU,W,O1,O2,X1,X2,STX,C
      DIMENSION PFU(1),W(1)
      COMMON/KSOS/M,N
      DOUBLE PRECISION A
      A=0.D0
      DO 1 J=1,N
      JJ=J-1
      X2=STX(JJ,O2)
      DO 1 I=2,M
      II=I-1
      IS=I-2
      X1=STX(IS,O1)
      NU=I+M*(J-1)
      C=II*X1*X2*W(NU)
    1 A=A+C
      PFU(1)=A
      A=0.D0
      DO 3 J=2,N
      JJ=J-1
      IS=J-2
      X2=STX(IS,O2)
      DO 3 I=1,M
      II=I-1
      X1=STX(II,O1)
      NU=I+M*(J-1)
      C=JJ*X1*X2*W(NU)
    3 A=A+C
      PFU(2)=A
      RETURN
      END
