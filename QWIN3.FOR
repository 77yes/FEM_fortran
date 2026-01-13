      SUBROUTINE QWIN3(RMN,MNL,NF)
      COMMON/JN64/NN(64)
      DOUBLE PRECISION RMN
      DIMENSION RMN(1),NF(1)
      M=0
      DO 1 I=1,MNL
      NU=NN(I)
      IZ=NF(NU)
      IPZ=IPRZAK(IZ,I1,I2,I3)
      DO 1 II=1,3
      IST=1
      IF(II.EQ.1.AND.I1.EQ.1)IST=0
      IF(II.EQ.2.AND.I2.EQ.1)IST=0
      IF(II.EQ.3.AND.I3.EQ.1)IST=0
      DO 1 J=I,MNL
      JHD=1
      IF(J.EQ.I)JHD=II
      MU=NN(J)
      IZ=NF(MU)
      IPZ=IPRZAK(IZ,J1,J2,J3)
      DO 1 JJ=JHD,3
      M=M+1
      IF(JJ.EQ.1.AND.J1.EQ.1)RMN(M)=0.D0
      IF(JJ.EQ.2.AND.J2.EQ.1)RMN(M)=0.D0
      IF(JJ.EQ.3.AND.J3.EQ.1)RMN(M)=0.D0
      IF(IST.EQ.0)RMN(M)=0.D0
    1 CONTINUE
      RETURN
      END
