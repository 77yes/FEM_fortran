      SUBROUTINE ZAKREP(I1,I2,I3,K1,K2,K3,IZ,NF)
      COMMON/DIMS/M1,M2,M3
      DIMENSION NF(1)
      DO 1 L1=I1,K1
      DO 1 L2=I2,K2
      DO 1 L3=I3,K3
      NU=L1+M1*(L2-1)+M1*M2*(L3-1)
    1 NF(NU)=NF(NU)-IZ
      RETURN
      END
