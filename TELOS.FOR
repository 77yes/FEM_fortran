      SUBROUTINE TELOS(I1,I2,I3,K1,K2,K3,NF)
      COMMON/DIMS/M1,M2,M3
      DIMENSION NF(1)
      DO 1 L1=I1,K1
      DO 1 L2=I2,K2
      DO 1 L3=I3,K3
      NU=L1+M1*(L2-1)+M1*M2*(L3-1)
      IF(L1.LT.K1.AND.L2.LT.K2.AND.L3.LT.K3)GOTO 2
      NF(NU)=7
      GOTO 1
    2 NF(NU)=71
    1 CONTINUE
      RETURN
      END
