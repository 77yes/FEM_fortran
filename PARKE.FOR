      SUBROUTINE PARKE(M,N,L)
      DOUBLE PRECISION ACSI,AAS,CSI,AS
      COMMON/ACSI/ACSI(3,10),AAS(3,10)
      COMMON/KKTI/KT1,KT2,KT3
      COMMON/CSI/CSI(10),AS(10)
      COMMON/IUPR/MRE,MCX,MAT,IRE
      COMMON/KSO/LDK(8)
      COMMON/PARLIS/NAR
      LDK(1)=M
      LDK(2)=N
      LDK(3)=L
      LDK(4)=1
      MNL=M*N*L
      KT1=M
      KT2=N
      KT3=L
      MCX=1
      IF(MNL.EQ.12)MCX=2
      IF(MNL.EQ.16)MCX=3
      IF(MNL.EQ.18)MCX=4
      IF(MNL.EQ.24)MCX=5
      IF(MNL.EQ.27)MCX=6
      IF(MNL.EQ.32)MCX=7
      IF(MNL.EQ.36)MCX=8
      IF(MNL.EQ.48)MCX=9
      IF(MNL.EQ.64)MCX=10
      CALL IPAMAT(NAR)
      CALL FGAUS(KT1)
      DO 1 I=1,KT1
      ACSI(1,I)=CSI(I)
    1 AAS(1,I)=AS(I)
      CALL FGAUS(KT2)
      DO 2 I=1,KT2
      ACSI(2,I)=CSI(I)
    2 AAS(2,I)=AS(I)
      CALL FGAUS(KT3)
      DO 3 I=1,KT3
      ACSI(3,I)=CSI(I)
    3 AAS(3,I)=AS(I)
      RETURN
      END
