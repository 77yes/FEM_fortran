      SUBROUTINE GALOA(RM,MR,B)
      DOUBLE PRECISION RM,B,BKK
      DIMENSION RM(MR),B(1)
      COMMON/PARGAU/NEQ,NST,NB,NL
      COMMON/DRIWG/LOA,TIME,NDRIW,ISUH
      NS1=NST-1
      NEQS=NEQ-NS1
      NES=(NEQ-1)/NB+1
      INS=NB*NST
      INSP=INS+1
      DO 53 K=1,NEQ
      IF(B(K))54,53,54
   53 CONTINUE
      K=NEQ
   54 NIS=(K-1)/NB+1
      K=NIS*NB-NB
      DO 55 ISU=NIS,NES
      CALL RLIM(ISU,RM,MR)
      KS=-NS1
   57 KS=KS+NST
      IF(KS-INS)56,55,55
   56 K=K+1
      IF(K-NEQ)62,52,52
   62 KI=KS
      BKK=-B(K)/RM(KS)
      IF(K-NEQS)60,60,61
   61 KINS=NEQ
      GO TO 58
   60 KINS=K+NS1
   58 I=K+1
      DO 59 J=I,KINS
      KI=KI+1
   59 B(J)=B(J)+BKK*RM(KI)
      GO TO 57
   55 CONTINUE
   52 CONTINUE
      K=NES*NB+1
      ISU=NES+1
   30 ISU=ISU-1
      IF(ISU)31,31,32
   32 KS=INSP
      CALL RLIM(ISU,RM,MR)
   39 KS=KS-NST
      IF(KS)30,30,33
   33 K=K-1
      KJ=KS
      BKK=0.D0
      IF(K-NEQS)35,35,36
   36 KINS=NEQ
      IF(K-NEQ)34,38,39
   35 KINS=K+NS1
   34 I=K+1
      DO 37 J=I,KINS
      KJ=KJ+1
   37 BKK=BKK-B(J)*RM(KJ)
   38 B(K)=(BKK+B(K))/RM(KS)
      GO TO 39
   31 CONTINUE
      RETURN
      END
