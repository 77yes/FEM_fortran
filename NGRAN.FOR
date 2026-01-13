      FUNCTION NGRAN(NF,NUKE)
      COMMON/DIMS/M1,M2,M3
      COMMON/KSO/M,N,L,LO(5)
      COMMON/NGR/IG(6)
      DIMENSION NF(1)
      IG(1)=0
      IG(2)=0
      IG(3)=0
      IG(4)=0
      IG(5)=0
      IG(6)=0
      KS1=KOS(NUKE,1)
      KS2=KOS(NUKE,2)
      KS3=KOS(NUKE,3)
      IF(KS1.GT.1)GOTO 1
      IG(1)=1
      GOTO 2
    1 NU=NUKE+1-M
      IP=NF(NU)
      IF(IP.LT.10)IG(1)=1
    2 NU=NUKE+M-1
      IP=NF(NU)
      IF(IP.LT.10)IG(2)=1
      IF(KS2.GT.1)GOTO 3
      IG(3)=1
      GOTO 4
    3 NU=NUKE-M1*(N-1)
      IP=NF(NU)
      IF(IP.LT.10)IG(3)=1
    4 NU=NUKE+M1*(N-1)
      IP=NF(NU)
      IF(IP.LT.10)IG(4)=1
      IF(KS3.GT.1)GOTO 5
      IG(5)=1
      GOTO 6
    5 NU=NUKE-M1*M2*(L-1)
       IP=NF(NU)
      IF(IP.LT.10)IG(5)=1
    6 NU=NUKE+M1*M2*(L-1)
      IP=NF(NU)
      IF(IP.LT.10)IG(6)=1
      NGRAN=0
      RETURN
      END
