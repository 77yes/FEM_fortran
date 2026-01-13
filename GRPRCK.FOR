      SUBROUTINE GRPRCK(NU,CK)
      COMMON/PRCILC/PREO,SVER,IPRI
      LOGICAL PREO,SVER
      DOUBLE PRECISION CK,ALF,CA,SA
      DIMENSION CK(3,3)
      COMMON/DIMS/M1,M2,M3
      KS3=KOS(NU,3)
      SVER=.FALSE.
      IF(KS3.EQ.M3)GOTO 1
      GOTO 2
    1 CONTINUE
      SVER=.TRUE.
      ALF=DATAN(1.D0)
      CA=DCOS(ALF)
      SA=DSIN(ALF)
      CK(1,1)=CA
      CK(2,1)=SA
      CK(3,1)=0.D0
      CK(1,2)=-SA
      CK(2,2)=CA
      CK(3,2)=0.D0
      CK(1,3)=0.D0
      CK(2,3)=0.D0
      CK(3,3)=1.D0
    2 CONTINUE
      RETURN
      END
