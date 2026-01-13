      SUBROUTINE AKMG2(RMN,MAT,MNL,AL,XE,US,NG)
      COMMON/KKTI/KTI(3)
      DOUBLE PRECISION CSI,AS,D,CK,WX,AL,
     ,XE,US,WU,GK,GN,O1,O2,Q1,Q2,S,FUNS,
     ,AQ,C,AGP
      COMMON/ACSI/CSI(3,10),AS(3,10)
      COMMON/DETS/D
      DIMENSION CK(6),WX(48),AL(1),XE(1),US(1),WU(16),
     ,GK(2,2),GN(2,2)
      DOUBLE PRECISION RMN
      DIMENSION RMN(1)
      GOTO(1,1,2,2,3,3),NG
    1 NT1=2
      NT2=3
      GOTO 4
    2 NT1=1
      NT2=3
      GOTO 4
    3 NT1=1
      NT2=2
    4 CONTINUE
      DO 9 I=1,MAT
    9 RMN(I)=0.D0
      CALL WPRO(WX(1),MNL,XE(1),AL)
      CALL WPRO(WX(MNL+1),MNL,XE(MNL+1),AL)
      CALL WPRO(WX(2*MNL+1),MNL,XE(2*MNL+1),AL)
      KT1=KTI(NT1)
      KT2=KTI(NT2)
      CALL WPRO(WU,MNL,US,AL)
      DO 10 I=1,KT1
      O1=CSI(NT1,I)
      Q1=AS(NT1,I)
      DO 10 J=1,KT2
      O2=CSI(NT2,J)
      Q2=AS(NT2,J)
      CALL CKPROG(CK,MNL,WX,O1,O2)
      CALL GKNG(GK,GN,CK)
      S=FUNS(WU,O1,O2)
      AQ=Q1*Q2*DSQRT(D)*S
      MK=0
      DO 20 IJ=1,MNL
      ITEK=MNL*(IJ-1)+1
      C=FUNS(AL(ITEK),O1,O2)
      MK=MK+1
      AGP=C*AQ
   20 RMN(MK)=RMN(MK)+AGP
   10 CONTINUE
      RETURN
      END
