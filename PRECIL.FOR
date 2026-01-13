      SUBROUTINE PRECIL(RMN,MNL)
      COMMON/JN64/NN(64)
      COMMON/PRCILC/PREO,SVER,IPRI
      LOGICAL PREO,SVER
      DOUBLE PRECISION RMN,CI,CJ,G,C,AGG,CAI,CAJ
      DIMENSION CI(9),CJ(9),G(9),C(9),RMN(1)
      DATA C/1.D0,3*0.D0,1.D0,3*0.D0,1.D0/
      MMM=6*MNL+2
      DO 1 I=1,MNL
      IP=1
      ND=(I-1)*3
      NU=NN(I)
      CALL GRPRCK(NU,CI)
      IF(.NOT.SVER)IP=0
      DO 1 J=I,MNL
      JP=1
      MD=(J-1)*3
      MU=NN(J)
      CALL GRPRCK(MU,CJ)
      IF(.NOT.SVER)JP=0
      DO 2 II=1,3
      N=ND+II
      DO 2 JJ=1,3
      M=MD+JJ
      IG=(JJ-1)*3+II
      AGG=0.D0
      IF(M.LT.N)GOTO 2
      DO 3 IIS=1,3
      NS=ND+IIS
      ICI=(IIS-1)*3+II
      CAI=CI(ICI)
      IF(IP.EQ.0)CAI=C(ICI)
      NUMD=(MMM-NS)*(NS-1)/2-NS+1
      DO 3 JJS=1,3
      MS=MD+JJS
      ICJ=(JJS-1)*3+JJ
      CAJ=CJ(ICJ)
      IF(JP.EQ.0)CAJ=C(ICJ)
      NUM=NUMD+MS
      IF(MS.LT.NS)NUM=(MMM-MS)*(MS-1)/2-MS+NS+1
    3 AGG=AGG+RMN(NUM)*CAI*CAJ
      G(IG)=AGG
    2 CONTINUE
      DO 4 II=1,3
      N=ND+II
      NUMD=(MMM-N)*(N-1)/2-N+1
      DO 4 JJ=1,3
      M=MD+JJ
      IG=(JJ-1)*3+II
      IF(M.LT.N)GOTO 4
      NUM=NUMD+M
      RMN(NUM)=G(IG)
    4 CONTINUE
    1 CONTINUE
      RETURN
      END
