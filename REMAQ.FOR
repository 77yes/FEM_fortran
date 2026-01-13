      SUBROUTINE REMAQ(RM1,RM3)
      DOUBLE PRECISION RM1,RM3,AIK
      DIMENSION RM1(1),RM3(1)
      COMMON/RABGAU/NS1,NL1,LDM,INS,NSL,N2S,INSS,IDM,NES
      COMMON/PARGAU/NEQ,NST,NB,NL
      COMMON/DRIWG/LOA,TIME,NDRIW,ISUH
      IL=1
      IS=1
      I=1
    5 I=I+1
      IF(I-NB)1,1,2
    1 INR=IDM-I
      IF(INR)2,92,92
   92 IS=IS+NST
      INR=INR+IS
      IL=IL+NL
      ILK=IL+NL1
      KS=I-NS1
      IF(KS-1)80,80,10
   10 KS=IS-N2S
      ISK=IS-1
      KSD=KS-NST
      LDK=-NSL
      GO TO 8
   80 KSD=-NS1
      LDK=-ILK
      ISK=IS-KS
    8 KS=KS+NS1
      IF(KS-IS)6,5,5
    6 KSD=KSD+NST
      IF(RM1(KS))9,88,9
   88 LDK=LDK+NL
      IF(ISK-INR)37,37,8
   37 ISK=ISK+1
      GOTO 8
    9 AIK=-RM1(KS)/RM1(KSD)
      IF(LOA)91,91,90
   91 IF(ISK-INR)93,93,94
   93 ISK=ISK+1
   94 KJ=KS
      DO 7 IJ=IS,ISK
      RM1(IJ)=RM1(IJ)+AIK*RM1(KJ)
    7 KJ=KJ+1
   90 IF(NL1)8,4,3
    4 LDK=LDK+NL
      KL=IL+LDK
      RM3(IL)=RM3(IL)+AIK*RM3(KL)
      GO TO 8
    3 LDK=LDK+NL
      DO 11 L=IL,ILK
      KL=L+LDK
   11 RM3(L)=RM3(L)+AIK*RM3(KL)
      GO TO 8
    2 CONTINUE
      RETURN
      END
