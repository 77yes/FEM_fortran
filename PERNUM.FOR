      SUBROUTINE PERNUM(MNL,NNN,NDD)
      DIMENSION NNN(1),NDD(1),KK(64)
      DO 1 I=1,MNL
    1 KK(I)=NNN(I)
      DO 2 I=1,MNL
      MIN=1000000
      DO 3 J=1,MNL
      NU=KK(J)
      IF(NU.LT.MIN)GO TO 4
      GO TO 3
    4 MIN=NU
      K=J
    3 CONTINUE
      NDD(I)=K
      KK(K)=1000000
    2 NNN(I)=MIN
      RETURN
      END
