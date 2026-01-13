      SUBROUTINE QVIN3(RMN,MNL,UV,QV)
      DOUBLE PRECISION RMN,UV,QV,A
      DIMENSION RMN(1),UV(1),QV(1)
      M=0
      DO 1 I=1,MNL
      DO 1 II=1,3
      NU=(II-1)*MNL+I
      DO 1 J=I,MNL
      JHD=1
      IF(J.EQ.I)JHD=II
      DO 1 JJ=JHD,3
      M=M+1
      A=RMN(M)
      MU=(JJ-1)*MNL+J
      QV(NU)=QV(NU)-A*UV(MU)
      IF(NU.EQ.MU)GOTO 1
      QV(MU)=QV(MU)-A*UV(NU)
    1 CONTINUE
      RETURN
      END
