      SUBROUTINE PNTS(NUMB,NG)
      COMMON/DIMS/M1,M2,M3
      COMMON/JN16/NN(16)
      COMMON/KSO/M,N,L,LO(5)
      COMMON/NUKE/KU(16)
      KN=0
      MH=1
      NH=1
      LH=1
      MK=M
      NK=N
      LK=L
      GOTO(1,2,3,4,5,6),NG
    1 MK=1
      GOTO 10
    2 MH=M
      GOTO 10
    3 NK=1
      GOTO 10
    4 NH=N
      GOTO 10
    5 LK=1
      GOTO 10
    6 LH=L
   10 DO 20 K=LH,LK
      DO 20 J=NH,NK
      DO 20 I=MH,MK
      KN=KN+1
      NU=I+M*(J-1)+M*N*(K-1)
      KU(KN)=NU
   20 NN(KN)=NUMB+I-1+M1*(J-1)+M1*M2*(K-1)
      RETURN
      END
