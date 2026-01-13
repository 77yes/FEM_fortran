      SUBROUTINE DEFCUE(F,W,V,O1,O2,O3)
      COMMON/KSO/M,N,L,LO(5)
      DOUBLE PRECISION F,W,V,O1,O2,O3,P1,P2,
     ,P3,D1,D2,D3,P11,P22,P33,P12,P21,P13,P31,
     ,P23,P32,X1,X2,X3,STX,XP1,XP2,XP3,
     ,PX1,PX2,PX3
      DIMENSION F(1),W(1),V(1)
      DIMENSION P1(64),P2(64),D1(64),D2(64),P3(64),D3(64)
      MM=M-1
      NN=N-1
      LL=L-1
      P11=0.D0
      P22=0.D0
      P33=0.D0
      P21=0.D0
      P12=0.D0
      P13=0.D0
      P31=0.D0
      P23=0.D0
      P32=0.D0
      MN=M*N
      DO 1 I=1,M
      MS=I-1
      X1=STX(MS,O1)
      XP1=MS*STX(MS-1,O1)
      DO 1 J=1,N
      NS=J-1
      X2=STX(NS,O2)
      XP2=NS*STX(NS-1,O2)
      DO 1 KK=1,L
      LS=KK-1
      X3=STX(LS,O3)
      XP3=LS*STX(LS-1,O3)
      PX1=XP1*X2*X3
      PX2=XP2*X1*X3
      PX3=XP3*X1*X2
      K=MN*LS+M*NS+MS+1
      P1(K)=W(K)*PX1
      D1(K)=V(K)*PX1
      P2(K)=W(K)*PX2
      D2(K)=V(K)*PX2
      P3(K)=W(K)*PX3
      D3(K)=V(K)*PX3
    1 CONTINUE
      DO 2 I=1,M
      MS=I-1
      DO 2 J=1,N
      NS=J-1
      DO 2 KK=1,L
      LS=KK-1
      KW=MN*LS+M*NS+MS+1
      DO 2 II=1,M
      MMS=II-1
      M1=MS+MMS
      DO 2 JJ=1,N
      NNS=JJ-1
      N1=NS+NNS
      DO 2 KKK=1,L
      LLS=KKK-1
      L1=LS+LLS
      KV=MN*LLS+M*NNS+MMS+1
      IF(MS.GT.0.AND.MMS.GT.0.AND.M1.LE.M.
     ,AND.N1.LE.NN.AND.L1.LE.LL)P11=P11+P1(KW)*D1(KV)
      IF(NS.GT.0.AND.NNS.GT.0.AND.N1.LE.N.
     ,AND.M1.LE.MM.AND.L1.LE.LL)P22=P22+P2(KW)*D2(KV)
      IF(LS.GT.0.AND.LLS.GT.0.AND.L1.LE.L.
     ,AND.M1.LE.MM.AND.N1.LE.NN)P33=P33+P3(KW)*D3(KV)
      IF(MS.GT.0.AND.NNS.GT.0.AND.M1.LE.MM.
     ,AND.N1.LE.NN.AND.L1.LE.LL)P12=P12+P1(KW)*D2(KV)
      IF(NS.GT.0.AND.MMS.GT.0.AND.N1.LE.NN.
     ,AND.M1.LE.MM.AND.L1.LE.LL)P21=P21+P2(KW)*D1(KV)
      IF(MS.GT.0.AND.LLS.GT.0.AND.M1.LE.MM.
     ,AND.L1.LE.LL.AND.N1.LE.NN)P13=P13+P1(KW)*D3(KV)
      IF(LS.GT.0.AND.MMS.GT.0.AND.L1.LE.LL.
     ,AND.M1.LE.MM.AND.N1.LE.NN)P31=P31+P3(KW)*D1(KV)
      IF(NS.GT.0.AND.LLS.GT.0.AND.N1.LE.NN.
     ,AND.L1.LE.LL.AND.M1.LE.MM)P23=P23+P2(KW)*D3(KV)
      IF(LS.GT.0.AND.NNS.GT.0.AND.L1.LE.LL.
     ,AND.N1.LE.NN.AND.M1.LE.MM)P32=P32+P3(KW)*D2(KV)
    2 CONTINUE
      F(1)=P11
      F(5)=P22
      F(9)=P33
      F(4)=0.5D0*(P12+P21)
      F(7)=0.5D0*(P13+P31)
      F(8)=0.5D0*(P23+P32)
      RETURN
      END
