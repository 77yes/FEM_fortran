      SUBROUTINE NMAQ1(NF,NG,X,T,Q,NUX)
      COMMON/KSO/M,N,L,LO(5)
      DOUBLE PRECISION X,Q,T,AL,W,
     ,XE,VT,BT,V
      DIMENSION X(NUX,3),Q(NUX,3),NF(1),NG(1),T(1),
     *AL(64),W(24),XE(24),VT(8),BT(8),V(24),LA(8),MA(8)
      MN=M*N
      MNL=MN*L
      MNL3=MNL*3
      CALL ALPRO(AL,MNL,LA,MA)
      CALL FOTEPQ(NF,X,T,Q,NUX,AL,MNL3,W,XE,
     *VT,BT,V,MN,MNL)
      RETURN
      END
