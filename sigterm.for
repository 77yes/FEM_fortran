      SUBROUTINE SIGMATERM(ED,S,CK0,T)
C     ***************************************************************
C     Ž„Žƒ€ŒŒ€ „‹Ÿ ‚›—ˆ‘‹…ˆŸ ’…ŒŽ““ƒˆ• €Ÿ†…ˆ‰ ‚ ŠŽŒŽ‡ˆ’…
C     ***************************************************************
C
C      … „Ž„…‹€€
C
      DOUBLE PRECISION S,V,G,DETER,DD,T,E,SS
      DOUBLE PRECISION AC11,AC22,AM11,AM22
      DOUBLE PRECISION APOV,DET,SI,ED,CK0,PI
      DOUBLE PRECISION E11,E22,E33,V31,V32,V21,V13,V12,V23,G23,G21,G31
ccc      DOUBLE PRECISION alr,ax,ay,az 
      DOUBLE PRECISION ALFA,BETA
      DIMENSION S(3,3),V(3,3),G(3,3),ED(3,3)
      DIMENSION E(3,3),APOV(3,3),CK0(3,3),SI(3,3)
ccc      DIMENSION alr(3,3)
      COMMON/DET/DET
      COMMON/KAMOD/E11,E22,E33,G23,G21,G31
      COMMON/KAPUAS/V23,V32,V21,V12,V31,V13
      COMMON/TEVO/AC11,AC22
      COMMON/TEMA/AM11,AM22
      DATA APOV/9*0.D0/
      PI=4.D0*DATAN(1.D0)
C     …Ž•Ž„ˆŒ›… ‚›—ˆ‘‹…ˆŸ 
      CALL UPRUCOM
C     ŒŽ„“‹ˆ ““ƒŽ‘’ˆ I ˆ II Ž„€ ˆ‚…„…ŽƒŽ Ž’Ž’ŽŽƒŽ 
C     Œ€’…ˆ€‹€
      E(1,1)=E11 
      E(2,2)=E22
      E(3,3)=E33       
      G(3,1)=G31
      G(2,1)=G21
      G(2,3)=G23       
C     ŠŽ””ˆ–ˆ…’ “€‘‘Ž€ 
      V(2,3)=V23
      V(3,2)=V32 
      V(1,2)=V12 
      V(2,1)=V21 
      V(1,3)=V13
      V(3,1)=V31
C     Ž€Ž… €‚…‘’‚Ž
      G(1,2)=G(2,1)
      G(1,3)=G(3,1)
      G(3,2)=G(2,3)
C     ‹ŽŠ Ž…„…‹…ˆŸ ’…ŒŽ““ƒˆ• •€€Š’…ˆ‘’ˆŠ
c      ax=am11-(am11-ac11)*(((1.d0-vc)*ec*c1-
c     -(1.d0-vc)*(e22-c2*er))/((vr-vc)*e22))
c      write(4,*)'Ax=',Ax
c      ay=am11+(am11-ax)*v23-(am11-ac11)*(1.d0+vc)*((vr-v23)/(vr-vc))
c      az=ay
c      write(4,*)'Ay=',Ay
c      alr(1,1)=az
c      alr(2,2)=ax
c      alr(3,3)=ay
c      alr(1,2)=0.d0
c      alr(1,3)=0.d0
c      alr(2,1)=0.d0
c      alr(2,3)=0.d0
c      alr(3,1)=0.d0
c      alr(3,2)=0.d0
C     ŠŽ””ˆ–ˆ…’› ““ƒŽ‘’ˆ „‹Ÿ ’…•Œ…ŽƒŽ ‘‹“—€Ÿ        
      DETER=1.D0/(E(1,1)*E(2,2)*E(3,3))*(1.D0-V(2,3)*V(3,2)-V(1,2)*
     *V(2,1)-V(2,1)*V(1,3)*V(3,2)-V(3,1)*V(1,2)*V(2,3)-V(1,3)*V(3,1))
      DD=1.D0/DETER
      A11=1.D0/(E(2,2)*E(3,3))*(1.D0-V(2,3)*V(3,2))*DD
      A12=1.D0/(E(1,1)*E(3,3))*(V(1,2)+V(1,3)*V(3,2))*DD
      A13=1.D0/(E(1,1)*E(2,2))*(V(1,2)*V(2,3)+V(1,3))*DD
      A21=1.D0/(E(2,2)*E(3,3))*(V(2,1)+V(3,1)*V(2,3))*DD
      A22=1.D0/(E(1,1)*E(3,3))*(1.D0-V(1,3)*V(3,1))*DD
      A23=1.D0/(E(1,1)*E(2,2))*(V(2,3)+V(2,1)*V(1,3))*DD
      A31=1.D0/(E(2,2)*E(3,3))*(V(2,1)*V(3,2)+V(3,1))*DD
      A32=1.D0/(E(1,1)*E(3,3))*(V(3,2)+V(3,1)*V(1,2))*DD
      A33=1.D0/(E(1,1)*E(2,2))*(1.D0-V(2,1)*V(1,2))*DD
      S(1,1)=A11*ED(1,1)+A12*ED(2,2)+A13*ED(3,3)
      S(2,2)=A21*ED(1,1)+A22*ED(2,2)+A23*ED(3,3)
      S(3,3)=A31*ED(1,1)+A32*ED(2,2)+A33*ED(3,3)
      S(1,2)=2.D0*G(1,2)*ED(1,2) 
      S(2,1)=S(1,2) 
      S(1,3)=2.D0*G(1,3)*ED(1,3) 
      S(3,1)=S(1,3) 
      S(2,3)=2.D0*G(2,3)*ED(2,3) 
      S(3,2)=S(2,3)
C      write(4,*)'S',S
      CALL ALBE(CK0,ALFA,BETA)
      APOV(1,1)=DCOS(ALFA)*DCOS(BETA)
      APOV(1,2)=-DSIN(BETA)
      APOV(1,3)=-DSIN(ALFA)*DCOS(BETA)
      APOV(2,1)=DSIN(BETA)*DCOS(ALFA)
      APOV(2,2)=DCOS(BETA)
      APOV(2,3)=-DSIN(BETA)*DSIN(ALFA)
      APOV(3,1)=DSIN(ALFA)
      APOV(3,2)=0.D0
      APOV(3,3)=DCOS(ALFA)
c      write(4,*) APOV(1,1),APOV(1,2),APOV(1,3)
c      write(4,*) APOV(2,1),APOV(2,2),APOV(2,3)
c      write(4,*) APOV(3,1),APOV(3,2),APOV(3,3)
C      stop
      DO 11 I=1,3
      DO 11 J=1,3
      SS=0.D0
      DO 13 K=1,3
      DO 13 L=1,3
   13 SS=SS+S(K,L)*APOV(I,K)*APOV(J,L)
   11 SI(I,J)=SS
c      write(4,*)'S',SI
c      stop
 1001 CONTINUE
      DO 1 I=1,3
      DO 1 J=1,3
      SS=0.D0
      DO 3 K=1,3
      DO 3 L=1,3
    3 SS=SS+SI(K,L)*CK0(I,K)*CK0(J,L)
    1 S(I,J)=SS
c      write(4,*)'S',S
c      stop
      RETURN
      END
