      SUBROUTINE TIPCK(N,U,X,MA,CK)
      DOUBLE PRECISION U,X,CK,PRS,F1,FO,F2,A,B,R
      COMMON/J123/J1,J2,J3
      COMMON/N1930/N19,N20,N21,N22,
     ,N14,N17,N24,N25,N31,N9,N33,N34
      DIMENSION U(MA,3),CK(3,3)
      DIMENSION X(MA,3)
      J=J1
      GOTO(1,2,3,4,5,6),J
    1 A=R(N20,N,X,MA)
      B=R(N,N21,X,MA)
      F1=U(N20,1)
      FO=U(N,1)
      F2=U(N21,1)
      CK(1,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N20,2)
      FO=U(N,2)
      F2=U(N21,2)
      CK(2,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N20,3)
      FO=U(N,3)
      F2=U(N21,3)
      CK(3,1)=PRS(J,A,B,F1,FO,F2)
      GOTO7
    2 A=R(N,N21,X,MA)
      B=R(N21,N22,X,MA)
      F1=U(N,1)
      FO=U(N21,1)
      F2=U(N22,1)
      CK(1,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N,2)
      FO=U(N21,2)
      F2=U(N22,2)
      CK(2,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N,3)
      FO=U(N21,3)
      F2=U(N22,3)
      CK(3,1)=PRS(J,A,B,F1,FO,F2)
      GOTO7
    3 A=R(N19,N20,X,MA)
      B=R(N20,N,X,MA)
      F1=U(N19,1)
      FO=U(N20,1)
      F2=U(N,1)
      CK(1,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N19,2)
      FO=U(N20,2)
      F2=U(N,2)
      CK(2,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N19,3)
      FO=U(N20,3)
      F2=U(N,3)
      CK(3,1)=PRS(J,A,B,F1,FO,F2)
      GOTO7
    4 A=R(N20,N,X,MA)
      B=0.D0
      F1=U(N20,1)
      FO=U(N,1)
      F2=0.D0
      CK(1,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N20,2)
      FO=U(N,2)
      F2=0.D0
      CK(2,1)=PRS(J,A,B,F1,FO,F2)
      F1=U(N20,3)
      FO=U(N,3)
      F2=0.D0
      CK(3,1)=PRS(J,A,B,F1,FO,F2)
      GOTO7
    5 A=0.D0
      B=R(N,N21,X,MA)
      F1=0.D0
      FO=U(N,1)
      F2=U(N21,1)
      CK(1,1)=PRS(J,A,B,F1,FO,F2)
      F1=0.D0
      FO=U(N,2)
      F2=U(N21,2)
      CK(2,1)=PRS(J,A,B,F1,FO,F2)
      F1=0.D0
      FO=U(N,3)
      F2=U(N21,3)
      CK(3,1)=PRS(J,A,B,F1,FO,F2)
      GOTO7
    6 CK(1,1)=0.D0
      CK(2,1)=0.D0
      CK(3,1)=0.D0
    7 J=J2
      GOTO(11,12,13,14,15,16),J
   11 A=R(N17,N,X,MA)
      B=R(N,N24,X,MA)
      F1=U(N17,1)
      FO=U(N,1)
      F2=U(N24,1)
      CK(1,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N17,2)
      FO=U(N,2)
      F2=U(N24,2)
      CK(2,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N17,3)
      FO=U(N,3)
      F2=U(N24,3)
      CK(3,2)=PRS(J,A,B,F1,FO,F2)
      GOTO 17
   12 A=R(N,N24,X,MA)
      B=R(N24,N25,X,MA)
      F1=U(N,1)
      FO=U(N24,1)
      F2=U(N25,1)
      CK(1,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N,2)
      FO=U(N24,2)
      F2=U(N25,2)
      CK(2,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N,3)
      FO=U(N24,3)
      F2=U(N25,3)
      CK(3,2)=PRS(J,A,B,F1,FO,F2)
      GOTO 17
   13 A=R(N14,N17,X,MA)
      B=R(N17,N,X,MA)
      F1=U(N14,1)
      FO=U(N17,1)
      F2=U(N,1)
      CK(1,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N14,2)
      FO=U(N17,2)
      F2=U(N,2)
      CK(2,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N14,3)
      FO=U(N17,3)
      F2=U(N,3)
      CK(3,2)=PRS(J,A,B,F1,FO,F2)
      GOTO 17
   14 A=R(N17,N,X,MA)
      B=0.D0
      F1=U(N17,1)
      FO=U(N,1)
      F2=0.D0
      CK(1,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N17,2)
      FO=U(N,2)
      F2=0.D0
      CK(2,2)=PRS(J,A,B,F1,FO,F2)
      F1=U(N17,3)
      FO=U(N,3)
      F2=0.D0
      CK(3,2)=PRS(J,A,B,F1,FO,F2)
      GOTO 17
   15 A=0.D0
      B=R(N,N24,X,MA)
      F1=0.D0
      FO=U(N,1)
      F2=U(N24,1)
      CK(1,2)=PRS(J,A,B,F1,FO,F2)
      F1=0.D0
      FO=U(N,2)
      F2=U(N24,2)
      CK(2,2)=PRS(J,A,B,F1,FO,F2)
      F1=0.D0
      FO=U(N,3)
      F2=U(N24,3)
      CK(3,2)=PRS(J,A,B,F1,FO,F2)
      GOTO 17
   16 CK(1,2)=0.D0
      CK(2,2)=0.D0
      CK(3,2)=0.D0
   17 J=J3
      GOTO(21,22,23,24,25,26),J
   21 A=R(N9,N,X,MA)
      B=R(N,N33,X,MA)
      F1=U(N9,1)
      FO=U(N,1)
      F2=U(N33,1)
      CK(1,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N9,2)
      FO=U(N,2)
      F2=U(N33,2)
      CK(2,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N9,3)
      FO=U(N,3)
      F2=U(N33,3)
      CK(3,3)=PRS(J,A,B,F1,FO,F2)
      GOTO 27
   22 A=R(N,N33,X,MA)
      B=R(N33,N34,X,MA)
      F1=U(N,1)
      FO=U(N33,1)
      F2=U(N34,1)
      CK(1,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N,2)
      FO=U(N33,2)
      F2=U(N34,2)
      CK(2,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N,3)
      FO=U(N33,3)
      F2=U(N34,3)
      CK(3,3)=PRS(J,A,B,F1,FO,F2)
      GOTO 27
   23 A=R(N31,N9,X,MA)
      B=R(N9,N,X,MA)
      F1=U(N31,1)
      FO=U(N9,1)
      F2=U(N,1)
      CK(1,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N31,2)
      FO=U(N9,2)
      F2=U(N,2)
      CK(2,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N31,3)
      FO=U(N9,3)
      F2=U(N,3)
      CK(3,3)=PRS(J,A,B,F1,FO,F2)
      GOTO 27
   24 A=R(N9,N,X,MA)
      B=0.D0
      F1=U(N9,1)
      FO=U(N,1)
      F2=0.D0
      CK(1,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N9,2)
      FO=U(N,2)
      F2=0.D0
      CK(2,3)=PRS(J,A,B,F1,FO,F2)
      F1=U(N9,3)
      FO=U(N,3)
      F2=0.D0
      CK(3,3)=PRS(J,A,B,F1,FO,F2)
      GOTO 27
   25 A=0.D0
      B=R(N,N33,X,MA)
      F1=0.D0
      FO=U(N,1)
      F2=U(N33,1)
      CK(1,3)=PRS(J,A,B,F1,FO,F2)
      F1=0.D0
      FO=U(N,2)
      F2=U(N33,2)
      CK(2,3)=PRS(J,A,B,F1,FO,F2)
      F1=0.D0
      FO=U(N,3)
      F2=U(N33,3)
      CK(3,3)=PRS(J,A,B,F1,FO,F2)
   26 CK(1,3)=0.D0
      CK(2,3)=0.D0
      CK(3,3)=0.D0
   27 CONTINUE
      RETURN
      END
