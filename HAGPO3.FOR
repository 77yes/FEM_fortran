      SUBROUTINE HAGPO3(NX1,NX2,NX3,
     ,KX1,KX2,KX3,KG,NUX,NF,X,QR)
      DOUBLE PRECISION X,QR
      COMMON/DIMS/M1,M2,M3   
      DIMENSION X(NUX,3),QR(NUX,3),NF(1)
      GOTO(1,1,2,2,3,3),KG
    1 CONTINUE
      MX2=KX2-1
      MX3=KX3-1
      DO 10 J=NX2,MX2
      DO 10 K=NX3,MX3
      N1=NX1+M1*(J-1)+M1*M2*(K-1)
      N2=N1+M1
      N3=N1+M1*M2
      N4=N3+M1
      CALL HAPOS3(N1,N2,N3,N4,KG,NUX,NF,X,QR)
   10 CONTINUE
      GOTO 4
    2 CONTINUE
      MX1=KX1-1
      MX3=KX3-1
      DO 20 I=NX1,MX1
      DO 20 K=NX3,MX3
      N1=I+M1*(NX2-1)+M1*M2*(K-1)
      N2=N1+1
      N3=N1+M1*M2
      N4=N3+1
      CALL HAPOS3(N1,N2,N3,N4,KG,NUX,NF,X,QR)
   20 CONTINUE
      GO TO 4
    3 CONTINUE
      MX1=KX1-1
      MX2=KX2-1
      DO 30 I=NX1,MX1
      DO 30 J=NX2,MX2
      N1=I+M1*(J-1)+M1*M2*(NX3-1)
      N2=N1+1
      N3=N1+M1
      N4=N3+1
      CALL HAPOS3(N1,N2,N3,N4,KG,NUX,NF,X,QR)
   30 CONTINUE
    4 CONTINUE
      RETURN
      END
