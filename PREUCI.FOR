      SUBROUTINE PREUCI(U,NUX,NMS)
      DOUBLE PRECISION U,C,U1,U2,U3
      DIMENSION U(NUX,3),C(3,3)
      COMMON/PRCILC/PREO,SVER,IPRI
      LOGICAL PREO,SVER
      DO 1 I=1,NMS
      CALL GRPRCK(I,C)
      IF(.NOT.SVER)GOTO 1
      U1=U(I,1)*C(1,1)+U(I,2)*C(2,1)+U(I,3)*C(3,1)
      U2=U(I,1)*C(1,2)+U(I,2)*C(2,2)+U(I,3)*C(3,2)
      U3=U(I,1)*C(1,3)+U(I,2)*C(2,3)+U(I,3)*C(3,3)
      U(I,1)=U1
      U(I,2)=U2
      U(I,3)=U3
    1 CONTINUE
      RETURN
      END

