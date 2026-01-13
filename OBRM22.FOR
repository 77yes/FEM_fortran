      SUBROUTINE OBRM22(A,B)
      DOUBLE PRECISION A,B,D
      DIMENSION A(1),B(1)
      COMMON/DETS/D
      D=A(1)*A(4)-A(2)*A(3)
      B(1)=A(4)/D
      B(4)=A(1)/D
      B(3)=-A(3)/D
      B(2)=-A(2)/D
      RETURN
      END
