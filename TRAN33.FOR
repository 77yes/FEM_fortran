      SUBROUTINE TRAN33(A,AT)
      DOUBLE PRECISION A,AT
      DIMENSION A(1),AT(1)
      AT(1)=A(1)
      AT(5)=A(5)
      AT(9)=A(9)
      AT(2)=A(4)
      AT(3)=A(7)
      AT (4)=A(2)
      AT(6)=A(8)
      AT(7)=A(3)
      AT(8)=A(6)
      RETURN
      END
