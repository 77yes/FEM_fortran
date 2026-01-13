      SUBROUTINE DEFOR1(E,CK,P,K1)
      DOUBLE PRECISION E,CK,P
      DIMENSION E(3,3),CK(3,3),P(3)
      E(1,1)=P(1)*CK(K1,1)
      E(2,2)=P(2)*CK(K1,2)
      E(3,3)=P(3)*CK(K1,3)
      E(1,2)=0.5D0*(P(1)*CK(K1,2)+P(2)*CK(K1,1))
      E(1,3)=0.5D0*(P(1)*CK(K1,3)+P(3)*CK(K1,1))
      E(2,3)=0.5D0*(P(2)*CK(K1,3)+P(3)*CK(K1,2))
      RETURN
      END
