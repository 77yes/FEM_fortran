      DOUBLE PRECISION FUNCTION RMNLI(F,S)
      DOUBLE PRECISION F,S,A
      DIMENSION F(1),S(1)
      A=F(1)*S(1)+F(4)*S(4)+F(6)*S(6)+
     ,2.D0*(F(2)*S(2)+F(3)*S(3)+F(5)*S(5))
      RMNLI=A
      RETURN
      END
