      SUBROUTINE SIGDEK(S,SD,CK)
C
C     èOÑèPOÉPAMMA BõóàCãEHàü KOMèOHEHT
C     TEHáOPA HAèPüÜEHàâ B ÅAáàCHõâ
C     ÑEKAPTOBOâ CàCTEME KOOPÑàHAT
C
      DOUBLE PRECISION S,SD,CK,P1,P4,P5,P7,P8,P9,
     ,Q1,Q2,Q3,Q4,Q5,Q6,Q7,Q8,Q9
      DIMENSION S(1),SD(1),CK(1)
      P1=S(1)
      P4=S(4)
      P5=S(5)
      P7=S(7)
      P8=S(8)
      P9=S(9)
      Q1=CK(1)
      Q2=CK(2)
      Q3=CK(3)
      Q4=CK(4)
      Q5=CK(5)
      Q6=CK(6)
      Q7=CK(7)
      Q8=CK(8)
      Q9=CK(9)
      SD(1)=P1*Q1*Q1+P5*Q4*Q4+P9*Q7*Q7+
     +2.D0*(P4*Q1*Q4+P7*Q1*Q7+P8*Q4*Q7)
      SD(5)=P1*Q2*Q2+P5*Q5*Q5+P9*Q8*Q8+
     +2.D0*(P4*Q2*Q5+P7*Q2*Q8+P8*Q5*Q8)
      SD(9)=P1*Q3*Q3+P5*Q6*Q6+P9*Q9*Q9+
     +2.D0*(P4*Q3*Q6+P7*Q3*Q9+P8*Q6*Q9)
      SD(4)=P1*Q1*Q2+P5*Q4*Q5+P9*Q7*Q8+
     +P4*(Q1*Q5+Q4*Q2)+P7*(Q1*Q8+Q7*Q2)+P8*(Q4*Q8+Q7*Q5)
      SD(7)=P1*Q1*Q3+P5*Q4*Q6+P9*Q7*Q9+
     +P4*(Q1*Q6+Q4*Q3)+P7*(Q1*Q9+Q7*Q3)+P8*(Q4*Q9+Q7*Q6)
      SD(8)=P1*Q2*Q3+P5*Q5*Q6+P9*Q8*Q9+
     +P4*(Q2*Q6+Q5*Q3)+P7*(Q2*Q9+Q8*Q3)+P8*(Q5*Q9+Q8*Q6)
      SD(2)=SD(4)
      SD(3)=SD(7)
      SD(6)=SD(8)
      RETURN
      END
