      SUBROUTINE CKPRO(CK,MN,MNL,W,O1,O2,O3)
      DOUBLE PRECISION CK,P,W,O1,O2,O3
      DIMENSION CK(3,3),P(3),W(1)
      CALL PRFMK(P,MN,W(1),O1,O2,O3)
      CK(1,1)=P(1)
      CK(1,2)=P(2)
      CK(1,3)=P(3)
      CALL PRFMK(P,MN,W(MNL+1),O1,O2,O3)
      CK(2,1)=P(1)
      CK(2,2)=P(2)
      CK(2,3)=P(3)
      CALL PRFMK(P,MN,W(2*MNL+1),O1,O2,O3)
      CK(3,1)=P(1)
      CK(3,2)=P(2)
      CK(3,3)=P(3)
      RETURN
      END
