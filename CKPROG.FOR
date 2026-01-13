      SUBROUTINE CKPROG(CK,MNL,W,O1,O2)
      DOUBLE PRECISION CK,W,O1,O2,P
      DIMENSION CK(6),P(2),W(1)
      CALL PRFMKS(P,W(1),O1,O2)
      CK(1)=P(1)
      CK(4)=P(2)
      CALL PRFMKS(P,W(MNL+1),O1,O2)
      CK(2)=P(1)
      CK(5)=P(2)
      CALL PRFMKS(P,W(2*MNL+1),O1,O2)
      CK(3)=P(1)
      CK(6)=P(2)
      RETURN
      END
