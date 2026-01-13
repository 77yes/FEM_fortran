      DOUBLE PRECISION FUNCTION PRS(J,A,B,F1,FO,F2)
      DOUBLE PRECISION A,B,F1,FO,F2,C
      GOTO(1,2,3,4,5,6),J
    1 C=(A*A*F2+(B*B-A*A)*FO-B*B*F1)/
     /(A*B*(A+B))
      GOTO 7
    2 C=(2.*A*(-A*F2+(A+B)*FO-B*F1)+
     +(A*A*F2+(B*B-A*A)*FO-B*B*F1))/
     /(A*B*(A+B))
      GOTO 7
    3 C=(2.*B*(A*F2-(A+B)*FO+B*F1)+
     +(A*A*F2+(B*B-A*A)*FO-B*B*F1))/
     /(A*B*(A+B))
      GOTO 7
    4 C=(FO-F1)/A
      GOTO 7
    5 C=(F2-FO)/B
      GOTO 7
    6 C=0.D0
    7 PRS=C
      RETURN
      END
