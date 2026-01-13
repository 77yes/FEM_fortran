      DOUBLE PRECISION FUNCTION STX(I,A)
      DOUBLE PRECISION A,B
      IF(I.LE.0)GOTO 4
      GOTO (1,2,3,6,7,8,9),I
    1 B=A
      GOTO 5
    2 B=A*A
      GOTO 5
    3 B=A*A*A
      GOTO 5
    6 B=A*A*A*A
      GOTO 5
    7 B=A*A*A*A*A
      GOTO 5
    8 B=A*A*A*A*A*A
      GOTO 5
    9 B=A*A*A*A*A*A*A
      GOTO 5
    4 B=1.D0
    5 STX=B
      RETURN
      END
