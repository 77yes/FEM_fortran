      SUBROUTINE FGAUS(KTI)
      DOUBLE PRECISION CSI,AS,PE
      COMMON/CSI/CSI(10),AS(10)
      GO TO(1,2,3,4,5),KTI
    1 CSI(1)=0.D0
      AS(1)=2.D0
      GO TO 33
    2 CSI(1)=-DSQRT(1.D0/3.D0)
      CSI(2)=-CSI(1)
      DO 12 I=1,2
      PE=3.D0*CSI(I)
   12 AS(I)=2.D0/((1.D0-CSI(I)*CSI(I))*PE*PE)
      GO TO 33
    3 CSI(1)=0.D0
      CSI(2)=DSQRT(3.D0/5.D0)
      CSI(3)=-CSI(2)
      DO 13 I=1,3
      PE=0.5D0*(15.D0*CSI(I)*CSI(I)-3.D0)
   13 AS(I)=2.D0/((1.D0-CSI(I)*CSI(I))*PE*PE)
      GO TO 33
    4 CSI(1)=DSQRT((15.D0-2.D0*DSQRT(30.D0))/35.D0)
      CSI(2)=-CSI(1)
      CSI(3)=DSQRT((15.D0+2.D0*DSQRT(30.D0))/35.D0)
      CSI(4)=-CSI(3)
      DO 14 I=1,4
      PE=0.5D0*(35.D0*CSI(I)*CSI(I)*CSI(I)-15.D0*CSI(I))
   14 AS(I)=2.D0/((1.D0-CSI(I)*CSI(I))*PE*PE)
      GO TO 33
    5 CSI(1)=0.D0
      CSI(2)=DSQRT((35.D0+2.D0*DSQRT(70.D0))/63.D0)
      CSI(3)=-CSI(2)
      CSI(4)=DSQRT((35.D0-2.D0*DSQRT(70.D0))/63.D0)
      CSI(5)=-CSI(4)
      DO 15 I=1,5
      PE=(315.D0*CSI(I)*CSI(I)*CSI(I)*CSI(I)-
     -210.D0*CSI(I)*CSI(I)+15.D0)*0.125D0
   15 AS(I)=2.D0/((1.D0-CSI(I)*CSI(I))*PE*PE)
   33 CONTINUE
      RETURN
      END
