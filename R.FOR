      DOUBLE PRECISION FUNCTION R(N1,N2,X,NUX)
      DOUBLE PRECISION X,A1,A2,A3,B1,B2,B3,
     ,C1,C2,C3,D
      DIMENSION X(NUX,3)
      A1=X(N1,1)
      A2=X(N1,2)
      A3=X(N1,3)
      B1=X(N2,1)
      B2=X(N2,2)
      B3=X(N2,3)
      C1=(A1-B1)*(A1-B1)
      C2=(A2-B2)*(A2-B2)
      C3=(A3-B3)*(A3-B3)
      D=DSQRT(C1+C2+C3)
      R=D
      RETURN
      END
