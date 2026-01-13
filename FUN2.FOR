      DOUBLE PRECISION FUNCTION FUN2(W,O1,O2,O3)
      DOUBLE PRECISION W,A,O1,O2,O3
      DIMENSION W(1)
      A=W(1)+W(2)*O1+W(3)*.5*O1*O1+
     +W(4)*O2+W(5)*O1*O2+W(6)*.5*O1*O1*O2+
     +W(7)*.5*O2*O2+W(8)*.5*O1*O2*O2+
     +W(9)*O3+W(10)*O1*O3+W(11)*.5*O1*O1*O3+
     +W(12)*O2*O3+W(13)*O1*O2*O3+
     +W(14)*.5*O1*O1*O2*O3+W(15)*.5*O2*O2*O3+
     +W(16)*.5*O1*O2*O2*O3+W(17)*.5*O3*O3+
     +W(18)*.5*O1*O3*O3+W(19)*.5*O2*O3*O3+
     +W(20)*.5*O1*O2*O3*O3
      FUN2=A
      RETURN
      END
