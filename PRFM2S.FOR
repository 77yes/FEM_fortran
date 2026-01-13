      SUBROUTINE PRFM2S(PFU,MN,W,O1,O2,O3)
      DOUBLE PRECISION PFU,W,O1,O2,O3
      DIMENSION PFU(1),W(1)
      PFU(1)=W(2)+W(3)*O1+W(5)*O2+W(6)*O1*O2+
     +W(8)*.5*O2*O2+W(10)*O3+W(11)*O1*O3+
     +W(13)*O2*O3+W(14)*O1*O2*O3+
     +W(16)*.5*O2*O2*O3+W(18)*.5*O3*O3+
     +W(20)*.5*O2*O3*O3
      PFU(2)=W(4)+W(5)*O1+W(6)*.5*O1*O1+
     +W(7)*O2+W(8)*O1*O2+W(12)*O3+W(13)*O1*O3+
     +W(14)*.5*O1*O1*O3+W(15)*O2*O3+
     +W(16)*O1*O2*O3+W(19)*.5*O3*O3+
     +W(20)*.5*O1*O3*O3
      PFU(3)=W(9)+W(10)*O1+W(11)*.5*O1*O1+
     +W(12)*O2+W(13)*O1*O2+W(14)*.5*O1*O1*O2+
     +W(15)*.5*O2*O2+W(16)*.5*O1*O2*O2+
     +W(17)*O3+W(18)*O1*O3+W(19)*O2*O3+
     +W(20)*O1*O2*O3
      RETURN
      END
