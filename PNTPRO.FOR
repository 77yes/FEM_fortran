      SUBROUTINE PNTPRO(NUMB,I)
      COMMON/DIMS/M1,M2,M3
      COMMON/JN64/NN(64)
      COMMON/KSO/M,N,L,LO(5)
      KN=0
      DO 1 K=1,L
      DO 1 J=1,N
      DO 1 II=1,M
      KN=KN+1
    1 NN(KN)=NUMB+II-1+M1*(J-1)+M1*M2*(K-1)
   10 RETURN
      END
