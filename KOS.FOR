      FUNCTION KOS(N,J)
      COMMON/DIMS/M1,M2,M3
      MN=M1*M2
      GOTO(1,2,3),J
    1 I3=(N-1)/MN+1
      M=N-(I3-1)*MN
      I2=(M-1)/M1+1
      K=M-(I2-1)*M1
      GOTO 4
    2 I3=(N-1)/MN+1
      M=N-(I3-1)*MN
      K=(M-1)/M1+1
      GOTO 4
    3 K=(N-1)/MN+1
    4 KOS=K
      RETURN
      END
