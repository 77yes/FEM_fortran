      SUBROUTINE  PECDA3(X,Q,T,NF,NG,NUX,NMS)
      DOUBLE PRECISION X,Q,T
      DIMENSION X(NUX,3),Q(NUX,3),T(1),NF(1),NG(1)
      DIMENSION A1(32),A2(32)
      DATA A1/'  ì ','á E ','ã   ','    ','    ',
     ,'  K ','O O ','P Ñ ','à H ','A T ','õ   ',
     ,'    ','    ','    ','    ','    ','    ',' H A',
     ,' É ê',' ì á',' ä à','    ','    ','    ','    ',
     ,'  T ','E M-','P A ','  è ','P à ','á H ','A K '/
      DATA A2/'    ','NU  ','    ','   Z','1   ','    ',
     ,'    ','  Z2','    ','    ','    ',' Z3 ','    ',
     ,'    ','    ','Q1  ','    ','    ','   Q','2   ',
     ,'    ','    ','  Q3','    ','    ','    ',' TT ',
     ,'    ','    ','NF  ','   N','G   '/
    1 FORMAT(/,32A4/)
    2 FORMAT(3X,I4,3X,D12.5,3X,D12.5,3X,D12.5,
     ,3X,D12.5,3X,D12.5,3X,D12.5,3X,D12.5,
     ,3X,I4,3X,I4)
      WRITE(4,1)A1
      WRITE(4,1)A2
      DO 3 I=1,NMS
      WRITE(4,2)I,X(I,1),X(I,2),X(I,3),
     ,Q(I,1),Q(I,2),Q(I,3),T(I),NF(I),NG(I)
    3 CONTINUE
      RETURN
      END
