      SUBROUTINE DARMIR(X,NF,NG,T,Q,NUX)
C     *****************************************************
C     Ž„Žƒ€ŒŒ€ „€›• "DARMIR" ‚ 3-X MEPŽ‰ Ž‘’€Ž‚Š…
C     *****************************************************
      DOUBLE PRECISION X,T,Q,DN,DSPUS,PI,ICO,DC,RO,RR,HT,HL
      DOUBLE PRECISION CORECT,EPS,PA3,PA2,PH,HA,C1,C2,CQ,ARRR,URR,
     ,RR1,RR2,RR3
      DOUBLE PRECISION EC11,EC22,GC12,VC12,VC23,ER11,ER22,GR12,VR12,VR23
      DOUBLE PRECISION AC11,AC22,AM11,AM22
      DOUBLE PRECISION E11,E22,E33,G23,G12,G13,V23,V32,V21,V12,V31,V13
      LOGICAL SMESI,ABOLINSH,VANIN,VARIACIAM,VARIACIAP,KASPAROV,
     ,KRISTENSEN,KLASTORNIR,KLASTORNIO,KLASTORNIS,ENERG,DLINA,
     ,KARPINOS,STOLYAROVA
      LOGICAL PREO,SVER
      LOGICAL UVIN,UTEM
      LOGICAL UPRO
      COMMON/RESZAP/ITAPE(4),IDRUM(4)
      COMMON/QNAGR3/DSPUS
      COMMON/ipec/ipec
      COMMON/KSO/LDK(8)
      COMMON/DIMS/M1,M2,M3
      COMMON/NEQ/NEQ/DEFNEL/DN
      COMMON/PARLIS/ILIS
      COMMON/MAXNZZ/MAX,NZZ,NNP
      COMMON/NUSTR/NUS
      COMMON/NNBRS/NACHH,NBRS,JJJ,NEL,EPS
      COMMON/NVZ/NZM,NTB
      COMMON/PRCILC/PREO,SVER,IPRI
      COMMON/UVINO/UVIN,UTEM
      COMMON/UPRO/UPRO
      COMMON/MSKE/MSKE
      COMMON/CORECT/CORECT
      COMMON/PA23/PA2,PA3,PH
      COMMON/SIZE3/RO,RR,HT,HL
      COMMON/ARMIR/DC,HA,ICO
      COMMON/UKVO/EC11,EC22,GC12,VC12,VC23
      COMMON/UKMA/ER11,ER22,GR12,VR12,VR23 
      COMMON/TEVO/AC11,AC22
      COMMON/TEMA/AM11,AM22     
      COMMON/CONCEN/C1,C2      
      COMMON/CONPOR/CQ
      COMMON/TEORIAI/SMESI,ABOLINSH,VANIN,DLINA
      COMMON/TEORIAA/VARIACIAM,VARIACIAP,KASPAROV,KRISTENSEN,KLASTORNIR,
     ,KLASTORNIO,KLASTORNIS,ENERG
      COMMON/TEORIAP/KARPINOS,STOLYAROVA
      COMMON/KAMOD/E11,E22,E33,G23,G12,G13
      COMMON/KAPUAS/V23,V32,V21,V12,V31,V13
      DIMENSION NF(1),NG(1),T(1)
C     O‹E HAƒP“‡OK 3-X MEPH. TEPMO“P“ƒOCTˆ
      DIMENSION Q(NUX,3)
C     PA‡MEP› KOHE—HOƒO ‹EMEHTA
C     APAMETP› ƒEOMETPˆˆ 3-X MEPH. KOH-–ˆˆ
      DIMENSION X(NUX,3)
      DATA M,N,L/2,2,2/
C     Pˆ‡HAKˆ TEMEPAT“P›,CME™EHˆ‰,“P. OCH.,PEOPA‡OBAHˆŸ
      UTEM=.false.
      UVIN=.FALSE.
      UPRO=.FALSE.
      PREO=.FALSE.
      ipec=0
      SMESI=.false.
      ABOLINSH=.FALSe.
      VANIN=.falsE.
      VARIACIAM=.false.      
      VARIACIAP=.FALSE.      
      KASPAROV=.falsE.
      KRISTENSEN=.FALSE.
      KLASTORNIR=.FALSE.
      KLASTORNIO=.FALSE.
      KLASTORNIS=.falsE.
      ENERG=.FALSE.
      DLINA=.FALSE.      
      KARPINOS=.true.
      STOLYAROVA=.FALSE.
C     PA‡MEP› CETO—HO‰ O‹ACTˆ
      M1=4
      M21=2
      M2=4*M21+1
      M3=3
      WRITE(4,*)'M1 x M2 x M3',M1,'x',M2,'x',M3
      NMS=M1*M2*M3
      LDK(1)=M
      LDK(2)=N
      LDK(3)=L
      LDK(7)=1
      MA1=M1-1
      MA2=M2-1
      MA3=M3-1
      ILIS=911
      NUS=1
      ITAPE(1)=8
      ITAPE(2)=1
      ITAPE(3)=2
      DN=0.D0
C     “—…’ ŒŽŒ…’Ž‰ ‘•…Œ›     
      MSKE=2
      CORECT=0.D0
      PI=4.D0*DATAN(1.D0)
C     DC - „ˆ€Œ…’ ‚Ž‹ŽŠŽ €ŒˆŽ‚€ˆŸ
      DC=0.07D-2
C     ICO - —€‘’Ž’€ €ŒˆŽ‚€ˆŸ
      ICO=1100.D0
C     ““ƒˆ… Ž‘’ŽŸ›… Œ€’…ˆ€‹€ ŠŽ„€
      EC11=73.D0
      EC22=73.D0
c      EC11=1277.5D0
c      EC22=1277.5D0
C      EC11=4.4D0
C      EC22=4.4D0
      VC23=0.22D0
      VC12=0.22D0
c      VC23=0.3D0
c      VC12=0.3D0
C      VC23=0.49D0
C      VC12=0.49D0
      GC12=EC11/(2.D0*(1.D0+VC12))
C     ““ƒˆ… Ž‘’ŽŸ›… Œ€’…ˆ€‹€ Œ€’ˆ–›
      ER11=3.24D0
c      ER11=4.4D0
C      ER11=1277.5D0
      ER22=ER11
      VR12=0.385D0
c      VR12=0.49D0
C      VR12=0.3D0
      VR23=VR12
      GR12=ER11/(2.D0*(1.D0+VR12))
C     ’…ŒŽ““ƒˆ… •€€Š’…ˆ‘’ˆŠˆ Œ€’…ˆ€‹€ ŠŽ„€
      AC11=1.D-6
      AC22=1.D-6
C     ’…ŒŽ““ƒˆ… •€€Š’…ˆ‘’ˆŠˆ Œ€’…ˆ€‹€ Œ€’ˆ–›
      AM11=1.D-6
      AM22=1.D-6
C     ŠŽ‹ˆ—…‘’‚Ž ‘‹Ž…‚
      KSLOY=1     
C     HA - ’Ž‹™ˆ€ €ŒˆŽ‚€ŽƒŽ ‘‹ŽŸ
      HA=0.05D0
      RR=0.1D0
C     „‹ˆ€ ŠŽ‘’“Š–ˆˆ
      HL=0.01D0      
C     ˜ˆˆ€ ŠŽ‘’“Š–ˆˆ
      PA2=1.D0      
C     ’Ž‹™ˆ€ ŠŽ‘’“Š–ˆˆ
      HT=KSLOY*HA
C     ˆ’…‘ˆ‚Ž‘’œ €ƒ“‡Šˆ
      DSPUS=5.D0
      C1=(PI*(DC**2.D0)/(4.D0*HA))*ICO
      C1=0.5D0
      C2=1.D0-C1
      CQ=DSQRT(0.5D0)
C     ‡€„€ˆ… ’ŽŽ‹Žƒˆˆ ’…•Œ…Ž‰ ŠŽ‘’“Š–ˆˆ
      CALL UKARPINOS
      WRITE(4,*)'E1=',E11,' E2=',E22
      WRITE(4,*)'E3=',E33,' G12=',G12
      WRITE(4,*)'G23=',G23,' G13=',G13
      WRITE(4,*)'V12=',V12,' V21=',V21
      WRITE(4,*)'V13=',V13,' V31=',V31
      WRITE(4,*)'V23=',V23,' V32=',V32
c      CALL USMESI
c      WRITE(4,*)'E1=',E11,' E2=',E22
c      WRITE(4,*)'E3=',E33,' G12=',G12
c      WRITE(4,*)'G23=',G23,' G13=',G13
c      WRITE(4,*)'V12=',V12,' V21=',V21
c      WRITE(4,*)'V13=',V13,' V31=',V31
c      WRITE(4,*)'V23=',V23,' V32=',V32
      ARRR=-DSPUS*(1.D0-V12*V21)*(RR**(DSQRT(E11/E22)+1.D0))/
     /((DSQRT(E22*E11)-E11*V21)*((RR+HA)**(2.D0*DSQRT(E11/E22)))+
     +(DSQRT(E11*E22)+E11*V21)*((RR)**(2.D0*DSQRT(E11/E22))))
      URR=ARRR*(RR**(DSQRT(E11/E22))-((RR+HA)**(2.D0*DSQRT(E11/E22)))/
     /(RR**(DSQRT(E11/E22))))
      WRITE(4,*)'UR=',URR,ARRR
      ARRR=-DSPUS*(1.D0-V23*V32)*(RR**(DSQRT(E33/E22)+1.D0))/
     /((DSQRT(E22*E33)-E33*V23)*((RR+HA)**(2.D0*DSQRT(E33/E22)))+
     +(DSQRT(E33*E22)+E33*V23)*((RR)**(2.D0*DSQRT(E33/E22))))
      URR=ARRR*(RR**(DSQRT(E33/E22))-((RR+HA)**(2.D0*DSQRT(E33/E22)))/
     /(RR**(DSQRT(E33/E22))))
      WRITE(4,*)'UR=',URR,ARRR
c
c      STOP
c
c      ARRR=-DSPUS*(1.D0-V12*V21)*(RR**(DSQRT((E11/E22)+1.D0)))/
c     /((DSQRT(E11*E22)-E11*V21)*((RR+HA)**(2.D0*DSQRT(E11/E22)))+
c     +(DSQRT(E11*E22)+E11*V21)*((RR)**(2.D0*DSQRT(E11/E22))))
c      URR=ARRR*(RR**(DSQRT(E11/E22))-((RR+HA)**(2.D0*DSQRT(E11/E22)))/
c     /(RR**(DSQRT(E11/E22))))
c      WRITE(4,*)'UR=',URR,ARRR
c      RR1=RR+0.33333333333333D0*HA
c      URR=ARRR*(RR1**(DSQRT(E11/E22))-((RR+HA)**(2.D0*DSQRT(E11/E22)))/
c     /(RR1**(DSQRT(E11/E22))))
c      WRITE(4,*)'UR=',URR,ARRR
c      RR2=RR+0.666666666666666666666666666D0*HA
c      URR=ARRR*(RR2**(DSQRT(E11/E22))-((RR+HA)**(2.D0*DSQRT(E11/E22)))/
c     /(RR2**(DSQRT(E11/E22))))
c      WRITE(4,*)'UR=',URR,ARRR
c      RR3=RR+HA
c      URR=ARRR*(RR3**(DSQRT(E11/E22))-((RR+HA)**(2.D0*DSQRT(E11/E22)))/
c     /(RR3**(DSQRT(E11/E22))))
c      WRITE(4,*)'UR=',URR,ARRR
C      STOP
      CALL DANPRI
      CALL TELOS(1,1,1,M1,M2,M3,NF)
C      DO 10 I=1,M1-1
C      DO 10 J=M2,M2
C      DO 10 K=1,M3-1
C      NU=I+M1*(J-1)+M1*M2*(K-1)
C   10 NF(NU)=71
C     ƒ€ˆ—›… “‘‹Ž‚ˆŸ
c      CALL ZAKREP(1,1,1,M1-1,M2,1,4,NF)
c      CALL ZAKREP(1,1,M3,M1-1,M2,M3,4,NF)
c      CALL ZAKREP(1,1,1,M1-1,1,M3,2,NF)
c      CALL ZAKREP(1,M2,1,M1-1,M2,M3,1,NF)
c      CALL ZAKREP(m1,1,1,M1,M2,M3,7,NF)
      CALL ZAKREP(1,1,2,M1-1,M2,2,4,NF)
      CALL ZAKREP(1,1,1,M1-1,1,M3,2,NF)
      CALL ZAKREP(1,M2,1,M1-1,M2,M3,1,NF)
      CALL ZAKREP(m1,1,1,M1,M2,M3,7,NF)
C      CALL ZAKREP(1,3*M21+1,1,M1,3*M21+1,M3,2,NF)
      CALL KORCIL(X,NUX)
      CALL HAGPO3(1,1,1,1,M2,M3,1,NUX,NF,X,Q)
C     ƒ‹OA‹œHAŸ H“MEPA–ˆŸ “‡‹OB 3-X MEP. KOH-–ˆˆ
      J=3
      LL=3
      CALL NUGLOB(X,NUX,J,NF,NG,LL,NEQ)
      CALL NNNST3(NF,NG,LL,NSTR)
      LDK(6)=NSTR
      CALL PARKE(M,N,L)
      LDK(4)=3
      RETURN
      END
      DOUBLE PRECISION FUNCTION ALFAT(T)
C     KO””ˆ–ˆEHT ‹ˆHE‰HOƒO TEMEPAT“PHOƒO PAC˜ˆPEHˆŸ ‘‚Ÿ‡“ž™…ƒŽ
      DOUBLE PRECISION T,A
      A=8.2D-6
      ALFAT=A
      RETURN
      END
      DOUBLE PRECISION FUNCTION UVIS3(NU,J)
      UVIS3=0.D0
      RETURN
      END
      SUBROUTINE KASAT(XT,X1,X2,X3)
      DOUBLE PRECISION PI,XT,X1,X2,X3
      DIMENSION XT(3)
      COMMON/JN64/NN(64)
      NU=NN(1)
      KS1=KOS(NU,1)
      PI=4.D0*DATAN(1.D0)
      XT(1)=0.d0
      XT(2)=0.d0
      XT(3)=1.D0
c      XT(1)=x1
c      XT(2)=x2
c      XT(3)=0.D0
c      XT(1)=-x2
c      XT(2)=x1
c      XT(3)=0.D0
C      IF(KS1.EQ.1) XT(1)=-X2
C      IF(KS1.EQ.1) XT(2)=X1
C      IF(KS1.EQ.1) XT(3)=0.D0
C      IF(KS1.EQ.2) XT(1)=0.D0
C      IF(KS1.EQ.2) XT(2)=0.D0
C      IF(KS1.EQ.2) XT(3)=1.D0
      RETURN
      END
      DOUBLE PRECISION FUNCTION UPRO3(NU,NG,IZ)
      UPRO3=0.D0
      RETURN
      END
      DOUBLE PRECISION FUNCTION POVNA3(NU,NG,X,NUX,JM)
      DOUBLE PRECISION X,A,QNAGR3
      COMMON/QNAGR3/QNAGR3
      COMMON/ITER/ITER
      DIMENSION X(NUX,3)
      A=0.D0
      IF(NG.EQ.1.AND.JM.EQ.1)A=QNAGR3
      POVNA3=A
      RETURN
      END
      SUBROUTINE KORCIL(X,NUX)
      DOUBLE PRECISION X,RR,HT,PI2,PI,RO,HL
      COMMON/SIZE3/RO,RR,HT,HL
      COMMON/DIMS/M1,M2,M3
      DIMENSION X(NUX,3)
      PI=4.D0*DATAN(1.D0)
      PI2=PI/2.D0  
      DO 3 N1=1,M1
      DO 3 N2=1,M2
      DO 3 N3=1,M3
      NF=N1+M1*(N2-1)+M1*M2*(N3-1)
      X(NF,1)=(RR+HT/(M1-1)*(N1-1))*DCOS(PI2/(M2-1)*(N2-1))
      X(NF,2)=(RR+HT/(M1-1)*(N1-1))*DSIN(PI2/(M2-1)*(N2-1))
      X(NF,3)=HL/(M3-1)*(N3-1)
    3 CONTINUE
      RETURN
      END
      SUBROUTINE DANPRI
C     ********************************************
C     Ž„Žƒ€ŒŒ€ …—€’ˆ „€›• ˆ‘‘‹…„“…Œ›• ‡€„€—
C     ********************************************
      DOUBLE PRECISION DC,HA,ICO,C1,C2,QNAGR3,PA2,PA3,PH
      DOUBLE PRECISION EC11,EC22,GC12,VC12,VC23,ER11,ER22,GR12,VR12,VR23
      LOGICAL SMESI,ABOLINSH,VANIN,VARIACIAM,VARIACIAP,KASPAROV,
     ,KRISTENSEN,KLASTORNIR,KLASTORNIO,KLASTORNIS,ENERG,DLINA
      COMMON/TEORIAI/SMESI,ABOLINSH,VANIN,DLINA
      COMMON/TEORIAA/VARIACIAM,VARIACIAP,KASPAROV,KRISTENSEN,KLASTORNIR,
     ,KLASTORNIO,KLASTORNIS,ENERG
      COMMON/PA23/PA2,PA3,PH
      COMMON/QNAGR3/QNAGR3
      COMMON/MSKE/MSKE
      COMMON/ARMIR/DC,HA,ICO
      COMMON/UKVO/EC11,EC22,GC12,VC12,VC23
      COMMON/UKMA/ER11,ER22,GR12,VR12,VR23
      COMMON/CONCEN/C1,C2      
      COMMON/DIMS/M1,M2,M3      
      WRITE(4,*)'***„€›… Ž …˜€…ŒŽ‰ ‡€„€—…***'
      WRITE(4,*)'***ƒ……žŠ ‘…ƒ…‰ ˆŠŽ‹€…‚ˆ—***'
      WRITE(4,*)'˜ˆˆ€ ‹€‘’ˆ› PA2=',PA2
      WRITE(4,*)'˜ˆˆ€ ‹€‘’ˆ› PA3=',PA3
      WRITE(4,*)'HA - ’Ž‹™ˆ€ €ŒˆŽ‚€ŽƒŽ ‘‹ŽŸ',HA
      WRITE(4,*)'’Ž‹™ˆ€ ‹€‘’ˆ› PH=',PH
      WRITE(4,*)'ˆ’…‘ˆ‚Ž‘’œ €ƒ“‡Šˆ QNAGR3=',QNAGR3
      WRITE(4,*)'‘…’Š€ €‡ˆ…ˆŸ M1=',M1
      WRITE(4,*)'‘…’Š€ €‡ˆ…ˆŸ M2=',M2
      WRITE(4,*)'‘…’Š€ €‡ˆ…ˆŸ M3=',M3
      IF(SMESI) WRITE(4,*)'’…ŽˆŸ ‘Œ…‘…‰'
      IF(ABOLINSH) WRITE(4,*)'’…ŽˆŸ €Ž‹ˆœ˜€'
      IF(VANIN) WRITE(4,*)'’…ŽˆŸ ‚€ˆ€'
      IF(DLINA) WRITE(4,*)'’…ŽˆŸ ‘ “—…’ŽŒ „‹ˆ› ‚Ž‹ŽŠŽ'
      IF(VARIACIAM) WRITE(4,*)'‚€ˆ€–ˆŽ€Ÿ ’…ŽˆŸ (Œ…’€‹‹›)'
      IF(VARIACIAP) WRITE(4,*)'‚€ˆ€–ˆŽ€Ÿ ’…ŽˆŸ (Ž‹ˆŒ…›)'
      IF(KASPAROV) WRITE(4,*)'’…ŽˆŸ Š€‘€Ž‚€'
      IF(KRISTENSEN) WRITE(4,*)'’…ŽˆŸ Šˆ‘’…‘…€'
      IF(KLASTORNIR) WRITE(4,*)'’…ŽˆŸ Š‹€‘’Ž› (€„ˆ€‹œ›…)'
      IF(KLASTORNIO) WRITE(4,*)'’…ŽˆŸ Š‹€‘’Ž› (ŽŠ“†›…)'
      IF(KLASTORNIS) WRITE(4,*)'’…ŽˆŸ Š‹€‘’Ž› (‹ˆ…‰›…)'
      IF(ENERG) WRITE(4,*)'……ƒ…’ˆ—…‘Š€Ÿ ’…ŽˆŸ'
      IF(MSKE.NE.2)WRITE(4,*)'’€„ˆ–ˆŽ€Ÿ ‘•…Œ€ ŠŽ…—ŽƒŽ ‹…Œ…’€'
      IF(MSKE.EQ.2)WRITE(4,*)'ŒŽŒ…’€Ÿ ‘•…Œ€ ŠŽ…—ŽƒŽ ‹…Œ…’€'
      WRITE(4,*)'DC - „ˆ€Œ…’ ‚Ž‹ŽŠŽ €ŒˆŽ‚€ˆŸ',DC
      WRITE(4,*)'ICO - —€‘’Ž’€ €ŒˆŽ‚€ˆŸ',ICO
      WRITE(4,*)'C1 - Žš…ŒŽ… ‘Ž„…†€ˆ… ‚Ž‹ŽŠŽ',C1
      WRITE(4,*)'EC11 - ŒŽ„“‹œ ““ƒŽ‘’ˆ „‹Ÿ Œ€’…ˆ€‹€ ŠŽ„€',EC11
      WRITE(4,*)'EC22 - ŒŽ„“‹œ ““ƒŽ‘’ˆ „‹Ÿ Œ€’…ˆ€‹€ ŠŽ„€',EC22
      WRITE(4,*)'GC12 - ŒŽ„“‹œ ‘„‚ˆƒ€ „‹Ÿ Œ€’…ˆ€‹€ ŠŽ„€',GC12
      WRITE(4,*)'VC12 - ŠŽ””ˆ–ˆ…’ “€‘‘Ž€ „‹Ÿ Œ€’…ˆ€‹€ ŠŽ„€',VC12
      WRITE(4,*)'VC23 - ŠŽ””ˆ–ˆ…’ “€‘‘Ž€ „‹Ÿ Œ€’…ˆ€‹€ ŠŽ„€',VC23
      WRITE(4,*)'ER11 - ŒŽ„“‹œ ““ƒŽ‘’ˆ Œ€’…ˆ€‹€ Œ€’ˆ–›',ER11
      WRITE(4,*)'ER22 - ŒŽ„“‹œ ““ƒŽ‘’ˆ Œ€’…ˆ€‹€ Œ€’ˆ–›',ER22
      WRITE(4,*)'GR12 - ŒŽ„“‹œ ‘„‚ˆƒ€ Œ€’…ˆ€‹€ Œ€’ˆ–›',GR12
      WRITE(4,*)'VR12 - ŠŽ””ˆ–ˆ…’ “€‘‘Ž€ Œ€’…ˆ€‹€ Œ€’ˆ–›',VR12
      WRITE(4,*)'VR23 - ŠŽ””ˆ–ˆ…’ “€‘‘Ž€ Œ€’…ˆ€‹€ Œ€’ˆ–›',VR23
      WRITE(4,*)'*****************************************'
      RETURN
      END