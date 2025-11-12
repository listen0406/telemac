!> @brief PREPARES THE VARIABLES WHICH WILL BE WRITTEN TO
!!        THE RESULTS FILE OR TO THE LISTING.
      SUBROUTINE PRERES_TELEMAC2D
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D
      USE DECLARATIONS_WAQTEL, ONLY : IND_O2
      USE INTERFACE_TELEMAC2D
      USE OUT_HISTORY, ONLY : HISTPERIOD,YAHIST
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_MAX,P_MIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER LTT,N,IMAX,I,J
!
      DOUBLE PRECISION HHH,HIH,HAH,XMAX
      DOUBLE PRECISION, PARAMETER :: EPSS=1.E-10
      DOUBLE PRECISION LPRDTIME,RESTE,SEUIL
      DOUBLE PRECISION PROB_TOTAL
      
      LOGICAL LEOHIS,LEOCALC
!
      INTRINSIC MAX,SQRT,CEILING
!
!-----------------------------------------------------------------------
!
!     THE OUTPUT VARIABLES ARE BUILT ONLY IF NECESSARY, HENCE THE
!     FOLLOWING TESTS, WHICH MUST BE THE SAME AS IN BIEF_DESIMP (BIEF LIBRARY)
!
      IMP=.FALSE.
!      LEO=.FALSE.
!     THIS WILL TRIGGER THE OUTPUT OF LAST TIMESTEP
!     BUT NOT WITH PARAMETER ESTIMATION (LISPRD WOULD STAY AT 1
!     FOR FURTHER COMPUTATIONS)
!      IF(LT.EQ.NIT.AND.ESTIME(1:1).EQ.' ') THEN
!        IMP=.FALSE.
!        LEO=.FALSE.
!      ENDIF
!     Always write the initial conditions
      IF(LT.EQ.0) THEN
        IMP=.TRUE.
        LEO=.TRUE.
      ELSE
        IF(EQUA(1:15).NE.'SAINT-VENANT VF') THEN
!         FEM
          LTT=(LT/LISPRD)*LISPRD
          IF(LT.EQ.LTT.AND.LT.GE.PTINIL) IMP=.TRUE.
          LTT=(LT/LEOPRD)*LEOPRD
          IF(LT.EQ.LTT.AND.LT.GE.PTINIG) LEO=.TRUE.
          IF(ABS(AT-(DUREE+AT0)).LT.1.E-14)LEO=.TRUE.
        ELSE
!         FVM
          IF(LT.GT.PTINIL)THEN
!           LISTING OUTPUT
            LPRDTIME=LISPRD*DTCAS
            LTT=CEILING(AT/LPRDTIME)
            RESTE=(LTT*LPRDTIME-AT)/LPRDTIME
            IF(RESTE.LT.EPSS.OR.ABS(RESTE-1.D0).LT.EPSS.OR.
!                                   CASE WHERE RESTE=1
     &        LT.EQ.NIT)THEN
              IMP=.TRUE.
            ENDIF
          ENDIF
        ENDIF
      ENDIF
      
!     CHECK IF TIME SERIES OUTPUT IS NEEDED
      IF(YAHIST) THEN
        CALL HISTPERIOD('T2D   ',AT,LEOHIS)
      ELSE
        LEOHIS = .FALSE.
      ENDIF
      LEOCALC = LEO.OR.LEOHIS
!
!-----------------------------------------------------------------------
!
! 1)  PART WHICH MUST BE DONE EVEN IF THERE IS NO OUTPUT FOR THIS TIMESTEP
!     BUT ONLY AFTER FIRST TIMESTEP FOR GRAPHIC PRINTOUTS
!
!-----------------------------------------------------------------------
!
      IF(LT.GE.PTINIG) THEN
!
!=======================================================================
! COMPUTES THE MAXIMUM ELEVATION AND ASSOCIATED TIME
!=======================================================================
!
      IF(SORLEO(27).OR.SORIMP(27)) THEN
        IF(.NOT.DEJA1_PRERES) THEN
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(27).NE.1) THEN
            CALL OS('X=Y     ',X=MAXZ ,Y=ZF)
          ENDIF
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(28).NE.1) THEN
            CALL OS('X=C     ',X=TMAXZ,C=AT)
          ENDIF
          DEJA1_PRERES=.TRUE.
        ELSE
          DO N=1,NPOIN
            XMAX=H%R(N)+ZF%R(N)
!           DRY LAND EXCLUDED (TO AVOID RANDOM TIMES)
            IF(XMAX.GT.MAXZ%R(N).AND.H%R(N).GT.0.01D0) THEN
              IF(SORLEO(28).OR.SORIMP(28))THEN
                SEUIL=ABS(MAXZ%R(N)-XMAX)/(ABS(MAXZ%R(N))+ABS(XMAX))
                IF(SEUIL.GT.EPSS) TMAXZ%R(N)=AT
              ENDIF
              MAXZ%R(N)=XMAX
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!=======================================================================
! COMPUTES THE MAXIMUM SPEED AND ASSOCIATED TIME
!=======================================================================
!
      IF(SORLEO(29).OR.SORIMP(29)) THEN
        IF(.NOT.DEJA2_PRERES) THEN
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(29).NE.1) THEN
            CALL OS('X=C     ',X=MAXV ,C=0.D0)
          ENDIF
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(30).NE.1) THEN
            CALL OS('X=C     ',X=TMAXV,C=AT)
          ENDIF
          DEJA2_PRERES=.TRUE.
        ELSE
          DO N=1,NPOIN
            XMAX=SQRT(U%R(N)**2+V%R(N)**2)
!           DRY LAND EXCLUDED (TO AVOID RANDOM TIMES)
            IF(XMAX.GT.MAXV%R(N).AND.H%R(N).GT.0.01D0) THEN
              MAXV%R(N)=XMAX
              IF(SORLEO(30).OR.SORIMP(30)) TMAXV%R(N)=AT
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!=======================================================================
! COMPUTES THE MAXIMUM WATER DEPTH AND ASSOCIATED TIME.
! ASSOCIATED TIME SHOULD BE THE SAME AS FOR MAXIMUM ELEVATION
! COMPUTED HERE IN CASE NOT COMPUTED WITH MAXIMUM ELEVATION
!=======================================================================
!
      IF(SORLEO(43).OR.SORIMP(43)) THEN
        IF(.NOT.DEJA3_PRERES) THEN
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(43).NE.1) THEN
            CALL OS('X=0     ',X=MAXH)
          ENDIF
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(28).NE.1) THEN
            CALL OS('X=C     ',X=TMAXZ,C=AT)
          ENDIF
          DEJA3_PRERES=.TRUE.
        ELSE
          DO N=1,NPOIN
            XMAX=H%R(N)
!           DRY LAND EXCLUDED (TO AVOID RANDOM TIMES)
            IF(XMAX.GT.MAXH%R(N).AND.H%R(N).GT.0.01D0) THEN
              IF((SORLEO(28).OR.SORIMP(28)).AND.
     &           .NOT.SORLEO(27).AND..NOT.SORIMP(27)) THEN
                SEUIL=ABS(MAXH%R(N)-XMAX)/(ABS(MAXH%R(N))+ABS(XMAX))
                IF(SEUIL.GT.EPSS) TMAXZ%R(N)=AT
              ENDIF
              MAXH%R(N)=XMAX
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!=======================================================================
! COMPUTES THE MAXIMUM FLOWRATE AND ASSOCIATED TIME
!=======================================================================
!
      IF(SORLEO(44).OR.SORIMP(44)) THEN
        IF(.NOT.DEJA4_PRERES) THEN
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(44).NE.1) THEN
            CALL OS('X=0     ',X=MAXQ)
          ENDIF
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(45).NE.1) THEN
            CALL OS('X=C     ',X=TMAXQ,C=AT)
          ENDIF
          DEJA4_PRERES=.TRUE.
        ELSE
          DO N=1,NPOIN
            XMAX=SQRT(U%R(N)**2+V%R(N)**2)*H%R(N)
!           DRY LAND EXCLUDED (TO AVOID RANDOM TIMES)
            IF(XMAX.GT.MAXQ%R(N).AND.H%R(N).GT.0.01D0) THEN
              MAXQ%R(N)=XMAX
              IF(SORLEO(45).OR.SORIMP(45)) TMAXQ%R(N)=AT
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!=======================================================================
! COMPUTES THE TIME OF SURGE ARRIVAL
!=======================================================================
!
      IF(SORLEO(46).OR.SORIMP(46)) THEN
        IF(.NOT.DEJA5_PRERES) THEN
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(46).NE.1) THEN
            CALL OS('X=0     ', X=TSAR)
          ENDIF
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(47).NE.1) THEN
            CALL OS('X=Y     ', X=H0, Y=H)
          ENDIF
          IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(48).NE.1) THEN
            DO N=1,NPOIN
              FIND_TSAR(N) = .FALSE.
              IF(RESTART_MODE) FIND_TSAR_RST%R(N) = 0.D0
            ENDDO
          ENDIF
          DEJA5_PRERES=.TRUE.
        ELSE
          DO N=1,NPOIN
            IF(H%R(N)-H0%R(N).GT.EPS_SURGE_ARR
     &         .AND..NOT.FIND_TSAR(N)) THEN
              TSAR%R(N) = AT
              FIND_TSAR(N) = .TRUE.
              IF(RESTART_MODE) FIND_TSAR_RST%R(N) = 1.D0
            ENDIF
          ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      ELSE
!
!     CASE WHERE OUTINI=.TRUE. : PRIORITY ON PTINIG, VALUES FOR LT=0
!     OTHERWISE THEY WOULD NOT BE INITIALISED
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(27).NE.1) THEN
          IF(SORLEO(27).OR.SORIMP(27)) CALL OS('X=Y     ',X=MAXZ, Y=ZF)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(28).NE.1) THEN
          IF(SORLEO(28).OR.SORIMP(28)) CALL OS('X=C     ',X=TMAXZ,C=AT)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(29).NE.1) THEN
          IF(SORLEO(29).OR.SORIMP(29)) CALL OS('X=C     ',X=MAXV,C=0.D0)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(30).NE.1) THEN
          IF(SORLEO(30).OR.SORIMP(30)) CALL OS('X=C     ',X=TMAXV,C=AT)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(43).NE.1) THEN
          IF(SORLEO(43).OR.SORIMP(43)) CALL OS('X=0     ',X=MAXH)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(44).NE.1) THEN
          IF(SORLEO(44).OR.SORIMP(44)) CALL OS('X=0     ',X=MAXQ)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(45).NE.1) THEN
          IF(SORLEO(45).OR.SORIMP(45)) CALL OS('X=C     ',X=TMAXQ,C=AT)
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(46).NE.1) THEN
          IF(SORLEO(46).OR.SORIMP(46)) THEN
            CALL OS('X=0     ',X=TSAR)
            DO N=1,NPOIN
              FIND_TSAR(I) = .FALSE.
            ENDDO 
          ENDIF
        ENDIF
        IF(DEBU.OR..NOT.MAX_PREV.OR.TROUVE(47).NE.1) THEN
          IF(SORLEO(47).OR.SORIMP(47)) CALL OS('X=Y     ',X=H0, Y=H)
        ENDIF
!
!     ENDIF FOR : IF(LT.GE.PTINIG) THEN
      ENDIF
!
!=======================================================================
! COMPUTES BREACH PROBABILITY
!=======================================================================
!   
      IF (LEOCALC) THEN
        DO I = 1, NBRECH
          IF (DEBU) WRITE(LU,78) I, PROB_SEEP%R(I)
          IF (DEBU) WRITE(LU,77) I, PROB_CRIT_PIPE%R(I)
          IF (DEBU) WRITE(LU,76) I, PROB_PIPE%R(I)
          IF (DEBU) WRITE(LU,75) I, PROB_RUPTURE%R(I)
          IF (DEBU) WRITE(LU,74) I, PROB_SEEP_CORE%R(I)
          PROB_TOTAL = (1.D0 - (1.D0 - PROB_SEEP%R(I)) *
     &                   (1.D0 - PROB_CRIT_PIPE%R(I)) *
     &                   (1.D0 - PROB_PIPE%R(I)) *
     &                   (1.D0 - PROB_RUPTURE%R(I)) *
     &                   (1.D0 - PROB_SEEP_CORE%R(I)) ) *
     &                   100.D0
          WRITE(LU,73) I, PROB_TOTAL
        END DO

78      FORMAT(1X,'DIKE : ',I4,' PROB OF SEEPAGE FUNDATION : ',G16.7)
77      FORMAT(1X,'DIKE : ',I4,' PROB OF CRITICAL PIPING   : ',G16.7)
76      FORMAT(1X,'DIKE : ',I4,' PROB OF PIPING            : ',G16.7)
75      FORMAT(1X,'DIKE : ',I4,' PROB OF RUPTURE           : ',G16.7)
74      FORMAT(1X,'DIKE : ',I4,' PROB OF SEEPAGE CORE      : ',G16.7)
73      FORMAT(1X,'DIKE : ',I4,' TOTAL PROBABILITY OF BREACH: ',F6.2)
      ENDIF

!
!-----------------------------------------------------------------------
!
! 2)  PART WHICH MUST BE DONE ONLY IF THERE IS AN OUTPUT FOR THIS TIMESTEP
!
!-----------------------------------------------------------------------
!
!     NO PRINTOUT REQUIRED (LISTING OR RESULT FILE): EXITS
      IF(.NOT.(LEOCALC.OR.IMP)) GO TO 1000
!
!
!=======================================================================
! COMPUTES CELERITY (IN T13, SEE BLOCK: VARSOR)
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(3)).OR.(IMP.AND.SORIMP(3))) THEN
        CALL CPSTVC(ZF,T13)
        DO N=1,NPOIN
          T13%R(N) = SQRT ( GRAV * MAX(H%R(N),0.D0) )
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES FREE SURFACE ELEVATION (= H + ZF, IN T14)
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(5)).OR.(IMP.AND.SORIMP(5))) THEN
        CALL CPSTVC(ZF,T14)
        DO N=1,NPOIN
          T14%R(N) = H%R(N)+ZF%R(N)
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES FROUDE NUMBER
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(7)).OR.(IMP.AND.SORIMP(7))) THEN
        CALL CPSTVC(ZF,T2)
        DO N=1,NPOIN
          HHH = MAX( H%R(N) , 1.D-8 )
          T2%R(N) = SQRT (( U%R(N)**2 + V%R(N)**2 ) / ( HHH*GRAV ))
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES FLOWRATE
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(8)).OR.(IMP.AND.SORIMP(8))) THEN
        CALL CPSTVC(ZF,T3)
        DO N=1,NPOIN
          T3%R(N) = SQRT (U%R(N)**2 + V%R(N)**2) * H%R(N)
        ENDDO
      ENDIF
!
!=======================================================================
! RETRIEVING LONGITUDINAL DISPERSION
!=======================================================================
!
      IF(((LEOCALC.AND.SORLEO(12)).OR.(IMP.AND.SORIMP(12)))
     &   .AND.ITURB.EQ.2) THEN
        DO N=1,NPOIN
!         RETRIEVING KL (SEE SUBROUTINE DISPER) AND ADDING PROPNU.
          T10%R(N) = (VISC%R(N)+VISC%R(N+NPOIN)-2*PROPNU)*ELDER(1)/
     &              (ELDER(1)+ELDER(2)) + PROPNU
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES FLOWRATE ALONG X
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(13)).OR.(IMP.AND.SORIMP(13))) THEN
        CALL CPSTVC(ZF,T4)
        DO N=1,NPOIN
          T4%R(N)=H%R(N)*U%R(N)
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES FLOWRATE ALONG Y
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(14)).OR.(IMP.AND.SORIMP(14))) THEN
        CALL CPSTVC(ZF,T5)
        DO N=1,NPOIN
          T5%R(N)=H%R(N)*V%R(N)
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES SPEED
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(15)).OR.(IMP.AND.SORIMP(15))) THEN
        CALL OS( 'X=N(Y,Z)' , X=T6 , Y=U , Z=V )
      ENDIF
!
!=======================================================================
! LAGRANGIAN DRIFTS
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(20)).OR.(IMP.AND.SORIMP(20))) THEN
        IF(LT.EQ.0) CALL OS('X=0     ',X=T7)
      ENDIF
      IF((LEOCALC.AND.SORLEO(21)).OR.(IMP.AND.SORIMP(21))) THEN
        IF(LT.EQ.0) CALL OS('X=0     ',X=T8)
      ENDIF
!
!=======================================================================
! COMPUTES COURANT NUMBER
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(22)).OR.(IMP.AND.SORIMP(22))) THEN
!                             IELM
        CALL CFLPSI(T9,U,V,DT,11,MESH,MSK,MASKEL)
        CALL MAXI(XMAX,IMAX,T9%R,NPOIN)
        IF(NCSIZE.GT.1) XMAX = P_MAX(XMAX)
        WRITE(LU,79) XMAX
79      FORMAT(1X,'PRERES: MAXIMUM COURANT NUMBER: ',G16.7)
      ENDIF
!
!=======================================================================
! COMPUTES FRICTION SPEED
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(31)).OR.(IMP.AND.SORIMP(31))) THEN
        CALL CPSTVC(CF,T7)
        DO N=1,NPOIN
          T7%R(N) = SQRT(0.5D0*CF%R(N)*(U%R(N)**2+V%R(N)**2))
        ENDDO
      ENDIF
!
!=======================================================================
! COMPUTES THE SUM OF SOLUBLE COMPONENT DURING THE OIL SPILL
!=======================================================================
!
      IF((SORLEO(23).OR.SORIMP(23)).AND.SPILL_MODEL.AND.NTRAC.GT.0) THEN
        DO N=1,NPOIN
          PRIVE1(N) = T%ADR(1)%P%R(N)
        ENDDO
        IF(NTRAC.GT.1) THEN
          DO I=2,NTRAC
            DO N=1,NPOIN
              PRIVE1(N) = PRIVE1(N) + T%ADR(I)%P%R(N)
            ENDDO
          ENDDO
        ENDIF
      ENDIF
!
!=======================================================================
! UPDATE THE POINTERS TO THE DIFFERENTIATED VARIABLES
!=======================================================================
!
      J = ADR_TRAC+NTRAC+2*NPERIAF+VARCL%N
      DO I = 1,NADVAR
        IF((LEOCALC.AND.SORLEO(J)).OR.(IMP.AND.SORIMP(J))) THEN
          CALL AD_GET_TELEMAC2D(I,ADVAR%ADR(I)%P)
          J = J + 1
        ENDIF
      ENDDO
!
!=======================================================================
! COMPUTES PERCENTAGE OF OXYGEN SATURATION
!=======================================================================
!
      IF((LEOCALC.AND.SORLEO(42)).OR.(IMP.AND.SORIMP(42))) THEN
        CALL CPSTVC(ZF,T12)
        DO N=1,NPOIN
          T12%R(N) = T%ADR(IND_O2)%P%R(N)/CSO2%R(N)*100.D0
        ENDDO
      ENDIF
!
!=======================================================================
!
1000  CONTINUE
!
!=======================================================================
! HARMONIC ANALYSIS USING LEAST MEAN ERROR SQUARE METHOD
!=======================================================================
!
      IF(NPERIAF.GT.0) CALL SPECTRE
!
!=======================================================================
! PRINTOUTS FOR THE REMARKABLE POINTS
!=======================================================================
!
      IF(LT.EQ.NIT.AND.NPTS.GT.0) THEN
        DO I=1,MAXVAR
!         BEWARE : HERE SORLEO IS USED INSTEAD OF SORIMP
          IF(SORLEO(I)) THEN
            WRITE(LU,*) ' '
            WRITE(LU,*) ' '
            WRITE(LU,*) ' '
            WRITE(LU,*) TEXTE(I)(1:16)
            WRITE(LU,*) ' '
            DO N=1,NPTS
!             IN PARALLEL POINT DOES NOT ALWAYS EXIST, MAYBE ELSEWHERE
              IF(NCSIZE.GT.1) THEN
                HHH = 0.D0
                IF(LIST_PTS(N).GT.0) HHH=VARSOR%ADR(I)%P%R(LIST_PTS(N))
                HIH = HHH
                HIH = P_MIN(HIH)
                HAH = HHH
                HAH = P_MAX(HAH)
                WRITE(LU,*) NAME_PTS(N),' : ',HIH+HAH
              ELSE
                WRITE(LU,*) NAME_PTS(N),' : ',
     &                                    VARSOR%ADR(I)%P%R(LIST_PTS(N))
              ENDIF
            ENDDO
            IF(T2D_FILES(T2DRFO)%NAME(1:1).NE.' ') THEN
              IF(IPID.EQ.0) THEN
                WRITE(T2D_FILES(T2DRFO)%LU,*) ' '
                WRITE(T2D_FILES(T2DRFO)%LU,*) ' '
                WRITE(T2D_FILES(T2DRFO)%LU,*) ' '
                WRITE(T2D_FILES(T2DRFO)%LU,*) TEXTE(I)(1:16)
                WRITE(T2D_FILES(T2DRFO)%LU,*) ' '
              ENDIF
              DO N=1,NPTS
!             IN PARALLEL POINT DOES NOT ALWAYS EXIST, MAYBE ELSEWHERE
                IF(NCSIZE.GT.1) THEN
                  HHH = 0.D0
                  IF(LIST_PTS(N).GT.0)THEN
                    HHH=VARSOR%ADR(I)%P%R(LIST_PTS(N))
                  ENDIF
                  HIH = HHH
                  HIH = P_MIN(HIH)
                  HAH = HHH
                  HAH = P_MAX(HAH)
                  IF(IPID.EQ.0) THEN
                    WRITE(T2D_FILES(T2DRFO)%LU,*) NAME_PTS(N),' : '
     &                      ,HIH+HAH
                  ENDIF
                ELSE
                  WRITE(T2D_FILES(T2DRFO)%LU,*) NAME_PTS(N),' : ',
     &                    VARSOR%ADR(I)%P%R(LIST_PTS(N))
                ENDIF
              ENDDO
            ENDIF
          ENDIF
        ENDDO
      ENDIF
!
!=======================================================================
!
      CALL USER_PRERES_TELEMAC2D
!
      RETURN
      END
