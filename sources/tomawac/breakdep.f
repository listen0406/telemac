!                   *******************
                    SUBROUTINE BREAKDEP
!                   *******************
!
     & (F   ,  NF   , NDIRE, NPOIN2, TAUX3, DT)
!
!***********************************************************************
! TOMAWAC   V7P3
!***********************************************************************
!
!brief    IMPLICIT CALCULATION BATTJES-JANSEN
!         Note: not yes compatible with
!            vegetation/porosity and currents
!
!history  alexander breugem
!+        11/10/20
!

!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TAUX3          |<->| WORK TABLE
!| F              |<->| DIRECTIONAL SPECTRUM
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| DT             |-->| TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE DECLARATIONS_TOMAWAC, ONLY : VARIAN, IFRBJ, CBAJ, DEBUG,
     &   SBREK, FMOY,COEFHS, DEPTH,
     &   STRIA, XDTBRK,NDTBRK, XK, STSTOT

      USE INTERFACE_TOMAWAC, EX_SEMIMP => SEMIMP
!
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN2,NDIRE,NF
      DOUBLE PRECISION, INTENT (IN) :: DT
      DOUBLE PRECISION, INTENT(INOUT) :: TAUX3(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IFCAR, IP, IFF, IPOIN, IDT,JP
      DOUBLE PRECISION :: SOMME, DTN
      DOUBLE PRECISION, DIMENSION(:,:,:), POINTER :: TSTOT
      
      DOUBLE PRECISION :: HM0MAX,HM0
!
!-----------------------------------------------------------------------



!      DEPTH INDUCED BREAKING
       IF   (SBREK.EQ.10) THEN

!       0.1 COMPUTES THE TOTAL VARIANCE OF THE SPECTRUM
!       -----------------------------------------------
!
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE TOTNRJ'
          CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE TOTNRJ'
!
!       0.2 COMPUTES THE CORRECTION COEFFICIENT ON THE SPECTRUM
!       -------------------------------------------------------
!
          DO IP=1,NPOIN2
            HM0MAX=COEFHS*DEPTH(IP)
            HM0 =MAX(4.D0*SQRT(VARIAN(IP)),1.D-20)
            TAUX3(IP)=MIN((HM0MAX/HM0)**2,1.D0)
          ENDDO
  !
!       0.3 CORRECTS THE SPECTRUM
!       --------------------------
!
            DO IFF=1,NF
              DO JP=1,NDIRE
                DO IP=1,NPOIN2
                  F(IP,JP,IFF)=F(IP,JP,IFF)*TAUX3(IP)
                ENDDO
              ENDDO
            ENDDO

!
!     BREAKING
!
            IFCAR = IFRBJ
            IF (IFCAR.EQ.1) THEN
!
!             MEAN FREQUENCY FMOY
!             - - - - - - - - - - - -
              IF (CBAJ.EQ.1) THEN
                IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREMOY'
                CALL FREMOY(TAUX3, F, NF, NDIRE, NPOIN2 )
                IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREMOY'
              ELSE
                DO IP=1,NPOIN2
                  TAUX3(IP)=FMOY(IP)
                ENDDO
              ENDIF

            ELSE IF (IFCAR.EQ.2) THEN
!
!             MEAN FREQUENCY F01
!             - - - - - - - - - - -
              IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREM01'
              CALL FREM01( TAUX3, F, NF, NDIRE, NPOIN2)
              IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREM01'

            ELSE IF (IFCAR.EQ.3) THEN
!
!             MEAN FREQUENCY F02
!             - - - - - - - - - - -
              IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREM02'
              CALL FREM02( TAUX3, F, NF, NDIRE, NPOIN2)
              IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREM02'

            ELSE IF (IFCAR.EQ.4) THEN
!
!             PEAK FREQUENCY (DISCRETE FREQUENCY WITH MAX VARIANCE)
!             - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
              IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREPIC'
              CALL FREPIC( TAUX3, F, NF, NDIRE, NPOIN2)
              IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREPIC'

            ELSE IF (IFCAR.EQ.5) THEN
!
!             PEAK FREQUENCY (READ WITH EXPONENT 5)
!             - - - - - - - - - - - - - - - - - - - - - - - - - -
              IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FPREAD'
              CALL FPREAD( TAUX3, F, NF, NDIRE, NPOIN2, 5.D0)
              IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FPREAD'

            ELSE IF (IFCAR.EQ.6) THEN
!
!             PEAK FREQUENCY (READ WITH EXPONENT 8)
!             - - - - - - - - - - - - - - - - - - - - - - - - - -
              IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FPREAD'
              CALL FPREAD( TAUX3, F, NF, NDIRE, NPOIN2, 8.D0)
              IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FPREAD'

            ELSE

              WRITE(LU,*) 'WAVE FREQUENCY NOT EXPECTED......IFCAR=',
     &                       IFCAR
              CALL PLANTE(1)
              STOP
            ENDIF

            CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)
            CALL QBREK1IMP (F, TAUX3 ,VARIAN,
     &           NF , NDIRE , NPOIN2, DT)
     
      ENDIF!sbrek

     
!**********************************************************************
!           TRIADS
!
!.........LOOP ON SUB-TIME STEPS FOR TRIADS
!
!**********************************************************************

      IF(STRIA.EQ.1) THEN

!          check convergence
!          CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)


          TSTOT(1:NPOIN2,1:NDIRE,1:NF) => STSTOT%R
          !local time steps
          SOMME=(XDTBRK**NDTBRK-1.D0)/(XDTBRK-1.D0)
          DTN=DT/SOMME
          ! RESET TSTOT
          DO IDT=1,NDTBRK
            DO IFF=1,NF
              DO JP=1,NDIRE
                DO IP=1,NPOIN2
                  TSTOT(IP,JP,IFF)=0.D0
                ENDDO
              ENDDO
            ENDDO

            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREMOY'
            CALL FREMOY( FMOY, F, NF, NDIRE, NPOIN2)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREMOY'


            !TODO: reprogram QTRIA1
            ! Possible methodes
            ! Make local (update f within loop to update ipoin; may lead to cache misses)
            ! Adapative timestep runge kutta (not sure whether it will be faster; )
            !  2-3 methods https://en.wikipedia.org/wiki/Bogacki%E2%80%93Shampine_method
            !  4-5 method https://en.wikipedia.org/wiki/Dormand%E2%80%93Prince_method
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QTRIA1'
            CALL QTRIA1( F,XK, NF, NDIRE,NPOIN2,TSTOT,VARIAN,FMOY)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QTRIA1'
!
            DO IFF=1,NF
              DO JP=1,NDIRE
                DO IP=1,NPOIN2
                  F(IP,JP,IFF)=MAX(F(IP,JP,IFF)+DTN*TSTOT(IP,JP,IFF)
     &             ,0.D0)
                ENDDO
              ENDDO
            ENDDO
          DTN=DTN*XDTBRK
!
        ENDDO !idt
!        check convergence
!        maxDiff = 0.0d0
!        CALL TOTNRJ(VARIAM, F, NF, NDIRE, NPOIN2)
!        do ip = 1,npoin2
!           maxDiff = max(abs((varian(ip)-variam(ip))),maxDiff)
!        enddo
!       write (lu,*) 'maxdiff'

       !IMPLICIT CALCULATION OF TRIADS
       ELSEIF(STRIA.EQ.10) THEN
           CALL QTRIA1IMP( F,XK, NF, NDIRE,NPOIN2,TSTOT,VARIAN,FMOY,DT)
       ENDIF !srtia



       END SUBROUTINE
!       ---------------------------------------------------------------
!