!                   *************************
                    SUBROUTINE SMALLSCALEBWC
!                   *************************
!
     & (F   ,  NF   , NDIRE, NPOIN2, TAUX3, DT)
!
!***********************************************************************
! TOMAWAC   V7P3
!***********************************************************************
!
!brief    calculation of small scale processes
!         backward compatible version
!         should give (almost) same results as original version if called from semimp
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
      USE DECLARATIONS_TOMAWAC, ONLY : VARIAN, DEBUG,
     &   SBREK, FMOY,COEFHS, DEPTH,NSPROP,
     &   STRIA, XDTBRK,NDTBRK, XK, STSTOT, XKMOY,USOLD,USNEW,
     &   VEGETATION, POROUS, SDSCU, PROINF, LT,
     &   AMORP, T3_01,T3_02,CF,CG, DISSIP_BREAK
     

!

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
      INTEGER  IP, IFF, IDT,JP
      DOUBLE PRECISION :: SOMME, DTN
      DOUBLE PRECISION, DIMENSION(:,:,:), POINTER :: TSTOT
      
      LOGICAL :: FIRST_LOOP, SECOND_LOOP
      DOUBLE PRECISION :: HM0MAX,HM0
!
!-----------------------------------------------------------------------

      TSTOT(1:NPOIN2,1:NDIRE,1:NF)=>STSTOT%R

      DO IP=1,NPOIN2
         DISSIP_BREAK%R(IP) = 0.0D0
      ENDDO



!     0.1 COMPUTES THE TOTAL VARIANCE OF THE SPECTRUM
!     -----------------------------------------------
!
!     In case nsprop.eq.1, this is done in semimp.
!     Todo, add in subroutine
!
      IF (NSPROP.GT.1) THEN
        IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE TOTNRJ'
        CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)
        IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE TOTNRJ'
!
!     0.2 COMPUTES THE CORRECTION COEFFICIENT ON THE SPECTRUM
!     -------------------------------------------------------
!
        DO IP=1,NPOIN2
          HM0MAX=COEFHS*DEPTH(IP)
          HM0 =MAX(4.D0*SQRT(VARIAN(IP)),1.D-20)
          TAUX3(IP)=MIN((HM0MAX/HM0)**2,1.D0)
        ENDDO
!
!     0.3 CORRECTS THE SPECTRUM
!     --------------------------
!
          DO IFF=1,NF
            DO JP=1,NDIRE
              DO IP=1,NPOIN2
                F(IP,JP,IFF)=F(IP,JP,IFF)*TAUX3(IP)
              ENDDO
            ENDDO
          ENDDO
        ENDIF

!======================================================================

!
!     1.0 SMALL SCALE PROCESSES IN ONE LOOP
!     --------------------------
!
      FIRST_LOOP  = (((SBREK.GT.0 .AND. SBREK.LT.10).OR.
     & (STRIA.GT.0.AND.STRIA.LT.10).OR.
     &  VEGETATION.OR.POROUS).AND..NOT.PROINF).OR.(SDSCU.EQ.2)
      SECOND_LOOP = .NOT.PROINF.AND.
     &  (SBREK.EQ.10.OR.SBREK.EQ.20.OR.SBREK.EQ.40.OR.
     &    STRIA.EQ.10.OR.SDSCU.EQ.20)

      IF(FIRST_LOOP) THEN
!
!       1.1 COMPUTES A REPRESENTATIVE FREQUENCY
!       ------------------------------------------
!
          IF (SBREK.GT.0. .AND. SBREK .LT.10) THEN
            CALL BREAKFREQ (F   ,  NF   , NDIRE, NPOIN2, TAUX3, DT)
          ENDIF
!
!.........LOOP ON SUB-TIME STEPS FOR BREAKING
!         = = = = = = = = = = = = = = = = = = = = = = = = = = =
        SOMME=(XDTBRK**NDTBRK-1.D0)/(XDTBRK-1.D0)
        DTN=DT/SOMME
!
        DO IDT=1,NDTBRK
!         1.2 INITIALISES THE ARRAYS FOR THE SOURCE-TERMS
!         ----------------------------------------------------
          DO IFF=1,NF
            DO JP=1,NDIRE
              DO IP=1,NPOIN2
                TSTOT(IP,JP,IFF)=0.D0
              ENDDO
            ENDDO
          ENDDO
!
!         1.3 COMPUTES THE TOTAL VARIANCE OF THE SPECTRUM
!         --------------------------------------------
!
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE TOTNRJ'
          CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE TOTNRJ'
!
!
!         1.4 COMPUTES THE WAVE BREAKING CONTRIBUTION
!         --------------------------------------
!
!         1.4.1 BREAKING ACCORDING TO BATTJES AND JANSSEN (1978)
!         - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
!
          IF(SBREK.EQ.1) THEN
!
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK1'
          CALL QBREK1
     & ( TSTOT , F     , TAUX3 , VARIAN, NF    , NDIRE , NPOIN2, DTN)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK1'
!
!
!         1.4.2 BREAKING ACCORDING TO THORNTON AND GUZA (1983)
!         - - - - - - - - - - - - - - - - - - - - - - - - - - - -
!
          ELSEIF(SBREK.EQ.2) THEN
!
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK2'
          CALL QBREK2
     & ( TSTOT , F     , TAUX3 , VARIAN, NF    , NDIRE ,
     &   NPOIN2, DTN)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK2'
!
!
!         1.4.3 BREAKING ACCORDING TO ROELVINK (1993)
!         - - - - - - - - - - - - - - - - - - - - - -
!
          ELSEIF(SBREK.EQ.3) THEN
!
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK3'
          CALL QBREK3
     &( TSTOT , F     , TAUX3 , VARIAN, NF    , NDIRE ,
     &  NPOIN2, DTN)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK3'
!
!
!         1.4.4 BREAKING ACCORDING TO IZUMIYA AND HORIKAWA (1984)
!         - - - - - - - - - - - - - - - - - - - - - - - - - - - -
!
          ELSEIF(SBREK.EQ.4) THEN
!
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK4'
          CALL QBREK4
     &( TSTOT , F     ,TAUX3,VARIAN, NF    , NDIRE , NPOIN2, DTN)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK4'
!
          ELSEIF((SBREK.NE.0) .AND.(SBREK.NE.10).AND.
     &           (SBREK.NE.20).AND.(SBREK.NE.40)) THEN
            WRITE(LU,*) 'BREAKING FORMULATION NOT PROGRAMMED: ',
     &                     SBREK
            CALL PLANTE(1)
            STOP
          ENDIF
!
!       1.5 NON-LINEAR INTERACTIONS BETWEEN FREQUENCY TRIPLETS
!       -----------------------------------------------------------
          IF(STRIA.EQ.1) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREMOY'
            CALL FREMOY( FMOY, F, NF, NDIRE, NPOIN2)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREMOY'
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QTRIA1'
            CALL QTRIA1
     &( F     , XK    , NF    , NDIRE , NPOIN2, TSTOT , VARIAN, FMOY  )
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QTRIA1'
!
          ELSEIF(STRIA.EQ.2) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QTRIA2'
            CALL QTRIA2
     &( F     , XK    , NF    , NDIRE , NPOIN2, TSTOT )
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QTRIA2'
          ENDIF
!
!
!         1.6 WAVE BLOCKING DISSIPATION
!         -----------------------------
          IF(SDSCU.EQ.2) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QDSCUR'
            CALL QDSCUR
     &( TSTOT ,  F     , CF    , XK    , USOLD , USNEW ,
     &  NF    , NDIRE , NPOIN2, TAUX3 ,T3_01%R,T3_02%R)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QDSCUR'
          ENDIF
!
!======================================================================
!         1.7 VEGETATION
!VBA PRISE EN COMPTE VEGETATION
!======================================================================
!
          IF(VEGETATION) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QVEG'
            CALL QVEG( TSTOT, F, VARIAN, FMOY, XKMOY, NF,
     &                   NDIRE  ,NPOIN2)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QVEG'
          ENDIF
!======================================================================
!         1.8 POROUS MEDIA
!TF PRISE EN COMPTE POROSITE
!======================================================================
!
          IF(POROUS) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QPOROS'
            CALL QPOROS( TSTOT , F , CG, LT, XK,
     &                   NF    , NDIRE  , NPOIN2, AMORP)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QPOROS'
          ENDIF
!
!======================================================================
!VBA PRISE EN COMPTE VEGETATION
!======================================================================
!
!
!         1.9 UPDATES THE SPECTRUM - TAKES THE BREAKING SOURCE TERM
!             INTO ACCOUNT (EXPLICIT EULER SCHEME)
!         ---------------------------------------------------------
!
        DO IFF=1,NF
          DO JP=1,NDIRE
            DO IP=1,NPOIN2
              F(IP,JP,IFF)=MAX(F(IP,JP,IFF)+DTN*TSTOT(IP,JP,IFF),0.D0)
            ENDDO
          ENDDO
        ENDDO
!
        DTN=DTN*XDTBRK
!
        ENDDO
        !update breaking dissipation
        DO IP=1,NPOIN2
           DISSIP_BREAK%R(IP) = DISSIP_BREAK%R(IP)/DT
        ENDDO
      ENDIF

!======================================================================
!IMDC-ABR: processes with their own internal time step
!======================================================================

!----------------------------------------------------------------------

!new triads (Eldeberky)




      IF (SECOND_LOOP) THEN
        IF(STRIA.EQ.10) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE FREMOY'
            CALL FREMOY( FMOY, F, NF, NDIRE, NPOIN2)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE FREMOY'

            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE TOTNRJ'
            CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE TOTNRJ'

            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QTRIA10'
            CALL QTRIA10(F ,XK, NF, NDIRE, NPOIN2, VARIAN, FMOY, DT)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QTRIA10'
        ENDIF

!new wci

        IF (SDSCU.EQ.20) THEN
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QDSCUR20'
            CALL QDSCUR20
     &(  F     ,TSTOT,  CF    , XK    , USOLD , USNEW,
     &  NF    , NDIRE , NPOIN2, TAUX3,  DT)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QDSCUR20'
        ENDIF

!newer wave breaking

        IF(SBREK.GE.10) THEN
          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE BREAKFREQ'
          CALL BREAKFREQ (F   ,  NF   , NDIRE, NPOIN2, TAUX3,DT)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE BREAKFREQ'

          IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE TOTNRJ'
          CALL TOTNRJ(VARIAN, F, NF, NDIRE, NPOIN2)
          IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE TOTNRJ'

          IF(SBREK.EQ.10) THEN      
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK10'
            CALL QBREK10 (F, TAUX3 ,VARIAN,
     &             NF , NDIRE , NPOIN2, DT)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK10'
          ELSEIF(SBREK.EQ.20) THEN      
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK20'
            CALL QBREK20 (F, TAUX3 ,VARIAN,
     &             NF , NDIRE , NPOIN2, DT)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK20'
          ELSEIF(SBREK.EQ.40) THEN      
            IF(DEBUG.EQ.2) WRITE(LU,*) '     APPEL DE QBREK40'
            CALL QBREK40 (F, TAUX3 ,VARIAN,
     &             NF , NDIRE , NPOIN2, DT)
            IF(DEBUG.EQ.2) WRITE(LU,*) '     RETOUR DE QBREK40'
          ENDIF
        ENDIF  


!======================================================================

!
      ENDIF










       END SUBROUTINE
!      ---------------------------------------------------------------
!
