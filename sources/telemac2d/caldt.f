!                      ****************
                       SUBROUTINE CALDT
!                      ****************
!
     &(NS,G,H,U,V,DTHAUT,DT,DTN,LT,AT,TMAX,CFL,ICIN,DTVARI,LISTIN,
     & LEO,SORDER,TORDER)
!
!***********************************************************************
! TELEMAC-2D
!***********************************************************************
!
!>@brief  Computes the time step under CFL condition
!
!>@history  INRIA FOR KINETIC SCHEMES
!!
!!        V5P8
!!
!
!>@history  R. ATA (EDF-LNHE) DT FOR REMAINING SCHEMES
!!        15/03/2010
!!        V6P1
!!   Translation of French comments within the FORTRAN sources into
!!   English comments
!
!>@history  R. ATA (EDF-LNHE)
!!        15/01/2013
!!        V6P3
!!   introduce fixed time step
!!   handle very specific cases
!!   parallelization
!
!>@history  R. ATA (EDF-LNHE) INTRODUCE FIXED TIME STEP
!!        30/06/2013
!!        V6P3
!!  clean and remove unused variables
!
!>@history  R. ATA (EDF-LNHE) INTRODUCE FIXED TIME STEP
!!        11/01/2016
!!        V7P2
!!  adjust time step to graphical outputs
!
!>@history  J,RIEHME (ADJOINTWARE)
!!        November 2016
!!        V7P2
!!   Replaced EXTERNAL statements to parallel functions / subroutines
!!   by the INTERFACE_PARALLEL
!
!>@history  R. ATA (EDF-LNHE)
!!        18/10/ 2018
!!        V78P0
!!   fix a bug with graphical output when coupling with sisyphe
!!   COMPLEO is now incremented only by preres_telemac (like FE)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      NS      TOTAL NUMBER OF NODES
!>@param  [in]      G       GRAVITY
!>@param  [in]      H       WATER DEPTHS
!>@param  [in]      U       X-COMPONENT OF VELOCITY
!>@param  [in]      V       Y-COMPONENT OF VELOCITY
!>@param  [in]      DTHAUT  CHARACTERISTIC LENTH FOR CFL (DX)
!>@param  [in,out]  DT      TIME STEP
!>@param  [in]      DTN     TIME STEP AT PREVIOUS ITERATION
!>@param  [in]      AT      CURRENT TIME
!>@param  [in]      TMAX    MAX SIMULATION TIME
!>@param  [in]      CFL     CFL
!>@param  [in]      LT        CURRENT TIME ITERATION
!>@param  [in]      ICIN    WHICH SCHEME (SEE LIST BELOW)
!>@param  [in]      DTVARI  LOGICAL: VARIABLE TIME STEP
!>@param  [in]      LISTIN  LOGICAL: OUTPUT LISTING
!>@param  [in]      SORDER  ORDER IN SPACE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF, ONLY:NCSIZE
      USE DECLARATIONS_TELEMAC2D,ONLY:DTINI,LEOPRD,PTINIG,
     &                                LEO_TRAC
      USE INTERFACE_TELEMAC2D, EX_CALDT => CALDT
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NS,ICIN,SORDER,TORDER,LT
      DOUBLE PRECISION, INTENT(INOUT) :: DT,DTN
      DOUBLE PRECISION, INTENT(IN)    :: H(NS),U(NS),V(NS),DTHAUT(NS)
      DOUBLE PRECISION, INTENT(IN)    :: G,CFL,AT,TMAX
      LOGICAL        ,  INTENT(IN)    :: DTVARI,LISTIN
      LOGICAL        ,  INTENT(INOUT) :: LEO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IS
      LOGICAL DEJA,THEEND
      DOUBLE PRECISION RA3,EPSL,SIGMAX,UA2,UA3,UNORM,DTT
      DOUBLE PRECISION RESTE,GPRDTIME,DT2
!
      INTRINSIC MIN,CEILING
!
!-----------------------------------------------------------------------
!

      THEEND=.FALSE.
      IF(LEO.OR.LT.EQ.1) LEO_TRAC = .FALSE.
      LEO   =.FALSE.
!   +++++++++++++++++++++++++
!     VARIABLE TIME STEP
      IF(DTVARI)THEN
!   +++++++++++++++++++++++++
      DEJA=.FALSE.
      DT = 1.E+12
      EPSL = 0.01D0
!
!     KINETIC SCHEME
      IF(ICIN.EQ.1)THEN
!
        RA3 = SQRT(1.5D0*G)
        DO IS=1,NS
          IF(H(IS).LT.0.D0.AND.LISTIN.AND..NOT.DEJA)THEN
            WRITE(LU,*) 'CALDT WARNING : NEGATIVE WATER DEPTH'
            WRITE(LU,*) ' SEE NODE:',IS,' FOR EXAMPLE'
            DEJA = .TRUE.
          ELSE
            SIGMAX = ABS(H(IS))
            UA2    = U(IS)
            UA3    = V(IS)
            UNORM=SQRT(UA2*UA2 + UA3*UA3)
            SIGMAX= MAX(EPSL, RA3*SQRT(SIGMAX) +UNORM )
            DT = MIN(DT, CFL*DTHAUT(IS)/SIGMAX)
          ENDIF
        ENDDO
!
!       FOR NEWMARK SCHEME
        IF (TORDER.EQ.2) THEN
          IF (LT.EQ.1) THEN
            DTN = DT
          ELSE
            DT2 = MIN(DT, DTN)
            DTN = DT
            DT = DT2
          ENDIF
        ENDIF
!
!     SCHEMES OF ROE, ZOKAGOA, TCHAMEN, HLLC AND WAF
      ELSEIF(ICIN.EQ.0.OR.ICIN.EQ.2.OR.ICIN.EQ.3.OR.
     &       ICIN.EQ.4.OR.ICIN.EQ.5) THEN
!
        DO IS=1,NS
          IF(H(IS).LT.0.D0.AND.LISTIN.AND..NOT.DEJA)THEN
            WRITE(LU,*) 'CALDT WARNING : NEGATIVE WATER DEPTH'
            WRITE(LU,*) ' SEE NODE:',IS,' FOR EXAMPLE'
            DEJA = .TRUE.
          ELSE
            UA2    = U(IS)
            UA3    = V(IS)
            UNORM=SQRT(UA2*UA2 + UA3*UA3)
            SIGMAX= MAX(EPSL,SQRT(G*ABS(H(IS)))+UNORM)
!           DTHAUT=|Ci|/Sum(Lij)
            DT  = MIN(DT, CFL*DTHAUT(IS)/SIGMAX)
          ENDIF
        ENDDO
!
!       FOR NEWMARK SCHEME
        IF (TORDER.EQ.2) THEN
          IF (LT.EQ.1) THEN
            DTN = DT
          ELSE
            DT2 = MIN(DT, DTN)
            DTN = DT
            DT = DT2
          ENDIF
        ENDIF
!
      ELSE
        WRITE(LU,4020) ICIN
4020    FORMAT(1X,'CALDT: ERROR IN THE CHOICE OF ICIN: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
      ENDIF
!
!     FOR PARALLELISM
      IF(NCSIZE.GT.1) DT=P_DMIN(DT)
!
      IF(DTVARI) THEN
!
        IF(TMAX.LT.DT)DT=TMAX !REALLY CRAZY CASES
        DTT=TMAX-AT
        IF(CFL.GE.1.D0) DT=0.9D0*DT/CFL
        IF(DTT.LE.DT.AND.DTT.GT.0.D0) THEN !LAST TIME STEP
          DT=DTT
!         END OF COMUTATION WILL BE DETECTED IN RESOLU FOR ORDER 2
          IF(SORDER.EQ.1)THEEND=.TRUE.
        ENDIF
        IF(AT.GT.TMAX) THEN
          WRITE(LU,*)'CALDT: BAD TIME PARAMETERS'
          WRITE(LU,*)'TIME AND TMAX',AT,TMAX
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ELSE
!
!       DT NOT VARIABLE
        WRITE(LU,*) 'ERROR: FIXED TIME-STEP AND CFL NOT GIVEN!...! '
        WRITE(LU,*) 'TIME-STEP MAY NOT SATISFY CFL CONDITION '
        WRITE(LU,*) 'THIS OPTION IS NOT ACCEPTED WITH FINITE VOLUMES '
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!*************************************************************************
!      GRAPHIC OUTPUTS LIKE ASKED BY USER: DT ADAPTATION
!*************************************************************************
        GPRDTIME=LEOPRD*DTINI
        IF(GPRDTIME.LT.1.E-12)THEN
          WRITE(LU,*) 'CALDT: PROBLEM WITH PARAMETERS: DTINI,LEOPRD',
     &                 DTINI,LEOPRD
          CALL PLANTE(1)
          STOP
!       CASE WHERE TIME STEP IS BIGGER THEN GRAPHIC OUTPUT (GPRDTIME)
        ELSEIF(GPRDTIME.LT.DT)THEN
          DT=DTINI
          IF(LISTIN)THEN
            WRITE(LU,*) 'WARNING: GRAPHICAL OUTPUT NOT OPTIMIZED: '
            WRITE(LU,*) '   - INITIAL TIME STEP TOO SMALL '
            WRITE(LU,*) '   - AND/OR PERIOD OF GRAPHIC OUTPUT TOO SMALL'
            WRITE(LU,*) 'THIS COULD REDUCE COMPUTATION TIME-STEP'
            WRITE(LU,*) 'AND INCREASE CPU TIME'
          ENDIF
        ENDIF
!       ADAPT DT TO TAKE INTO ACCOUNT GRAPHIC OUTPUT
!       ONLY FOR ORDER 1, ORDER 2 WILL BE DONE IN RESOLU
        IF(SORDER.EQ.1)THEN
          IS=CEILING(AT/GPRDTIME)
          RESTE=IS*GPRDTIME-AT
!
          IF(THEEND.OR.
     &      (RESTE.LE.DT.AND.RESTE.GT.1.D-16.AND.LT.GT.PTINIG))THEN
!           HERE THERE IS GRAPHICAL OUTPUT
            LEO = .TRUE.
            DT=MIN(RESTE,DT)
          ENDIF
        ENDIF
!
!
!*************************************************************************
!     ERROR TREATMENT AND LISTING OUTPUTS
!*************************************************************************
!
!     CASE DT <=0
!
      IF(DT.LE.1.E-13) THEN
        WRITE(LU,*) 'NEGATIVE (OR NIL) TIME-STEP: ',DT
        WRITE(LU,*) 'PROBABLY DUE TO NIL WATER'
        WRITE(LU,*) 'DEPTH EVERYWHERE IN THE DOMAIN ...'
        CALL PLANTE(1)
        STOP
      ENDIF
!
      IF(LISTIN) WRITE(LU,*) 'TIME-STEP: ',DT
      IF(CFL.GE.1.D0) THEN
        IF(LISTIN) THEN
          WRITE(LU,*) 'WARNING: CFL NOT GIVEN OR >1 !...! '
          WRITE(LU,*) 'TIME-STEP (WITH CFL = 0.9): ',DT
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
