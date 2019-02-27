!                    ********************************
                     SUBROUTINE GAIA_SUSPENSION_ERODE
!                    ********************************
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Computes reference elevation for erosion flux.
!        After computing fluer, set compute_susp.eq.true for coupling
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!>@todo: Prepares the advection eq:
!!     Takes details of the continuity equation into account
!!     in charac ielmt is intent(inout)
!!
!!     ielmt=ielm
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
! 1.  COMPUTES THE REFERENCE ELEVATION  -->  ZREF
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!
!     THREE OPTIONS : ICQ=1: FREDSOE REFERENCE CONC. ZREF = 2.D50
!                     ICQ=2: BIJKER METHOD ZREF = MAX(KSP,KS)
!                     ICQ=3: VAN RIJN ZREF= 0.5 KS
!                     ICQ=4: SOULSBY/VAN RIJN ZREF= 0.5 KS
!
!     Each relation proposed to estimate the near-bed concentration
!     under equilibrium conditions has an associated reference height
!     called zref. For further details see Sedimentation Engineering
!     (edited by Garcia, M.)
!      
      IF(ICQ.EQ.1) THEN
        CALL OS('X=Y     ', X=ZREF, Y=KSP)
      ELSEIF(ICQ.EQ.2) THEN
        CALL OS('X=Y     ', X=ZREF, Y=KSR)
      ELSEIF(ICQ.EQ.3) THEN
        CALL OS('X=CY    ', X=ZREF, Y=KS,C=0.5D0)
      ELSEIF(ICQ.EQ.4) THEN
        CALL OS('X=CY    ', X=ZREF, Y=KS,C=0.5D0)
      ELSEIF(ICQ.EQ.0) THEN
!     CALL OS('X=CY    ', X=ZREF, Y=KS,C=0.5D0)
!     The value of ZREF must be provided by the user according to the
!     near-bed concentration formula
        WRITE(LU,201)
201     FORMAT(1X,'SUSPENSION_MAIN_GAIA:',/,1X,
     &            'DEFINE ZREF FOR USER FORMULA')
        CALL PLANTE(1)
        STOP
      ELSE
        WRITE(LU,203) ICQ
203     FORMAT(1X,'SUSPENSION_MAIN_GAIA:',/,1X,
     &            'REFERENCE CONCENTRATION FORMULA',/,1X,
     &            'UNEXPECTED VALUE:',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
! 2.  ADVECTION VELOCITY -->  UCONV, VCONV
!     TAKING INTO ACCOUNT THE VERTICAL PROFILE
!     OF CONCENTRATIONS AND VELOCITIES
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!>@todo This part will be done directly in t2d
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!     COMPUTES EROSION FLUX   : FLUER
!+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
!     SKIN FRICTION TAUP
!
      CALL OS('X=CYZ   ', X=TAUP, Y=TOBCW_MEAN, Z=MU, C=1.D0)
      CALL OS('X=+(Y,C)', X=TAUP, Y=TAUP, C=ZERO)
!
      IF (BED_MODEL.EQ.1.OR.BED_MODEL.EQ.2)THEN
        IF(DEBUG.GT.0) WRITE(LU,*) 'BED1_SUSPENSION_ERODE'
        CALL BED1_SUSPENSION_ERODE
        IF(DEBUG.GT.0) WRITE(LU,*) 'END_BED1_SUSPENSION_ERODE'
      ELSE
        WRITE(LU,*)'ONLY BED_MODEL 1 or 2 for tis time'
        STOP
      ENDIF
!
      RETURN
      END
