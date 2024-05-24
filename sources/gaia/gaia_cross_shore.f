!                    ********************************
                     SUBROUTINE GAIA_CROSS_SHORE
!                    ********************************
     &(UCONV,VCONV)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Calculates change in velocity field to take cross shore
!        currents into account
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param [in]     UCONV_TEL   X velocity field of TELEMAC
!>@param [in]     VCONV_TEL   Y velocity field of TELEMAC
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: UCONV,VCONV
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION UMAG
      INTEGER IPOIN

      TYPE(BIEF_OBJ),POINTER :: DZFDX,DZFDY

      DOUBLE PRECISION :: URMS,URSELL,BETA1,PSI,SKEW,ASYM,VV_W,VV_R
      DOUBLE PRECISION :: KAPPA,C,USTOKES

      ! Parameters for computing skewness and asymmetry
      ! Values by Ruessink etal. (2012) Coastal Engineering, Elsevier
      DOUBLE PRECISION, PARAMETER :: P1=0.0D0
      DOUBLE PRECISION, PARAMETER :: P2=0.857D0
      DOUBLE PRECISION, PARAMETER :: P3=0.471D0
      DOUBLE PRECISION, PARAMETER :: P4=0.297D0
      DOUBLE PRECISION, PARAMETER :: P5=0.815D0
      DOUBLE PRECISION, PARAMETER :: P6=0.672D0
      DOUBLE PRECISION, PARAMETER :: HNMIN=0.050D0
      DOUBLE PRECISION, PARAMETER :: RAD2DEG = 90.0D0/ACOS(0.0D0)
      DOUBLE PRECISION, PARAMETER :: DEG2RAD = ACOS(0.0D0)/90.0D0
!
!-----------------------------------------------------------------------
!


      IF (HOULE) THEN
        DO IPOIN=1,NPOIN
          IF(TW%R(IPOIN).GT.ZERO.AND.HN%R(IPOIN).GE.HNMIN) THEN
          ! Stokes drift addition
          ! In gaia_prepare_step for irregular waves they multiply by sqrt(2)
          ! so we do that to get again the rms
            URMS = UW%R(IPOIN)/SQRT(2.0D0)
            CALL WNSCOU(KAPPA,(1.0D0/TW%R(IPOIN)),HN%R(IPOIN))
  
            C = 2.*PI/(KAPPA*TW%R(IPOIN))
  
            URSELL = 0.375D0*HW%R(IPOIN)*KAPPA/
     &            (KAPPA*HN%R(IPOIN))**3.0D0
            BETA1 = P1 + (P2 - P1)/
     &            (1.0D0 + EXP((-P3-LOG(URSELL))/P4))
            PSI = -90.0D0 + 90.0D0*TANH(P5/URSELL**P6)
            SKEW = BETA1*COS(DEG2RAD*PSI)
            ASYM = BETA1*SIN(DEG2RAD*PSI)
            VV_W = (F_SK*SKEW - F_AS*ASYM)*URMS

            ! Assymetry/skewness effect --> nonlinearity, return flow
            USTOKES = GRAV*HW%R(IPOIN)**2.0D0
     &          /(16.0D0*MAX(HN%R(IPOIN),HNMIN)*
     &            MAX(C,SQRT(GRAV*HNMIN)))


           ! Surface roller contribution
            IF (SURFROL_GAIA) THEN
              VV_R = 2.0D0*SURF_ENG%R(IPOIN)/MAX(C,SQRT(GRAV*HNMIN))/
     &                MAX(HN%R(IPOIN),HNMIN)
            ELSE
              VV_R = 0.D0
            ENDIF

            UCONV%R(IPOIN) = UCONV%R(IPOIN) +
     &            COS(DEG2RAD*THETAW%R(IPOIN))*(VV_W-VV_R-USTOKES)
  
            VCONV%R(IPOIN) = VCONV%R(IPOIN) +
     &            SIN(DEG2RAD*THETAW%R(IPOIN))*(VV_W-VV_R-USTOKES)
          ELSE
            UCONV%R(IPOIN)=0.0D0
            VCONV%R(IPOIN)=0.0D0
          ENDIF
        ENDDO
      ENDIF
!======================================================================

!     SLOPE EFFECTS
!======================================================================


!
!     COMPUTES THE SLOPE  : D(ZF)/DX ET D(ZF)/DY (AT THE NODES)
!
      IF (SLOPEFF.GT.0) THEN

        DZFDX => T1
        DZFDY => T2

        CALL VECTOR(DZFDX, '=', 'GRADF          X',IELMT,1.D0,ZF,S,S,
     &            S,S,S,MESH,MSK,MASKEL)
        CALL VECTOR(DZFDY, '=', 'GRADF          Y',IELMT,1.D0,ZF,S,S,
     &            S,S,S,MESH,MSK,MASKEL)
!
        IF(NCSIZE.GT.1) THEN
          CALL PARCOM(DZFDX,2,MESH)
          CALL PARCOM(DZFDY,2,MESH)
        ENDIF
!
        CALL OS('X=XY    ',X=DZFDX,Y=UNSV2D)
        CALL OS('X=XY    ',X=DZFDY,Y=UNSV2D)

      ENDIF
!
!-----------------------------------------------------------------------

      IF (SLOPEFF.EQ.1) THEN
       !Add effect of slopes to flow field
       DO IPOIN=1,NPOIN
         UMAG = BETA*SQRT(UCONV%R(IPOIN)**2+VCONV%R(IPOIN)**2)
         UCONV%R(IPOIN) = UCONV%R(IPOIN) - UMAG*DZFDX%R(IPOIN)
         VCONV%R(IPOIN) = VCONV%R(IPOIN) - UMAG*DZFDY%R(IPOIN)
       ENDDO
      ELSEIF (SLOPEFF.EQ.2) THEN
         WRITE (LU,*) 'ERROR: SLOPE EFFECT=2 IS NOT IMPLEMENTED'
         CALL PLANTE(1)
      ENDIF


!======================================================================

!
      RETURN
      END