!> @brief COMPUTES THE WAVE NUMBER.
!!        SOLVES THE DISPERSION EQUATION WITHOUT CURRENT.
!!
!! @verbatim
!!     3 METHODS ARE USED DEPENDING ON THE VALUE OF K0*D
!!     (K0: WAVE NUMBER IN INFINITE DEPTH)
!!                      3.2                  5.6
!!      -----------------!--------------------!-----------------> K0*D
!!                       !                    !
!!   EXPLICIT METHODE    ! ITERATIVE METHODE  !     K=K0
!!   (HUNT 9TH ORDER)    !                    ! (INFINITE DEPTH)
!! @endverbatim
!!
!! @param[in,out] CK2   WAVE NUMBER
!! @param[in]     FREQ  DISCRETIZED FREQUENCY
!! @param[in]     DEPTH WATER DEPTH
      SUBROUTINE WNSCOU
     &( CK2   , FREQ  , DEPTH )
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,GRAVIT
!
      USE INTERFACE_TOMAWAC, EX_WNSCOU => WNSCOU
      IMPLICIT NONE
!
!.....VARIABLES IN ARGUMENT
!     """"""""""""""""""""
      DOUBLE PRECISION, INTENT(IN)    :: FREQ  , DEPTH
      DOUBLE PRECISION, INTENT(INOUT) :: CK2
!
!.....LOCAL VARIABLES
!     """""""""""""""""
      INTEGER  I
      DOUBLE PRECISION :: P(9)  , XK0   , XK0D
      DOUBLE PRECISION :: AUX   , A     , Y     , YI    , OM
!
      DOUBLE PRECISION, PARAMETER :: EPS = 0.0001D0
      PARAMETER ( P   = (/
     &       0.66667D0,0.35550D0,0.16084D0,0.06320D0,0.02174D0,
     &       0.00654D0,0.00171D0,0.00039D0,0.00011D0 /) )
!
!.....COMPUTES THE ANGULAR FREQUENCY (OM), K0 AND K0D
      OM=FREQ*DEUPI
      XK0=OM**2/GRAVIT
      XK0D=XK0*DEPTH
!
!.....DETERMINES THE METHOD OF RESOLUTION DEPENDING ON THE VALUE OF XK0D
!     ================================================================
!
      IF(XK0D.LE.3.2D0) THEN
!
!.......EXPLICIT METHOD (HUNT 9TH ORDER)
!
        Y=XK0*DEPTH
        AUX=1.D0
        YI=1.D0
        DO I=1,9
          YI=YI*Y
          AUX=AUX+P(I)*YI
        ENDDO ! I
        AUX=Y+1.D0/AUX
        CK2=OM/SQRT(GRAVIT*DEPTH/AUX)
!
      ELSEIF(XK0D.LE.5.6D0) THEN
!
!.......ITERATIVE METHOD (FROM HUNT 9TH ORDER)
!
        Y=XK0*DEPTH
        AUX=1.D0
        YI=1.D0
        DO I=1,9
          YI=YI*Y
          AUX=AUX+P(I)*YI
        ENDDO ! I
        AUX=Y+1.D0/AUX
        CK2=OM/SQRT(GRAVIT*DEPTH/AUX)
        DO
        A=CK2
        CK2=XK0/TANH(A*DEPTH)
        IF (ABS(CK2-A)/CK2.LT.EPS) EXIT
        ENDDO
!
      ELSE
!
!.......APPROXIMATION OF INFINITE DEPTH
!
        CK2=XK0
!
      ENDIF
!
      RETURN
      END
