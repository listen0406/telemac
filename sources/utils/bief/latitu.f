!> @brief COMPUTES THE ARRAYS THAT DEPEND ON THE LATITUDE
!!        OF THE GIVEN POINT.
!!
!! @param[in,out] YDIST
!! @param[in,out] COSLAT COSINUS OF LAMBDA0
!! @param[in,out] SINLAT SINUS OF LAMBDA0
!! @param[in]     LAMBD0 LATITUDE OF ORIGIN POINT
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
!! @param[in]     NPOIN  NUMBER OF POINTS
      SUBROUTINE LATITU
     &(YDIST,COSLAT,SINLAT,LAMBD0,Y,NPOIN)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NPOIN
      DOUBLE PRECISION, INTENT(IN)    :: Y(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: YDIST(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: COSLAT(NPOIN),SINLAT(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: LAMBD0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
      DOUBLE PRECISION LB2RAD,R,SURR,PISUR4,PISUR2,XLAMB
!
      INTRINSIC TAN,ATAN,SIN,COS,EXP
!
!-----------------------------------------------------------------------
!
! EARTH RADIUS
!
      R = 6370000.D0
      SURR = 1.D0 / R
!
!-----------------------------------------------------------------------
!
      PISUR4 = ATAN(1.D0)
      PISUR2 = PISUR4 + PISUR4
!
!     LAMBD0/2 IN RADIANS
!
      LB2RAD = LAMBD0 * PISUR4 / 90.D0
!
!     1/COS(LAMBDA),COS(LAMBDA),SIN(LAMBDA)
!
      DO I = 1 , NPOIN
!
        XLAMB = 2.D0* ATAN(EXP(Y(I)*SURR)*TAN(LB2RAD+PISUR4))-PISUR2
        YDIST(I) = XLAMB * R
        COSLAT(I) = COS(XLAMB)
        SINLAT(I) = SIN(XLAMB)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
