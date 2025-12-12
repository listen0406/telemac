!> @brief Forcing of the littoral current along the boundary
!!        assuming : bottom friction = wave induced forcing
!!
!! @param[in]     H      Water depth
!! @param[in,out] UBOR   X-component of prescribed velocity
!! @param[in,out] VBOR   Y-component of prescribed velocity
!! @param[in]     U      X-velocity field
!! @param[in]     V      Y-velocity field
!! @param[in]     LIUBOR Type of boundary conditions on velocity
!! @param[in]     XNEBOR X-component of normal vector at boundary nodes
!! @param[in]     YNEBOR Y-component of normal vector at boundary nodes
!! @param[in]     NBOR   Global number of boundary points
!! @param[in]     NPTFR  Number of boundary points
!! @param[in]     NPTFR2 Number of boundary points (including double points)
!! @param[in]     KENT   Flag: imposed flow rate
!! @param[in]     KENTU  Flag: imposed velocity
      SUBROUTINE LITTORAL_CURRENT
     &(H,UBOR,VBOR,U,V,LIUBOR,XNEBOR,YNEBOR,NBOR,NPTFR,NPTFR2,
     &KENT,KENTU)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY: FXWAVE, FYWAVE,CF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+

      INTEGER, INTENT(IN) :: NPTFR,NPTFR2
      INTEGER, INTENT(IN) :: KENT,KENTU
      INTEGER, INTENT(IN) :: LIUBOR(NPTFR)
      INTEGER, INTENT(IN) :: NBOR(NPTFR2)
      DOUBLE PRECISION, INTENT(IN) :: XNEBOR(NPTFR),YNEBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: UBOR(NPTFR2,2),VBOR(NPTFR,2)
      TYPE(BIEF_OBJ), INTENT(INOUT)   :: H,U,V
!
      INTEGER K
      DOUBLE PRECISION FORCE, UMAG,FX,FY,EPS,CCF,HH,HBREAK
!
      EPS= 1.D-04
!
! BREAKING DEPTH : OUTSIDE THE BREAK ZONE ,FORCING IS SET TO ZERO
!
      HBREAK=2.5D0
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
      DO K=1,NPTFR
        IF(LIUBOR(K).EQ.KENTU.OR.LIUBOR(K).EQ.KENT) THEN
          FX=FXWAVE%R(NBOR(K))
          FY=FYWAVE%R(NBOR(K))
          FORCE = -(FX*XNEBOR(K)+FY*YNEBOR(K))
          CCF= MAX(CF%R(NBOR(K)),EPS)
          HH=MAX(H%R(NBOR(K)),0.D0)
          IF(HH.GE.HBREAK) FORCE=0.D0
          UMAG= SQRT(2*ABS(FORCE)*HH/CCF)
          IF (FORCE.GE.EPS) THEN
!           UBOR(K,1) = UBOR(K,1)- XNEBOR(K) * UMAG
!           VBOR(K,1) = VBOR(K,1)- YNEBOR(K) * UMAG
            UBOR(K,1) = - XNEBOR(K) * UMAG
            VBOR(K,1) = - YNEBOR(K) * UMAG

          ELSEIF (FORCE.LE.-EPS) THEN
!           UBOR(K,1) = UBOR(K,1)+XNEBOR(K) * UMAG
!           VBOR(K,1) = VBOR(K,1)+YNEBOR(K) * UMAG
            UBOR(K,1) = +XNEBOR(K) * UMAG
            VBOR(K,1) = +YNEBOR(K) * UMAG
          ELSE
!           UBOR(K,1)= UBOR(K,1)
!           VBOR(K,1)= UBOR(K,1)
            UBOR(K,1)= 0.D0
            VBOR(K,1)= 0.D0

          ENDIF
          U%R(NBOR(K)) =  UBOR(K,1)
          V%R(NBOR(K)) = VBOR(K,1)
        ENDIF
      ENDDO
!-----------------------------------------------------------------------
      RETURN
      END

