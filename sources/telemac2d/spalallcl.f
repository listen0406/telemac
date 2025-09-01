!> @brief BOUNDARY CONDITIONS FOR SPALART-ALLMARAS MODEL.
!!
!! @warning To be improved: here we consider no friction on the walls
!!          while the friction has non negligeable effects on the
!!          production and destruction terms
!!
!! @param[in,out] NUBOR  SPALART ALLAMRAS VISCOSITY ON BOUNDARIES
!! @param[in]     LIMSA  BOUNDARY CONDITIONS ON VISCSA
!! @param[in]     LIUBOR TYPE OF BOUNDARY CONDITIONS ON VELOCITY
!! @param[in]     NPTFR  NUMBER OF BOUNDARY POINTS
!! @param[in]     NUMIN
!! @param[in]     KDIR
!! @param[in]     KENT   CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VALUE
!! @param[in]     KENTU  CONVENTION FOR LIQUID INPUT WITH FREE OUTPUT
!! @param[in]     KADH   CONVENTION FOR NO SLIP BOUNDARY CONDITION
!! @param[in]     KLOG   CONVENTION FOR SOLID BOUNDARY
      SUBROUTINE SPALALLCL
     &(NUBOR, LIMSA, LIUBOR, NPTFR,NUMIN,
     &  KDIR, KENT, KENTU, KADH, KLOG)
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TELEMAC2D, EX_SPALALLCL => SPALALLCL
      USE DECLARATIONS_TELEMAC2D, ONLY : CF,UN,VN,HN,MESH
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)      :: NPTFR
      INTEGER, INTENT(IN)      :: KDIR,KENT,KADH, KLOG,KENTU
      INTEGER, INTENT(IN)      :: LIMSA(NPTFR), LIUBOR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: NUBOR(*)
      DOUBLE PRECISION, INTENT(IN) :: NUMIN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          :: K,N
      DOUBLE PRECISION :: USTAR,NUFOND,CNU
!
!-----------------------------------------------------------------------
!
!=======================================================================
!
!  LOOP ON THE BOUNDARY NODES
!
!  COMPUTES NUBOR
!
!=======================================================================

      CNU=1.D0/12.96D0
      DO K=1, NPTFR
        NUBOR(K)=NUMIN
        N=MESH%NBOR%I(K)
!
!  DIRICHLET ON VISCSA
!
        IF(LIMSA(K).EQ.KDIR) THEN
          IF(LIUBOR(K).EQ.KENT.OR.LIUBOR(K).EQ.KENTU) THEN
!
!           INPUT BOUNDARY: TURBULENCE DUE TO THE BOTTOM
!
            USTAR = SQRT(0.5D0*CF%R(N)*(UN%R(N)**2+VN%R(N)**2 ))
            NUFOND=USTAR*HN%R(N)*CNU
            NUBOR(K) = MAX(NUFOND,NUMIN)
          ELSEIF(LIUBOR(K).EQ.KLOG.OR.LIUBOR(K).EQ.KADH) THEN
!
!           WALL
!
            NUBOR(K)=NUMIN
          ELSE
            WRITE(LU, 501) K, LIUBOR(K)
501         FORMAT(1X,'SPALALLCL: BOUNDARY POINT ',1I6,
     &                'UNKNOWN CASE FOR NUBOR',1X,'LIUBOR=',1I6)
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF

      ENDDO

      RETURN
      END SUBROUTINE
