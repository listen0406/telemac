!> @brief INITIALISES THE BOUNDARY CONDITIONS FOR THE DIFFUSION
!!        SOURCE TERM STEP OF THE SPALART MODEL.
!!
!! @param[in,out] LINUBOF
!! @param[in]     LIUBOF  TYPE OF BOUNDARY CONDITIONS ON U AT THE BOTTOM
!! @param[in,out] LINUBOL
!! @param[in]     LIUBOL  TYPE OF BOUNDARY CONDITIONS ON U ON THE LATERAL WALLS
!! @param[in,out] LINUBOS
!! @param[in]     NPTFR   NUMBER OF BOUNDARY POINTS IN 2D
!! @param[in]     NPLAN   NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     NPOIN2  NUMBER OF POINTS IN 2D
!! @param[in]     KENT    CONVENTION FOR LIQUID INPUT WITH PRESCRIBED VALUE
!! @param[in]     KSORT   CONVENTION FOR FREE OUTPUT
      SUBROUTINE SAPICL
     & (LINUBOF,LIUBOF,LINUBOL,LIUBOL,LINUBOS,
     &  NPTFR,NPLAN,NPOIN2,KENT,KSORT)
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC3D, ONLY : LIMNUF,LIMNUS
!
      USE BIEF
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NPTFR, NPLAN, NPOIN2
      INTEGER, INTENT(IN)    :: KENT, KSORT
      INTEGER, INTENT(IN)    :: LIUBOF(NPOIN2)
      INTEGER, INTENT(IN)    :: LIUBOL(NPTFR*NPLAN*2)
      INTEGER, INTENT(INOUT) :: LINUBOF(NPOIN2), LINUBOS(NPOIN2)
      INTEGER, INTENT(INOUT) :: LINUBOL(NPTFR*NPLAN*2)

!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IPTFR, IPOIN2,NPTFR3
!
!-----------------------------------------------------------SAPICL------------
!
!     LATERAL BOUNDARIES :
!
!-----------------------------------------------------------------------
!
      NPTFR3=NPLAN*NPTFR
!
      DO IPTFR=1,NPTFR3
        IF(LIUBOL(IPTFR).EQ.KENT) THEN
          LINUBOL(IPTFR) = KENT
        ELSE
          LINUBOL(IPTFR) = KSORT
        ENDIF
!       SAVING VALUES IN THE SECOND DIMENSION (SEE POINT_TELEMAC3D)
        LINUBOL(IPTFR+NPTFR3) = KSORT
      ENDDO
!
!-----------------------------------------------------------------------
!
!     BOTTOM
!
!-----------------------------------------------------------------------
!
      IF(LIMNUF.EQ.2) THEN
        DO IPOIN2 = 1,NPOIN2
          LINUBOF(IPOIN2) = KENT
        ENDDO
      ELSE
        DO IPOIN2 = 1,NPOIN2
          IF(LIUBOF(IPOIN2).EQ.KSORT) THEN
            LINUBOF(IPOIN2) = KSORT
          ELSE
            LINUBOF(IPOIN2) = KENT
          ENDIF
        ENDDO
      ENDIF

!
!-----------------------------------------------------------------------
!
!     FREE SURFACE
!
!-----------------------------------------------------------------------
!
      IF(LIMNUS.EQ.2) THEN
        DO IPOIN2 = 1,NPOIN2
          LINUBOS(IPOIN2) = KENT
        ENDDO
      ELSE
        DO IPOIN2 = 1,NPOIN2
          LINUBOS(IPOIN2) = KSORT
        ENDDO
      ENDIF

!
!-----------------------------------------------------------------------
!
      RETURN
      END
