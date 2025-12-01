!> @brief COMPUTES THE SUM ON THE VERTICAL OF A 3D VARIABLE
!!        DEFINED ON LATERAL BOUNDARIES.
!!        THE RESULT IS A 2D BOUNDARY VECTOR.
!!
!! @param[in,out] FINT  MEAN VARIABLE
!! @param[in]     F     VARIABLES TO AVERAGE
!! @param[in]     NPLAN NUMBER OF HORIZONTAL PLANES
!! @param[in]     NPTFR NUMBER OF BOUNDARY POINTS
      SUBROUTINE SUMVER
     &(FINT,F,NPLAN,NPTFR)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPLAN,NPTFR
      DOUBLE PRECISION, INTENT(INOUT) :: FINT(NPTFR)
      DOUBLE PRECISION, INTENT(IN)    :: F(NPTFR,NPLAN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IP,IPTFR
!
!-----------------------------------------------------------------------
!
      DO IPTFR=1,NPTFR
        FINT(IPTFR) = F(IPTFR,1)
      ENDDO
!
      DO IP = 2,NPLAN
        DO IPTFR=1,NPTFR
          FINT(IPTFR)=FINT(IPTFR)+F(IPTFR,IP)
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
