!> @brief COMPUTES THE AREA (VOLUME) OF THE ELEMENTS OF A MESH.
!!
!! @verbatim
!!  MEANING OF IELM:
!!  TYPE OF ELEMENT      NUMBER OF POINTS      CODED IN THIS SUBROUTINE
!!  11 : TRIANGLE P1            3                       YES
!!  21 : QUADRILATERAL Q1       4                       YES
!!  41 : TELEMAC-3D PRISMS      6                       NO
!! @endverbatim
!!
!! @param[in,out] SURFAC AREA OR VOLUME OF ELEMENTS
!! @param[in]     XEL    ABSCISSAE OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     YEL    ORDINATES OF POINTS IN THE MESH, PER ELEMENT
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     IELM   TYPE OF ELEMENT
      SUBROUTINE SURVOL
     &(SURFAC, XEL,YEL,NELEM,NELMAX,IELM)
!
      USE BIEF, EX_SURVOL => SURVOL
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IELM,NELEM,NELMAX
!
      DOUBLE PRECISION, INTENT(INOUT) :: SURFAC(*)
      DOUBLE PRECISION, INTENT(IN) :: XEL(NELMAX,*)
      DOUBLE PRECISION, INTENT(IN) :: YEL(NELMAX,*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF(IELM.EQ.11) THEN
!
        CALL SURV11(SURFAC, XEL,YEL,NELEM,NELMAX)
!
!     ELSEIF(IELM.EQ.21) THEN
!
!       CALL SURV21(SURFAC, XEL,YEL,NELEM,NELMAX)
!
!     ELSEIF(IELM.EQ.41) THEN
!
!       CALL SURV41(SURFAC, XEL,YEL,ZEL,NELEM,NELMAX)
!
!  VALUE FOR IELM NOT PERMITTED : ERROR
!
      ELSE
        WRITE(LU,101) IELM
101     FORMAT(1X,
     &  'SURVOL (BIEF) : IELM = ',1I6,' ELEMENT NOT AVAILABLE')
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
