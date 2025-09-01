!> @brief DETERMINES THE LENGTH OF A VECTOR WITHOUT BACK
!!        DEPENDENCIES FOR LOOPS ON THE ELEMENTS.
!!
!! @note ONLY LOOKS FOR VALUES:
!!       1, 64, 128, 256, 512, OR 1024.
!!       THE PRINCIPLE IS TO PERFORM, IN SCALAR AND VECTOR
!!       MODE, AN ALGORITHM WHICH COMPUTES THE NUMBER OF
!!       ADJACENT ELEMENTS AT EACH POINT.
!!
!! @warning IN VECTOR MODE WITH DEPENDENCIES, THE RESULT IS WRONG
!!
!! @param[in,out] LV     VECTOR LENGTH OF THE MACHINE
!! @param[in]     NDP    NUMBER OF POINTS PER ELEMENT
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in,out] V      ARRAY OF SIZE NPOIN
      SUBROUTINE VECLEN
     & (LV,NDP,IKLE,NELEM,NELMAX,NPOIN,V)
!
      USE BIEF, EX_VECLEN => VECLEN
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: LV
      INTEGER, INTENT(IN)    :: NELEM,NELMAX,NDP,NPOIN
      INTEGER, INTENT(IN)    :: IKLE(NELMAX,NDP)
!
      DOUBLE PRECISION, INTENT(INOUT) :: V(NPOIN)
!
!-----------------------------------------------------------------------
!
      IF(NDP.EQ.3) THEN
        CALL VECLE3(LV,IKLE,NELEM,NELMAX,NPOIN,V)
      ELSEIF(NDP.EQ.4) THEN
        CALL VECLE4(LV,IKLE,NELEM,NELMAX,NPOIN,V)
      ELSEIF(NDP.EQ.6) THEN
        CALL VECLE6(LV,IKLE,NELEM,NELMAX,NPOIN,V)
      ELSE
        WRITE(LU,60) NDP
60      FORMAT(1X,'VECLEN : UNEXPECTED VALUE OF NDP: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
