!> @brief MULTIPLICATIVE ASSEMBLY FOR A VECTOR.
!!
!! @warning THIS VECTOR IS INITIALISED TO 1 IF INIT = .TRUE.
!!
!! @param[in,out] X      ASSEMBLED VECTOR
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NPOIN  NUMBER OF POINTS IN X
!! @param[in]     NELEM  NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     NELMAX FIRST DIMENSION OF IKLE AND W
!! @param[in]     NDP    SECOND DIMENSION OF IKLE
!! @param[in]     W      WORK ARRAY WITH A NON ASSEMBLED FORM OF THE
!!                       RESULT
!!                       W HAS DIMENSION NELMAX * NDP(IELM)
!!                       NDP IS THE NUMBER OF POINTS IN THE ELEMENT
!! @param[in]     INIT   LOGICAL : IF TRUE X IS INITIALISED TO 0
!! @param[in]     LV     VECTOR LENGTH OF THE COMPUTER
      SUBROUTINE ASMVEC
     &(X, IKLE,NPOIN,NELEM,NELMAX,NDP,W,INIT,LV)
!
      USE BIEF, EX_ASMVEC => ASMVEC
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NELMAX,NPOIN,NELEM,NDP,LV
      DOUBLE PRECISION, INTENT(INOUT) :: X(NPOIN)
      INTEGER         , INTENT(IN)    :: IKLE(NELMAX,NDP)
      DOUBLE PRECISION, INTENT(IN)    :: W(NELMAX,NDP)
      LOGICAL         , INTENT(IN)    :: INIT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IDP
!
!-----------------------------------------------------------------------
!   INITIALISES VECTOR X TO 1 IF(INIT)
!-----------------------------------------------------------------------
!
      IF(INIT) CALL OV('X=C     ', X=X, C=1.D0, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!   ASSEMBLES, CONTRIBUTION OF LOCAL POINTS 1,... TO NDP
!-----------------------------------------------------------------------
!
      DO IDP = 1 , NDP
!
        CALL ASMVE1(X, IKLE(1,IDP),W(1,IDP),NPOIN,NELEM,NELMAX,LV)
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
