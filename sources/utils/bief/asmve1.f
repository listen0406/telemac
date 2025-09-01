!> @brief MULTIPLICATIVE ASSEMBLY LOOP FOR A VECTOR.
!!        THIS FORM OF ASSEMBLY IS USED WITH PRECONDITIONINGS
!!        OF THE TYPE ELEMENTARY 'CROUT'.
!!
!! @param[in,out] X      ASSEMBLED VECTOR
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     W      WORK ARRAY WITH A NON ASSEMBLED FORM OF THE
!!                       RESULT
!! @param[in]     NPOIN  NUMBER OF POINTS IN X
!! @param[in]     NELEM  NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     NELMAX FIRST DIMENSION OF IKLE AND W
!! @param[in]     LV     VECTOR LENGTH OF THE COMPUTER
      SUBROUTINE ASMVE1
     &(X, IKLE,W, NPOIN,NELEM,NELMAX,LV)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NELEM,NELMAX,NPOIN,LV
      DOUBLE PRECISION, INTENT(INOUT) :: X(NPOIN)
      INTEGER         , INTENT(IN)    :: IKLE(NELMAX)
      DOUBLE PRECISION, INTENT(IN)    :: W(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IB
!
      INTRINSIC MIN
!
!-----------------------------------------------------------------------
! LOOP IN SCALAR MODE (LV=1) OR WITH FORCED VECTORISATION
!-----------------------------------------------------------------------
!
      IF(LV.EQ.1) THEN
!
!  SCALAR MODE
!
      DO IELEM = 1 , NELEM
        X(IKLE(IELEM)) = X(IKLE(IELEM)) * W(IELEM)
      ENDDO ! IELEM
!
      ELSE
!
!  VECTOR MODE
!
      DO IB = 1,(NELEM+LV-1)/LV
!VOCL LOOP,NOVREC
!DIR$ IVDEP
      DO IELEM = 1+(IB-1)*LV , MIN(NELEM,IB*LV)
        X(IKLE(IELEM)) = X(IKLE(IELEM)) * W(IELEM)
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
