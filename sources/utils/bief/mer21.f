!> @brief PRODUCT X = U B (BEWARE: ELEMENT BY ELEMENT).
!!        HERE: Q1 ELEMENT OR ELEMENT WITH 4 POINTS.
!!
!! @note REVERSE OPERATION FROM THAT IN SUBROUTINE REMONT,
!!       HENCE THE NAME.
!!
!! @verbatim
!!        THE MATRIX U IS HERE THE RESULT OF A DECOMPOSITION
!!        DONE IN SUBROUTINE DECLDU.
!!        EACH ELEMENTARY MATRIX HAS BEEN FACTORISED IN THE FORM :
!!        LE X DE X UE
!!        LE : LOWER TRIANGULAR WITH 1S ON THE DIAGONAL
!!        DE : DIAGONAL
!!        UE : UPPER TRIANGULAR WITH 1S ON THE DIAGONAL
!!                                            T
!!        IF THE MATRIX IS SYMMETRICAL : LE =  UE
!! @endverbatim
!!
!! @param[in,out] X      RESULTING VECTOR
!! @param[in]     XA1    OFF-DIAGONAL TERM
!! @param[in]     XA2    OFF-DIAGONAL TERM
!! @param[in]     XA3    OFF-DIAGONAL TERM
!! @param[in]     XA4    OFF-DIAGONAL TERM
!! @param[in]     XA5    OFF-DIAGONAL TERM
!! @param[in]     XA6    OFF-DIAGONAL TERM
!! @param[in]     IKLE1  FIRST POINTS OF QUADRILATERALS
!! @param[in]     IKLE2  SECOND POINTS OF QUADRILATERALS
!! @param[in]     IKLE3  THIRD POINTS OF QUADRILATERALS
!! @param[in]     IKLE4  FOURTH POINTS OF QUADRILATERALS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     LV     VECTOR LENGTH OF THE MACHINE
      SUBROUTINE MER21
     &(X, XA1,XA2,XA3,XA4,XA5,XA6 , IKLE1,IKLE2,IKLE3,IKLE4,
     & NELEM,NELMAX,NPOIN,LV)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NELEM,NELMAX,LV
      INTEGER, INTENT(IN)             :: IKLE1(NELMAX),IKLE2(NELMAX)
      INTEGER, INTENT(IN)             :: IKLE3(NELMAX),IKLE4(NELMAX)
      DOUBLE PRECISION, INTENT(INOUT) :: X(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: XA1(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA2(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA3(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA4(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA5(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA6(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IB
!
      INTRINSIC MIN
!
!-----------------------------------------------------------------------
!
! RESUMES INVERSION OF THE LOWER TRIANGULAR MATRICES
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
          X(IKLE1(IELEM))=X(IKLE1(IELEM))+XA3(IELEM)*X(IKLE4(IELEM))
     &                                   +XA2(IELEM)*X(IKLE3(IELEM))
     &                                   +XA1(IELEM)*X(IKLE2(IELEM))
          X(IKLE2(IELEM))=X(IKLE2(IELEM))+XA5(IELEM)*X(IKLE4(IELEM))
     &                                   +XA4(IELEM)*X(IKLE3(IELEM))
          X(IKLE3(IELEM))=X(IKLE3(IELEM))+XA6(IELEM)*X(IKLE4(IELEM))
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
          X(IKLE1(IELEM))=X(IKLE1(IELEM))+XA3(IELEM)*X(IKLE4(IELEM))
     &                                   +XA2(IELEM)*X(IKLE3(IELEM))
     &                                   +XA1(IELEM)*X(IKLE2(IELEM))
          X(IKLE2(IELEM))=X(IKLE2(IELEM))+XA5(IELEM)*X(IKLE4(IELEM))
     &                                   +XA4(IELEM)*X(IKLE3(IELEM))
          X(IKLE3(IELEM))=X(IKLE3(IELEM))+XA6(IELEM)*X(IKLE4(IELEM))
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
