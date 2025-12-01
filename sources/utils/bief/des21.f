!> @brief SOLVES THE SYSTEM L X = B (ELEMENT: Q1 QUADRILATERAL).
!!
!! @verbatim
!!            B IS THE SAME AS X TO START WITH
!!            L IS THE LOWER PART OF THE MATRIX, BUILT IN
!!            SUBROUTINE DECLDU.
!!            EACH ELEMENTARY MATRIX IS DECOMPOSED IN THE FORM:
!!            LE X DE X UE
!!            LE : LOWER TRIANGULAR WITH 1S ON THE DIAGONAL
!!            DE : DIAGONAL
!!            UE : UPPER TRIANGULAR WITH 1S ON THE DIAGONAL
!!                                                T
!!            IF THE MATRIX IS SYMMETRICAL : LE =  UE
!! @endverbatim
!!
!! @param[in,out] X      AT THE BEGINNING : B
!!                       AT THE END       : THE RESULT
!! @param[in]     XA1    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA2    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA3    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA4    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA5    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA6    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     IKLE1  GLOBAL NUMBER OF THE FIRST POINT OF QUADRILATERALS
!! @param[in]     IKLE2  GLOBAL NUMBER OF THE SECOND POINT OF QUADRILATERALS
!! @param[in]     IKLE3  GLOBAL NUMBER OF THE THIRD POINT OF QUADRILATERALS
!! @param[in]     IKLE4  GLOBAL NUMBER OF THE FOURTH POINT OF QUADRILATERALS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     LV     VECTOR LENGTH OF THE MACHINE
      SUBROUTINE DES21
     &(X, XA1,XA2,XA3,XA4,XA5,XA6 , IKLE1,IKLE2,IKLE3,IKLE4,
     & NELEM,NELMAX,NPOIN,LV)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN)    :: NPOIN,NELEM,NELMAX,LV
      DOUBLE PRECISION , INTENT(INOUT) :: X(NPOIN)
      DOUBLE PRECISION , INTENT(IN)    :: XA1(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA2(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA3(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA4(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA5(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA6(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE1(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE2(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE3(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE4(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IB
!
      INTRINSIC MIN
!
!-----------------------------------------------------------------------
!
! RESUMES INVERSIONS OF THE LOWER TRIANGULAR MATRICES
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
        X(IKLE2(IELEM))=X(IKLE2(IELEM))-XA1(IELEM)*X(IKLE1(IELEM))
        X(IKLE3(IELEM))=X(IKLE3(IELEM))-XA2(IELEM)*X(IKLE1(IELEM))
     &                                 -XA4(IELEM)*X(IKLE2(IELEM))
        X(IKLE4(IELEM))=X(IKLE4(IELEM))-XA3(IELEM)*X(IKLE1(IELEM))
     &                                 -XA5(IELEM)*X(IKLE2(IELEM))
     &                                 -XA6(IELEM)*X(IKLE3(IELEM))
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
        X(IKLE2(IELEM))=X(IKLE2(IELEM))-XA1(IELEM)*X(IKLE1(IELEM))
        X(IKLE3(IELEM))=X(IKLE3(IELEM))-XA2(IELEM)*X(IKLE1(IELEM))
     &                                 -XA4(IELEM)*X(IKLE2(IELEM))
        X(IKLE4(IELEM))=X(IKLE4(IELEM))-XA3(IELEM)*X(IKLE1(IELEM))
     &                                 -XA5(IELEM)*X(IKLE2(IELEM))
     &                                 -XA6(IELEM)*X(IKLE3(IELEM))
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
