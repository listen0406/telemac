!> @brief SOLVES THE SYSTEM L X = B (ELEMENT: P1 PRISM).
!!
!! @verbatim
!!            B IS THE SAME AS X TO START WITH
!!            L IS THE LOWER PART OF THE MATRIX, BUILT IN
!!            SUBROUTINE DECLDU.
!!            EACH ELEMENTARY MATRIX IS DECOMPOSED IN THE FORM:
!!            LE * DE * UE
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
!! @param[in]     XA7    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA8    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA9    OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA10   OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA11   OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA12   OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA13   OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA14   OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     XA15   OFF-DIAGONAL TERMS OF THE LOWER PART OF MATRIX
!! @param[in]     IKLE1  GLOBAL NUMBER OF THE FIRST POINT OF PRISMS
!! @param[in]     IKLE2  GLOBAL NUMBER OF THE SECOND POINT OF PRISMS
!! @param[in]     IKLE3  GLOBAL NUMBER OF THE THIRD POINT OF PRISMS
!! @param[in]     IKLE4  GLOBAL NUMBER OF THE FOURTH POINT OF PRISMS
!! @param[in]     IKLE5  GLOBAL NUMBER OF THE FIFTH POINT OF PRISMS
!! @param[in]     IKLE6  GLOBAL NUMBER OF THE SIXTH POINT OF PRISMS
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     LV     VECTOR LENGTH OF THE MACHINE
      SUBROUTINE DES41
     &(X, XA1 ,XA2 ,XA3 ,XA4 ,XA5 ,
     &    XA6 ,XA7 ,XA8 ,XA9 ,XA10,
     &    XA11,XA12,XA13,XA14,XA15,
     &    IKLE1,IKLE2,IKLE3,IKLE4,IKLE5,IKLE6,
     &    NELEM,NELMAX,NPOIN,LV)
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
      DOUBLE PRECISION , INTENT(IN)    :: XA7(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA8(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA9(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA10(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA11(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA12(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA13(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA14(NELMAX)
      DOUBLE PRECISION , INTENT(IN)    :: XA15(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE1(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE2(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE3(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE4(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE5(NELMAX)
      INTEGER          , INTENT(IN)    :: IKLE6(NELMAX)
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
     &                                 -XA6(IELEM)*X(IKLE2(IELEM))
        X(IKLE4(IELEM))=X(IKLE4(IELEM))-XA3(IELEM)*X(IKLE1(IELEM))
     &                                 -XA7(IELEM)*X(IKLE2(IELEM))
     &                                -XA10(IELEM)*X(IKLE3(IELEM))
        X(IKLE5(IELEM))=X(IKLE5(IELEM))-XA4(IELEM)*X(IKLE1(IELEM))
     &                                 -XA8(IELEM)*X(IKLE2(IELEM))
     &                                -XA11(IELEM)*X(IKLE3(IELEM))
     &                                -XA13(IELEM)*X(IKLE4(IELEM))
        X(IKLE6(IELEM))=X(IKLE6(IELEM))-XA5(IELEM)*X(IKLE1(IELEM))
     &                                 -XA9(IELEM)*X(IKLE2(IELEM))
     &                                -XA12(IELEM)*X(IKLE3(IELEM))
     &                                -XA14(IELEM)*X(IKLE4(IELEM))
     &                                -XA15(IELEM)*X(IKLE5(IELEM))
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
     &                                 -XA6(IELEM)*X(IKLE2(IELEM))
        X(IKLE4(IELEM))=X(IKLE4(IELEM))-XA3(IELEM)*X(IKLE1(IELEM))
     &                                 -XA7(IELEM)*X(IKLE2(IELEM))
     &                                -XA10(IELEM)*X(IKLE3(IELEM))
        X(IKLE5(IELEM))=X(IKLE5(IELEM))-XA4(IELEM)*X(IKLE1(IELEM))
     &                                 -XA8(IELEM)*X(IKLE2(IELEM))
     &                                -XA11(IELEM)*X(IKLE3(IELEM))
     &                                -XA13(IELEM)*X(IKLE4(IELEM))
        X(IKLE6(IELEM))=X(IKLE6(IELEM))-XA5(IELEM)*X(IKLE1(IELEM))
     &                                 -XA9(IELEM)*X(IKLE2(IELEM))
     &                                -XA12(IELEM)*X(IKLE3(IELEM))
     &                                -XA14(IELEM)*X(IKLE4(IELEM))
     &                                -XA15(IELEM)*X(IKLE5(IELEM))
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
