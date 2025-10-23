!> @brief SOLVES THE SYSTEM U X = B (ELEMENT P1 TRIANGLE)
!!        B BEING THE SAME AS X TO START WITH.
!!
!! @verbatim
!!            U IS HERE THE UPPER PART OF MATRIX A BUILT IN
!!            SUBROUTINE DECLDU.
!!            EACH ELEMENTARY MATRIX WAS FACTORISED IN THE FORM:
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
!! @param[in]     IKLE1  GLOBAL NUMBER OF THE FIRST POINT OF TRIANGLES
!! @param[in]     IKLE2  GLOBAL NUMBER OF THE SECOND POINT OF TRIANGLES
!! @param[in]     IKLE3  GLOBAL NUMBER OF THE THIRD POINT OF TRIANGLES
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     NPOIN  NUMBER OF POINTS
!! @param[in]     LV     VECTOR LENGTH OF THE MACHINE
      SUBROUTINE REM11
     &(X, XA1,XA2,XA3,IKLE1,IKLE2,IKLE3,NELEM,NELMAX,NPOIN,LV)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,NELEM,NELMAX,LV
      INTEGER, INTENT(IN) :: IKLE1(NELMAX),IKLE2(NELMAX),IKLE3(NELMAX)
!
      DOUBLE PRECISION, INTENT(INOUT) :: X(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: XA1(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA2(NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: XA3(NELMAX)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IB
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
      DO IELEM = NELEM , 1 , -1
        X(IKLE2(IELEM))=X(IKLE2(IELEM))-XA3(IELEM)*X(IKLE3(IELEM))
        X(IKLE1(IELEM))=X(IKLE1(IELEM))-XA1(IELEM)*X(IKLE2(IELEM))
     &                                 -XA2(IELEM)*X(IKLE3(IELEM))
      ENDDO ! IELEM
!
      ELSE
!
!  VECTOR MODE
!
      DO IB = (NELEM+LV-1)/LV , 1 , -1
!VOCL LOOP,NOVREC
!DIR$ IVDEP
      DO IELEM = MIN(NELEM,IB*LV) , 1+(IB-1)*LV , -1
        X(IKLE2(IELEM))=X(IKLE2(IELEM))-XA3(IELEM)*X(IKLE3(IELEM))
        X(IKLE1(IELEM))=X(IKLE1(IELEM))-XA1(IELEM)*X(IKLE2(IELEM))
     &                                 -XA2(IELEM)*X(IKLE3(IELEM))
      ENDDO ! IELEM
      ENDDO ! IB
!
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END
