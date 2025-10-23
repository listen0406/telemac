!> @brief CHANGES THE DISCRETISATION OF A VECTOR
!!        FROM 11 TO 13 HERE (LINEAR TO QUADRATIC).
!!
!! @param[in,out] X      VECTOR TO BE MODIFIED
!! @param[in]     DIM1   FIRST DIMENSION OF X
!! @param[in,out] DIM2   SECOND DIMENSION OF X
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     NELEM  NUMBER OF ELEMENTS IN THE MESH
!! @param[in]     NELMAX FIRST DIMENSION OF IKLE AND W
      SUBROUTINE CG1113
     &(X,DIM1,DIM2,IKLE,NELEM,NELMAX)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NELEM,NELMAX,DIM1,DIM2
      DOUBLE PRECISION, INTENT(INOUT) :: X(DIM1,DIM2)
      INTEGER         , INTENT(IN)    :: IKLE(NELMAX,6)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,IDIM
!
!-----------------------------------------------------------------------
!
!VOCL LOOP,NOVREC
!DIR$ IVDEP
      DO IDIM  = 1 , DIM2
      DO IELEM = 1 , NELEM
!
        X(IKLE(IELEM,4),IDIM) = 0.5D0 * ( X(IKLE(IELEM,1),IDIM)
     &                                  + X(IKLE(IELEM,2),IDIM) )
        X(IKLE(IELEM,5),IDIM) = 0.5D0 * ( X(IKLE(IELEM,2),IDIM)
     &                                  + X(IKLE(IELEM,3),IDIM) )
        X(IKLE(IELEM,6),IDIM) = 0.5D0 * ( X(IKLE(IELEM,3),IDIM)
     &                                  + X(IKLE(IELEM,1),IDIM) )
!
      ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
