!> @brief INITIALISES A FUNCTION TO A CONSTANT VALUE
!!        INSIDE OF A POLYGON.
!!
!! @param[in,out] F     THE FUNCTION
!! @param[in]     C     THE CONSTANT VALUE
!! @param[in]     XSOM  ABSCISSAE OF POINTS IN THE POLYGON
!! @param[in]     YSOM  ORDINATES OF POINTS IN THE POLYGON
!! @param[in]     NSOM  NUMBER OF VERTICES IN THE POLYGON
!! @param[in]     X     ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y     ORDINATES OF POINTS IN THE MESH
!! @param[in]     NPOIN NUMBER OF POINTS
      SUBROUTINE FILP11
     &( F , C , XSOM , YSOM , NSOM , X , Y , NPOIN )
!
      USE BIEF, EX_FILP11 => FILP11
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NSOM , NPOIN
      DOUBLE PRECISION, INTENT(INOUT) :: F(*)
      DOUBLE PRECISION, INTENT(IN) :: X(*) , Y(*)
      DOUBLE PRECISION, INTENT(IN) :: XSOM(NSOM) , YSOM(NSOM) , C
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I
!
!-----------------------------------------------------------------------
!
      DO I = 1 , NPOIN
!
        IF(INPOLY(X(I),Y(I),XSOM,YSOM,NSOM)) F(I) = C
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
