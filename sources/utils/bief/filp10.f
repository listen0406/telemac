!> @brief INITIALISES A FUNCTION TO A CONSTANT VALUE
!!        INSIDE OF A POLYGON.
!!
!! @param[in,out] F      THE FUNCTION
!! @param[in]     C      THE CONSTANT VALUE
!! @param[in]     XSOM   ABSCISSAE OF POINTS IN THE POLYGON
!! @param[in]     YSOM   ORDINATES OF POINTS IN THE POLYGON
!! @param[in]     NSOM   NUMBER OF VERTICES IN THE POLYGON
!! @param[in]     X      ABSCISSAE OF POINTS IN THE MESH
!! @param[in]     Y      ORDINATES OF POINTS IN THE MESH
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     IKLE   CONNECTIVITY TABLE
      SUBROUTINE FILP10
     &( F , C , XSOM , YSOM , NSOM , X , Y , NELEM , NELMAX , IKLE )
!
      USE BIEF, EX_FILP10 => FILP10
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NSOM,NELEM,NELMAX
      DOUBLE PRECISION, INTENT(INOUT) :: F(*)
      DOUBLE PRECISION, INTENT(IN)    :: X(*) , Y(*)
      DOUBLE PRECISION, INTENT(IN)    :: XSOM(NSOM) , YSOM(NSOM) , C
      INTEGER, INTENT(IN)             :: IKLE(NELMAX,3)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM , I1 , I2 , I3
!
!-----------------------------------------------------------------------
!
      DO IELEM = 1 , NELEM
!
        I1 = IKLE(IELEM,1)
        I2 = IKLE(IELEM,2)
        I3 = IKLE(IELEM,3)
        IF( INPOLY(X(I1),Y(I1),XSOM,YSOM,NSOM) .AND.
     &      INPOLY(X(I2),Y(I2),XSOM,YSOM,NSOM) .AND.
     &      INPOLY(X(I3),Y(I3),XSOM,YSOM,NSOM) ) F(IELEM) = C
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
