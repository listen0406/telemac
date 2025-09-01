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
!! @param[in]     NPOIN  NUMBER OF POINTS IN THE MESH
!! @param[in]     NELEM  NUMBER OF ELEMENTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
!! @param[in]     IKLE   CONNECTIVITY TABLE
      SUBROUTINE FILP12
     &(F,C,XSOM,YSOM,NSOM,X,Y,NPOIN,NELEM,NELMAX,IKLE)
!
      USE BIEF, EX_FILP12 => FILP12
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NSOM , NELEM , NELMAX , NPOIN
      DOUBLE PRECISION, INTENT(INOUT) :: F(*)
      DOUBLE PRECISION, INTENT(IN) :: X(*) , Y(*)
      DOUBLE PRECISION, INTENT(IN) :: XSOM(NSOM) , YSOM(NSOM) , C
      INTEGER, INTENT(IN) :: IKLE(NELMAX,4)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I , I1 , I2 , I3 , IELEM
!
      DOUBLE PRECISION XX , YY
!
!-----------------------------------------------------------------------
!
      DO I = 1 , NPOIN
!
        IF(INPOLY(X(I),Y(I),XSOM,YSOM,NSOM)) F(I) = C
!
      ENDDO ! I
!
      DO IELEM = 1 , NELEM
!
        I1 = IKLE(IELEM,1)
        I2 = IKLE(IELEM,2)
        I3 = IKLE(IELEM,3)
        XX = 0.3333333333D0 * ( X(I1)+X(I2)+X(I3) )
        YY = 0.3333333333D0 * ( Y(I1)+Y(I2)+Y(I3) )
        IF(INPOLY(XX,YY,XSOM,YSOM,NSOM)) F(IELEM+NPOIN) = C
!
      ENDDO ! IELEM
!
!-----------------------------------------------------------------------
!
      RETURN
      END
