!> @brief Reading the geometry file created by ADCIRC
!!
!! @param[in,out] X    Abscissae of the mesh points
!! @param[in,out] Y    Ordinates of the mesh points
!! @param[in,out] ZF   Bottom values
!! @param[in,out] IKLE Connectivity
!! @param[in]     NGEO Index refering to the mesh generator file
      SUBROUTINE LECADC
     &( X , Y , ZF , IKLE , NGEO )
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_STBTEL, ONLY: NELEM,NPOIN,NELMAX
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NGEO
      INTEGER, INTENT(INOUT) :: IKLE(NELMAX,4)
      DOUBLE PRECISION, INTENT(INOUT) :: X(*) , Y(*),ZF(*)
!
      INTEGER I,J,IBID
!
!
!=======================================================================
!     INITIALISATION
!=======================================================================
!
!     REWIND NGEO
!
!
!=======================================================================
!    READING COORDINATES
!=======================================================================
!
      DO I=1,NPOIN
        READ(NGEO,*) J,X(I),Y(I),ZF(I)
        IF(I.NE.J) THEN
          WRITE(LU,*) 'ERROR IN THE LIST OF COORDINATES LINE ',I
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDDO
!
!=======================================================================
!     READING THE CONNECTIVITY ARRAY IKLE
!=======================================================================
!
      DO I=1,NELEM
        READ(NGEO,*) J,IBID,IKLE(I,1),IKLE(I,2),IKLE(I,3)
      ENDDO
!
!=======================================================================
!
      RETURN
      END
