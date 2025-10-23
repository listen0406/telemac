!> @brief FINDS THE CLOSEST GRID POINTS AMONGST THE PLANES
!!        OF THE 3D GRID.
!!
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D
!! @param[in]     NPLAN  NUMBER OF PLANES IN THE 3D MESH OF PRISMS
!! @param[in]     Z      Z COORDINATES
!! @param[in]     NSCE   NUMBER OF GIVEN POINTS FOR SOURCES
!! @param[in]     ISCE   NODE ADRESSES IN 2D MESH FOR SOURCES
!! @param[in]     ZSCE   COORDINATES OF GIVEN POINTS
!! @param[in,out] KSCE   NUMBER OF PLANE FOR SOURCES
!! @param[in]     INFO   IF YES, LISTING PRINTOUT
      SUBROUTINE FINDKSCE
     &(NPOIN2,NPLAN,Z,NSCE,ISCE,ZSCE,KSCE,INFO)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NPOIN2,NPLAN,NSCE
      INTEGER, INTENT(IN)    :: ISCE(NSCE)
      INTEGER, INTENT(INOUT) :: KSCE(NSCE)
!
      DOUBLE PRECISION, INTENT(IN) :: Z(NPOIN2,NPLAN)
      DOUBLE PRECISION, INTENT(IN) :: ZSCE(NSCE)
!
      LOGICAL, INTENT(IN) :: INFO
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER K,I
!
      DOUBLE PRECISION DISTANCE,TEMPO
!
      INTRINSIC ABS
!
!-----------------------------------------------------------------------
!
      DO I=1,NSCE
!
        DISTANCE=1.D10
        KSCE(I)=0
!
        IF(ISCE(I).GT.0) THEN
!
          DO K=1,NPLAN
            TEMPO=ABS(ZSCE(I)-Z(ISCE(I),K))
            IF(TEMPO.LT.DISTANCE) THEN
              DISTANCE=TEMPO
              KSCE(I)=K
            ENDIF
          ENDDO
!
!-----------------------------------------------------------------------
!
          IF(INFO) THEN
            WRITE(LU,*) 'SOURCE POINT ',I,' PUT ON PLANE ',KSCE(I)
            WRITE(LU,*) 'LOCATED AT ',DISTANCE,' METRES'
          ENDIF
!
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
