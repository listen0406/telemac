!> @brief Gives the starting element and the barycentric coordinates of
!!        the head of characteristics, here for tetrahedra.
!!
!! @param[in,out] SHP    BARYCENTRIC COORDINATES OF NODES IN THEIR
!!                       ASSOCIATED ELEMENT "ELT"
!! @param[in,out] ELT    ELEMENT CHOSEN FOR EVERY POINT
!! @param[in]     IKLE   CONNECTIVITY TABLE
!! @param[in]     ELTCAR STARTING ELEMENT FOR LINEAR AND QUADRATIC POINTS
!! @param[in,out] NPOIN  NUMBER OF POINTS
!! @param[in]     NELMAX MAXIMUM NUMBER OF ELEMENTS
      SUBROUTINE GTSH31
     &(SHP,ELT,IKLE,ELTCAR,NPOIN,NELMAX)
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NPOIN,NELMAX
      INTEGER, INTENT(IN)             :: IKLE(NELMAX,4),ELTCAR(NPOIN)
      INTEGER, INTENT(INOUT)          :: ELT(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SHP(4,NPOIN)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,IELEM,IPLAN
!
!-----------------------------------------------------------------------
!
      DO I=1,NPOIN
        IELEM=ELTCAR(I)
        ELT(I) = IELEM
        IF(IELEM.NE.0) THEN
          IF(IKLE(IELEM,1).EQ.I) THEN
            SHP(1,I)=1.D0
            SHP(2,I)=0.D0
            SHP(3,I)=0.D0
            SHP(4,I)=0.D0
          ELSEIF(IKLE(IELEM,2).EQ.I) THEN
            SHP(1,I)=0.D0
            SHP(2,I)=1.D0
            SHP(3,I)=0.D0
            SHP(4,I)=0.D0
          ELSEIF(IKLE(IELEM,3).EQ.I) THEN
            SHP(1,I)=0.D0
            SHP(2,I)=0.D0
            SHP(3,I)=1.D0
            SHP(4,I)=0.D0
          ELSEIF(IKLE(IELEM,4).EQ.I) THEN
            SHP(1,I)=0.D0
            SHP(2,I)=0.D0
            SHP(3,I)=0.D0
            SHP(4,I)=1.D0
          ELSE
            WRITE(LU,*) 'PROBLEM IN GTSH31'
            WRITE(LU,*) 'POINT ',I,' ELEMENT ',IELEM
            WRITE(LU,*) 'NPOIN=',NPOIN
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
