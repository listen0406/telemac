!> @brief GIVES THE FIRST DIMENSION OF A MATRICE'S EXTRA-DIAGONAL
!!        TERMS.
!!
!! @param[in]     IELM1  TYPE OF LINE ELEMENT
!! @param[in]     IELM2  TYPE OF COLUMN ELEMENT
!! @param[in]     MESH   MESH STRUCTURE
!! @param[in]     STO    TYPE OF STORAGE
!! @param[in]     TYPEXT TYPE OF OFF-DIAGONAL TERMS
      INTEGER FUNCTION BIEF_DIM1_EXT
     &(IELM1,IELM2,STO,TYPEXT,MESH)
!
      USE BIEF, EX_BIEF_DIM1_EXT => BIEF_DIM1_EXT
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN) :: IELM1,IELM2,STO
      CHARACTER(LEN=1), INTENT(IN) :: TYPEXT
      TYPE(BIEF_MESH) , INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELMX,N
!
!-----------------------------------------------------------------------
!
      IELMX = 10*(IELM1/10)
!
      IF(TYPEXT.EQ.'0') THEN
!
!       NOT 0 TO ENABLE BOUND CHECKING
        BIEF_DIM1_EXT = 1
!
      ELSEIF(STO.EQ.1) THEN
!
!       CLASSICAL EBE STORAGE
!
        BIEF_DIM1_EXT =BIEF_NBMPTS(IELMX,MESH)
!
      ELSEIF(STO.EQ.3) THEN
!
!       EDGE-BASED STORAGE
!
        IF(TYPEXT.EQ.'S') THEN
          BIEF_DIM1_EXT=BIEF_NBSEG(IELM1,MESH)
        ELSE
          BIEF_DIM1_EXT=BIEF_NBSEG(IELM1,MESH)+BIEF_NBSEG(IELM2,MESH)
          N=MAX(BIEF_NBPEL(IELM1,MESH),BIEF_NBPEL(IELM2,MESH))
     &     -MIN(BIEF_NBPEL(IELM1,MESH),BIEF_NBPEL(IELM2,MESH))
          IF(N.GE.2) THEN
!           SOME SEGMENTS LINK ONLY E.G. QUADRATIC POINTS AND
!           WILL NOT BE CONSIDERED IN A RECTANGULAR MATRIX
!           THIS IS THE CASE WITH 3 SEGMENTS IN QUADRATIC TRIANGLE
            BIEF_DIM1_EXT=BIEF_DIM1_EXT
     &                   -N*(N-1)*BIEF_NBMPTS(IELMX,MESH)/2
          ENDIF
        ENDIF
!
      ELSE
!
        WRITE(LU,101) STO
101     FORMAT(1X,'BIEF_DIM1_EXT : UNKNOWN TYPE OF STORAGE: ',1I6)
        CALL PLANTE(1)
        STOP
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
