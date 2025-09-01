!> @brief ALLOCATES MEMORY FOR A BLOCK STRUCTURE.
!!
!! @param[in,out] BLO THE BLOCK TO BE ALLOCATED
!! @param[in]     NOM FORTRAN NAME OF THIS BLOCK
      SUBROUTINE ALLBLO
     &( BLO , NOM )
!
      USE BIEF, EX_ALLBLO => ALLBLO
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ)  , INTENT(INOUT) :: BLO
      CHARACTER(LEN=6), INTENT(IN)    :: NOM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,ERR
!
!-----------------------------------------------------------------------
!  COMMON PART FOR ALL OBJECTS
!-----------------------------------------------------------------------
!
!     KEY OF THE OBJECT
!
      BLO%KEY = 123456
!
!     TYPE OF THE OBJECT
!
      BLO%TYPE = 4
!
!     Defines how the object was created
!
      BLO%FATHER = 'XXXXXX'
!
!     NAME OF THE OBJECT
!
      BLO%NAME = NOM
!
!-----------------------------------------------------------------------
!  PART SPECIFIC TO BLOCKS
!-----------------------------------------------------------------------
!
!     NUMBER OF OBJECTS IN THE BLOCK
!
      BLO%N = 0
!
!     ALLOCATES THE POINTERS ARRAY ADR
!
      BLO%MAXBLOCK = 256
      ERR=0
      IF(.NOT.ASSOCIATED(BLO%ADR)) THEN
        ALLOCATE(BLO%ADR(BLO%MAXBLOCK),STAT=ERR)
        DO I=1,BLO%MAXBLOCK
          NULLIFY(BLO%ADR(I)%P)
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(ERR.NE.0) THEN
        WRITE(LU,20) NOM,ERR
20      FORMAT(1X,'ERROR DURING ALLOCATION OF BLOCK: ',A6,/,1X,
     &            'ERROR CODE: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
