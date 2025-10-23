!> @brief CALLS FUNCTION MPI_TYPE_STRUCT.
!!
!! @param[in]     NBLOCK       NUMBER OF BLOCKS
!! @param[in]     NELEM        NUMBER OF ELEMENTS IN EACH BLOCK
!! @param[in,out] DISPL        BYTE DISLACEMENT   IN EACH BLOCK
!! @param[in]     ELEM_TYPE    TYPE OF ELEMENTS   IN EACH BLOCK
!! @param[out]    NEW_DATATYPE NEW DATATYPE
!! @param[out]    IERR         ERROR VALUE
      SUBROUTINE P_MPI_TYPE_CREATE_STRUCT
     &(NBLOCK,NELEM,DISPL,ELEM_TYPE,NEW_DATATYPE,IERR)
!
      USE DECLARATIONS_PARALLEL
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)                           :: NBLOCK
      INTEGER, INTENT(OUT)                          :: IERR
      INTEGER, INTENT(OUT)                          :: NEW_DATATYPE
      INTEGER, INTENT(IN)                           :: NELEM(NBLOCK)
      INTEGER, INTENT(IN)                           :: ELEM_TYPE(NBLOCK)
      INTEGER(KIND=MY_ADDRESS_KIND), INTENT(INOUT) :: DISPL(NBLOCK)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I

      IERR = 0
      NEW_DATATYPE = 0
#if defined HAVE_MPI
      CALL MPI_TYPE_CREATE_STRUCT(NBLOCK,NELEM,DISPL,ELEM_TYPE,
     &                            NEW_DATATYPE,IERR)
!
      IF(IERR.NE.0) THEN
        CALL MPI_ERROR_STRING(IERR, MPI_ERROR_MSG, MPI_ERROR_LEN, I)
        WRITE(LU,*) 'P_MPI_TYPE_STRUCT:'
        WRITE(LU,*) 'MPI_MSG: ', TRIM(MPI_ERROR_MSG)
        WRITE(LU,*) 'MPI ERROR ',IERR
        CALL PLANTE(1)
        STOP
      ENDIF
      RETURN
#else
      WRITE(LU,*) 'CALL OF P_MPI_TYPE_CREATE_STRUCT IN '//
     &                         'ITS VOID VERSION'
#endif
!
!-----------------------------------------------------------------------
!
      END
