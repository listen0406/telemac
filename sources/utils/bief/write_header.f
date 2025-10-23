!> @brief Write the header of the result file
!!
!! @param[in]     FFORMAT FILE FORMAT
!! @param[in]     NRES    LOGICAL UNIT OF FILE
!! @param[in]     TITLE   TITLE OF FILE
!! @param[in]     NVAR    TOTAL NUMBER OF VARIABLES
!! @param[in]     NOMVAR  NAME OF VARIABLES
!! @param[in]     OUTVAR  VARIABLES TO BE PUT IN THE FILE
      SUBROUTINE WRITE_HEADER
     &(FFORMAT,NRES,TITLE,NVAR,NOMVAR,OUTVAR)
!
      USE INTERFACE_HERMES
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8)                 , INTENT(IN) :: FFORMAT
      INTEGER                          , INTENT(IN) :: NRES
      CHARACTER(LEN=72)                , INTENT(IN) :: TITLE
      INTEGER                          , INTENT(IN) :: NVAR
      CHARACTER(LEN=32),DIMENSION(NVAR), INTENT(IN) :: NOMVAR
      LOGICAL          ,DIMENSION(NVAR), INTENT(IN) :: OUTVAR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=80) :: F_TITLE
      CHARACTER(LEN=32), ALLOCATABLE :: VAR_NAME(:)
      INTEGER F_NVAR, IERR, I
!
      ! COUTING THE REAL NUMBER OF VARIABLE
      F_NVAR = 0
      DO I=1,NVAR
        IF(OUTVAR(I)) F_NVAR = F_NVAR + 1
      ENDDO
      ! BUILD THE ARRAY CONTAING ONLY THE OUTPUT VARIABLE
      ALLOCATE(VAR_NAME(F_NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR,'VAR_NAME')
      F_NVAR = 0
      DO I=1,NVAR
        IF(OUTVAR(I)) THEN
          F_NVAR = F_NVAR + 1
          VAR_NAME(F_NVAR)(1:32) = NOMVAR(I)(1:32)
        ENDIF
      ENDDO
!
      ! ADD THE FORMAT TO THE TITLE
      F_TITLE = TITLE(1:72)//FFORMAT
      CALL SET_HEADER(FFORMAT,NRES,F_TITLE,F_NVAR,VAR_NAME,IERR)
      CALL CHECK_CALL(IERR,'WRITE_HEADER:SET_HEADER')
!
      DEALLOCATE(VAR_NAME)
!
      RETURN
      END
