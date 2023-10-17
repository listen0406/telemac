!                   ****************************
                    SUBROUTINE CHECK_VAR_EXIST
!                   ****************************
!
     &(FFORMAT,FID,VAR_EXIST,VARNAME,IERR)
!
!***********************************************************************
! HERMES   V7P0                                               01/05/2014
!***********************************************************************
!
!brief    Checks whether a variable is present in a file
!
!history  WA Breugem (IMDC)
!+        06/10/2023
!+        V8P5
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FFORMAT        |-->| FORMAT OF THE FILE
!| FID            |-->| FILE DESCRIPTOR
!| VAR_EXIST      |<->| LIST OF VARIABLE NAME
!| VARNAME        |<->| NAME OF THE VARIABLE
!| IERR           |<--| 0 IF NO ERROR DURING THE EXECUTION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE UTILS_SERAFIN
      USE UTILS_MED
      USE UTILS_CGNS
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=8),  INTENT(IN)  :: FFORMAT
      INTEGER,           INTENT(IN)  :: FID
      CHARACTER(LEN=16), INTENT(IN)  :: VARNAME
      LOGICAL,           INTENT(OUT) :: VAR_EXIST
      INTEGER,           INTENT(OUT) :: IERR
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: NVAR, I
      CHARACTER(LEN=16), ALLOCATABLE :: VAR_LIST(:)
      CHARACTER(LEN=16), ALLOCATABLE :: UNIT_LIST(:)


!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CALL GET_DATA_NVAR(FFORMAT,FID,NVAR,IERR)
      CALL CHECK_CALL(IERR, 'FIND_VARIABLE:GET_DATA_NVAR')
      ALLOCATE(VAR_LIST(NVAR),STAT=IERR)
      ALLOCATE(UNIT_LIST(NVAR),STAT=IERR)
      CALL CHECK_ALLOCATE(IERR, 'VAR_LIST')
      CALL GET_DATA_VAR_LIST(FFORMAT,FID,NVAR,VAR_LIST,
     &                         UNIT_LIST,IERR)
      CALL CHECK_CALL(IERR, 'FIND_VARIABLE:GET_DATA_VAR_LIST')
      I=1
      DO WHILE(I.LE.NVAR)
        IF (VAR_LIST(I).EQ.VARNAME) THEN
          VAR_EXIST = .TRUE.
          EXIT
        ENDIF
      I = I +1
      ENDDO
      IF(I.EQ.NVAR+1) THEN
        VAR_EXIST = .FALSE.
      ENDIF
      DEALLOCATE(VAR_LIST)
      DEALLOCATE(UNIT_LIST)

!
!-----------------------------------------------------------------------
!
      RETURN
      END





