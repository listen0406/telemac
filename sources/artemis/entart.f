!> @brief WRITES HEADER LINES FOR VARIOUS AGITATION COMPUTATIONS
!!        IN THE LISTING FILE.
!!
!! @param[in]     ITITRE TYPE OF TITLE TO PRINT
!! @param[in]     X      REAL TO PRINT
!! @param[in]     NBR    NUMBER OF CURRENT PERIOD OR DIRECTION
!! @param[in,out] NBRTOT TOTAL NUMBER OF PERIOD OR DIRECTION
!! @param[in]     ALEMON TRUE IF MONODIRECTIONAL RANDOM WAVES
!! @param[in]     ALEMUL TRUE IF MULTIDIRECTIONAL RANDOM WAVES
!! @param[in]     BALAYE TRUE IF PERIOD SCANNING
      SUBROUTINE ENTART
     &(ITITRE,X,NBR,NBRTOT,ALEMON,ALEMUL,BALAYE)
!
      USE INTERFACE_ARTEMIS, EX_ENTART => ENTART
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: ITITRE,NBR
      INTEGER, INTENT(INOUT) :: NBRTOT
      DOUBLE PRECISION, INTENT(IN) :: X
      LOGICAL, INTENT(IN) :: ALEMON,ALEMUL,BALAYE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=32) :: TEXTGB(5)
!
!-----------------------------------------------------------------------
!
!     NO DATA STATEMENT FOR TYPES WITH ALLOCATABLE COMPONENTS
      PARAMETER ( TEXTGB = (/
     &    'PERIOD                          ' ,
     &    ' SECONDS                        ' ,
     &    'DIRECTION                       ' ,
     &    ' DEGREES                        ' ,
     &    '                                ' /) )
!
! REGULAR WAVES
!
      IF (.NOT.ALEMON .AND. .NOT.ALEMUL .AND. .NOT.BALAYE) THEN
        NBRTOT = 1
      ENDIF
!
!-----------------------------------------------------------------------
!
!   WRITES OUT THE COMPUTED WAVE PERIOD
!
!
      IF (ITITRE.EQ.1) THEN
        WRITE(LU,100) TEXTGB(1),NBR,NBRTOT,X,TEXTGB(2)
      ENDIF
!
100   FORMAT(/,80('='),/,7X,A8,I2,'/',I2,' : ',F12.4,A10,/)
!
!
!-----------------------------------------------------------------------
!
!   WRITES OUT THE COMPUTED WAVE DIRECTION
!
!
      IF (ITITRE.EQ.2) THEN
        WRITE(LU,110) TEXTGB(3),NBR,NBRTOT,X,TEXTGB(4)
      ENDIF
!
110   FORMAT(/,7X,A10,I2,'/',I2,' : ',F12.4,A10,/)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
