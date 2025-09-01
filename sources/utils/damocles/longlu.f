!> @brief RETURNS THE POSITION OF THE LAST NON-WHITE AND NON-
!!        TABULATION CHARACTER OF THE LINE IN ARGUMENT.
!!
!! @note PORTABILITY : IBM,CRAY,HP,SUN
!!
!! @param[in]     LIGNE ARGUMENT A ANALYSER
      INTEGER FUNCTION LONGLU
     &( LIGNE )
!
      IMPLICIT NONE
!
      CHARACTER(LEN=*) LIGNE
!
!-----------------------------------------------------------------------
!
      INTEGER       I,LONG
      CHARACTER(LEN=1)   TABUL
      INTRINSIC CHAR
!
!***********************************************************************
!                                    RCS AND SCCS MARKING
!
!***********************************************************************
!
      TABUL = CHAR(9)
      LONG = LEN(LIGNE)
      IF (LONG .EQ. 0) THEN
        I = 0
        GO TO 110
      ENDIF
      DO I = LONG , 1 , -1
        IF (LIGNE(I:I).NE.' '.AND.LIGNE(I:I).NE.TABUL) EXIT
      ENDDO ! I
110   CONTINUE
      LONGLU = I
!
!-----------------------------------------------------------------------
!
      RETURN
      END
