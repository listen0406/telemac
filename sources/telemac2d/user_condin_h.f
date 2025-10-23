!> @brief USER INITIALISES THE PHYSICAL PARAMETERS H
      SUBROUTINE USER_CONDIN_H
!
      USE BIEF
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE TPXO
      USE OKADA
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      WRITE(LU,11)
11    FORMAT(1X,'CONDIN: WITH SPECIAL INITIAL CONDITIONS'
     &    ,/,1X,'        YOU HAVE TO MODIFY USER_CONDIN_H')
      CALL PLANTE(1)
      STOP
!
!-----------------------------------------------------------------------
!
      RETURN
      END
