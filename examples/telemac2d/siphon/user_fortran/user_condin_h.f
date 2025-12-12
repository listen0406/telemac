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
      INTEGER I
!
!-----------------------------------------------------------------------
!
!     DANS CHACUN DES DEUX BASSINS LA SURFACE LIBRE N'EST PAS PLATE
!     VOIR CORFON !!!!!!
!
      DO I = 1,NPOIN
        IF(X(I).LT.250.D0) THEN
          H%R(I) = 4.D0
        ELSE
          H%R(I) = 2.D0
        ENDIF
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
