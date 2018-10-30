!                    ************************
                     SUBROUTINE USER_CONDIN_H
!                    ************************
!
!
!***********************************************************************
! TELEMAC2D   V7P3
!***********************************************************************
!
!brief    USER INITIALISES THE PHYSICAL PARAMETERS U, V
!
!history  J-M HERVOUET (LNHE)
!+        30/08/2007
!+        V6P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
!  TO BE MODIFIED BY USER
!  MODIFIED BY QINGHUI ZHANG 15 JULY 2013
!  FOR THE PURPOSE OF PRECSCRIBING A CONSTANT INITIAL DEPTH AND VELOCITY
      DO I=1,NPOIN
        H%R(I) = 10.D0
        U%R(I) = 3.D-2
        V%R(I) = 0.D0
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
