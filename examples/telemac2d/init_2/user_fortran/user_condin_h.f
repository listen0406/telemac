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
      DOUBLE PRECISION COT
      INTEGER :: LIST_POINT(17)
      INTEGER :: I
      INTEGER ID
!
!-----------------------------------------------------------------------
!
      CALL OS('X=0     ', X=H)
      CALL OS('X=X-Y   ', X=H, Y=ZF)
      COT=260.D0
      LIST_POINT = (/ 1,47,48,49,50,140,141,142,143,144,145,
     &                147,148,150,151,152,186/)
      DO I=1,17
        ID = LIST_POINT(I)
        IF(NCSIZE.GT.1) ID = GLOBAL_TO_LOCAL_POINT(ID,MESH)
        IF(ID.NE.0) H%R(ID) = COT-ZF%R(ID)
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
