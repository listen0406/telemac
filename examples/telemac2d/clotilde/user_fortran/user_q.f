!                    *****************
                     SUBROUTINE USER_Q
!                    *****************
!
     &(I, Q)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    USER PRESCRIBES THE DISCHARGE FOR FLOW IMPOSED
!+                LIQUID BOUNDARIES.
!
!history  J-M HERVOUET (LNHE)
!+        09/01/2004
!+        V5P6
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| I              |-->| NUMBER OF THE LIQUID BOUNDARY.
!| Q              |<->| DISCHARGE VALUE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_Q => USER_Q, EX_Q => Q
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN) :: I
      DOUBLE PRECISION, INTENT(INOUT) :: Q
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      Q = DEBIT(I)
      IF (I.EQ.2) THEN
        IF (AT.LE.36000.D0) THEN
          Q = AT - 26000.D0
        ELSE
          Q = DEBIT(I)
        ENDIF
      ELSEIF (I.EQ.3) THEN
        IF (AT.LE.30800.D0) THEN
          Q= -0.05D0*AT+1550.D0
        ELSE
          Q = DEBIT(I)
        ENDIF
      ELSEIF (I.EQ.4) THEN
        IF (AT.LE.29500.D0) THEN
          Q= -1.D0*AT+28000.D0
        ELSE
          Q = DEBIT(I)
        ENDIF
      ELSEIF (I.EQ.5) THEN
        IF (AT.LE.29500.D0) THEN
          Q= AT-28000.D0
        ELSE
          Q = DEBIT(I)
        ENDIF
      ELSEIF (I.EQ.6) THEN
        IF (AT.LE.35500.D0) THEN
          Q= AT-27000.D0
        ELSE
          Q = DEBIT(I)
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
