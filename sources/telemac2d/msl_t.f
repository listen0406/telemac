!                   *********************************
                    DOUBLE PRECISION FUNCTION MSL_T()
!                   *********************************
!
!***********************************************************************
! TELEMAC2D   V8P4                                   19/03/2023
!***********************************************************************
!
!brief    PRESCRIBES THE MEAN SEA LEVEL FOR IMPOSED TIDES ON
!+                LIQUID BOUNDARIES.
!
!history  C. COULET (BRGM)
!+        19/03/2023
!+        V8P5
!+   Creation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_MSL_T => MSL_T
!
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      CHARACTER(LEN=9) FCT
!
!-----------------------------------------------------------------------
!
!     IF THE LIQUID BOUNDARY FILE EXISTS, ATTEMPTS TO FIND
!     THE VALUE IN IT. IF YES, OKMSL REMAINS TO .TRUE. FOR NEXT CALLS
!                      IF  NO, OKMSL IS SET  TO .FALSE.
!
      IF(OKMSL.AND.T2D_FILES(T2DIMP)%NAME(1:1).NE.' ') THEN
!
!       FCT WILL BE SL(1), SL(2), ETC, SL(99), DEPENDING ON I
        FCT='MSL      '
        CALL READ_FIC_FRLIQ(MSL_T,FCT,AT,T2D_FILES(T2DIMP)%LU,
     &                      ENTET,OKMSL)
!
      ENDIF
!
      IF(.NOT.OKMSL.OR.T2D_FILES(T2DIMP)%NAME(1:1).EQ.' ') THEN
!
!     MSL IS READ FROM THE STEERING FILE, BUT MAY BE CHANGED
!
        MSL_T = MSL
        ! USER UDPATE OF VALUE
        CALL USER_MSL(MSL_T)
!
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
