!                    ******************
                     SUBROUTINE USER_SL
!                    ******************
!
     &(I , N, SL)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    USER PRESCRIBES THE FREE SURFACE ELEVATION FOR LEVEL IMPOSED
!+                LIQUID BOUNDARIES.
!
!history  J-M HERVOUET (LNHE)
!+        17/08/1994
!+        V6P0
!+
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| I              |-->| NUMBER OF LIQUID BOUNDARY
!| N              |-->| GLOBAL NUMBER OF POINT
!|                |   | IN PARALLEL NUMBER IN THE ORIGINAL MESH
!| SL             |<->| FREE SURFACE ELEVATION
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC
      USE DECLARATIONS_TELEMAC2D
      USE INTERFACE_TELEMAC2D, EX_USER_SL => USER_SL, EX_SL => SL
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: I,N
      DOUBLE PRECISION, INTENT(INOUT) :: SL
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION :: FLXCR
      COMMON/FLUX/FLXCR
      DOUBLE PRECISION Q1CR, Q2CR, Z1CR, Z2CR
      CHARACTER(LEN=9) FCT
      DOUBLE PRECISION CLIMIT
      EXTERNAL CLIMIT
      INTEGER ID
!
!-----------------------------------------------------------------------
!
      ID = T2D_FILES(T2DFO1)%LU
      REWIND ID
      SL = COTE(I)
      IF(I.EQ.7) THEN
        IF(AT.LE.35400.D0) THEN
          SL = 0.0005D0*AT+41.3D0
        ELSE
          READ(ID,200) Q2CR, Z2CR
          Q1CR = 3900.D0
          Z1CR = 58.50D0
          DO WHILE (Q2CR.LT.FLXCR)
            Q1CR = Q2CR
            Z1CR = Z2CR
            READ(ID,200) Q2CR, Z2CR
          ENDDO
 200      FORMAT((F10.2,F5.2))
          SL = CLIMIT(Q1CR,Q2CR,Z1CR,Z2CR)
        ENDIF
      ENDIF
      IF(I.EQ.1) THEN
        IF(AT.LE.42860.D0) THEN
          SL = 0.0005D0*AT+16.7D0
        ELSE
          SL = COTE(I)
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
