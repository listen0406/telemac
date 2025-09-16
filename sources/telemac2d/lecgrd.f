!                   *****************
                    SUBROUTINE LECGRD
!                   *****************
!
     &(IFIC, NGRID, LRGBAR, DPTHBAR, SPCBAR, LONGGRD, HAUGRD, ANGGRD,
     & PROFBAR, CTSHGRD, NBAR, IUPGRD)
!
!***********************************************************************
! TELEMAC2D   V9P0
!***********************************************************************
!
!brief    READS THE DATA FOR GRIDS
!
!history  C.COULET (ARTELIA)
!+        23/05/2012
!+        V6P2
!+   Creation
!
!history  J-M HERVOUET (LNHE)
!+        30/07/2012
!+        V6P2
!+   Parallelism
!
!history S SMOLDERS
!+       20/11/15
!+       V7P1
!+   Adding global variables
!+   CV,C56,CV5,C5,CTSHGRD,FRICGRD,LONGGRD
!
!history  J,RIEHME (ADJOINTWARE)
!+        November 2016
!+        V7P2
!+   Replaced EXTERNAL statements to parallel functions / subroutines
!+   by the INTERFACE_PARALLEL
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AAGRD          |<--| HORIZONTAL ANGLE OF THE PIPE USER DEFINED OR
!|                |   | CALCULATED BASED ON THE MESH
!| ALTGRD         |<--| ELEVATION OF ENTRY AND EXIT OF GRIDS
!| ANGGRD         |<--| ANGLE OF GRIDS WITH AXIS OX
!|                |   |   AUTOMATICALLY COMPUTED BY DEFAULT
!| C5             |<--| CORRECTION COEFFICIENT FOR FLOW TYPE 5
!| C56            |<--| COEFFICIENT TO DIFFERENTIATE BETWEEN FLOW TYPE 5
!|                |   | AND 6
!| CEGRD          |<--| HEAD LOSS COEFFICIENT WHEN WORKING AS AN INFLOW
!| CIRC           |<--| GRID ROUND (=1) OR RECTANGULAR (=0)
!| CLPGRD         |<--| INTEGER FLAG FOR FLOW DIRECTION (VALVE)
!|                |   |   0 - BOTH DIRECTIONS
!|                |   |   1 - ONLY FROM ENTRY TO EXIT
!|                |   |   2 - ONLY FROM EXIT TO ENTRY
!|                |   |   3 - NO FLOW
!| CSGRD          |<--| HEAD LOSS COEFFICIENT WHEN WORKING AS AN OUTFLOW
!| CTSHGRD         |<--| HEAD LOSS COEFFICIENT FOR TRASH SCREEN
!| CV             |<--| HEAD LOSS COEFFICIENT OF VALVE
!| CV5            |<--| CORRECTION COEFFICIENT FOR FLOW TYPE 5
!| ENTGRD         |<--| INDICES OF ENTRY OF GRIDS IN GLOBAL NUMBERING
!| FRICGRD        |<--| MANNING COEFFICIENT FOR WATER FLOWING
!|                |   | OVER GRID MATERIAL
!| HAUGRD         |<--| HEIGHT OF GRIDS
!| IFIC           |-->| LOGICAL UNIT OF GRID DATA FILE
!| LGRD           |<--| LINEAR HEAD LOSS OF GRIDS
!| LONGGRD        |<--| LENGTH OF GRIDS
!| LRGGRD         |<--| WIDTH OF GRIDS
!| MESH           |-->| MESH STRUCTURE
!| NGRID          |-->| NUMBER OF GRIDS
!| RELAXB         |<--| RELAXATION COEFFICIENT.
!| SORGRD         |<--| INDICES OF GRIDS EXITS IN GLOBAL MESH NUMBERING
!| DELGRD         |<--| ANGLE OF THE PIPES WITH THE VERTICAL
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY : MESH, NELMAX, NPOIN, NELEM
      USE INTERFACE_PARALLEL, ONLY : P_MAX_ARRAY,P_MIN_ARRAY
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          , INTENT(IN)    :: IFIC,NGRID
      DOUBLE PRECISION , INTENT(INOUT) :: HAUGRD(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: ANGGRD(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: CTSHGRD(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: LONGGRD(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: LRGBAR(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: SPCBAR(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: DPTHBAR(NGRID)
      INTEGER , INTENT(INOUT)          :: NBAR(NGRID)
      INTEGER , INTENT(INOUT)          :: IUPGRD(NGRID)
      CHARACTER(LEN=2) , INTENT(INOUT) :: PROFBAR(NGRID)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,NUMGRID
!
      DOUBLE PRECISION PI, X_AM, Y_AM
      DOUBLE PRECISION, PARAMETER:: EPSL=1.D-12
      INTRINSIC     SIGN
      CHARACTER(LEN=60) toto
!
!-----------------------------------------------------------------------
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) 'IN LECGRD'
      READ(IFIC,*,END=900) toto
      WRITE(LU,*) toto
      READ(IFIC,*,ERR=998) NUMGRID
      READ(IFIC,*,END=900) toto
      WRITE(LU,*) toto
      READ(IFIC,*,END=900) toto
      WRITE(LU,*) toto

!
      IF (NUMGRID.NE.NGRID) THEN
        WRITE(LU,*) 'LECGRD: NUMBER OF GRIDS:',NUMGRID
        WRITE(LU,*) '        DIFFERENT FROM THE ONE GIVEN IN THE'
        WRITE(LU,*) '        STEERING FILE: ',NGRID
        CALL PLANTE(1)
        STOP
      ENDIF
!
      DO N=1,NGRID
        READ(IFIC,*,ERR=997) LRGBAR(N), DPTHBAR(N),SPCBAR(N),
     &                       LONGGRD(N), HAUGRD(N), ANGGRD(N),
     &                       PROFBAR(N), CTSHGRD(N), X_AM, Y_AM
        CALL PROXIM(IUPGRD(N),(/X_AM/),(/Y_AM/),MESH%X%R,
     &              MESH%Y%R, 1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)
!
      ENDDO !  N
      
      DO N=1, NGRID
!     Retrieving number of vertical bars from grid parameter
        NBAR(N) = INT( (LONGGRD(N) + SPCBAR(N)) *
     &   (1 / (LRGBAR(N) + SPCBAR(N))))
        WRITE(LU,*) LONGGRD(N), ANGGRD(N), SPCBAR(N), LRGBAR(N)
        WRITE(LU,*) SIN(PI * ANGGRD(N) / 180)
      ENDDO
!
      GO TO 1000
!
!-----------------------------------------------------------------------
!     ERROR MESSAGES
!-----------------------------------------------------------------------
!
998   CONTINUE
      WRITE(LU,*) 'LECGRD: READ ERROR ON THE'
      WRITE(LU,*) '        GRIDS DATA FILE'
      WRITE(LU,*) '        AT LINE 2'
      CALL PLANTE(1)
      STOP
!
997   CONTINUE
      WRITE(LU,*) 'LECGRD: READ ERROR ON THE'
      WRITE(LU,*) '        GRIDS DATA FILE'
      WRITE(LU,*) '        FOR GRID NUMBER ',N
      WRITE(LU,*) '        THE DATA CANNOT BE READ'
      CALL PLANTE(1)
      STOP
!
900   CONTINUE
      WRITE(LU,*) 'LECGRD: READ ERROR ON THE'
      WRITE(LU,*) '        GRIDS DATA FILE'
      WRITE(LU,*) '        UNEXPECTED END OF FILE'
      CALL PLANTE(1)
      STOP
!
1000  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END
