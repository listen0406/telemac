!> @brief READS THE DATA FOR GRIDS
!!
!! @param[in,out] ANGGRD     ANGLE OF GRIDS WITH HORIZONTAL AXIS
!! @param[in,out] CTSHGRD    HEAD LOSS COEFFICIENT FOR TRASH SCREEN
!! @param[in,out] HAUGRD     GRID HEIGHT
!! @param[in]     IFIC       LOGICAL UNIT OF GRID DATA FILE
!! @param[in,out] LONGGRD    LENGTH OF GRIDS
!! @param[in,out] LRGBAR     WIDTH OF GRIDS
!! @param[in]     NGRID      NUMBER OF GRIDS
!! @param[in,out] DPTHBAR    BAR DEPTH
!! @param[in,out] SPCBAR     SPACING BEWTEEN BARS
!! @param[in,out] PROFBAR    BAR PROFILE(RECTANGULAR OR HYDRODYNAMIC)
!! @param[in,out] NBAR       NUMBER OF BARS
!! @param[in,out] IUPGRD     INDEXES OF UPSTREAM NODES
!! @param[in,out] IDWNGRD    INDEXES OF DOWNSTREAM NODES
!! @param[in,out] NUMSPC     NUMBER OF HORIZONTAL SPACERS (SUPPORTS)
!! @param[in,out] DIAMSP     DIAMETERS OF HORIZONTAL SPACERS (SUPPORTS)
!! @param[in,out] BEXTSP     DIAMETERS OF LATERAL SUPPORTS
!! @param[in,out] AUTOANG    AUTOMATIC CALCULATION OF ANGLE WITH FLOW
                    SUBROUTINE LECGRD
     &(IFIC, NGRID, LRGBAR, DPTHBAR, SPCBAR, LONGGRD, HAUGRD, ANGGRD,
     & PROFBAR, CTSHGRD, NBAR, IUPGRD, IDWNGRD, NUMSPC, DIAMSP, BEXTSP,
     & AUTOANG)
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
      INTEGER , INTENT(INOUT)          :: IDWNGRD(NGRID)
      INTEGER , INTENT(INOUT)          :: NUMSPC(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: DIAMSP(NGRID)
      DOUBLE PRECISION , INTENT(INOUT) :: BEXTSP(NGRID)
      CHARACTER(LEN=2) , INTENT(INOUT) :: PROFBAR(NGRID)
      INTEGER, INTENT(INOUT)           :: AUTOANG(NGRID)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,NUMGRID
!
      DOUBLE PRECISION PI, X_AM, Y_AM, X_AV, Y_AV
      DOUBLE PRECISION, PARAMETER:: EPSL=1.D-12
      INTRINSIC     SIGN
      CHARACTER(LEN=60) TEMPO
!
!-----------------------------------------------------------------------
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!-----------------------------------------------------------------------
!
      WRITE(LU,*) 'IN LECGRD'
      READ(IFIC,*,END=900) TEMPO
      WRITE(LU,*) TEMPO
      READ(IFIC,*,ERR=998) NUMGRID
      READ(IFIC,*,END=900) TEMPO
      WRITE(LU,*) TEMPO
      READ(IFIC,*,END=900) TEMPO
      WRITE(LU,*) TEMPO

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
     &                       PROFBAR(N), CTSHGRD(N), BEXTSP(N),
     &                       DIAMSP(N), NUMSPC(N), X_AM, Y_AM,
     &                       X_AV, Y_AV, AUTOANG(N)
     
        CALL PROXIM(IUPGRD(N),(/X_AM/),(/Y_AM/),MESH%X%R,
     &              MESH%Y%R, 1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)
     
        CALL PROXIM(IDWNGRD(N),(/X_AV/),(/Y_AV/),MESH%X%R,
     &              MESH%Y%R, 1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)

!
      ENDDO !  N
      
      DO N=1, NGRID
!     Retrieving number of vertical bars from grid parameter
        NBAR(N) = INT( (LONGGRD(N) - 2 * BEXTSP(N) - SPCBAR(N)) /
     &   (LRGBAR(N) + SPCBAR(N)))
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
