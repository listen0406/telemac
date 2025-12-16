!> @brief READS THE DATA FOR GRIDS
!!
!! @param[in,out] ANGGRD  ANGLE OF GRIDS WITH HORIZONTAL AXIS
!! @param[in,out] CTHGRD HEAD LOSS COEFFICIENT FOR TRASH SCREEN
!! @param[in,out] HAUGRD  GRID HEIGHT
!! @param[in]     IFIC    LOGICAL UNIT OF GRID DATA FILE
!! @param[in,out] LONGRD LENGTH OF GRIDS
!! @param[in,out] LRGBAR  WIDTH OF GRIDS
!! @param[in]     NGRID   NUMBER OF GRIDS
!! @param[in,out] DPTBAR BAR DEPTH
!! @param[in,out] SPCBAR  SPACING BEWTEEN BARS
!! @param[in,out] PROFBAR BAR PROFILE(RECTANGULAR OR HYDRODYNAMIC)
!! @param[in,out] NBAR    NUMBER OF BARS
!! @param[in,out] IUPGRD  INDEXES OF UPSTREAM NODES
!! @param[in,out] IDWGRD INDEXES OF DOWNSTREAM NODES
!! @param[in,out] NUMSPC  NUMBER OF HORIZONTAL SPACERS (SUPPORTS)
!! @param[in,out] DIAMSP  DIAMETERS OF HORIZONTAL SPACERS (SUPPORTS)
!! @param[in,out] BEXTSP  DIAMETERS OF LATERAL SUPPORTS
!! @param[in,out] AUTANG AUTOMATIC CALCULATION OF ANGLE WITH FLOW
      SUBROUTINE LECGRD
     &(IFIC,NGRID,LRGBAR,DPTBAR,SPCBAR,LONGRD,HAUGRD,ANGGRD,PROFBAR,
     & CTHGRD,NBAR,IUPGRD,IDWGRD,NUMSPC,DIAMSP,BEXTSP,AUTANG)
!
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY : MESH,NELMAX,NPOIN,NELEM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: IFIC,NGRID
      DOUBLE PRECISION, INTENT(INOUT) :: HAUGRD(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: ANGGRD(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: CTHGRD(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: LONGRD(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: LRGBAR(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: SPCBAR(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: DPTBAR(NGRID)
      INTEGER, INTENT(INOUT)          :: NBAR(NGRID)
      INTEGER, INTENT(INOUT)          :: IUPGRD(NGRID)
      INTEGER, INTENT(INOUT)          :: IDWGRD(NGRID)
      INTEGER, INTENT(INOUT)          :: NUMSPC(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: DIAMSP(NGRID)
      DOUBLE PRECISION, INTENT(INOUT) :: BEXTSP(NGRID)
      CHARACTER(LEN=2), INTENT(INOUT) :: PROFBAR(NGRID)
      INTEGER, INTENT(INOUT)          :: AUTANG(NGRID)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER N,NUMGRID
      DOUBLE PRECISION PI,X_AM,Y_AM,X_AV,Y_AV
      CHARACTER(LEN=60) TEMPO
!
!-----------------------------------------------------------------------
!
      PI = 4.D0*ATAN(1.D0)
!
      READ(IFIC,*,END=900) TEMPO
      READ(IFIC,*,ERR=998) NUMGRID
      READ(IFIC,*,END=900) TEMPO
      READ(IFIC,*,END=900) TEMPO
!
      IF(NUMGRID.NE.NGRID) THEN
        WRITE(LU,*) 'LECGRD: NUMBER OF GRIDS:',NUMGRID
        WRITE(LU,*) '        DIFFERENT FROM THE ONE GIVEN IN THE'
        WRITE(LU,*) '        STEERING FILE: ',NGRID
        CALL PLANTE(1)
        STOP
      ENDIF
!
      DO N=1,NGRID
        READ(IFIC,*,ERR=997) LRGBAR(N),DPTBAR(N),SPCBAR(N),LONGRD(N),
     &                       HAUGRD(N),ANGGRD(N),PROFBAR(N),CTHGRD(N),
     &                       BEXTSP(N),DIAMSP(N),NUMSPC(N),X_AM,Y_AM,
     &                       X_AV,Y_AV,AUTANG(N)
        CALL PROXIM(IUPGRD(N),(/X_AM/),(/Y_AM/),MESH%X%R,MESH%Y%R,1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)
        CALL PROXIM(IDWGRD(N),(/X_AV/),(/Y_AV/),MESH%X%R,MESH%Y%R,1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)
      ENDDO

      DO N=1,NGRID
!       RETRIEVING NUMBER OF VERTICAL BARS FROM GRID PARAMETER
        NBAR(N) = INT( (LONGRD(N)-2.D0*BEXTSP(N)-SPCBAR(N))
     &                /(LRGBAR(N)+SPCBAR(N)))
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
