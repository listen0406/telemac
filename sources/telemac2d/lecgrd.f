!> @brief READS THE DATA FOR GRIDS
!!
!! @param[in]     IFIC    LOGICAL UNIT OF GRID DATA FILE
      SUBROUTINE LECGRD
     &(IFIC)
!
      USE DECLARATIONS_TELEMAC2D
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: IFIC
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
!! @param[in,out] ANGGRD  ANGLE OF GRIDS WITH HORIZONTAL AXIS
!! @param[in,out] CTSHGRD HEAD LOSS COEFFICIENT FOR TRASH SCREEN
!! @param[in,out] HAUGRD  GRID HEIGHT
!! @param[in,out] LONGGRD LENGTH OF GRIDS
!! @param[in,out] LRGBAR  WIDTH OF GRIDS
!! @param[in]     NGRID   NUMBER OF GRIDS
!! @param[in,out] DPTHBAR BAR DEPTH
!! @param[in,out] SPCBAR  SPACING BEWTEEN BARS
!! @param[in,out] PROFBAR BAR PROFILE(RECTANGULAR OR HYDRODYNAMIC)
!! @param[in,out] NBAR    NUMBER OF BARS
!! @param[in,out] IUPGRD  INDEXES OF UPSTREAM NODES
!! @param[in,out] IDWNGRD INDEXES OF DOWNSTREAM NODES
!! @param[in,out] NUMSPC  NUMBER OF HORIZONTAL SPACERS (SUPPORTS)
!! @param[in,out] DIAMSP  DIAMETERS OF HORIZONTAL SPACERS (SUPPORTS)
!! @param[in,out] BEXTSP  DIAMETERS OF LATERAL SUPPORTS
!! @param[in,out] AUTOANG AUTOMATIC CALCULATION OF ANGLE WITH FLOW
!
      DO N=1,NGRID
        READ(IFIC,*,ERR=997) LRGBAR%R(N),DPTHBAR%R(N),SPCBAR%R(N),
     &                       LONGGRD%R(N),HAUGRD%R(N),ANGGRD%R(N),
     &                       PROFBAR(N),CTSHGRD%R(N),BEXTSP%R(N),
     &                       DIAMSP%R(N),NUMSPC%I(N),
     &                       X_AM,Y_AM,X_AV,Y_AV,AUTOANG%I(N)
        CALL PROXIM(IUPGRD%I(N),(/X_AM/),(/Y_AM/),MESH%X%R,MESH%Y%R,1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)
        CALL PROXIM(IDWNGRD%I(N),(/X_AV/),(/Y_AV/),MESH%X%R,MESH%Y%R,1,
     &              NPOIN,MESH%IKLE%I,NELEM,NELMAX)
      ENDDO

      DO N=1,NGRID
!       RETRIEVING NUMBER OF VERTICAL BARS FROM GRID PARAMETER
        NBAR%I(N) = INT( (LONGGRD%R(N)-2.D0*BEXTSP%R(N)-SPCBAR%R(N))
     &                  /(LRGBAR%R(N)+SPCBAR%R(N)))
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
