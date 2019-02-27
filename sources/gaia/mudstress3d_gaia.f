!                    ***************************
                     SUBROUTINE MUDSTRESS3D_GAIA
!                    ***************************
!
     &(NGEO,FFORMAT,LAYTOCE,NCOUCH,MESH,LISTIN)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Looks in geometry file for erosion stresses (for mud)
!!        for each bed layer and reads them if they are present.
!!        values are read in as stresses (n/m2) and outputted as stresses
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     NGEO    File id for the geometry file
!>@param[in]     FFORMAT File format of the geometry file
!>@param[in,out] LAYTOCE Shear stress of each layer
!>@param[in]     NCOUCH  Number of layer
!>@param[in]     MESH    Mesh stricture
!>@param[in]     LISTIN  If true writing to the listing
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
!
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      TYPE(BIEF_OBJ), INTENT(INOUT) :: LAYTOCE
      INTEGER, INTENT(IN)           :: NGEO
      INTEGER, INTENT(IN)           :: NCOUCH
      LOGICAL, INTENT(IN)           :: LISTIN
      CHARACTER(LEN=8), INTENT(IN)  :: FFORMAT
!
!!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER :: ERR
      DOUBLE PRECISION :: BID
      CHARACTER(LEN=16) :: VARNAME
      INTEGER :: I, IERR
!
!-----------------------------------------------------------------------
!
!     LOOKS FOR 1. CRITICAL SHEAR STRESS FOR EROSION PER LAYER
!     IN THE GEOMETRY FILE:
!     VARIABLE NAMES ARE ERO SHEAR1, ERO SHEAR2, etc....FOR EACH LAYER
!     UP TO NCOUCH
!
      DO I=1,NCOUCH
!
!       MAKE THE NUMBERED NAME STRING
!
        WRITE(VARNAME,'(A9,I0)')  'ERO SHEAR',I
!
        CALL FIND_VARIABLE(FFORMAT, NGEO, VARNAME,LAYTOCE%ADR(I)%P%R,
     &                 MESH%NPOIN,IERR,RECORD=0,TIME_RECORD=BID)
!
        IF (IERR.EQ.0) THEN
          WRITE(LU,*)
     &    'EROSION SHEAR (LAYER', I, ') FOUND IN GEOMETRY FILE'
        ELSE
          WRITE(LU,*)
     &    'EROSION SHEAR (LAYER', I, ') NOT FOUND IN GEOMETRY FILE'
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
