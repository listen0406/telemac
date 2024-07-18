!                       *********************
                        SUBROUTINE POINT_SWMM
!                       *********************
!
     &( NOBSCE,FILSWI,FILSWO,FILSWR,MESH )
!
!***********************************************************************
!  SWMM V8P5
!***********************************************************************
!
!brief
!+      Memory allocation of all arrays required to couple
!+        TELEMAC and SWMM. It also calls SWMM_OPEN.
!+
!+      SWMM is the open source software from the US-EPA
!+        (Storm Water Management Model), which predicts runoff
!+        quantity and quality from drainage systems
!+      SWMM is written in C++. The TELEMAC module SWMM provides
!+        Fortran interfaces to the main C++ function of SWMM.
!
!history  S.E.BOURBAN (EDF), D.TINGYU, Z.YUE, Z.LU (YUANSUAN)
!+        20/01/2024
!+        V8P5
!+   First version for testing calls to SWMM in a stand alone mode.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| MESH           |-->| REFERENCE TO THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!###>      USE INTERFACE_SWMM
      USE, INTRINSIC :: ISO_C_BINDING
      USE BIEF_DEF, ONLY: BIEF_FILE, BIEF_MESH
      USE DECLARATIONS_SPECIAL
      USE OBS_GEOMETRY, ONLY: MSK_OBS_ZERO
      USE OBS_SWMM
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: NOBSCE
      TYPE(BIEF_FILE), INTENT(IN) :: FILSWI,FILSWO,FILSWR
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, PARAMETER :: SIZELIGN = 30000
      CHARACTER(LEN=SIZELIGN) :: LIGNE
      INTEGER :: IDEB,IFIN,ILIN
!
!=======================================================================
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     READ SWMM NETWORK DEFINITION FILE AND ALLOCATE GEOMETRY
      CALL READ_FIC_SWM_GEOMETRY( FILSWI%LU )
!
!     INITIATE SWMM STARTING WITH ALL 3 FILES
!
!###> SEB@EDF: TEMPORARY REMOVAL OF INTERFACE_SWMM!
!    ===========================================================
!     SWMM STEERING FILE (WITH C-COMPATIBLE END OF STRING)
!      T2D_FILES(T2DSWI)%NAME =
!     &  TRIM(MOTCAR( ADRESS(4,44) ))//C_NULL_CHAR
!     SWMM RESULT FILE (WITH C-COMPATIBLE END OF STRING)
!      T2D_FILES(T2DSWO)%NAME =
!     &  TRIM(MOTCAR( ADRESS(4,45) ))//C_NULL_CHAR
!     SWMM REPORTING FILE (WITH C-COMPATIBLE END OF STRING)
!      T2D_FILES(T2DSWR)%NAME =
!     &  TRIM(MOTCAR( ADRESS(4,46) ))//C_NULL_CHAR
!     > LETTING SWMM OPEN THESE FILES, SO FIRST CLOSE THEM
!      CLOSE(FILSWI%LU)
!      CLOSE(FILSWO%LU)
!      CLOSE(FILSWR%LU)
!     > OPEN FILES AND READ INPUT DATA BY ONE PROCESSOR ONLY
!      IF( IPID.EQ.0 ) THEN
!        CALL SWMM_OPEN( FILSWI%NAME,FILSWO%NAME,FILSWR%NAME )
!      ENDIF
!###< SEB@EDF
!!
!!     > GLOBAL NUMBER OF SOURCES, JUST AS IN 3D
!      NOBSCE = NOBSCE + N_CTRLJCTS
!!
!!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!!
!!     MEMORY ALLCOATION FOR THOSE ARRAYS DEFINED ACROSS DOMAINS
!      CALL BIEF_ALLVEC(2,MSK_OBS_ZERO,'MSKOBZ',MESH%NPOIN,1,0,MESH)
!!
!!     MATCHUP THE NETWORK GEOMERTY WITH THAT OF TELEMAC
!      IF( N_CTRLJCTS.GT.0 ) THEN
!        DO J = 1,N_CTRLJCTS
!          CALL MATCHUP( OBS_SWM(ILIN)%GEO%OID,
!     &        MESH,MESH%IKLE%I,MESH%NELMAX )
!
!          CALL SET_CTR_LOCATION( OBS_SWM(J)%GEO%CTRLS,
!     &        MESH,MESH%IKLE%I,MESH%NELMAX )
!          CALL SET_CTR_SURROUND( OBS_SWM(J)%GEO, MESH )
!          NOBSCE = NOBSCE + OBS_SWM(J)%GEO%NUNIQS
!        ENDDO
!      ENDIF
!!
!!     DEALLOCATE ARRAYS DEFINED ACROSS DOMAINS
!      CALL BIEF_DEALLOBJ(MSK_OBS_ZERO)
!!     __________________________________________________________________
!!     MATCH-UP COORDINATES WITH NODE NUMBERS ( OBS_SWM%OID = ILIN )
!
!=======================================================================
!
      RETURN
      END
