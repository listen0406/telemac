!                 *************************
                  SUBROUTINE POINT_OBSTACLE
!                 *************************
!
     &( NOBSCE,FILOBS,FILOGE,FILOTS,FILOHY,MESH,NPLAN,NTRAC )
!
!***********************************************************************
! TELEMAC-2D/3D   V8P3
!***********************************************************************
!
!brief    Allocate all there is to do with obstacles, whether
!+        defined as masked or porous areas through which fluxes are
!+        computed or controlled.
!
!history  S.E.BOURBAN (EDF R&D)
!+        21/08/2021
!+        V8P3
!+        Initial implementation as part of OBS_CONDIN.
!
!history  S.E.BOURBAN (EDF R&D), M.S.TURNBULL (HRW)
!+        11/11/2023
!+        V8P3
!+        Extraction of the first part of the original CONDIM subrtouine
!+        into POINT_OBSTACLE, so to be consistent with allocation of
!+        sources/sinks in 3D, now called from POINT_TELEMACxD
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IKLE           |-->| CONNECTIVITY TABLE.
!| NELEM          |-->| NUMBER OF ELEMENTS
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS
!| NPOIN          |-->| NUMBER OF POINTS
!| X              |-->| ABSCISSAE OF POINTS IN THE MESH
!| Y              |-->| ORDINATES OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF, ONLY: BIEF_FILE, BIEF_MESH
      USE OBSTACLES
      USE OBS_GEOMETRY, ONLY: MSK_OBS_ID,MSK_OBS_SIDE,MSK_OBS_WAVE,
     &  MSK_OBS_ZERO,MSK_PND, OBS_PLY
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(INOUT) :: NOBSCE
      TYPE(BIEF_FILE), INTENT(IN) :: FILOBS,FILOGE,FILOTS,FILOHY
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: NTRAC,NPLAN
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     READ USER FILES FOR OBSTACLES AND ALLOCATE GEOMETRY
!     (POLY ARE FIRST SO EPAI IS USED FOR DEFAULT VALUES ON OBSTACLE)
      IF( FILOGE%NAME(1:1).NE.' ' ) THEN
        CALL READ_FIC_OBS_POLYGONS( FILOGE%LU )
      ENDIF
!     (POLY IS NOT USED FOR CONTROL POINTS AND SWMM JUNCTIONS)
      CALL READ_FIC_OBS_SETTINGS( FILOBS%LU )
!
!     MEMORY ALLCOATION FOR THOSE ARRAYS DEFINED ACROSS DOMAINS
      ALLOCATE(MSK_OBS_ID( MESH%NELEM ))
      CALL BIEF_ALLVEC(2,MSK_OBS_SIDE,'MSKOBS',MESH%NPOIN,1,0,MESH)
      CALL BIEF_ALLVEC(2,MSK_OBS_WAVE,'MSKOBW',MESH%NPOIN,1,0,MESH)
      CALL BIEF_ALLVEC(2,MSK_OBS_ZERO,'MSKOBZ',MESH%NPOIN,1,0,MESH)
      CALL BIEF_ALLVEC(2,MSK_PND,'MSKPND',MESH%NPOIN,1,0,MESH)
      MSK_PND%I = 0
!
!     EXPAND WAVES AND PAIR UPSTREAM AND DOWNSTREAM NODES
      CALL SET_OBS_GEOMETRY( NOBSCE,MESH )
!
!     DEALLOCATE ARRAYS DEFINED ACROSS DOMAINS ...
!     ( UNLESS THESE ARE USED AT EVERY TIME STEP ?)
      CALL BIEF_DEALLOBJ(MSK_OBS_SIDE)
      CALL BIEF_DEALLOBJ(MSK_OBS_WAVE)
      CALL BIEF_DEALLOBJ(MSK_OBS_ZERO)
      CALL BIEF_DEALLOBJ(MSK_PND)
!
!     CONNECT OBSTACLES WITH PONDS AND CONTROL FILES
!      CALL SET_OBS_CONNECTION( MESH%NPOIN,NPLAN,NTRAC )
!
!     ACQUIRE EXTRA FILES
      IF( FILOTS%NAME(1:1).NE.' ' ) THEN
        CALL READ_FIC_OBS_CONTROLS( FILOTS%LU,OBS_FTS )
      ENDIF
      IF( FILOHY%NAME(1:1).NE.' ' ) THEN
        CALL READ_FIC_OBS_CONTROLS( FILOHY%LU,OBS_FHY )
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
