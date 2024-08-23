!                 *************************
                  SUBROUTINE POINT_OBSTACLE
!                 *************************
!
     &( FILOBS,FILOGE,FILOTS,FILOHY,MESH )
!
!***********************************************************************
! TELEMAC-2D/3D   V8P3
!***********************************************************************
!
!brief    Allocate all there is to do with obstacles, whether
!+        defined as masked, porous or open areas through which
!+        fluxes are computed or controlled.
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
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P0
!+        Extending the use of obstacles from 2D to 3D.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FILOBS     |-->| FILE OF SETTINGS FOR THE OBSTACLES
!| FILOGE     |-->| FILE OF GEOMETRIES FOR THE OBSTACLES
!| FILOTS     |-->| TEMPORAL CONTROL FILE FOR THE OBSTACLES
!| FILOHY     |-->| FILE OF VARIABLE SETTINGS FOR THE OBSTACLES
!| MESH       |-->| REFERENCE TO THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF, ONLY: BIEF_FILE, BIEF_MESH
      USE OBSTACLES
      USE OBS_GEOMETRY, ONLY: MSK_OBS_ID,MSK_OBS_SIDE,MSK_OBS_WAVE,
     &  MSK_OBS_ZERO,MSK_PND, OBS_PLY
      USE OBS_CONTROLS
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE), INTENT(IN) :: FILOBS,FILOGE,FILOTS,FILOHY
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     READ USER FILES FOR OBSTACLES AND ALLOCATE GEOMETRY
!     (POLY ARE FIRST SO EPAI IS USED FOR DEFAULT VALUES ON OBSTACLE)
      IF( FILOGE%NAME(1:1).NE.' ' ) THEN
        CALL READ_FIC_OBS_POLYGONS( FILOGE%LU )
      ENDIF
      IF( FILOBS%NAME(1:1).NE.' ' ) THEN
        CALL READ_FIC_OBS_SETTINGS( FILOBS%LU )
      ENDIF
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
      CALL SET_OBS_GEOMETRY( MESH )
!
!     DEALLOCATE ARRAYS DEFINED ACROSS DOMAINS ...
!     ( UNLESS THESE ARE USED AT EVERY TIME STEP ?)
      CALL BIEF_DEALLOBJ(MSK_OBS_SIDE)
      CALL BIEF_DEALLOBJ(MSK_OBS_WAVE)
      CALL BIEF_DEALLOBJ(MSK_OBS_ZERO)
      CALL BIEF_DEALLOBJ(MSK_PND)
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
