!                   *********************
                    SUBROUTINE OBS_CONDIN
!                   *********************
!
     &( FILOBS,FILOGE,FILOUT,FILOTS,FILOHY,
     &  X,Y,IKLE,SURFAC,XNEBOR,YNEBOR,NELEM,NELMAX,NPOIN,NPTFR,NTRAC )
!
!***********************************************************************
! TELEMAC-2D/3D   V8P3
!***********************************************************************
!
!brief    Initialise all there is to do with obstacles, whether
!+        defined as masked or porous areas through which fluxes are
!+        computed or controlled.
!
!history  S.E.BOURBAN (EDF R&D)
!+        21/08/2021
!+        V8P3
!+        Initial implementation.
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
      USE BIEF_DEF, ONLY: BIEF_FILE
      USE OBSTACLES
      USE OBS_GEOMETRY
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_FILE), INTENT(IN) :: FILOBS,FILOGE,FILOUT,FILOTS,FILOHY
      INTEGER, INTENT(IN) :: NELEM,NPOIN,NELMAX,NPTFR,NTRAC
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),SURFAC(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: XNEBOR(NPTFR,2),YNEBOR(NPTFR,2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!##>      IF( FILOBS%NAME(1:1).NE.' ' .AND. FILOGE%NAME(1:1).NE.' ' ) THEN
!
!       READ USER FILES FOR OBSTACLES AND ALLOCATE GEOMETRY
!       (POLY ARE FIRST SO EPAI IS USED FOR DEFAULT VALUES ON OBSTACLE)
!##>        CALL READ_FIC_OBS_POLYGONS( FILOGE%LU )
!##>        CALL READ_FIC_OBS_SETTINGS( FILOBS%LU,NTRAC )
!
!       MEMORY ALLCOATION FOR THOSE ARRAYS DEFINED ACROSS DOMAINS
!##>        ALLOCATE(MSK_OBS_ID(NELEM))
!##>        CALL BIEF_ALLVEC(2,MSK_OBS_SIDE,'MSKOBS',NPOIN,1,0,MESH)
!##>        CALL BIEF_ALLVEC(2,MSK_OBS_WAVE,'MSKOBW',NPOIN,1,0,MESH)
!##>        CALL BIEF_ALLVEC(2,MSK_OBS_ZERO,'MSKOBZ',NPOIN,1,0,MESH)
!##>        CALL BIEF_ALLVEC(1,MSK_OBS_SURF,'MSKOBF',NPOIN,1,0,MESH)
!##>        CALL BIEF_ALLVEC(2,MSK_PND,'MSKPND',NPOIN,1,0,MESH)
!##>        MSK_PND%I = 0
!
!       EXPAND WAVES AND PAIR UPSTREAM AND DOWNSTREAM NODES
!##>        CALL SET_OBS_GEOMETRY( X,Y,IKLE,SURFAC,XNEBOR,YNEBOR,
!##>     &    NELEM,NELMAX,NPOIN,NPTFR,NTRAC )
!        CALL WRT_OBS_INFORMATION .. FILOUT%NAME, FILOUT%LU
!
!       DEALLOCATE ARRAYS DEFINED ACROSS DOMAINS ...
!       ( UNLESS THESE ARE USED AT EVERY TIME STEP ?)
!##>        CALL BIEF_DEALLOBJ(MSK_OBS_SIDE)
!##>        CALL BIEF_DEALLOBJ(MSK_OBS_WAVE)
!##>        CALL BIEF_DEALLOBJ(MSK_OBS_ZERO)
!##>        CALL BIEF_DEALLOBJ(MSK_OBS_SURF)
!##>        CALL BIEF_DEALLOBJ(MSK_PND)
!
!       ACQUIRE EXTRA FILES
!##>        IF( FILOTS%NAME(1:1).NE.' ' ) THEN
!##>          CALL READ_FIC_OBS_CONTROLS( FILOTS%LU,OBS_FTS )
!##>        ENDIF
!##>        IF( FILOHY%NAME(1:1).NE.' ' ) THEN
!##>          CALL READ_FIC_OBS_CONTROLS(FILOHY%LU,OBS_FHY )
!##>        ENDIF
!
!       CONNECT OBSTACLES WITH PONDS AND CONTROL FILES
!##>        CALL SET_OBS_CONNECTION( NTRAC )
!
!##>      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
