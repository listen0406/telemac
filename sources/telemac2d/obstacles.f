!                         ****************
                          MODULE OBSTACLES
!                         ****************
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Module containing all subroutines to deal with the specifics
!+        of obstacles defined as masked or porous areas through which
!+        fluxes are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HR Wallingford
!+        by M.S. TURNBULL together with the author S.E. BOURBAN
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        26/04/2023
!+        V8P5
!+        Correction to OBSTACLES to work on a shared dataset
!+        acrosss all processors.
!+        Restructuration of where is what
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        20/06/2023
!+        V8P5
!+        Adding control locations and linkages
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        13/07/2023
!+        V8P5
!+        Adding tracers amongst variables transported and allowing
!+        the geometry file of ostacle the geometry file of ostacle
!+        to define the reference height of the obstacle
!+        (crest heigth, angle?, orifice heights, etc.)
!
!details
!+
!+        TODO : Factorise the GEO/VAR where possible
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE DECLARATIONS_TELEMAC2D, ONLY: ENTET
      USE OBS_POND
      USE OBS_GEOMETRY, ONLY : OBS_PLY,ALLOBS_GEOMERTY,
     &  SET_OBS_SIDESWAY,SET_CTR_LOCATION,SET_LNK_RELATION,
     &  SET_OBS_PONDSWAY,SET_OBS_BLOCKAGE,SET_OBS_COUPLING,
     &  SET_OBS_SURROUND,SET_CTR_SURROUND,SET_LNK_SURROUND,
     &  ALLOBS_VARIABLE,SET_OBJ_VARIABLE,SET_OBJ_PROPERTY
      USE OBS_BREACH
      USE OBS_SLUICE
      USE OBS_WEIR
      USE OBS_BRIDGE
      USE OBS_CLOSURE
      USE OBS_TURBINE
      USE OBS_CULVERT
      USE OBS_CTRLLOC
      USE OBS_SWMM
!
      IMPLICIT NONE
!
      PRIVATE
      PUBLIC :: READ_FIC_OBS_SETTINGS,READ_FIC_OBS_POLYGONS,
     &          SET_OBS_GEOMETRY,SET_OBS_VARIABLE,GET_OBS_VARIABLE,
     &          GET_OBS_BLOCKAGE,GET_OBS_FLOWRATE,GET_OBS_TRACRATE,
     &          READ_FIC_OBS_CONTROLS,WRT_OBS_INFORMATION,
     &          OBS_FTS,OBS_FHY,GET_OBS_CONTROLS,
     &          SET_OBS_PROPERTY
!
!======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!----------------------------------------------------------------------
!
      TYPE OBS_FILECTRLS
        INTEGER :: NCOL,NROW,NCAR, IFIC, IDR
        LOGICAL :: DEJA = .FALSE.
        INTEGER :: MCAR = 9
        CHARACTER(LEN=9), DIMENSION(:), ALLOCATABLE :: CHOIX
        DOUBLE PRECISION, DIMENSION(:,:), ALLOCATABLE :: VALUES
        DOUBLE PRECISION, DIMENSION(:), ALLOCATABLE :: DRIVE
      END TYPE OBS_FILECTRLS
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!       OBS_CTRLFILE CAN BE USED FOR BOTH OBS_FTS AND OBS_FHY
!
!----------------------------------------------------------------------
!
      TYPE(OBS_FILECTRLS) :: OBS_FTS, OBS_FHY
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                      ***************************
                       SUBROUTINE SET_OBS_VARIABLE
!                      ***************************
!
     &( H,U,V,T,ZF )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: H,ZF,U,V,T
!
      INTEGER J,I,IELEM,JPAIR
      INTEGER K,JPOIN,KPOIN,WAVE, PU,PD
      DOUBLE PRECISION HU,HD, QIJ,WIDTH
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     CONTROL LOCATIONS ARE FIRST
!
      IF( N_CTRLLOCS.GT.0 ) THEN
        DO J = 1,N_CTRLLOCS
          CALL SET_OBJ_VARIABLE( OBS_CTR(J)%GEO,OBS_CTR(J)%VAR,
     &      H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     STORAGE PONDS ARE SET THROUGH GET_PND_VARIABLE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH OBSTACLES
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
          CALL SET_OBJ_VARIABLE( OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,
     &      H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          CALL SET_OBJ_VARIABLE( OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,
     &      H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          CALL SET_OBJ_VARIABLE( OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,
     &        H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          CALL SET_OBJ_VARIABLE( OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,
     &        H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
!      IF( N_TIDALBARS.GT.0 ) THEN
!        DO J = 1,N_TIDALBARS
!          CALL SET_OBJ_VARIABLE( OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,
!     &        H,U,V,T,ZF  )
!        ENDDO
!      ENDIF
!
!      IF( N_CLOSURES.GT.0 ) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF( N_CULVERTS.GT.0 ) THEN
        DO J = 1,N_CULVERTS
          CALL SET_OBJ_VARIABLE( OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,
     &        H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
!      IF( N_BYPASSES.GT.0 ) THEN
!        DO J = 1,N_BYPASSES
!          CALL SET_OBJ_VARIABLE( OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,
!     &        H,U,V,T,ZF  )
!        ENDDO
!      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
        DO J = 1,N_TURBINES
          CALL SET_OBJ_VARIABLE( OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,
     &        H,U,V,T,ZF  )
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_VARIABLE
!
!======================================================================
!
!                      ***************************
                       SUBROUTINE SET_OBS_PROPERTY
!                      ***************************
!
     &( SURF,MESH,NPLAN,NTRAC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Finalise the setup and the connections to PONDs.
!
!history  S.E.BOURBAN (EDF R&D)
!+        11/11/2023
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| SURF     |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| MESH     |-->| BIEF_MESH 2D MESH OBJECT (INLCUDING X,Y, IKLE, ETC.)
!| NPALN    |-->| NUMBER OF HORIZONTAL PALNE IN 3D (=1 IN 2D)
!| NTRAC    |-->| NUMBER OF TRACERS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(BIEF_OBJ), INTENT(IN)    :: SURF
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      INTEGER, INTENT(IN) :: NPLAN,NTRAC
!
      INTEGER J,I,IP
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     LAST MINUTE CHECK ON PREPAREDNESS OF STORAGE PONDS
!
!
      IF( N_PONDS.GT.0 ) THEN
        DO J = 1,N_PONDS
!
!         VERIFY MEMORY ALLOCATION
          IF( OBS_PND(J)%NTRAC.EQ.0 ) THEN
            OBS_PND(J)%NTRAC = NTRAC
            ALLOCATE( OBS_PND(J)%SUMT(NTRAC) )
            ALLOCATE( OBS_PND(J)%T(NTRAC) )
            OBS_PND(J)%SUMT = 0.D0
            OBS_PND(J)%T = 0.D0
          ELSEIF( OBS_PND(J)%NTRAC.NE.NTRAC ) THEN
            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
            WRITE(LU,*) '    ',OBS_PND(J)%NAME
            WRITE(LU,*) '    SEEMS TO HAVE BEEN INITIALISE WITH'
            WRITE(LU,*) '    THE WRONG NUMBER OF TRACERS'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDDO
!
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     STORAGE PONDS ARE SET THROUGH GET_PND_VARIABLE
!
!     THROUGH OBSTACLES
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
!
          CALL SET_OBJ_PROPERTY( OBS_BRC(J)%GEO,SURF,MESH,.FALSE. )
!
          OBS_BRC(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_BRC(J)%VAR,OBS_BRC(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
!
          IF( OBS_BRC(J)%GEO%ISPOND ) THEN
            IP = 0
            DO I = 1,N_PONDS
              IF( OBS_BRC(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
            ENDDO
            IF( IP.NE.0 ) THEN
              OBS_BRC(J)%GEO%POND => OBS_PND(IP)
            ELSE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
      WRITE(LU,*) '    ',OBS_BRC(J)%GEO%NAME
      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
      CALL PLANTE(1)
      STOP
            ENDIF
          ENDIF
!
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
!
          CALL SET_OBJ_PROPERTY( OBS_SLU(J)%GEO,SURF,MESH,.FALSE. )
!
          OBS_SLU(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_SLU(J)%VAR,OBS_SLU(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
!
          IF( OBS_SLU(J)%GEO%ISPOND ) THEN
            IP = 0
            DO I = 1,N_PONDS
              IF( OBS_SLU(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
            ENDDO
            IF( IP.NE.0 ) THEN
              OBS_SLU(J)%GEO%POND => OBS_PND(IP)
            ELSE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
      WRITE(LU,*) '    ',OBS_SLU(J)%GEO%NAME
      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
      CALL PLANTE(1)
      STOP
            ENDIF
          ENDIF
!
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
!
          CALL SET_OBJ_PROPERTY( OBS_WEI(J)%GEO,SURF,MESH,.TRUE. )
!
          OBS_WEI(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_WEI(J)%VAR,OBS_WEI(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
!
          IF( OBS_WEI(J)%GEO%ISPOND ) THEN
            IP = 0
            DO I = 1,N_PONDS
              IF( OBS_WEI(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
            ENDDO
            IF( IP.NE.0 ) THEN
              OBS_WEI(J)%GEO%POND => OBS_PND(IP)
            ELSE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
      WRITE(LU,*) '    ',OBS_WEI(J)%GEO%NAME
      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
      CALL PLANTE(1)
      STOP
            ENDIF
          ENDIF
!
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
!
          CALL SET_OBJ_PROPERTY( OBS_BDG(J)%GEO,SURF,MESH,.FALSE. )
!
          OBS_BDG(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_BDG(J)%VAR,OBS_BDG(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
!
          IF( OBS_BDG(J)%GEO%ISPOND ) THEN
            IP = 0
            DO I = 1,N_PONDS
              IF( OBS_BDG(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
            ENDDO
            IF( IP.NE.0 ) THEN
              OBS_BDG(J)%GEO%POND => OBS_PND(IP)
            ELSE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
      WRITE(LU,*) '    ',OBS_BDG(J)%GEO%NAME
      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
      CALL PLANTE(1)
      STOP
            ENDIF
          ENDIF
!
        ENDDO
      ENDIF
!
!      IF( N_TIDALBARS.GT.0 ) THEN
!        DO J = 1,N_TIDALBARS
!
!          CALL SET_OBJ_PROPERTY( OBS_TBA(J)%GEO,SURF,MESH,.FALSE. )
!
!          OBS_TBA(J)%VAR%DEJA = .FALSE.
!          CALL ALLOBS_VARIABLE( OBS_TBA(J)%VAR,OBS_TBA(J)%GEO%NPOIN,
!     &                          MESH%NPOIN,NPLAN,NTRAC )
!
!          IF( OBS_TBA(J)%GEO%ISPOND ) THEN
!            IP = 0
!            DO I = 1,N_PONDS
!              IF( OBS_TBA(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
!            ENDDO
!            IF( IP.NE.0 ) THEN
!              OBS_TBA(J)%GEO%POND => OBS_PND(IP)
!            ELSE
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!      WRITE(LU,*) '    ',OBS_TBA(J)%GEO%NAME
!      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
!      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
!      CALL PLANTE(1)
!      STOP
!            ENDIF
!          ENDIF
!
!        ENDDO
!      ENDIF
!
!      IF( N_CLOSURES.GT.0 ) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     STAND ALONE LOCATIONS
!
      IF( N_CTRLLOCS.GT.0 ) THEN
        DO J = 1,N_CTRLLOCS
          OBS_CTR(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_CTR(J)%VAR,OBS_CTR(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
        ENDDO
      ENDIF
!
      IF( N_CTRLJCTS.GT.0 ) THEN
        DO J = 1,N_CTRLJCTS
          OBS_SWM(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_SWM(J)%VAR,OBS_SWM(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF( N_CULVERTS.GT.0 ) THEN
        DO J = 1,N_CULVERTS
!
          CALL SET_OBJ_PROPERTY( OBS_CVT(J)%GEO,SURF,MESH,.FALSE. )
!
          OBS_CVT(J)%VAR%DEJA = .FALSE.
          CALL ALLOBS_VARIABLE( OBS_CVT(J)%VAR,OBS_CVT(J)%GEO%NPOIN,
     &                          MESH%NPOIN,NPLAN,NTRAC )
!
          IF( OBS_CVT(J)%GEO%ISPOND ) THEN
            IP = 0
            DO I = 1,N_PONDS
              IF( OBS_CVT(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
            ENDDO
            IF( IP.NE.0 ) THEN
              OBS_CVT(J)%GEO%POND => OBS_PND(IP)
            ELSE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
      WRITE(LU,*) '    ',OBS_CVT(J)%GEO%NAME
      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
      CALL PLANTE(1)
      STOP
            ENDIF
          ENDIF
!
        ENDDO
      ENDIF
!
!      IF( N_BYPASSES.GT.0 ) THEN
!        DO J = 1,N_BYPASSES
!
!          CALL SET_OBJ_PROPERTY( OBS_BPS(J)%GEO,SURF,MESH,.FALSE. )
!
!          OBS_BPS(J)%VAR%DEJA = .FALSE.
!          CALL ALLOBS_VARIABLE( OBS_BPS(J)%VAR,OBS_BPS(J)%GEO%NPOIN,
!     &                          MESH%NPOIN,NPLAN,NTRAC )
!
!          IF( OBS_BPS(J)%GEO%ISPOND ) THEN
!            IP = 0
!            DO I = 1,N_PONDS
!              IF( OBS_BPS(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
!            ENDDO
!            IF( IP.NE.0 ) THEN
!              OBS_BPS(J)%GEO%POND => OBS_PND(IP)
!            ELSE
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!      WRITE(LU,*) '    ',OBS_BPS(J)%GEO%NAME
!      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
!      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
!      CALL PLANTE(1)
!      STOP
!            ENDIF
!          ENDIF
!
!        ENDDO
!      ENDIF
!
!      IF( N_TURBINES.GT.0 ) THEN
!        DO J = 1,N_TURBINES
!
!          CALL SET_OBJ_PROPERTY( OBS_TBI(J)%GEO,SURF,MESH,.FALSE. )
!
!          OBS_TBI(J)%VAR%DEJA = .FALSE.
!          CALL ALLOBS_VARIABLE( OBS_TBI(J)%VAR,OBS_BPS(J)%GEO%NPOIN,
!     &                          MESH%NPOIN,NPLAN,NTRAC )
!
!          IF( OBS_TBI(J)%GEO%ISPOND ) THEN
!            IP = 0
!            DO I = 1,N_PONDS
!              IF( OBS_TBI(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP = I
!            ENDDO
!            IF( IP.NE.0 ) THEN
!              OBS_TBI(J)%GEO%POND => OBS_PND(IP)
!            ELSE
!      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!      WRITE(LU,*) '    ',OBS_TBI(J)%GEO%NAME
!      WRITE(LU,*) '    SEEMS TO BE CONNECTED TO A POND'
!      WRITE(LU,*) '    BUT I COULD NOT REFER TO IT'
!      CALL PLANTE(1)
!      STOP
!            ENDIF
!          ENDIF
!
!        ENDDO
!      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_PROPERTY
!
!======================================================================
!
!                      ***************************
                       SUBROUTINE GET_OBS_VARIABLE
!                      ***************************
!
     &( H,T,ZF, IKLE,NELMAX )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!note
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(BIEF_OBJ), INTENT(IN)     :: ZF
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: H,T
      INTEGER, INTENT(IN) :: NELMAX
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      INTEGER J,I,K,IELEM,OJ,IPOIN,ITRAC
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     STORAGE PONDS ARE CORRECTED FOR VISUALS
!
      IF( N_PONDS.GT.0 ) THEN
        DO J = 1,N_PONDS
!
          CALL GET_PND_VARIABLE( OBS_PND(J) )
!
          OJ = OBS_PND(J)%NELMSK
          IF( OJ.GT.0 ) THEN
!
            DO I = 1,OJ
              IELEM = OBS_PND(J)%IEMSK(I)
              DO K = 1,3
                IPOIN = IKLE(IELEM,K)
                H%R(IPOIN) = MAX( 0.D0, OBS_PND(J)%WLVL-ZF%R(IPOIN) )
              ENDDO
            ENDDO
            IF( OBS_PND(J)%NTRAC.NE.0 ) THEN
              DO I = 1,OJ
                IELEM = OBS_PND(J)%IEMSK(I)
                DO K = 1,3
                  IPOIN = IKLE(IELEM,K)
                  DO ITRAC = 1,OBS_PND(J)%NTRAC
                    T%ADR(ITRAC)%P%R(IPOIN) = OBS_PND(J)%T(ITRAC)
                  ENDDO
                ENDDO
              ENDDO
            ENDIF
!
          ENDIF
!
          IF( ENTET ) THEN
            WRITE(LU,4020) OBS_PND(J)%NAME(1:8),OBS_PND(J)%WLVL
4020        FORMAT(10X,'STORAGE LEVEL IN ',A12,': ', G16.7 ,' M')
            IF( OBS_PND(J)%NTRAC.NE.0 ) THEN
              DO ITRAC = 1,OBS_PND(J)%NTRAC
      WRITE(LU,4021) ITRAC,OBS_PND(J)%NAME(1:8),OBS_PND(J)%T(ITRAC)
              ENDDO
4021  FORMAT(11X,'+ TRACER ',I3,' IN ',A12,': ', G16.7 ,' UNIT')
            ENDIF
          ENDIF
!
        ENDDO
      ENDIF
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_VARIABLE
!
!======================================================================
!
!                      ***************************
                       SUBROUTINE GET_OBS_FLOWRATE
!                      ***************************
!
     &( SMH,FU,FV,GRAV,NPOIN,AT,LT,DT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: NPOIN,LT
      DOUBLE PRECISION, INTENT(IN)  :: AT,DT, GRAV
      TYPE(BIEF_OBJ), INTENT(INOUT) :: SMH,FU,FV
!
      INTEGER J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     CONTROL LOCATIONS ARE FIRST
!
!      IF( N_CTRLLOCS.GT.0 ) THEN
!        IF( ENTET ) THEN
!          WRITE(LU,*) "     CONTROL LOCATIONS :"
!        ENDIF
!        DO J = 1,N_CTRLLOCS
!        ENDDO
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH OBSTACLES
!
      IF( N_BREACHES.GT.0 ) THEN
        IF( ENTET ) THEN
          WRITE(LU,*) "     OBSTACLES (BREACHES) :"
        ENDIF
        DO J = 1,N_BREACHES
          CALL GET_BRC_FLOWRATE( OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,
     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        IF( ENTET ) THEN
          WRITE(LU,*) "     OBSTACLES (SLUICES) :"
        ENDIF
        DO J = 1,N_SLUICES
          CALL GET_SLU_FLOWRATE( OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,
     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        IF( ENTET ) THEN
          WRITE(LU,*) "     OBSTACLES (WEIRS) :"
        ENDIF
        DO J = 1,N_WEIRS
!          IF( N_CTRLLOCS.GT.0 ) THEN
!            CALL USER_WEI_CONTROLS( OBS_WEI(J),
!     &        OBS_WEI(J)%VAR,GRAV,AT,LT,ENTET )
!          ENDIF
          CALL GET_WEI_FLOWRATE( OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,
     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        IF( ENTET ) THEN
          WRITE(LU,*) "     OBSTACLES (BRIDGES) :"
        ENDIF
        DO J = 1,N_BRIDGES
          CALL GET_BDG_FLOWRATE( OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,
     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!      IF( N_TIDALBARS.GT.0 ) THEN
!        IF( ENTET ) THEN
!          WRITE(LU,*) "     OBSTACLES (TIDAL BARRIERS) :"
!        ENDIF
!        DO J = 1,N_TIDALBARS
!          CALL GET_TBA_FLOWRATE( OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,
!     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
!        ENDDO
!      ENDIF
!
!      IF( N_CLOSURES.GT.0 ) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF( N_CULVERTS.GT.0 ) THEN
        IF( ENTET ) THEN
          WRITE(LU,*) "     PIPELINES (CULVERTS) :"
        ENDIF
        DO J = 1,N_CULVERTS
          CALL GET_CVT_FLOWSRCE( OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,
     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!      IF( N_BYPASSES.GT.0 ) THEN
!        IF( ENTET ) THEN
!          WRITE(LU,*) "     PIPELINES (BYPASSES) :"
!        ENDIF
!        DO J = 1,N_BYPASSES
!          CALL GET_BPS_FLOWSRCE( OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,
!     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
!        ENDDO
!      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
        IF( ENTET ) THEN
          WRITE(LU,*) "     PIPELINES (TURBINES) :"
        ENDIF
        DO J = 1,N_TURBINES
          CALL GET_TBI_FLOWSRCE( OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,
     &           SMH%R,FU%R,FV%R,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_FLOWRATE
!
!======================================================================
!
!                      ***************************
                       SUBROUTINE GET_OBS_TRACRATE
!                      ***************************
!
     &( TSCEXP,NPOIN,DT,HPROP )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TEXP     |<->| EXPLICIT SOURCE TERM.
!| TIMP     |<->| IMPLICIT SOURCE TERM.
!| NPOIN    |-->| NUMBER OF NODE IN THE 2D MESH
!| DT       |-->| TIME STEP IN SECONDS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: DT
      TYPE(BIEF_OBJ), INTENT(IN)    :: HPROP
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TSCEXP
!
      INTEGER J,ITRAC
      DOUBLE PRECISION QIJ
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     CONTROL LOCATIONS ARE FIRST
!
!      IF( N_CTRLLOCS.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
!        DO J = 1,N_CTRLLOCS
!        ENDDO
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH OBSTACLES
!
      IF( N_BREACHES.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
        DO J = 1,N_BREACHES
          CALL GET_BRC_TRACRATE( OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,
     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
        DO J = 1,N_SLUICES
          CALL GET_SLU_TRACRATE( OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,
     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
        DO J = 1,N_WEIRS
          CALL GET_WEI_TRACRATE( OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,
     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
        DO J = 1,N_BRIDGES
          CALL GET_BDG_TRACRATE( OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,
     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!      IF( N_TIDALBARS.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
!        DO J = 1,N_TIDALBARS
!          CALL GET_TBA_TRACRATE( OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,
!     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
!        ENDDO
!      ENDIF
!
!      IF( N_CLOSURES.GT.0 ) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF( N_CULVERTS.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
        DO J = 1,N_CULVERTS
          CALL GET_CVT_TRACSRCE( OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,
     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!      IF( N_BYPASSES.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
!        DO J = 1,N_BYPASSES
!          CALL GET_BPS_TRACSRCE( OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,
!     &      TSCEXP,
!     &      DT,HPROP%R,NPOIN,ENTET )
!        ENDDO
!      ENDIF
!
      IF( N_TURBINES.GT.0 ) THEN
!        IF( ENTET ) THEN
!        ENDIF
        DO J = 1,N_TURBINES
          CALL GET_TBI_TRACSRCE( OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,
     &      TSCEXP,DT,HPROP%R,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_TRACRATE
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_OBS_POLYGONS
!                    ********************************
!
     &( IFIC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: IFIC
      INTEGER I,J,NP, K0,K1,K2,K3,K4,K5, N1,N2
      INTEGER NPOLY,NPOIN
      DOUBLE PRECISION DIST
!
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FIRST PASS FOR MEMORY ALLOCATION
!
      NPOLY = 0
      NPOIN = 0
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=101) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' .OR.
     &    STRING(K1:K1).EQ.':' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSING OF NPOIN ONLY
!
!     STRIP SPACES
      K5 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K1:K5), ' ') + K1-1
!     STRIP TO THE END OF THE FIRST VALUE
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     _________________________________________________________________
!     READ A HEADER LINE AND THE REST OF THE POLYGON
!
      READ(STRING(K1:K2),*) NP
      NPOLY = NPOLY + 1
      NPOIN = NPOIN + NP
      DO I = 1,NP
        READ(IFIC,*)
      ENDDO
!
      GOTO 100
!     _________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 101  CONTINUE
      REWIND(IFIC)
!     _________________________________________________________________
!     ALLOCATING MEMORY
!
      CALL ALLOBS_GEOMERTY( NPOLY,NPOIN )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SECOND PASS FOR RECORDING
!
      I = 0
      OBS_PLY%P(1) = 1
!
 200  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 200
      ELSEIF( STRING(K1:K1).EQ.'#' .OR.
     &    STRING(K1:K1).EQ.':' ) THEN
        GO TO 200
      ENDIF
!     _________________________________________________________________
!     PARSING OF ( NPOIN THICKNESS "NAME OF THE OBSTACLE" )
!
!     STRIP SPACES
      K5 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K1:K5), ' ') + K1-1
!     STRIP TO THE END OF THE FIRST VALUE
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE TO THE NEXT SPACE
      K3 =  VERIFY(STRING(K0:K5), ' ') + K0-1
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K3:K5), ' ') + K3-1
!     STRIP TO THE END OF THE FIRST VALUE
      K4 = VERIFY(STRING(K3:K0-1), ' ',BACK=.TRUE.) + K3-1
!     MOVE TO THE NEXT SPACE
      K0 = VERIFY(STRING(K0:K5), ' ') + K0-1
!     _________________________________________________________________
!     READ A HEADER LINE AND THE REST OF THE POLYGON
!
      I = I + 1
!
      READ(STRING(K1:K2),*) NP
      OBS_PLY%P(I+1) = OBS_PLY%P(I) + NP
      READ(STRING(K3:K4),*) OBS_PLY%EPAI(I)
      OBS_PLY%N(I)(1:) = STRING(K0+1:K5-1)
!
      N1 = OBS_PLY%P(I)
      N2 = OBS_PLY%P(I+1)-1
      DO J = N1,N2
        READ(IFIC,*) OBS_PLY%XPOLY(J),OBS_PLY%YPOLY(J)
      ENDDO
      DO J = N1+1,N2
        OBS_PLY%LPOLY(J) = OBS_PLY%LPOLY(J-1) + SQRT(
     &       ( OBS_PLY%XPOLY(J)-OBS_PLY%XPOLY(J-1) )**2 +
     &       ( OBS_PLY%YPOLY(J)-OBS_PLY%YPOLY(J-1) )**2 )
      ENDDO
      IF( ABS(OBS_PLY%XPOLY(N1)-OBS_PLY%XPOLY(N2)).LT.1.D-6 .AND.
     &    ABS(OBS_PLY%YPOLY(N1)-OBS_PLY%YPOLY(N2)).LT.1.D-6 ) THEN
        OBS_PLY%L(I) = -2
      ENDIF
!
      GOTO 200
!     _________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 201  CONTINUE
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_OBS_POLYGONS
!
!======================================================================
!
!
!                    ********************************
                     SUBROUTINE READ_FIC_OBS_SETTINGS
!                    ********************************
!
     &( IFIC )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(IN) :: IFIC
!
      INTEGER I,J, K0,K1,K2,K3,K4, IERR
      INTEGER I_BRC,I_SLU,I_WEI,I_BDG,I_CLS,I_TBA,
     &        I_CTR,I_PND, I_CVT,I_BPS,I_TBI,I_SWM
      CHARACTER*2500 STRING
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     /!\ INITIATE VARIABLE TO ZERO WITHIN DECLARATION ::
!
!     OBSTACLES
      N_BREACHES = 0
      I_BRC = 0
      N_SLUICES = 0
      I_SLU = 0
      N_WEIRS = 0
      I_WEI = 0
      N_BRIDGES = 0
      I_BDG = 0
      N_CLOSURES = 0
      I_CLS = 0
!      N_TIDALBARS = 0
!      I_TBA = 0
!
!     CONTROL LOCATIONS
      N_CTRLLOCS = 0
      I_CTR = 0
!     SPECIAL JUNCTIONS
!      N_CTRLJCTS has already been set
      I_SWM = 0
!     STORAGE PONDS
      N_PONDS = 0
      I_PND = 0
!
!     LINKAGES
      N_CULVERTS = 0
      I_CVT = 0
!      N_BYPASSES = 0
!      I_BPS = 0
      N_TURBINES = 0
      I_TBI = 0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
      IERR = 0
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
      CALL MAJUS(STRING)
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' .OR.
     &    STRING(K1:K1).EQ.'/' ) THEN
        GO TO 100
      ENDIF
!     _________________________________________________________________
!     PARSE SIZES OF ( KEYWORD : VALUE )
!
!     STRIP SPACES
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE COLUMN SYMBOL
      K0 =  MAX( INDEX(STRING(K1:K4), ':'),
     &           INDEX(STRING(K1:K4), '=') ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     MOVE AFTER THE COLUMN SYMBOL
      K3 = VERIFY(STRING(K0+1:K4), ' ') + K0
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
      IF( STRING(K1:K1+30).EQ.'NUMBER OF OBSTACLES DEFINED AS' ) THEN
        IF( STRING(K1+31:K2).EQ.'BREACHES' ) THEN
          READ(STRING(K3:K4),*) N_BREACHES
          ALLOCATE( OBS_BRC(N_BREACHES) )
        ELSEIF( STRING(K1+31:K2).EQ.'SLUICES' ) THEN
          READ(STRING(K3:K4),*) N_SLUICES
          ALLOCATE( OBS_SLU(N_SLUICES) )
        ELSEIF( STRING(K1+31:K2).EQ.'WEIRS' ) THEN
          READ(STRING(K3:K4),*) N_WEIRS
          ALLOCATE( OBS_WEI(N_WEIRS) )
        ELSEIF( STRING(K1+31:K2).EQ.'BRIDGES' ) THEN
          READ(STRING(K3:K4),*) N_BRIDGES
          ALLOCATE( OBS_BDG(N_BRIDGES) )
        ELSEIF( STRING(K1+31:K2).EQ.'CLOSURES' ) THEN
          READ(STRING(K3:K4),*) N_CLOSURES
          ALLOCATE( OBS_CLS(N_CLOSURES) )
!        ELSEIF( STRING(K1+31:K2).EQ.'TIDALBARS' ) THEN
!          READ(STRING(K3:K4),*) N_TIDALBARS
!          ALLOCATE( OBS_TBA(N_TIDALBARS) )
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
          WRITE(LU,*) '    COULD NOT RECOGNISE THE TYPE OF OBSTACLE :'
          WRITE(LU,*) '    ',STRING(K1:K2)
          CALL PLANTE(1)
          STOP
        ENDIF
!     _________________________________________________________________
!     READ NUMBER OF CONTROL LOCATIONS FOR MEMORY ALLOCATION
!
      ELSEIF( STRING(K1:K1+27).EQ.'NUMBER OF CONTROL LOCATIONS' ) THEN
        READ(STRING(K3:K4),*) N_CTRLLOCS
        ALLOCATE( OBS_CTR(N_CTRLLOCS) )
!     _________________________________________________________________
!     READ NUMBER OF SPECIAL JUNCTIONS FOR MEMORY ALLOCATION
!
!      ELSEIF( STRING(K1:K1+27).EQ.'NUMBER OF SPECIAL JUNCTIONS' ) THEN
!        READ(STRING(K3:K4),*) OBS_SWM%NJCTS
!        ALLOCATE( OBS_SWM%GEO(OBS_SWM%NJCTS) )
!     _________________________________________________________________
!     READ NUMBER OF STORAGE PONDS FOR MEMORY ALLOCATION
!
      ELSEIF( STRING(K1:K1+23).EQ.'NUMBER OF STORAGE PONDS' ) THEN
        READ(STRING(K3:K4),*) N_PONDS
        ALLOCATE( OBS_PND(N_PONDS) )
!     _________________________________________________________________
!     READ NUMBER OF LINKAGES FOR MEMORY ALLOCATION
!
      ELSEIF( STRING(K1:K1+29).EQ.'NUMBER OF LINKAGES DEFINED AS' ) THEN
        IF( STRING(K1+30:K2).EQ.'CULVERTS' ) THEN
          READ(STRING(K3:K4),*) N_CULVERTS
          ALLOCATE( OBS_CVT(N_CULVERTS) )
!        ELSEIF( STRING(K1+30:K2).EQ.'BYPASSES' ) THEN
!          READ(STRING(K3:K4),*) N_BYPASSES
!          ALLOCATE( OBS_BPS(N_BYPASSES) )
        ELSEIF( STRING(K1+30:K2).EQ.'TURBINES' ) THEN
          READ(STRING(K3:K4),*) N_TURBINES
          ALLOCATE( OBS_TBI(N_TURBINES) )
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
          WRITE(LU,*) '    COULD NOT RECOGNISE THE TYPE OF THIS'
          WRITE(LU,*) '    LINKAGE: ',STRING(K1:K2)
          CALL PLANTE(1)
          STOP
        ENDIF
!
!     _________________________________________________________________
!     READ NAME OF OBSTACLES AS THE START OF THE BLOCK
!
      ELSEIF( STRING(K1:K1+11).EQ.'NAME OF THE' ) THEN
!
        IF( STRING(K1+12:K2).EQ.'BREACH' ) THEN
          IF( N_BREACHES.EQ.0 .OR. I_BRC.GT.N_BREACHES ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_BRC = I_BRC + 1
          OBS_BRC(I_BRC)%GEO%OID = 0
          OBS_BRC(I_BRC)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_BRC(I_BRC)%GEO%NAME ) THEN
              OBS_BRC(I_BRC)%GEO%OID = I
              OBS_BRC(I_BRC)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_BRC(I_BRC)%GEO%OID.EQ.0 ) GOTO 502
          OBS_BRC(I_BRC)%GEO%OBJ = I_BRC
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BRC_SETTINGS(IFIC,I_BRC,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'SLUICE' ) THEN
          IF( N_SLUICES.EQ.0 .OR. I_SLU.GT.N_SLUICES ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_SLU = I_SLU + 1
          OBS_SLU(I_SLU)%GEO%OID = 0
          OBS_SLU(I_SLU)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_SLU(I_SLU)%GEO%NAME ) THEN
              OBS_SLU(I_SLU)%GEO%OID = I
              OBS_SLU(I_SLU)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_SLU(I_SLU)%GEO%OID .EQ. 0 ) GOTO 502
          OBS_SLU(I_SLU)%GEO%OBJ = I_SLU
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_SLU_SETTINGS(IFIC,I_SLU,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'WEIR' ) THEN
          IF( N_WEIRS.EQ.0 .OR. I_WEI.GT.N_WEIRS ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_WEI = I_WEI + 1
          OBS_WEI(I_WEI)%GEO%OID = 0
          OBS_WEI(I_WEI)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_WEI(I_WEI)%GEO%NAME ) THEN
              OBS_WEI(I_WEI)%GEO%OID = I
              OBS_WEI(I_WEI)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_WEI(I_WEI)%GEO%OID .EQ. 0 ) GOTO 502
          OBS_WEI(I_WEI)%GEO%OBJ = I_WEI
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_WEI_SETTINGS(IFIC,I_WEI,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'BRIDGE' ) THEN
          IF( N_BRIDGES.EQ.0 .OR. I_BDG.GT.N_BRIDGES ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_BDG = I_BDG + 1
          OBS_BDG(I_BDG)%GEO%OID = 0
          OBS_BDG(I_BDG)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_BDG(I_BDG)%GEO%NAME ) THEN
              OBS_BDG(I_BDG)%GEO%OID = I
              OBS_BDG(I_BDG)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_BDG(I_BDG)%GEO%OID .EQ. 0 ) GOTO 502
          OBS_BDG(I_BDG)%GEO%OBJ = I_BDG
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BDG_SETTINGS(IFIC,I_BDG,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'CLOSURE' ) THEN
          IF( N_CLOSURES.EQ.0 .OR. I_CLS.GT.N_CLOSURES ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_CLS = I_CLS + 1
          OBS_CLS(I_CLS)%GEO%OID = 0
          OBS_CLS(I_CLS)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_CLS(I_CLS)%GEO%NAME ) THEN
              OBS_CLS(I_CLS)%GEO%OID = I
              OBS_CLS(I_CLS)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
            ENDIF
          ENDDO
          IF( OBS_CLS(I_CLS)%GEO%OID .EQ. 0 ) GOTO 502
          OBS_CLS(I_CLS)%GEO%OBJ = I_CLS
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CLS_SETTINGS(IFIC,I_CLS,IERR)
!
!        ELSEIF( STRING(K1+12:K2).EQ.'TIDALBAR' ) THEN
!          IF( N_TIDALBARS.EQ.0 .OR. I_TBA.GT.N_TIDALBARS ) GOTO 501
!          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
!          I_TBA = I_TBA + 1
!          OBS_TBA(I_TBA)%GEO%OID = 0
!          OBS_TBA(I_TBA)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I = 1,OBS_PLY%NPOLY
!            IF( OBS_PLY%N(I).EQ.OBS_TBA(I_TBA)%GEO%NAME ) THEN
!              OBS_TBA(I_TBA)%GEO%OID = I
!              OBS_TBA(I_TBA)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
!            ENDIF
!          ENDDO
!          IF( OBS_TBA(I_TBA)%GEO%OID .EQ. 0 ) GOTO 502
!          OBS_TBA(I_TBA)%GEO%OBJ = I_TBA
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_TBA_SETTINGS(IFIC,I_TBA,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'CONTROL LOCATION' ) THEN
          IF( N_CTRLLOCS.EQ.0 .OR. I_CTR.GT.N_CTRLLOCS ) GOTO 501
          I_CTR = I_CTR + 1
          OBS_CTR(I_CTR)%GEO%OID = I_CTR
          OBS_CTR(I_CTR)%GEO%OBJ = I_CTR
          OBS_CTR(I_CTR)%GEO%NAME(1:) = STRING(K3:K4)
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CTR_SETTINGS(IFIC,I_CTR,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'SPECIAL JUNCTION' ) THEN
          I_SWM = FIND_IN_SWMM_NAMES( STRING(K3:K4) )
!         READ SPECIFIC PARAMETERS FOR THIS JUNCTION
          CALL READ_FIC_SWM_SETTINGS(IFIC,I_SWM,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'POND' ) THEN
          IF( N_PONDS.EQ.0 .OR. I_PND.GT.N_PONDS ) GOTO 501
          I_PND = I_PND + 1
          OBS_PND(I_PND)%OID = 0
          OBS_PND(I_PND)%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE IF ANY
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_PND(I_PND)%NAME ) THEN
              OBS_PND(I_PND)%OID = I
            ENDIF
          ENDDO
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_PND_SETTINGS(IFIC,I_PND,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'CULVERT' ) THEN
          IF( N_CULVERTS.EQ.0 .OR. I_CVT.GT.N_CULVERTS ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_CVT = I_CVT + 1
          OBS_CVT(I_CVT)%GEO%OID = 0
          OBS_CVT(I_CVT)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_CVT(I_CVT)%GEO%NAME ) THEN
              OBS_CVT(I_CVT)%GEO%OID = I
              OBS_CVT(I_CVT)%GEO%LINKS%LID = I
              OBS_CVT(I_CVT)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_CVT(I_CVT)%GEO%OID .EQ. 0 ) GOTO 502
          OBS_CVT(I_CVT)%GEO%OBJ = I_CVT
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CVT_SETTINGS(IFIC,I_CVT,IERR)
!
!        ELSEIF( STRING(K1+12:K2).EQ.'BYPASS' ) THEN
!          IF( N_BYPASSES.EQ.0 .OR. I_BPS.GT.N_BYPASSES ) GOTO 501
!          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
!          I_BPS = I_BPS + 1
!          OBS_BPS(I_BPS)%GEO%OID = 0
!          OBS_BPS(I_BPS)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I = 1,OBS_PLY%NPOLY
!            IF( OBS_PLY%N(I).EQ.OBS_BPS(I_BPS)%GEO%NAME ) THEN
!              OBS_BPS(I_BPS)%GEO%OID = I
!              OBS_BPS(I_BPS)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
!            ENDIF
!          ENDDO
!          IF( OBS_BPS(I_BPS)%GEO%OID .EQ. 0 ) GOTO 502
!          OBS_BPS(I_BPS)%GEO%OBJ = I_BPS
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BPS_SETTINGS(IFIC,I_BPS,IERR)
!
        ELSEIF( STRING(K1+12:K2).EQ.'TURBINE' ) THEN
          IF( N_TURBINES.EQ.0 .OR. I_TBI.GT.N_TURBINES ) GOTO 501
          IF( OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0 ) GOTO 504
          I_TBI = I_TBI + 1
          OBS_TBI(I_TBI)%GEO%OID = 0
          OBS_TBI(I_TBI)%GEO%NAME(1:) = STRING(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I = 1,OBS_PLY%NPOLY
            IF( OBS_PLY%N(I).EQ.OBS_TBI(I_TBI)%GEO%NAME ) THEN
              OBS_TBI(I_TBI)%GEO%OID = I
              OBS_TBI(I_TBI)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF( OBS_PLY%L(I).NE.1 ) GOTO 503
            ENDIF
          ENDDO
          IF( OBS_TBI(I_TBI)%GEO%OID .EQ. 0 ) GOTO 502
          OBS_TBI(I_TBI)%GEO%OBJ = I_TBI
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_TBI_SETTINGS(IFIC,I_TBI,IERR)
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
          WRITE(LU,*) '    COULD NOT RECOGNISE THE NAME OF THIS'
          WRITE(LU,*) '    OBSTACLE: ',STRING(K1:K2)
          CALL PLANTE(1)
          STOP
        ENDIF
      ELSE
        RETURN
      ENDIF
!
      IF( IERR.LT.0 ) THEN
        GOTO 201
      ENDIF
      GOTO 100
!
 501  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    DEFINITION OF AN OBSTACLE FOUND WITH'
      WRITE(LU,*) '    INSUFFICIENT NUMBERS SET FOR ',STRING(K1+12:K2)
      CALL PLANTE(1)
      STOP
 502  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    MISSING POLYGON FOR ',STRING(K3:K4)
      CALL PLANTE(1)
      STOP
 503  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    A CLOSED POLYGON CANNOT BE USED AS SUPPORT'
      WRITE(LU,*) '    TO AN OBSTACLE OF TYPE ',STRING(K1+12:K2)
      CALL PLANTE(1)
      STOP
 504  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
      WRITE(LU,*) '    DEFINITION OF AN OBSTACLE FOUND WITHOUT ITS'
      WRITE(LU,*) '    ASSOCIATED POLYGON: ',STRING(K1:K2)
      CALL PLANTE(1)
      STOP
!
!     _________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 201  CONTINUE
!     _________________________________________________________________
!     REMAINING CHECKS IN ONE BUNDLE ...
!
      IF( I_BRC.NE.N_BREACHES .OR.
     &    I_SLU.NE.N_SLUICES .OR.
     &    I_WEI.NE.N_WEIRS .OR.
     &    I_BDG.NE.N_BRIDGES .OR.
     &    I_CLS.NE.N_CLOSURES .OR.
!     &    I_TBA.NE.N_TIDALBARS .OR.
     &    I_CTR.NE.N_CTRLLOCS .OR.
     &    I_PND.NE.N_PONDS .OR.
     &    I_CVT.NE.N_CULVERTS .OR.
!     &    I_BPS.NE.N_BYPASSES .OR.
     &    I_TBI.NE.N_TURBINES ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
        WRITE(LU,*) '    NOT ENOUGH OBSTACLE FOUND FOR WHAT WAS'
        WRITE(LU,*) '    DECLARED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_GEOMETRY
!                       ***************************
!
     &( NOBSCE,MESH )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!| NOBSCE         |-->| NUMBER OF SOURCES/SINKS RELATED TO OBSTACLES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER, INTENT(INOUT) :: NOBSCE
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
      INTEGER J
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     MASKS PONDS FIRST
!
      IF( N_PONDS.GT.0 ) THEN
        DO J = 1,N_PONDS
          IF( OBS_PND(J)%OID.NE.0 ) THEN
            CALL SET_OBS_PONDSWAY( OBS_PND(J)%OID,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
            CALL SET_OBS_BLOCKAGE( MESH%NELEM,
     &        OBS_PND(J)%NELMSK,OBS_PND(J)%IEMSK )
          ENDIF
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
          CALL SET_OBS_SIDESWAY( OBS_BRC(J)%GEO,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_OBS_BLOCKAGE( MESH%NELEM,
     &      OBS_BRC(J)%GEO%NELMSK,OBS_BRC(J)%GEO%IEMSK )
          CALL SET_OBS_SURROUND( OBS_BRC(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_BRC(J)%GEO%NUNIQS
          CALL SET_OBS_COUPLING( OBS_BRC(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          CALL SET_OBS_SIDESWAY( OBS_SLU(J)%GEO,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_OBS_BLOCKAGE( MESH%NELEM,
     &      OBS_SLU(J)%GEO%NELMSK,OBS_SLU(J)%GEO%IEMSK )
          CALL SET_OBS_SURROUND( OBS_SLU(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_SLU(J)%GEO%NUNIQS
          CALL SET_OBS_COUPLING( OBS_SLU(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          CALL SET_OBS_SIDESWAY( OBS_WEI(J)%GEO,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_OBS_BLOCKAGE( MESH%NELEM,
     &      OBS_WEI(J)%GEO%NELMSK,OBS_WEI(J)%GEO%IEMSK )
          CALL SET_OBS_SURROUND( OBS_WEI(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_WEI(J)%GEO%NUNIQS
          CALL SET_OBS_COUPLING( OBS_WEI(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          CALL SET_OBS_SIDESWAY( OBS_BDG(J)%GEO,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_OBS_BLOCKAGE( MESH%NELEM,
     &      OBS_BDG(J)%GEO%NELMSK,OBS_BDG(J)%GEO%IEMSK )
          CALL SET_OBS_SURROUND( OBS_BDG(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_BDG(J)%GEO%NUNIQS
          CALL SET_OBS_COUPLING( OBS_BDG(J)%GEO )
        ENDDO
      ENDIF
!
      IF( N_CLOSURES.GT.0 ) THEN
        DO J = 1,N_CLOSURES
!         POLYLINE
!!          IF( OBS_PLY%L(OBS_CLS(J)%GEO%OID).EQ.1 ) THEN
            CALL SET_OBS_SIDESWAY( OBS_CLS(J)%GEO,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
            CALL SET_OBS_BLOCKAGE( MESH%NELEM,
     &        OBS_CLS(J)%GEO%NELMSK,OBS_CLS(J)%GEO%IEMSK )
!           NO NEED FOR SURROUND SOUNDINGS OF A CLOSURE
!           NO NEED FOR COUPLING THROUGH A CLOSURE
!           NO NEED FOR ALLOCATING VARIABLES
!         POLYGONE
!!          ELSEIF( OBS_PLY%L(OBS_CLS(J)%GEO%OID).EQ.2 ) THEN
!!          ENDIF
        ENDDO
      ENDIF
!
!      IF( N_TIDALBARS.GT.0 ) THEN
!        DO J = 1,N_TIDALBARS
!          CALL SET_OBS_SIDESWAY( OBS_TBA(J)%GEO,
!     &        MESH,MESH%IKLE%I,MESH%NELMAX )
!          CALL SET_OBS_BLOCKAGE( MESH%NELEM,
!     &      OBS_TBA(J)%GEO%NELMSK,OBS_TBA(J)%GEO%IEMSK )
!          CALL SET_OBS_SURROUND( OBS_TBA(J)%GEO, MESH )
!          NOBSCE = NOBSCE + OBS_TBA(J)%GEO%NUNIQS
!          CALL SET_OBS_COUPLING( OBS_TBA(J)%GEO )
!        ENDDO
!      ENDIF
!
      IF( N_CTRLLOCS.GT.0 ) THEN
        DO J = 1,N_CTRLLOCS
          CALL SET_CTR_LOCATION( OBS_CTR(J)%GEO%CTRLS,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_CTR_SURROUND( OBS_CTR(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_CTR(J)%GEO%NUNIQS
        ENDDO
      ENDIF
!
      IF( N_CTRLJCTS.GT.0 ) THEN
        DO J = 1,N_CTRLJCTS
          CALL SET_CTR_LOCATION( OBS_SWM(J)%GEO%CTRLS,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_CTR_SURROUND( OBS_SWM(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_SWM(J)%GEO%NUNIQS
        ENDDO
      ENDIF
!
      IF( N_CULVERTS.GT.0 ) THEN
        DO J = 1,N_CULVERTS
          CALL SET_LNK_RELATION( OBS_CVT(J)%GEO%LINKS,
     &        MESH,MESH%IKLE%I,MESH%NELMAX )
          CALL SET_LNK_SURROUND( OBS_CVT(J)%GEO, MESH )
          NOBSCE = NOBSCE + OBS_CVT(J)%GEO%NUNIQS
        ENDDO
      ENDIF
!
!      IF( N_BYPASSES.GT.0 ) THEN
!        DO J = 1,N_BYPASSES
!          CALL SET_LNK_RELATION( OBS_BPS(J)%GEO%LINKS, MESH )
!          CALL SET_LNK_SURROUND( OBS_BPS(J)%GEO, MESH )
!          NOBSCE = NOBSCE + OBS_BPS(J)%GEO%NUNIQS
!        ENDDO
!      ENDIF
!
!      IF( N_TURBINES.GT.0 ) THEN
!        DO J = 1,N_TURBINES
!          CALL SET_LNK_RELATION( OBS_TBI(J)%GEO%LINKS, MESH )
!          CALL SET_LNK_SURROUND( OBS_TBI(J)%GEO, MESH )
!          NOBSCE = NOBSCE + OBS_TBI(J)%GEO%NUNIQS
!        ENDDO
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     AQUIRE INFO FROM LUOTS AND LUOHY
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_GEOMETRY
!
!======================================================================
!
!                    ********************************
                     SUBROUTINE READ_FIC_OBS_CONTROLS
!                    ********************************
!
     &( IFIC,F )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      INTEGER,                INTENT(IN) :: IFIC
      TYPE(OBS_FILECTRLS), INTENT(INOUT) :: F
!
      INTEGER I,J, K0,K1,K2,K3,K4, IERR
      CHARACTER*2500 STRING
      DOUBLE PRECISION ALPHA
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IF( .NOT.F%DEJA ) THEN
!
      F%NCOL = 0
      F%NROW = 0
      F%IFIC = IFIC ! FOR THE FUN OF IT
      F%DEJA = .TRUE.
!
!     _________________________________________________________________
!     COUNT COLUMNS AND ROWS FOR MEMORY ALLOCATION
      IERR = 0
 100  CONTINUE
      READ(IFIC,'(A)',END=103) STRING
      CALL MAJUS(STRING)
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 100
      ENDIF
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     _________________________________________________________________
!     PARSE NUMBER OF COLUMN HEADINGS
 101  CONTINUE
!     MOVE TO THE NEXT COLUMN
      K0 =  MAX( INDEX(STRING(K1:K4+2), ' '),
     &           INDEX(STRING(K1:K4+2), CHAR(9)) ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K1 = VERIFY(STRING(K0:K4), ' ') + K0-1
      F%NCOL = F%NCOL + 1
      IF( K1.LT.K4 ) GOTO 101
!     _________________________________________________________________
!     DUMMY READ OF UNITS
      READ(IFIC,'(A)',END=103) STRING
!     _________________________________________________________________
!     PARSE NUMBER OF LINES
 102  CONTINUE
      READ(IFIC,'(A)',END=103) STRING
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 102
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 102
      ENDIF
      F%NROW = F%NROW + 1
!
      GOTO 102
 103  CONTINUE
      IF( F%NROW.LE.1 ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_CONTROLS'
        WRITE(LU,*) '    DEFINITION OF A TIME PROFILE REQUIRES'
        WRITE(LU,*) '    AT LEAST TWO TIME FRAMES '
        CALL PLANTE(1)
        STOP
      ENDIF
!     _________________________________________________________________
!     ALLOCATE
      F%NCOL = F%NCOL - 1
      ALLOCATE( F%CHOIX(F%NCOL) )
      ALLOCATE( F%DRIVE(F%NROW) )
      F%DRIVE = 0.D0
      ALLOCATE( F%VALUES(F%NCOL,F%NROW) )
      F%VALUES = 0.D0
!
      REWIND(IFIC)
!     _________________________________________________________________
!     READ CHOIX
      IERR = 0
 200  CONTINUE
      READ(IFIC,'(A)',END=203) STRING
      CALL MAJUS(STRING)
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 200
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 200
      ENDIF
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     _________________________________________________________________
!     PARSE EADINGS INTO CHOIX
      I = 0
!     IGNORE THE TIME
      K0 =  MAX( INDEX(STRING(K1:K4+2), ' '),
     &           INDEX(STRING(K1:K4+2), CHAR(9)) ) + K1-1
      K2 = VERIFY(STRING(K0:K4), ' ') + K0-1
 201  CONTINUE
      K1 = K2
!     MOVE TO THE NEXT COLUMN
      K0 =  MAX( INDEX(STRING(K1:K4+2), ' '),
     &           INDEX(STRING(K1:K4+2), CHAR(9)) ) + K1-1
!     STRIP TO THE END OF THE FIRST KEYWORD
      K2 = VERIFY(STRING(K0:K4), ' ') + K0-1
      I = I + 1
      F%CHOIX(I)(1:) = STRING(K1:K0-1)
      IF( K2.LT.K4 ) GOTO 201
!     _________________________________________________________________
!     DUMMY READ OF UNITS
      READ(IFIC,'(A)',END=203) STRING
!     _________________________________________________________________
!     PARSE NUMBER OF LINES HEADINGS
      J = 0
 202  CONTINUE
      READ(IFIC,'(A)',END=203) STRING
!     _________________________________________________________________
!     SKIP BLANCK LINE AND COMMENTS STARTING WITH '#'
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 202
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
        GO TO 202
      ENDIF
      K4 = VERIFY(STRING, ' ', BACK=.TRUE.)
      J = J + 1
      READ(STRING(K1:K4),*) F%DRIVE(J),( F%VALUES(I,J), I=1,F%NCOL )
!
      GOTO 202
 203  CONTINUE
      F%IDR = 1
!
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_OBS_CONTROLS
!
!======================================================================
!
!                      ***************************
                       SUBROUTINE GET_OBS_CONTROLS
!                      ***************************
!
     &( V,WHAT,DR,F )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      CHARACTER(LEN=9),       INTENT(IN) :: WHAT
      DOUBLE PRECISION,       INTENT(IN) :: DR
      DOUBLE PRECISION,       INTENT(INOUT) :: V
      TYPE(OBS_FILECTRLS), INTENT(INOUT) :: F
!
      INTEGER I,J, K0,K1,K2,K3,K4, IERR
      CHARACTER*2500 STRING
      DOUBLE PRECISION ALPHA
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     _________________________________________________________________
!     LOOKING FOR MORE TIME
 300  CONTINUE
      IF( DR.GE.F%DRIVE(F%IDR) .AND. DR.LT.F%DRIVE(F%IDR+1) ) GOTO 301
      F%IDR = F%IDR + 1
      GOTO 300
 301  CONTINUE
      ALPHA = ( DR-F%DRIVE(F%IDR) )
     &  / ( F%DRIVE(F%IDR)-F%DRIVE(F%IDR+1) )
!
!     _________________________________________________________________
!     LOOKING FOR MORE CHOICES
      I = 0
      DO J = 1,F%NCOL
        IF( WHAT(1:9).EQ.F%CHOIX(J)(1:9) ) I = J
      ENDDO
      IF( I.EQ.0 ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE GET_OBS_CONTROLS'
        WRITE(LU,*) '    COULD NOT FIND THE COLUMN HEADING ',WHAT(1:9)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     _________________________________________________________________
!     INTERPOLATING VALUES
      V = (1.D0-ALPHA)*F%VALUES(I,F%IDR) + ALPHA*F%VALUES(I,F%IDR+1)
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_CONTROLS
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_OBS_BLOCKAGE
!                       ***************************
!
     &( BLOCKAGE,NELEM,AT,LT )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| NPOIN         |-->| NUMBER OF NODE IN THE 2D MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NELEM,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
      DOUBLE PRECISION, INTENT(INOUT) :: BLOCKAGE(NELEM)
!
      INTEGER J,I,IELEM,OJ
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
      IF( N_BREACHES.GT.0 ) THEN
        DO J = 1,N_BREACHES
          OJ = OBS_BRC(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_BRC(J)%GEO%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_SLUICES.GT.0 ) THEN
        DO J = 1,N_SLUICES
          OJ = OBS_SLU(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_SLU(J)%GEO%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_WEIRS.GT.0 ) THEN
        DO J = 1,N_WEIRS
          OJ = OBS_WEI(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_WEI(J)%GEO%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_BRIDGES.GT.0 ) THEN
        DO J = 1,N_BRIDGES
          OJ = OBS_BDG(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
            DO I = 1,OJ
              IELEM = OBS_BDG(J)%GEO%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_CLOSURES.GT.0 ) THEN
        DO J = 1,N_CLOSURES
          OJ = OBS_CLS(J)%GEO%NELMSK
          IF( OJ.GT.0 ) THEN
!           USE OF MASKOB
            IF( OBS_CLS(J)%GEO%OMSK.EQ.1 ) THEN
              DO I = 1,OJ
                IELEM = OBS_CLS(J)%GEO%IEMSK(I)
                BLOCKAGE(IELEM) = 0.D0
              ENDDO
!           USE OF POROS
            ELSEIF( OBS_CLS(J)%GEO%OMSK.EQ.2 ) THEN
              DO I = 1,OJ
                IELEM = OBS_CLS(J)%GEO%IEMSK(I)
                BLOCKAGE(IELEM) = OBS_CLS(J)%POBS
              ENDDO
            ENDIF
          ENDIF
        ENDDO
      ENDIF
!
      IF( N_PONDS.GT.0 ) THEN
        DO J = 1,N_PONDS
          OJ = OBS_PND(J)%NELMSK
          IF( OJ.GT.0 ) THEN
!           USE OF MASKOB
            DO I = 1,OJ
              IELEM = OBS_PND(J)%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
!      IF( N_TIDALBARS.GT.0 ) THEN
!        DO J = 1,N_TIDALBARS
!          OJ = OBS_TBA(J)%GEO%NELMSK
!          IF( OJ.GT.0 ) THEN
!            DO I = 1,OJ
!              IELEM = OBS_TBA(J)%GEO%IEMSK(I)
!              BLOCKAGE(IELEM) = 0.D0
!            ENDDO
!          ENDIF
!        ENDDO
!      ENDIF
!
!     NO BLOCKAGES FOR THE CONTROL LOCATIONS AND THE LINKAGES
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_BLOCKAGE
!
!======================================================================
!
!                   ******************************
                    SUBROUTINE WRT_OBS_INFORMATION
!                   ******************************
!
     &( )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,K,L,M, PU,PD
      LOGICAL FOUND
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      IF( ENTET ) THEN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     WRITE the i2s STRUCTURE OF THE OBSTACLE (PAIRS)
!
      IF( N_WEIRS.GT.0 ) THEN
        WRITE(LU,*) "###################################"
        WRITE(LU,*) ":FileType i2s  ASCII  EnSim 1.0"
        WRITE(LU,*) ":EndHeader"
!
        DO J = 1,N_WEIRS
!
        DO I = 1,OBS_WEI(J)%GEO%NPAIRS
          PU = OBS_WEI(J)%GEO%PAIRS(I)%PU
          PD = OBS_WEI(J)%GEO%PAIRS(I)%PD
          IF( ABS(OBS_WEI(J)%GEO%PAIRS(I)%WAVE).EQ.1 ) THEN
      WRITE(LU,*) 2,OBS_WEI(J)%GEO%PAIRS(I)%WAVE,J
      WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(PU),OBS_WEI(J)%GEO%YPOIN(PU)
      WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(PD),OBS_WEI(J)%GEO%YPOIN(PD)
          ENDIF
        ENDDO
!
        ENDDO
      ENDIF
!     _________________________________________________________________
!     WRITE the xyz STRUCTURE OF THE OBSTACLE
!
      IF( N_WEIRS.GT.0 ) THEN
        WRITE(LU,*) "###################################"
        DO J = 1,N_WEIRS
!
        DO I = 1,OBS_WEI(J)%GEO%NPOIN
          WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(I),OBS_WEI(J)%GEO%YPOIN(I),
     &      OBS_WEI(J)%GEO%WAVES(I)
        ENDDO
!
        ENDDO
      ENDIF
!     _________________________________________________________________
!     WRITE the t3v STRUCTURE OF THE OBSTACLE
!
      IF( N_WEIRS.GT.0 ) THEN
        WRITE(LU,*) "###################################"
        WRITE(LU,*) ":FileType t3v  ASCII  EnSim 1.0"
        K = 0
        DO J = 1,N_WEIRS
          K = K + OBS_WEI(J)%GEO%NPOIN
        ENDDO
        WRITE(LU,*) ":NodeCount ",K
        WRITE(LU,*) ":ElementCount 1"
        WRITE(LU,*) ":ElementType  T3"
        WRITE(LU,*) ":EndHeader"
        DO J = 1,N_WEIRS
!
        DO I = 1,OBS_WEI(J)%GEO%NPOIN
          WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(I),OBS_WEI(J)%GEO%YPOIN(I),
     &      OBS_WEI(J)%GEO%SOURCX(I),OBS_WEI(J)%GEO%SOURCY(I)
        ENDDO
!
        ENDDO
        WRITE(LU,*) "1 2 3"
      ENDIF
!     _________________________________________________________________
!     WRITE the i2s STRUCTURE OF THE OBSTACLE (MATES)
!
      IF( N_WEIRS.GT.0 ) THEN
        FOUND = .FALSE.
        DO J = 1,N_WEIRS
          FOUND = FOUND .OR. ( OBS_WEI(J)%GEO%NMATES.GT.0 )
        ENDDO
        IF( FOUND ) THEN
        WRITE(LU,*) "###################################"
        WRITE(LU,*) ":FileType i2s  ASCII  EnSim 1.0"
        WRITE(LU,*) ":EndHeader"
!
        DO J = 1,N_WEIRS
!
        DO I = 1,OBS_WEI(J)%GEO%NMATES
          IF( OBS_WEI(J)%GEO%MATES(I)%DIMS.GT.0 ) THEN
            DO K = 1,OBS_WEI(J)%GEO%MATES(I)%DIMS
              L = OBS_WEI(J)%GEO%MATES(I)%PM
              M = OBS_WEI(J)%GEO%MATES(I)%S(K)
      WRITE(LU,*) 2,L
      WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(L),OBS_WEI(J)%GEO%YPOIN(L)
      WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(M),OBS_WEI(J)%GEO%YPOIN(M)
            ENDDO
          ENDIF
        ENDDO
!
        ENDDO
!
      ENDIF
      ENDIF
!     _________________________________________________________________
!     WRITE the i2s STRUCTURE OF THE CONTROL LOCATION (MATES)
!
      IF( N_CTRLLOCS.GT.0 ) THEN
        FOUND = .FALSE.
        DO J = 1,N_CTRLLOCS
          FOUND = FOUND .OR. ( OBS_CTR(J)%GEO%MATES(1)%DIMS.GT.0 )
        ENDDO
        IF( FOUND ) THEN
        WRITE(LU,*) "###################################"
        WRITE(LU,*) ":FileType i2s  ASCII  EnSim 1.0"
        WRITE(LU,*) ":EndHeader"
!
        DO J = 1,N_CTRLLOCS
!
        I = OBS_CTR(J)%GEO%CTRLS%PC
        IF( I.GT.0 ) THEN
          IF( OBS_CTR(J)%GEO%MATES(1)%DIMS.GT.0 ) THEN
            DO K = 1,OBS_CTR(J)%GEO%MATES(1)%DIMS
              M = OBS_CTR(J)%GEO%MATES(1)%S(K)
      WRITE(LU,*) 2,0
      WRITE(LU,*) OBS_CTR(J)%GEO%XPOIN(I),OBS_CTR(J)%GEO%YPOIN(I)
      WRITE(LU,*) OBS_CTR(J)%GEO%XPOIN(M),OBS_CTR(J)%GEO%YPOIN(M)
            ENDDO
          ENDIF
        ENDIF
!
        ENDDO
!
      ENDIF
      ENDIF
!
!      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE WRT_OBS_INFORMATION
!
!======================================================================
!
      END MODULE OBSTACLES
