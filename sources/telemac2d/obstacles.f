!                         ****************
                          MODULE OBSTACLES
!                         ****************
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Module containing all subroutines to deal with the specifics
!+        of obstacles defined as masked or porous areas through which
!+        fluxes are computed or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!+        This work is inspired from work done at HR Wallingford
!+        by M.S. TURNBULL together with the author S.E. BOURBAN
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        26/04/2023
!+        V9P1
!+        Correction to OBSTACLES to work on a shared dataset
!+        across all processors.
!+        Restructuration of where is what
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        20/06/2023
!+        V9P1
!+        Adding control locations and linkages
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        13/07/2023
!+        V9P1
!+        Adding tracers amongst variables transported and allowing
!+        the geometry file of ostacle the geometry file of ostacle
!+        to define the reference height of the obstacle
!+        (crest heigth, angle?, orifice heights, etc.)
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P1
!+        Extending the use of obstacles from 2D to 3D.
!
!details
!+
!+        TODO : Factorise the GEO/VAR where possible
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE OBS_POND
      USE OBS_GEOMETRY, ONLY : OBS_PLY,ALLOBS_GEOMETRY,
     &  SET_OBS_SIDESWAY,SET_CTR_LOCATION,SET_LNK_RELATION,
     &  SET_OBS_PONDSWAY,SET_OBS_BLOCKAGE,SET_OBS_COUPLING,
     &  SET_OBS_SURROUND,SET_CTR_SURROUND,SET_LNK_SURROUND,
     &  SET_OBJ_VARIABLE,SET_OBJ_PROPERTY
!      USE OBS_BREACH
!      USE OBS_SLUICE
      USE OBS_WEIR
!      USE OBS_BRIDGE
      USE OBS_CLOSURE
!      USE OBS_TURBINE
      USE OBS_CULVERT
      USE OBS_CTRLLOC
#if defined HAVE_SWMM
      USE INTERFACE_SWMM
#endif
      USE OBS_SWMM
      USE OBS_MASCARET
!
      IMPLICIT NONE
!
      DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: SUMQ
!
      PRIVATE
      PUBLIC :: READ_FIC_OBS_SETTINGS,READ_FIC_OBS_POLYGONS,
     &          SET_OBS_GEOMETRY,SET_OBS_VARIABLE,GET_OBS_VARIABLE,
     &          GET_OBS_BLOCKAGE,GET_OBS_FLOWRATE,GET_OBS_TRACRATE,
     &          WRT_OBS_INFORMATION,SET_OBS_PROPERTY,SET_OBS_BEARINGS
!
!=======================================================================
!
      CONTAINS
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_VARIABLE
!                       ***************************
!
     &( DT,H,U,V,T,Z,M )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Copy the values of the local TELEMAC variables
!+        onto the obstacles.
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| H   |-->| WATER DEPTH (DEFINED ON THE LOCAL TELEMAC MESH)
!| U   |-->| U-VELOCITY COMPONENT
!| V   |-->| V-VELOCITY COMPONENT
!| T   |-->| TRACERS
!| Z   |-->| BED LEVEL IN 2D AND Z PLANES IN 3D ( Z(1)=ZF )
!| M   |-->| MASSES / VOLUMES IN 3D
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)  :: DT
      TYPE(BIEF_OBJ), INTENT(IN)    :: H,Z,U,V,T,M
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER J
      DOUBLE PRECISION ET
!
!-----------------------------------------------------------------------
!
!     BOTH TYPES OF CONTROL LOCATIONS ARE FIRST
!
      IF(N_CTRLLOCS.GT.0) THEN
        DO J=1,N_CTRLLOCS
          CALL SET_OBJ_VARIABLE(OBS_CTR(J)%GEO,OBS_CTR(J)%VAR,H,U,V,T,Z,
     &                          M)
        ENDDO
      ENDIF
!
      IF(N_CTRLJCTS.GT.0) THEN
        DO J=1,N_CTRLJCTS
          IF(OBS_SWM(J)%GEO%CTRLS%PC.GT.0) THEN
            CALL SET_OBJ_VARIABLE(OBS_SWM(J)%GEO,OBS_SWM(J)%VAR,
     &        H,U,V,T,Z,M  )
          ENDIF
        ENDDO
#if defined HAVE_SWMM
        IF(IPID.EQ.0) THEN
          CALL SET_TIMESTEPS(DT)
          CALL SWMM_STEP(ET)
        ENDIF
#endif
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     STORAGE PONDS ARE SET THROUGH GET_PND_VARIABLE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH OBSTACLES
!
!      IF(N_BREACHES.GT.0) THEN
!        DO J=1,N_BREACHES
!          CALL SET_OBJ_VARIABLE(OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,H,U,V,T,Z,
!     &                          M)
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        DO J=1,N_SLUICES
!          CALL SET_OBJ_VARIABLE(OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,H,U,V,T,Z,
!     &                          M)
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
        DO J=1,N_WEIRS
          CALL SET_OBJ_VARIABLE(OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,H,U,V,T,Z,
     &                          M)
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        DO J=1,N_BRIDGES
!          CALL SET_OBJ_VARIABLE(OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,H,U,V,T,Z,
!     &                          M)
!        ENDDO
!      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!        DO J=1,N_TIDALBARS
!          CALL SET_OBJ_VARIABLE(OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,H,U,V,T,Z,
!     &                          M)
!        ENDDO
!      ENDIF
!
!      IF(N_CLOSURES.GT.0) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF(N_CULVERTS.GT.0) THEN
        DO J=1,N_CULVERTS
          CALL SET_OBJ_VARIABLE(OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,H,U,V,T,Z,
     &                          M)
        ENDDO
      ENDIF
!
!      IF(N_BYPASSES.GT.0) THEN
!        DO J=1,N_BYPASSES
!          CALL SET_OBJ_VARIABLE(OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,H,U,V,T,Z,
!     &                          M)
!        ENDDO
!      ENDIF
!
!      IF(N_TURBINES.GT.0) THEN
!        DO J=1,N_TURBINES
!          CALL SET_OBJ_VARIABLE(OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,H,U,V,T,Z,
!     &                          M)
!        ENDDO
!      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_VARIABLE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_PROPERTY
!                       ***************************
!
     &( SURF,MESH,NPLAN,NTRAC,OPTOBS,SPHERI )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Finalise the setup and the connections to PONDs.
!
!history  S.E.BOURBAN (EDF R&D)
!+        11/11/2023
!+        V9P1
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| SURF     |-->| 2D SURFACES AROUND NODES
!| MESH     |-->| 2D MESH OBJECT (INCLUDING X, Y, IKLE, ETC.)
!| NPLAN    |-->| NUMBER OF HORIZONTAL PLANE IN 3D (=1 IN 2D)
!| NTRAC    |-->| NUMBER OF TRACERS
!| OPTOBS   |-->| TYPE OF SOURCES (1,2) AND WHETHER FE OR FV (+,-)
!|          |-->| ALSO SPECIFICS OF TRACERS' ADVECTION SCHEME
!| SPHERI   |-->| LOGICAL, IF YES : SPHERICAL COORDINATES.
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(IN)  :: SURF
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: NPLAN,NTRAC,OPTOBS(*)
      LOGICAL, INTENT(IN) :: SPHERI
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,K,IP(2)
!
!-----------------------------------------------------------------------
!
      ALLOCATE(SUMQ(MESH%NPOIN))
      SUMQ = 0.D0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     LAST MINUTE CHECK ON PREPAREDNESS OF STORAGE PONDS
!
      IF(N_PONDS.GT.0) THEN
        DO J=1,N_PONDS
!
!         VERIFY MEMORY ALLOCATION
          IF(OBS_PND(J)%NTRAC.EQ.0) THEN
            OBS_PND(J)%NTRAC = NTRAC
            ALLOCATE( OBS_PND(J)%SUMT(NTRAC) )
            ALLOCATE( OBS_PND(J)%T(NTRAC) )
            OBS_PND(J)%SUMT = 0.D0
            OBS_PND(J)%T = 0.D0
          ELSEIF(OBS_PND(J)%NTRAC.NE.NTRAC) THEN
            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
            WRITE(LU,*) '    ',OBS_PND(J)%NAME
            WRITE(LU,*) '    SEEMS TO HAVE BEEN INITIALISED WITH'
            WRITE(LU,*) '    THE WRONG NUMBER OF TRACERS'
            CALL PLANTE(1)
            STOP
          ENDIF
        ENDDO
!
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     STORAGE PONDS ARE SET THROUGH GET_PND_VARIABLE
!
!     THROUGH OBSTACLES
!
!      IF(N_BREACHES.GT.0) THEN
!        DO J=1,N_BREACHES
!
!          CALL SET_OBJ_PROPERTY(OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,SURF,MESH,
!     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!
!          IP = OBS_BRC(J)%GEO%PONDID
!          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_BRC(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
!            IP = 0
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_BRC(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ENDIF
!          IF(MIN(IP(1),IP(2)).LT.0) THEN
!            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!            WRITE(LU,*) '    ',OBS_BRC(J)%GEO%NAME
!            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
!            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
!            CALL PLANTE(1)
!            STOP
!          ENDIF
!          OBS_BRC(J)%GEO%PONDID = IP
!
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        DO J=1,N_SLUICES
!
!          CALL SET_OBJ_PROPERTY(OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,SURF,MESH,
!     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!
!          IP = OBS_SLU(J)%GEO%PONDID
!          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_SLU(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
!            IP = 0
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_SLU(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ENDIF
!          IF(MIN(IP(1),IP(2)).LT.0) THEN
!            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!            WRITE(LU,*) '    ',OBS_SLU(J)%GEO%NAME
!            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
!            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
!            CALL PLANTE(1)
!            STOP
!          ENDIF
!          OBS_SLU(J)%GEO%PONDID = IP
!
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
        DO J=1,N_WEIRS
!
          CALL SET_OBJ_PROPERTY(OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,SURF,MESH,
     &                          NPLAN,NTRAC,OPTOBS,.TRUE.,SPHERI)
!
          IP = OBS_WEI(J)%GEO%PONDID
          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
            DO K=1,2
              DO I=1,N_PONDS
                IF(OBS_WEI(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
              ENDDO
            ENDDO
          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
            IP = 0
            DO K=1,2
              DO I=1,N_PONDS
                IF(OBS_WEI(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
              ENDDO
            ENDDO
          ENDIF
          IF(MIN(IP(1),IP(2)).LT.0) THEN
            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
            WRITE(LU,*) '    ',OBS_WEI(J)%GEO%NAME
            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
            CALL PLANTE(1)
            STOP
          ENDIF
          OBS_WEI(J)%GEO%PONDID = IP
!
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        DO J=1,N_BRIDGES
!
!          CALL SET_OBJ_PROPERTY(OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,SURF,MESH,
!     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!
!          IP = OBS_BDG(J)%GEO%PONDID
!          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_BDG(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
!            IP = 0
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_BDG(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ENDIF
!          IF(MIN(IP(1),IP(2)).LT.0) THEN
!            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!            WRITE(LU,*) '    ',OBS_BDG(J)%GEO%NAME
!            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
!            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
!            CALL PLANTE(1)
!            STOP
!          ENDIF
!          OBS_BDG(J)%GEO%PONDID = IP
!
!        ENDDO
!      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!        DO J=1,N_TIDALBARS
!!
!          CALL SET_OBJ_PROPERTY(OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,SURF,MESH,
!     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!!
!          IP = OBS_TBA(J)%GEO%PONDID
!          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_TBA(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
!            IP = 0
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_TBA(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ENDIF
!          IF(MIN(IP(1),IP(2)).LT.0) THEN
!            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!            WRITE(LU,*) '    ',OBS_TBA(J)%GEO%NAME
!            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
!            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
!            CALL PLANTE(1)
!            STOP
!          ENDIF
!          OBS_TBA(J)%GEO%PONDID = IP
!!
!        ENDDO
!      ENDIF
!
!      IF(N_CLOSURES.GT.0) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!     STAND ALONE LOCATIONS
!
      IF(N_CTRLLOCS.GT.0) THEN
        DO J=1,N_CTRLLOCS
!
          CALL SET_OBJ_PROPERTY(OBS_CTR(J)%GEO,OBS_CTR(J)%VAR,SURF,MESH,
     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!
          IP(1) = OBS_CTR(J)%GEO%PONDID(1)
          IF(IP(1).EQ.-1) THEN
            DO I=1,N_PONDS
              IF(OBS_CTR(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(1) = I
            ENDDO
            OBS_CTR(J)%GEO%PONDID(1) = IP(1)
          ENDIF
          IF(IP(1).LT.0) THEN
            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
            WRITE(LU,*) '    ',OBS_CTR(J)%GEO%NAME
            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE POND'
            WRITE(LU,*) '    BUT I COULD NOT FIND IT AT ALL'
            CALL PLANTE(1)
            STOP
          ENDIF
!
        ENDDO
      ENDIF
!
      IF(N_CTRLJCTS.GT.0) THEN
        DO J=1,N_CTRLJCTS
!
          IF(OBS_SWM(J)%GEO%CTRLS%PC.GT.0) THEN
            CALL SET_OBJ_PROPERTY(OBS_SWM(J)%GEO,OBS_SWM(J)%VAR,
     &        SURF,MESH,NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
          ENDIF
!
          IP(1) = OBS_SWM(J)%GEO%PONDID(1)
          IF(IP(1).GT.0) THEN
            OBS_SWM(J)%NPOND = OBS_PND(IP(1))%NAME
          ELSEIF(IP(1).EQ.-1) THEN
            DO I=1,N_PONDS
              IF( OBS_SWM(J)%NPOND.EQ.OBS_PND(I)%NAME ) IP(1) = I
            ENDDO
            IF(IP(1).LT.0) THEN
              WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
              WRITE(LU,*) '    ',OBS_SWM(J)%GEO%NAME
              WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE POND'
              WRITE(LU,*) '    BUT I COULD NOT FIND IT AT ALL'
              CALL PLANTE(1)
              STOP
            ENDIF
            OBS_SWM(J)%GEO%PONDID(1) = IP(1)
          ENDIF
!
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF(N_CULVERTS.GT.0) THEN
        DO J=1,N_CULVERTS
!
          CALL SET_OBJ_PROPERTY(OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,SURF,MESH,
     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!
          IP = OBS_CVT(J)%GEO%PONDID
          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
            DO K=1,2
              DO I=1,N_PONDS
                IF(OBS_CVT(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
              ENDDO
            ENDDO
          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
            IP = 0
            DO K=1,2
              DO I=1,N_PONDS
                IF(OBS_CVT(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
              ENDDO
            ENDDO
          ENDIF
          IF(MIN(IP(1),IP(2)).LT.0) THEN
            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
            WRITE(LU,*) '    ',OBS_CVT(J)%GEO%NAME
            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
            CALL PLANTE(1)
            STOP
          ENDIF
          OBS_CVT(J)%GEO%PONDID = IP
!
        ENDDO
      ENDIF
!
!      IF(N_BYPASSES.GT.0) THEN
!        DO J=1,N_BYPASSES
!!
!          CALL SET_OBJ_PROPERTY(OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,SURF,MESH,
!     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!!
!          IP = OBS_BPS(J)%GEO%PONDID
!          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_BPS(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
!            IP = 0
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_BPS(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ENDIF
!          IF(MIN(IP(1),IP(2)).LT.0) THEN
!            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!            WRITE(LU,*) '    ',OBS_BPS(J)%GEO%NAME
!            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
!            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
!            CALL PLANTE(1)
!            STOP
!          ENDIF
!          OBS_BPS(J)%GEO%PONDID = IP
!!
!        ENDDO
!      ENDIF
!
!      IF(N_TURBINES.GT.0) THEN
!        DO J=1,N_TURBINES
!
!          CALL SET_OBJ_PROPERTY(OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,SURF,MESH,
!     &                          NPLAN,NTRAC,OPTOBS,.FALSE.,SPHERI)
!
!          IP = OBS_TBI(J)%GEO%PONDID
!          IF(MIN(IP(1),IP(2)).EQ.-2) THEN
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_TBI(J)%NPOND(K).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ELSEIF(MIN(IP(1),IP(2)).EQ.-1) THEN
!!           BOTH REFERENCES SET TO THE SAME POND, BUT THAT IS ALRIGHT
!            IP = 0
!            DO K=1,2
!              DO I=1,N_PONDS
!                IF(OBS_TBI(J)%NPOND(1).EQ.OBS_PND(I)%NAME) IP(K) = I
!              ENDDO
!            ENDDO
!          ENDIF
!          IF(MIN(IP(1),IP(2)).LT.0) THEN
!            WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_PROPERTY'
!            WRITE(LU,*) '    ',OBS_TBI(J)%GEO%NAME
!            WRITE(LU,*) '    SEEMS TO BE CONNECTED TO ONE OR TWO PONDS'
!            WRITE(LU,*) '    BUT I COULD NOT FIND IT THEM ALL'
!            CALL PLANTE(1)
!            STOP
!          ENDIF
!          OBS_TBI(J)%GEO%PONDID = IP
!
!        ENDDO
!      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_PROPERTY
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_OBS_VARIABLE
!                       ***************************
!
     &( H,T,Z,IKLE,NELMAX,NPOIN,NPLAN,ENTET )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Copy the values of the variables held by the obstacles,
!+        onto the local TELEMAC variables
!
!note
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| H         |<->| WATER DEPTH (DEFINED ON THE LOCAL TELEMAC MESH)
!| T         |<->| TRACERS
!| Z         |<->| BED LEVEL IN 2D AND Z PLANES IN 3D ( Z(1)=ZF )
!| IKLE      |-->| 2D CONNECTIVITY MATRIX
!| NELMAX    |-->| MAXIMUM NUMBER OF 2D ELEMENT IN THE MESH
!| NPOIN     |-->| NUMBER OF HORIZONTAL NODES IN 2D
!| NPLAN     |-->| NUMBER OF HORIZONTAL PLANES IN 3D (= 1 IN 2D)
!| ENTET     |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT)  :: H,T,Z
      INTEGER, INTENT(IN) :: NELMAX,NPOIN,NPLAN
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
      LOGICAL, INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER J,I,K,IELEM,OJ,IPOIN,ITRAC,IPLAN
!
!-----------------------------------------------------------------------
!
      IF(N_PONDS.EQ.0) RETURN
!
!     STORAGE PONDS ARE CORRECTED FOR VISUALS
!
      DO J=1,N_PONDS
!
        CALL GET_PND_VARIABLE( OBS_PND(J) )
!
        OJ = OBS_PND(J)%NELMSK
        IF(OJ.GT.0) THEN
!
          DO I=1,OJ
            IELEM = OBS_PND(J)%IEMSK(I)
            DO K=1,3
              IPOIN = IKLE(IELEM,K)
              H%R(IPOIN) = MAX(0.D0, OBS_PND(J)%WLVL-Z%R(IPOIN))
              IF(NPLAN.GT.1) THEN
                IPOIN = IPOIN + (NPLAN-1)*NPOIN
                Z%R(IPOIN) = OBS_PND(J)%WLVL
              ENDIF
            ENDDO
          ENDDO
          IF(OBS_PND(J)%NTRAC.NE.0) THEN
            DO ITRAC=1,OBS_PND(J)%NTRAC
              DO I=1,OJ
                IELEM = OBS_PND(J)%IEMSK(I)
                DO K=1,3
                  IPOIN = IKLE(IELEM,K)
                  DO IPLAN=1,NPLAN
          T%ADR(ITRAC)%P%R(IPOIN+(IPLAN-1)*NPOIN) = OBS_PND(J)%T(ITRAC)
                  ENDDO
                ENDDO
              ENDDO
            ENDDO
          ENDIF
!
        ENDIF
!
        IF(ENTET) THEN
          WRITE(LU,4020) OBS_PND(J)%NAME(1:8),OBS_PND(J)%WLVL
4020      FORMAT(10X,'STORAGE LEVEL IN ',A12,': ', G16.7 ,' M')
          IF(OBS_PND(J)%NTRAC.NE.0) THEN
            DO ITRAC=1,OBS_PND(J)%NTRAC
              WRITE(LU,4021) ITRAC,OBS_PND(J)%NAME(1:8),
     &                       OBS_PND(J)%T(ITRAC)
            ENDDO
4021  FORMAT(11X,'+ TRACER ',I3,' IN ',A12,': ', G16.7 ,' UNIT')
          ENDIF
        ENDIF
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_VARIABLE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_OBS_FLOWRATE
!                       ***************************
!
     &( SMH,FU,FV,GRAV,NPOIN,AT,LT,DT,ENTET )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Set the 1D flow transfer through the obstacles.
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| SMH      |<->| SOURCE TERM FOR THE CONTINUITY EQUATION
!| FU       |<->| SOURCE TERM FOR THE U-MOMENTUM EQUATION
!| FV       |<->| SOURCE TERM FOR THE V-MOMENTUM EQUATION
!| GRAV     |-->| GRAVITATIONAL CONSTANT
!| NPOIN    |-->| NUMBER OF NODES IN THE 2D MESH
!| AT       |-->| CURRENT TIME IN SECONDS
!| DT       |-->| TIME STEP IN SECONDS
!| LT       |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| ENTET    |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN,LT
      DOUBLE PRECISION, INTENT(IN)  :: AT,DT,GRAV
      TYPE(BIEF_OBJ), INTENT(INOUT) :: SMH,FU,FV
      LOGICAL, INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER J
!
!-----------------------------------------------------------------------
!
!     COMBINE DISCHARGES FROM OVERLAPPING OBSTACLES
!
      SUMQ = 0.D0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH OBSTACLES
!
!      IF(N_BREACHES.GT.0) THEN
!        IF(ENTET) THEN
!          WRITE(LU,*) "     OBSTACLES (BREACHES) :"
!        ENDIF
!        DO J=1,N_BREACHES
!          CALL GET_BRC_FLOWRATE(OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,SMH%R,
!     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        IF(ENTET) THEN
!          WRITE(LU,*) "     OBSTACLES (SLUICES) :"
!        ENDIF
!        DO J=1,N_SLUICES
!          CALL GET_SLU_FLOWRATE(OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,SMH%R,
!     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
        IF(ENTET) THEN
          WRITE(LU,*) "     OBSTACLES (WEIRS) :"
        ENDIF
        DO J=1,N_WEIRS
          IF(N_CTRLLOCS.GT.0) THEN
            CALL USER_WEI_CONTROLS( OBS_WEI(J),GRAV,AT,LT,ENTET )
          ENDIF
          CALL GET_WEI_FLOWRATE(OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,SMH%R,
     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        IF(ENTET) THEN
!          WRITE(LU,*) "     OBSTACLES (BRIDGES) :"
!        ENDIF
!        DO J=1,N_BRIDGES
!          CALL GET_BDG_FLOWRATE(OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,SMH%R,
!     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!        IF(ENTET) THEN
!          WRITE(LU,*) "     OBSTACLES (TIDAL BARRIERS) :"
!        ENDIF
!        DO J=1,N_TIDALBARS
!          CALL GET_TBA_FLOWRATE(OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,SMH%R,
!     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_CLOSURES.GT.0) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF(N_CULVERTS.GT.0) THEN
        IF(ENTET) THEN
          WRITE(LU,*) "     PIPELINES (CULVERTS) :"
        ENDIF
        DO J=1,N_CULVERTS
          CALL GET_CVT_FLOWSRCE(OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,SMH%R,
     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
        ENDDO
      ENDIF
!
!      IF(N_BYPASSES.GT.0) THEN
!        IF(ENTET) THEN
!          WRITE(LU,*) "     PIPELINES (BYPASSES) :"
!        ENDIF
!        DO J=1,N_BYPASSES
!          CALL GET_BPS_FLOWSRCE(OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,SMH%R,
!     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_TURBINES.GT.0) THEN
!        IF(ENTET) THEN
!          WRITE(LU,*) "     PIPELINES (TURBINES) :"
!        ENDIF
!        DO J=1,N_TURBINES
!          CALL GET_TBI_FLOWSRCE(OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,SMH%R,
!     &      FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     CONTROL LOCATIONS
!
      IF(N_CTRLJCTS.GT.0) THEN
        IF(ENTET) THEN
          WRITE(LU,*) "     SWMM NETWORK (CTRLJCTS) :"
        ENDIF
        DO J=1,N_CTRLJCTS
          CALL GET_SWM_FLOWSRCE( OBS_SWM(J)%GEO,OBS_SWM(J)%VAR,
     &      SMH%R,FU%R,FV%R,SUMQ,GRAV,AT,LT,DT,NPOIN,ENTET )
        ENDDO
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_FLOWRATE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_OBS_TRACRATE
!                       ***************************
!
     &( TSCEXP,NPOIN,DT,ENTET )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Set the 1D tracer transfer through the obstacles.
!
!note     THERE ARE LOOPS YOU DO ON ALL PAIRS, BECAUSE THE INFORMATION
!+          IS SHARED, BUT THE APPLICATION TO THE LOCAL MESH HAS TO GO
!+          THROUGH THE LOOPS ON IPIDS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| TSCEXP   |<->| SOURCE TERM FOR THE TRACER CONSERVATION EQUATION
!| NPOIN    |-->| NUMBER OF NODES IN THE 2D MESH
!| DT       |-->| TIME STEP IN SECONDS
!| ENTET    |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(IN)  :: DT
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TSCEXP
      LOGICAL, INTENT(IN) :: ENTET
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER J
!
!-----------------------------------------------------------------------
!
!     THROUGH OBSTACLES
!
!      IF(N_BREACHES.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
!        DO J=1,N_BREACHES
!          CALL GET_BRC_TRACRATE(OBS_BRC(J)%GEO,OBS_BRC(J)%VAR,TSCEXP,DT,
!     &                          SUMQ,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
!        DO J=1,N_SLUICES
!          CALL GET_SLU_TRACRATE(OBS_SLU(J)%GEO,OBS_SLU(J)%VAR,TSCEXP,DT,
!     &                          SUMQ,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
        DO J=1,N_WEIRS
          CALL GET_WEI_TRACRATE(OBS_WEI(J)%GEO,OBS_WEI(J)%VAR,TSCEXP,DT,
     &                          SUMQ,NPOIN,ENTET)
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
!        DO J=1,N_BRIDGES
!          CALL GET_BDG_TRACRATE(OBS_BDG(J)%GEO,OBS_BDG(J)%VAR,TSCEXP,DT,
!     &                          SUMQ,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
!        DO J=1,N_TIDALBARS
!          CALL GET_TBA_TRACRATE(OBS_TBA(J)%GEO,OBS_TBA(J)%VAR,TSCEXP,DT,
!     &                          SUMQ,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_CLOSURES.GT.0) THEN
!        NO EXCHANGES COMPUTED THROUGH CLOSURES
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     THROUGH PIPELINES
!
      IF(N_CULVERTS.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
        DO J=1,N_CULVERTS
          CALL GET_CVT_TRACSRCE(OBS_CVT(J)%GEO,OBS_CVT(J)%VAR,TSCEXP,DT,
     &                          SUMQ,NPOIN,ENTET)
        ENDDO
      ENDIF
!
!      IF(N_BYPASSES.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
!        DO J=1,N_BYPASSES
!          CALL GET_BPS_TRACSRCE(OBS_BPS(J)%GEO,OBS_BPS(J)%VAR,TSCEXP,DT,
!     &                          SUMQ,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!      IF(N_TURBINES.GT.0) THEN
!        IF(ENTET) THEN
!        ENDIF
!        DO J=1,N_TURBINES
!          CALL GET_TBI_TRACSRCE(OBS_TBI(J)%GEO,OBS_TBI(J)%VAR,TSCEXP,DT,
!     &                          SUMQ,NPOIN,ENTET)
!        ENDDO
!      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_TRACRATE
!
!=======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_OBS_POLYGONS
!                     ********************************
!
     &( IFIC )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Read the geometry of the obstacles, either defined as
!+        polylines or as polygons.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF GEOMETRIES FOR THE OBSTACLES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IFIC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,NP,K0,K1,K2,K3,K4,K5,N1,N2
      INTEGER NPOLY,NPOIN
!
      CHARACTER(LEN=2500) :: STRING
!
!-----------------------------------------------------------------------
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
      IF(K1.EQ.0) THEN
        GO TO 100
      ELSEIF(STRING(K1:K1).EQ.'#'.OR.STRING(K1:K1).EQ.':') THEN
        GO TO 100
      ENDIF
!     __________________________________________________________________
!     PARSING OF NPOIN ONLY
!
!     STRIP SPACES
      K5 = VERIFY(STRING, ' ', BACK=.TRUE.)
!     MOVE TO THE NEXT SPACE
      K0 =  INDEX(STRING(K1:K5), ' ') + K1-1
!     STRIP TO THE END OF THE FIRST VALUE
      K2 = VERIFY(STRING(K1:K0-1), ' ',BACK=.TRUE.) + K1-1
!     __________________________________________________________________
!     READ A HEADER LINE AND THE REST OF THE POLYGON
!
      READ(STRING(K1:K2),*) NP
      NPOLY = NPOLY + 1
      NPOIN = NPOIN + NP
!
      DO I=1,NP
        READ(IFIC,*)
      ENDDO
!
      GOTO 100
!     __________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 101  CONTINUE
      REWIND(IFIC)
!     __________________________________________________________________
!     ALLOCATING MEMORY
!
      CALL ALLOBS_GEOMETRY(NPOLY,NPOIN)
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
      IF(K1.EQ.0) THEN
        GO TO 200
      ELSEIF(STRING(K1:K1).EQ.'#'.OR.STRING(K1:K1).EQ.':') THEN
        GO TO 200
      ENDIF
!     __________________________________________________________________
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
!     __________________________________________________________________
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
      OBS_PLY%ISP3D(I) = .TRUE.
      DO J=N1,N2
!
        READ(IFIC,'(A)') STRING
!       > CAN YOU READ 3 VALUES ?
        READ(STRING,*,ERR=213,END=213)
     &    OBS_PLY%XPOLY(J),OBS_PLY%YPOLY(J),OBS_PLY%ZPOLY(J)
        CYCLE
!       > CAN YOU AT LEAST READ 2 VALUES ?
 213    READ(STRING,*,ERR=214,END=214)
     &    OBS_PLY%XPOLY(J),OBS_PLY%YPOLY(J)
        OBS_PLY%ISP3D(I) = .FALSE.
        CYCLE
 214    CONTINUE
        WRITE(LU,*) 'ERROR IN THE SUBROUTINE READ_FIC_OBS_POLYGONS'
        WRITE(LU,*) 'COULD NOT PARSE THE TWO OR THREE VALUES EXPECTED'
        WRITE(LU,*) 'PROBABLY A PROBLEM OF FORMAT'
        WRITE(LU,*) 'AT POLYLINE NUMBER: ',I
        WRITE(LU,*) 'AT LINE NUMBER:',J
        CALL PLANTE(1)
        STOP
!
      ENDDO
!
      DO J = N1+1,N2
        OBS_PLY%LPOLY(J) = OBS_PLY%LPOLY(J-1) +
     &                  SQRT( (OBS_PLY%XPOLY(J)-OBS_PLY%XPOLY(J-1))**2 +
     &                        (OBS_PLY%YPOLY(J)-OBS_PLY%YPOLY(J-1))**2 )
      ENDDO
      IF(ABS(OBS_PLY%XPOLY(N1)-OBS_PLY%XPOLY(N2)).LT.1.D-6.AND.
     &   ABS(OBS_PLY%YPOLY(N1)-OBS_PLY%YPOLY(N2)).LT.1.D-6) THEN
        OBS_PLY%L(I) = -2
      ENDIF
!
      GOTO 200
!     __________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 201  CONTINUE
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_OBS_POLYGONS
!
!=======================================================================
!
!
!                     ********************************
                      SUBROUTINE READ_FIC_OBS_SETTINGS
!                     ********************************
!
     &( IFIC )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Set a default value for all parameters defining the obstacle
!+        Then reads and sets these with the values read from the user
!+        file : FILE OF SETTINGS FOR THE OBSTACLES
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: IFIC
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,K0,K1,K2,K3,K4
!      INTEGER I_BRC,I_SLU,I_WEI,I_BDG,I_CLS,I_TBA,I_CTR,I_PND,I_CVT,
!     &        I_BPS,I_TBI
      INTEGER I_WEI,I_CLS,I_CTR,I_PND,I_CVT,I_SWM,I_MCT
      CHARACTER(LEN=2500) :: STRING,FIELDS
      CHARACTER(LEN=32) :: NAME
!
!-----------------------------------------------------------------------
!
!     /!\ INITIATE VARIABLE TO ZERO WITHIN DECLARATION ::
!
!     OBSTACLES
!      I_BRC = 0
!      I_SLU = 0
      I_WEI = 0
!      I_BDG = 0
      I_CLS = 0
!      I_TBA = 0
!
!     CONTROL LOCATIONS
      I_CTR = 0
!     SPECIAL JUNCTIONS
      I_SWM = 0
!     STORAGE PONDS
      I_PND = 0
!     MASCARET MODELS
      I_MCT = 0
!
!     LINKAGES
      I_CVT = 0
!      I_BPS = 0
!      I_TBI = 0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     __________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
!
      K1 = VERIFY(STRING, ' ')
      IF(K1.EQ.0) THEN
        GO TO 100
      ELSEIF(STRING(K1:K1).EQ.'#'.OR.STRING(K1:K1).EQ.'/') THEN
        GO TO 100
      ENDIF
!     __________________________________________________________________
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
!     SAFEGUARD LOWER CASE REFERENCES BEFORE SWITCHING
      FIELDS = STRING
      CALL MAJUS(STRING)
!     __________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
      IF(STRING(K1:K1+9).EQ.'NUMBER OF') THEN
!        IF(STRING(K1+10:K2).EQ.'BREACHES') THEN
!          READ(STRING(K3:K4),*) N_BREACHES
!          ALLOCATE( OBS_BRC(N_BREACHES) )
!        ELSEIF(STRING(K1+10:K2).EQ.'SLUICES') THEN
!          READ(STRING(K3:K4),*) N_SLUICES
!          ALLOCATE( OBS_SLU(N_SLUICES) )
        IF(STRING(K1+10:K2).EQ.'WEIRS') THEN
          READ(STRING(K3:K4),*) N_WEIRS
          ALLOCATE( OBS_WEI(N_WEIRS) )
!        ELSEIF(STRING(K1+10:K2).EQ.'BRIDGES') THEN
!          READ(STRING(K3:K4),*) N_BRIDGES
!          ALLOCATE( OBS_BDG(N_BRIDGES) )
        ELSEIF(STRING(K1+10:K2).EQ.'CLOSURES') THEN
          READ(STRING(K3:K4),*) N_CLOSURES
          ALLOCATE( OBS_CLS(N_CLOSURES) )
!        ELSEIF(STRING(K1+31:K2).EQ.'TIDALBARS') THEN
!          READ(STRING(K3:K4),*) N_TIDALBARS
!          ALLOCATE( OBS_TBA(N_TIDALBARS) )
        ELSEIF(STRING(K1+10:K2).EQ.'CONTROL LOCATIONS') THEN
          READ(STRING(K3:K4),*) N_CTRLLOCS
          ALLOCATE( OBS_CTR(N_CTRLLOCS) )
        ELSEIF(STRING(K1+10:K2).EQ.'SPECIAL JUNCTIONS') THEN
          READ(STRING(K3:K4),*) I_SWM
          IF(I_SWM.GT.N_CTRLJCTS) THEN
            WRITE(LU,*) '/!\ NUMBER OF SPECIAL JUNCTIONS GREATER THAN'
            WRITE(LU,*) '    THE NUMBER FOUND IN YOUR SWMM IMPUT FILE.'
            WRITE(LU,*) '    PLEASE UPDATE YOUR CONTROL FILE.'
            CALL PLANTE(1)
          ENDIF
          IF(I_SWM.EQ.1) THEN
            WRITE(LU,*) ' ONE OF WHICH IS CONSIDERED SPECIAL'
          ELSE
            WRITE(LU,*) I_SWM,' OF WHICH ARE CONSIDERED SPECIALS'
          ENDIF
        ELSEIF(STRING(K1+10:K2).EQ.'STORAGE PONDS') THEN
          READ(STRING(K3:K4),*) N_PONDS
          ALLOCATE( OBS_PND(N_PONDS) )
        ELSEIF(STRING(K1+10:K2).EQ.'CULVERTS') THEN
          READ(STRING(K3:K4),*) N_CULVERTS
          ALLOCATE( OBS_CVT(N_CULVERTS) )
!        ELSEIF(STRING(K1+10:K2).EQ.'BYPASSES') THEN
!          READ(STRING(K3:K4),*) N_BYPASSES
!          ALLOCATE( OBS_BPS(N_BYPASSES) )
!        ELSEIF(STRING(K1+10:K2).EQ.'TURBINES') THEN
!          READ(STRING(K3:K4),*) N_TURBINES
!          ALLOCATE( OBS_TBI(N_TURBINES) )
    
        ELSEIF(STRING(K1+10:K2).EQ.'RIVER REACHES') THEN
!!          ALREADY ALLOCATED IN READ_FIC_MCT_GEOMETRY
!          READ(STRING(K3:K4),*) N_REACHES
!          ALLOCATE( OBS_MCT(N_REACHES) )
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
          WRITE(LU,*) '    COULD NOT RECOGNISE THE TYPE OF OBSTACLE :'
          WRITE(LU,*) '    ',STRING(K1:K2)
          CALL PLANTE(1)
          STOP
        ENDIF
!     _________________________________________________________________
!     READ NUMBER OF RIVER REACHES FOR MEMORY ALLOCATION
!
!      ELSEIF(STRING(K1:K1+23).EQ.'NUMBER OF RIVER REACHES') THEN
!        READ(STRING(K3:K4),*) N_REACHES
!        ALLOCATE( OBS_MCT(N_REACHES) )
!
!     _________________________________________________________________
!     READ NAME OF OBSTACLES AS THE START OF THE BLOCK
!
      ELSEIF(STRING(K1:K1+11).EQ.'NAME OF THE') THEN
!
!        IF(STRING(K1+12:K2).EQ.'BREACH') THEN
!          IF(N_BREACHES.EQ.0 .OR. I_BRC.GT.N_BREACHES) GOTO 501
!          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
!          I_BRC = I_BRC + 1
!          OBS_BRC(I_BRC)%GEO%OID = 0
!          OBS_BRC(I_BRC)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I = 1,OBS_PLY%NPOLY
!            IF(OBS_PLY%N(I).EQ.OBS_BRC(I_BRC)%GEO%NAME) THEN
!              OBS_BRC(I_BRC)%GEO%OID = I
!              OBS_BRC(I_BRC)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF(OBS_PLY%L(I).NE.1) GOTO 503
!            ENDIF
!          ENDDO
!          IF(OBS_BRC(I_BRC)%GEO%OID.EQ.0) GOTO 502
!          OBS_BRC(I_BRC)%GEO%OBJ = I_BRC
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BRC_SETTINGS(IFIC,I_BRC)
!
!        ELSEIF(STRING(K1+12:K2).EQ.'SLUICE') THEN
!          IF(N_SLUICES.EQ.0 .OR. I_SLU.GT.N_SLUICES) GOTO 501
!          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
!          I_SLU = I_SLU + 1
!          OBS_SLU(I_SLU)%GEO%OID = 0
!          OBS_SLU(I_SLU)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I=1,OBS_PLY%NPOLY
!            IF(OBS_PLY%N(I).EQ.OBS_SLU(I_SLU)%GEO%NAME) THEN
!              OBS_SLU(I_SLU)%GEO%OID = I
!              OBS_SLU(I_SLU)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF(OBS_PLY%L(I).NE.1) GOTO 503
!            ENDIF
!          ENDDO
!          IF(OBS_SLU(I_SLU)%GEO%OID.EQ.0) GOTO 502
!          OBS_SLU(I_SLU)%GEO%OBJ = I_SLU
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_SLU_SETTINGS(IFIC,I_SLU)
!
        IF(STRING(K1+12:K2).EQ.'WEIR') THEN
          IF(N_WEIRS.EQ.0 .OR. I_WEI.GT.N_WEIRS) GOTO 501
          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
          I_WEI = I_WEI + 1
          OBS_WEI(I_WEI)%GEO%OID = 0
          OBS_WEI(I_WEI)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I=1,OBS_PLY%NPOLY
            IF(OBS_PLY%N(I).EQ.OBS_WEI(I_WEI)%GEO%NAME) THEN
              OBS_WEI(I_WEI)%GEO%OID = I
              OBS_WEI(I_WEI)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF(OBS_PLY%L(I).NE.1) GOTO 503
            ENDIF
          ENDDO
          IF(OBS_WEI(I_WEI)%GEO%OID.EQ.0) GOTO 502
          OBS_WEI(I_WEI)%GEO%OBJ = I_WEI
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_WEI_SETTINGS(IFIC,I_WEI)
!
!        ELSEIF(STRING(K1+12:K2).EQ.'BRIDGE') THEN
!          IF(N_BRIDGES.EQ.0 .OR. I_BDG.GT.N_BRIDGES) GOTO 501
!          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
!          I_BDG = I_BDG + 1
!          OBS_BDG(I_BDG)%GEO%OID = 0
!          OBS_BDG(I_BDG)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I=1,OBS_PLY%NPOLY
!            IF(OBS_PLY%N(I).EQ.OBS_BDG(I_BDG)%GEO%NAME) THEN
!              OBS_BDG(I_BDG)%GEO%OID = I
!              OBS_BDG(I_BDG)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF(OBS_PLY%L(I).NE.1) GOTO 503
!            ENDIF
!          ENDDO
!          IF(OBS_BDG(I_BDG)%GEO%OID.EQ.0) GOTO 502
!          OBS_BDG(I_BDG)%GEO%OBJ = I_BDG
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BDG_SETTINGS(IFIC,I_BDG)
!
        ELSEIF(STRING(K1+12:K2).EQ.'CLOSURE') THEN
          IF(N_CLOSURES.EQ.0 .OR. I_CLS.GT.N_CLOSURES) GOTO 501
          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
          I_CLS = I_CLS + 1
          OBS_CLS(I_CLS)%GEO%OID = 0
          OBS_CLS(I_CLS)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I=1,OBS_PLY%NPOLY
            IF(OBS_PLY%N(I).EQ.OBS_CLS(I_CLS)%GEO%NAME) THEN
              OBS_CLS(I_CLS)%GEO%OID = I
              OBS_CLS(I_CLS)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
            ENDIF
          ENDDO
          IF(OBS_CLS(I_CLS)%GEO%OID.EQ.0) GOTO 502
          OBS_CLS(I_CLS)%GEO%OBJ = I_CLS
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CLS_SETTINGS(IFIC,I_CLS)
!
!        ELSEIF(STRING(K1+12:K2).EQ.'TIDALBAR') THEN
!          IF(N_TIDALBARS.EQ.0 .OR. I_TBA.GT.N_TIDALBARS) GOTO 501
!          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0) GOTO 504
!          I_TBA = I_TBA + 1
!          OBS_TBA(I_TBA)%GEO%OID = 0
!          OBS_TBA(I_TBA)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I=1,OBS_PLY%NPOLY
!            IF(OBS_PLY%N(I).EQ.OBS_TBA(I_TBA)%GEO%NAME) THEN
!              OBS_TBA(I_TBA)%GEO%OID = I
!              OBS_TBA(I_TBA)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF(OBS_PLY%L(I).NE.1) GOTO 503
!            ENDIF
!          ENDDO
!          IF(OBS_TBA(I_TBA)%GEO%OID.EQ.0) GOTO 502
!          OBS_TBA(I_TBA)%GEO%OBJ = I_TBA
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_TBA_SETTINGS(IFIC,I_TBA)
!
        ELSEIF(STRING(K1+12:K2).EQ.'CONTROL LOCATION') THEN
          IF(N_CTRLLOCS.EQ.0 .OR. I_CTR.GT.N_CTRLLOCS) GOTO 501
          I_CTR = I_CTR + 1
          OBS_CTR(I_CTR)%GEO%OID = I_CTR
          OBS_CTR(I_CTR)%GEO%OBJ = I_CTR
          OBS_CTR(I_CTR)%GEO%NAME(1:) = FIELDS(K3:K4)
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CTR_SETTINGS(IFIC,I_CTR)
!
        ELSEIF(STRING(K1+12:K2).EQ.'SPECIAL JUNCTION') THEN
          IF(IPID.EQ.0) THEN
            NAME = '                                '
            NAME(1:) = FIELDS(K3:K4)
            I_SWM = FIND_IN_SWMM_NAMES(NAME(1:32))
          ENDIF
          I_SWM = P_MAX(I_SWM)
!         READ SPECIFIC PARAMETERS FOR THIS JUNCTION
          CALL READ_FIC_SWM_SETTINGS(IFIC,I_SWM)
!
        ELSEIF(STRING(K1+12:K2).EQ.'POND') THEN
          IF(N_PONDS.EQ.0 .OR. I_PND.GT.N_PONDS) GOTO 501
          I_PND = I_PND + 1
          OBS_PND(I_PND)%OID = 0
          OBS_PND(I_PND)%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE IF ANY
          DO I=1,OBS_PLY%NPOLY
            IF(OBS_PLY%N(I).EQ.OBS_PND(I_PND)%NAME) THEN
              OBS_PND(I_PND)%OID = I
            ENDIF
          ENDDO
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_PND_SETTINGS(IFIC,I_PND)
!
        ELSEIF(STRING(K1+12:K2).EQ.'CULVERT') THEN
          IF(N_CULVERTS.EQ.0 .OR. I_CVT.GT.N_CULVERTS) GOTO 501
          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN .EQ. 0) GOTO 504
          I_CVT = I_CVT + 1
          OBS_CVT(I_CVT)%GEO%OID = 0
          OBS_CVT(I_CVT)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
          DO I=1,OBS_PLY%NPOLY
            IF(OBS_PLY%N(I).EQ.OBS_CVT(I_CVT)%GEO%NAME) THEN
              OBS_CVT(I_CVT)%GEO%OID = I
              OBS_CVT(I_CVT)%GEO%LINKS%LID = I
              OBS_CVT(I_CVT)%GEO%EPAI = OBS_PLY%EPAI(I)
              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
              IF(OBS_PLY%L(I).NE.1) GOTO 503
            ENDIF
          ENDDO
          IF(OBS_CVT(I_CVT)%GEO%OID.EQ.0) GOTO 502
          OBS_CVT(I_CVT)%GEO%OBJ = I_CVT
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_CVT_SETTINGS(IFIC,I_CVT)
!
!        ELSEIF(STRING(K1+12:K2).EQ.'BYPASS') THEN
!          IF(N_BYPASSES.EQ.0 .OR. I_BPS.GT.N_BYPASSES) GOTO 501
!          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
!          I_BPS = I_BPS + 1
!          OBS_BPS(I_BPS)%GEO%OID = 0
!          OBS_BPS(I_BPS)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I = 1,OBS_PLY%NPOLY
!            IF(OBS_PLY%N(I).EQ.OBS_BPS(I_BPS)%GEO%NAME) THEN
!              OBS_BPS(I_BPS)%GEO%OID = I
!              OBS_BPS(I_BPS)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF(OBS_PLY%L(I).NE.1) GOTO 503
!            ENDIF
!          ENDDO
!          IF(OBS_BPS(I_BPS)%GEO%OID.EQ.0) GOTO 502
!          OBS_BPS(I_BPS)%GEO%OBJ = I_BPS
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_BPS_SETTINGS(IFIC,I_BPS)
!
!        ELSEIF(STRING(K1+12:K2).EQ.'TURBINE') THEN
!          IF(N_TURBINES.EQ.0 .OR. I_TBI.GT.N_TURBINES) GOTO 501
!          IF(OBS_PLY%NPOLY*OBS_PLY%NPOIN.EQ.0) GOTO 504
!          I_TBI = I_TBI + 1
!          OBS_TBI(I_TBI)%GEO%OID = 0
!          OBS_TBI(I_TBI)%GEO%NAME(1:) = FIELDS(K3:K4)
!         LINK A POLYGON TO THIS OBSTACLE
!          DO I=1,OBS_PLY%NPOLY
!            IF(OBS_PLY%N(I).EQ.OBS_TBI(I_TBI)%GEO%NAME) THEN
!              OBS_TBI(I_TBI)%GEO%OID = I
!              OBS_TBI(I_TBI)%GEO%EPAI = OBS_PLY%EPAI(I)
!              OBS_PLY%L(I) = ABS(OBS_PLY%L(I))
!              IF(OBS_PLY%L(I).NE.1) GOTO 503
!            ENDIF
!          ENDDO
!          IF(OBS_TBI(I_TBI)%GEO%OID.EQ.0) GOTO 502
!          OBS_TBI(I_TBI)%GEO%OBJ = I_TBI
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
!          CALL READ_FIC_TBI_SETTINGS(IFIC,I_TBI)
!
        ELSEIF(STRING(K1+12:K2).EQ.'REACH') THEN
          IF(N_REACHES.EQ.0 .OR. I_MCT.GT.N_REACHES) GOTO 501
          I_MCT = I_MCT + 1
          OBS_MCT(I_MCT)%GEO%OID = 0
          OBS_MCT(I_MCT)%GEO%NAME(1:) = FIELDS(K3:K4)
!         READ SPECIFIC PARAMETERS FOR THIS OBSTACLE
          CALL READ_FIC_MCT_SETTINGS(IFIC,I_MCT)
!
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
      WRITE(LU,*) '    MISSING POLYGON FOR ',FIELDS(K3:K4)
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
      WRITE(LU,*) '    ASSOCIATED POLYGON: ',FIELDS(K3:K4)
      CALL PLANTE(1)
      STOP
!
!     __________________________________________________________________
!     THIS IS THE END ... OF THE FILE
!
 201  CONTINUE
!     __________________________________________________________________
!     REMAINING CHECKS IN ONE BUNDLE ...
!
      IF( I_WEI.NE.N_WEIRS .OR.
!      I_BRC.NE.N_BREACHES .OR.
!     &   I_SLU.NE.N_SLUICES .OR.
!     &   I_BDG.NE.N_BRIDGES .OR.
     &   I_CLS.NE.N_CLOSURES .OR.
!     &   I_TBA.NE.N_TIDALBARS .OR.
     &   I_CTR.NE.N_CTRLLOCS .OR.
     &   I_PND.NE.N_PONDS .OR.
!     &   I_BPS.NE.N_BYPASSES .OR.
!     &   I_TBI.NE.N_TURBINES .OR.
     &   I_CVT.NE.N_CULVERTS ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_OBS_SETTINGS'
        WRITE(LU,*) '    NOT ENOUGH OBSTACLE FOUND FOR WHAT WAS'
        WRITE(LU,*) '    DECLARED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_GEOMETRY
!                       ***************************
!
     &( MESH )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Associate information about the TELEMAC MESH and the
!+        obstacles, in order to match both with one another.
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER J
!
!-----------------------------------------------------------------------
!
!     MASKS PONDS FIRST
!
      IF(N_PONDS.GT.0) THEN
        DO J=1,N_PONDS
          IF(OBS_PND(J)%OID.NE.0) THEN
            CALL SET_OBS_PONDSWAY(OBS_PND(J)%OID,MESH,MESH%IKLE%I,
     &                            MESH%NELMAX)
            CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_PND(J)%NELMSK,
     &                            OBS_PND(J)%IEMSK)
          ENDIF
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
!      IF(N_BREACHES.GT.0) THEN
!        DO J=1,N_BREACHES
!          CALL SET_OBS_SIDESWAY(OBS_BRC(J)%GEO,MESH,MESH%IKLE%I,
!     &                          MESH%NELMAX)
!          CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_BRC(J)%GEO%NELMSK,
!     &                          OBS_BRC(J)%GEO%IEMSK)
!          CALL SET_OBS_SURROUND(OBS_BRC(J)%GEO,MESH)
!          CALL SET_OBS_COUPLING(OBS_BRC(J)%GEO)
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        DO J=1,N_SLUICES
!          CALL SET_OBS_SIDESWAY(OBS_SLU(J)%GEO,MESH,MESH%IKLE%I,
!     &                          MESH%NELMAX)
!          CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_SLU(J)%GEO%NELMSK,
!     &                          OBS_SLU(J)%GEO%IEMSK)
!          CALL SET_OBS_SURROUND(OBS_SLU(J)%GEO,MESH)
!          CALL SET_OBS_COUPLING(OBS_SLU(J)%GEO)
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
        DO J=1,N_WEIRS
          CALL SET_OBS_SIDESWAY(OBS_WEI(J)%GEO,MESH,MESH%IKLE%I,
     &                          MESH%NELMAX)
          CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_WEI(J)%GEO%NELMSK,
     &                          OBS_WEI(J)%GEO%IEMSK)
          CALL SET_OBS_SURROUND(OBS_WEI(J)%GEO,MESH)
          CALL SET_OBS_COUPLING(OBS_WEI(J)%GEO)
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        DO J=1,N_BRIDGES
!          CALL SET_OBS_SIDESWAY(OBS_BDG(J)%GEO,MESH,MESH%IKLE%I,
!     &                          MESH%NELMAX)
!          CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_BDG(J)%GEO%NELMSK,
!     &                          OBS_BDG(J)%GEO%IEMSK)
!          CALL SET_OBS_SURROUND(OBS_BDG(J)%GEO,MESH)
!          CALL SET_OBS_COUPLING(OBS_BDG(J)%GEO)
!        ENDDO
!      ENDIF
!
      IF(N_CLOSURES.GT.0) THEN
        DO J=1,N_CLOSURES
!         POLYLINE
!!          IF(OBS_PLY%L(OBS_CLS(J)%GEO%OID).EQ.1) THEN
          CALL SET_OBS_SIDESWAY(OBS_CLS(J)%GEO,MESH,MESH%IKLE%I,
     &                          MESH%NELMAX)
          CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_CLS(J)%GEO%NELMSK,
     &                          OBS_CLS(J)%GEO%IEMSK)
!           NO NEED FOR SURROUND SOUNDINGS OF A CLOSURE
!           NO NEED FOR COUPLING THROUGH A CLOSURE
!           NO NEED FOR ALLOCATING VARIABLES
!         POLYGONE
!!          ELSEIF(OBS_PLY%L(OBS_CLS(J)%GEO%OID).EQ.2) THEN
!!          ENDIF
        ENDDO
      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!        DO J=1,N_TIDALBARS
!          CALL SET_OBS_SIDESWAY(OBS_TBA(J)%GEO,MESH,MESH%IKLE%I,
!     &                          MESH%NELMAX)
!          CALL SET_OBS_BLOCKAGE(MESH%NELEM,OBS_TBA(J)%GEO%NELMSK,
!     &                          OBS_TBA(J)%GEO%IEMSK)
!          CALL SET_OBS_SURROUND(OBS_TBA(J)%GEO,MESH)
!          CALL SET_OBS_COUPLING(OBS_TBA(J)%GEO)
!        ENDDO
!      ENDIF
!
      IF(N_CTRLLOCS.GT.0) THEN
        DO J=1,N_CTRLLOCS
!         ONLY ONE PONDID POSSIBLE WITH CONTROL LOCATIONS
!          IF(OBS_CTR(J)%GEO%PONDID(1).LT.0) CYCLE
          CALL SET_CTR_LOCATION(OBS_CTR(J)%GEO,MESH,MESH%IKLE%I,
     &                          MESH%NELMAX)
          IF(.NOT.OBS_CTR(J)%GEO%CTRLS%PD) CYCLE
          CALL SET_CTR_SURROUND(OBS_CTR(J)%GEO,MESH)
        ENDDO
      ENDIF
!
      IF(N_CTRLJCTS.GT.0) THEN
        DO J=1,N_CTRLJCTS
!         ONLY ONE PONDID POSSIBLE WITH CONTROL LOCATIONS
!          IF(OBS_SWM(J)%GEO%PONDID(1).LT.0) CYCLE
          CALL SET_CTR_LOCATION(OBS_SWM(J)%GEO,MESH,MESH%IKLE%I,
     &                          MESH%NELMAX)
          IF(.NOT.OBS_SWM(J)%GEO%CTRLS%PD) CYCLE
          CALL SET_CTR_SURROUND(OBS_SWM(J)%GEO,MESH)
        ENDDO
      ENDIF
!
      IF(N_CULVERTS.GT.0) THEN
        DO J=1,N_CULVERTS
          CALL SET_LNK_RELATION(OBS_CVT(J)%GEO%LINKS,MESH,MESH%IKLE%I,
     &                          MESH%NELMAX)
          CALL SET_LNK_SURROUND(OBS_CVT(J)%GEO,MESH)
        ENDDO
      ENDIF
!
!      IF(N_BYPASSES.GT.0) THEN
!        DO J=1,N_BYPASSES
!          CALL SET_LNK_RELATION(OBS_BPS(J)%GEO%LINKS,MESH)
!          CALL SET_LNK_SURROUND(OBS_BPS(J)%GEO,MESH)
!        ENDDO
!      ENDIF
!
!      IF(N_TURBINES.GT.0) THEN
!        DO J=1,N_TURBINES
!          CALL SET_LNK_RELATION(OBS_TBI(J)%GEO%LINKS,MESH)
!          CALL SET_LNK_SURROUND(OBS_TBI(J)%GEO,MESH)
!        ENDDO
!      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     ACQUIRE INFO FROM LUOTS AND LUOHY
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_GEOMETRY
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE GET_OBS_BLOCKAGE
!                       ***************************
!
     &( BLOCKAGE,NELEM,AT,LT )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Set the closure coefficient, either as MASK or POROUS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| BLOCKAGE    |<->| BLOCKAGE VARIABLES DEFINED ON THE LOCAL MESH
!| NELEM       |-->| NUMBER OF ELEMENTS IN THE 2D MESH
!| AT          |-->| CURRENT TIME IN SECONDS
!| LT          |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-----------------------------------------------------------------------
!
      INTEGER, INTENT(IN) :: NELEM,LT
      DOUBLE PRECISION, INTENT(IN) :: AT
      DOUBLE PRECISION, INTENT(INOUT) :: BLOCKAGE(NELEM)
!
!-----------------------------------------------------------------------
!
      INTEGER J,I,IELEM,OJ
!
!-----------------------------------------------------------------------
!
!      COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
!      IF(N_BREACHES.GT.0) THEN
!        DO J=1,N_BREACHES
!          IF(OBS_BRC(J)%GEO%OMSK.NE.1) CYCLE
!          OJ = OBS_BRC(J)%GEO%NELMSK
!          IF(OJ.GT.0) THEN
!            DO I=1,OJ
!              IELEM = OBS_BRC(J)%GEO%IEMSK(I)
!              BLOCKAGE(IELEM) = 0.D0
!            ENDDO
!          ENDIF
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        DO J = 1,N_SLUICES
!          IF(OBS_SLU(J)%GEO%OMSK.NE.1) CYCLE
!          OJ = OBS_SLU(J)%GEO%NELMSK
!          IF(OJ.GT.0) THEN
!            DO I=1,OJ
!              IELEM = OBS_SLU(J)%GEO%IEMSK(I)
!              BLOCKAGE(IELEM) = 0.D0
!            ENDDO
!          ENDIF
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
        DO J=1,N_WEIRS
          IF(OBS_WEI(J)%GEO%OMSK.NE.1) CYCLE
          OJ = OBS_WEI(J)%GEO%NELMSK
          IF(OJ.GT.0) THEN
            DO I=1,OJ
              IELEM = OBS_WEI(J)%GEO%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        DO J=1,N_BRIDGES
!          IF(OBS_BDG(J)%GEO%OMSK.NE.1) CYCLE
!          OJ = OBS_BDG(J)%GEO%NELMSK
!          IF(OJ.GT.0) THEN
!            DO I=1,OJ
!              IELEM = OBS_BDG(J)%GEO%IEMSK(I)
!              BLOCKAGE(IELEM) = 0.D0
!            ENDDO
!          ENDIF
!        ENDDO
!      ENDIF
!
      IF(N_CLOSURES.GT.0) THEN
        DO J=1,N_CLOSURES
          OJ = OBS_CLS(J)%GEO%NELMSK
          IF(OJ.GT.0) THEN
!           USE OF MASKOB
            IF(OBS_CLS(J)%GEO%OMSK.EQ.1) THEN
              DO I=1,OJ
                IELEM = OBS_CLS(J)%GEO%IEMSK(I)
                BLOCKAGE(IELEM) = 0.D0
              ENDDO
!           USE OF POROS
            ELSEIF(OBS_CLS(J)%GEO%OMSK.EQ.2) THEN
              DO I=1,OJ
                IELEM = OBS_CLS(J)%GEO%IEMSK(I)
                BLOCKAGE(IELEM) = OBS_CLS(J)%POBS
              ENDDO
            ENDIF
          ENDIF
        ENDDO
      ENDIF
!
      IF(N_PONDS.GT.0) THEN
        DO J=1,N_PONDS
          OJ = OBS_PND(J)%NELMSK
          IF(OJ.GT.0) THEN
!           USE OF MASKOB
            DO I=1,OJ
              IELEM = OBS_PND(J)%IEMSK(I)
              BLOCKAGE(IELEM) = 0.D0
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!        DO J=1,N_TIDALBARS
!          OJ = OBS_TBA(J)%GEO%NELMSK
!          IF(OJ.GT.0) THEN
!            DO I=1,OJ
!              IELEM = OBS_TBA(J)%GEO%IEMSK(I)
!              DO K=1,NETAGE
!                BLOCKAGE(IELEM,K) = 0.D0
!              ENDDO
!            ENDDO
!          ENDIF
!        ENDDO
!      ENDIF
!
!     NO BLOCKAGES FOR THE CONTROL LOCATIONS AND THE LINKAGES
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_OBS_BLOCKAGE
!
!=======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_BEARINGS
!                       ***************************
!
     &( AT,LT )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief    Set the physical or hydrodynamical state of the structure
!
!history  S.E.BOURBAN (EDF R&D)
!+        21/08/2024
!+        V9P4
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AT          |-->| CURRENT TIME IN SECONDS
!| LT          |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: LT
      DOUBLE PRECISION, INTENT(IN) :: AT
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER J,OJ
!
!-----------------------------------------------------------------------
!
!     COPY INFLUENCED LOCATIONS ONTO EACH OBSTACLE
!
!      IF(N_BREACHES.GT.0) THEN
!        DO J=1,N_BREACHES
!          OJ = OBS_BRC(J)%GEO%NPOIN
!          IF(OJ.GT.0) THEN
!           FORCE THE BATHYMETRY
!            IF(OBS_WEI(J)%GEO%OMSK.EQ.3) THEN
!           FORCE THE HYDRO
!            ELSEIF(OBS_WEI(J)%GEO%OMSK.EQ.5) THEN
!            ENDIF
!          ENDIF
!        ENDDO
!      ENDIF
!
!      IF(N_SLUICES.GT.0) THEN
!        DO J=1,N_SLUICES
!          OJ = OBS_SLU(J)%GEO%NELMSK
!          IF(OJ.GT.0) THEN
!           FORCE THE BATHYMETRY
!            IF(OBS_SLU(J)%GEO%OMSK.EQ.3) THEN
!           FORCE THE HYDRO
!            ELSEIF(OBS_SLU(J)%GEO%OMSK.EQ.5) THEN
!            ENDIF
!          ENDIF
!        ENDDO
!      ENDIF
!
      IF(N_WEIRS.GT.0) THEN
        DO J=1,N_WEIRS
          OJ = OBS_WEI(J)%GEO%NPOIN
          IF(OJ.GT.0) THEN
!           FORCE THE HYDRO
            IF(OBS_WEI(J)%GEO%OMSK.EQ.5) THEN
            ENDIF
          ENDIF
        ENDDO
      ENDIF
!
!      IF(N_BRIDGES.GT.0) THEN
!        DO J=1,N_BRIDGES
!          OJ = OBS_BDG(J)%GEO%NPOIN
!          IF(OJ.GT.0) THEN
!           FORCE THE HYDRO
!            IF(OBS_WEI(J)%GEO%OMSK.EQ.5) THEN
!            ENDIF
!          ENDIF
!        ENDDO
!      ENDIF
!
!     NO BEARING ON CLOSURES AND PONDS, OR ON GENERATING TIDALBARS
!
!      IF(N_CLOSURES.GT.0) THEN
!      ENDIF
!
!      IF(N_PONDS.GT.0) THEN
!      ENDIF
!
!      IF(N_TIDALBARS.GT.0) THEN
!      ENDIF
!
!     NO BEARING ON CONTROL LOCATIONS AND LINKAGES EITHER
!
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_BEARINGS
!
!=======================================================================
!
!                   ******************************
                    SUBROUTINE WRT_OBS_INFORMATION
!                   ******************************
!
     &( )
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!brief   Writes out geometrical information about the obstacle,
!+       its pairs, its mates, its connectivity, etc.
!+       Called only once, at the begining.
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|     |-->|
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER I,J,K,L,M,PU,PD
      LOGICAL FOUND
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!
!-----------------------------------------------------------------------
!     __________________________________________________________________
!     WRITE the i2s STRUCTURE OF THE OBSTACLE (PAIRS)
!
      IF(N_WEIRS.GT.0) THEN
        WRITE(LU,*) "###################################"
        WRITE(LU,*) ":FileType i2s  ASCII  EnSim 1.0"
        WRITE(LU,*) ":EndHeader"
!
        DO J=1,N_WEIRS
!
          DO I=1,OBS_WEI(J)%GEO%NPAIRS
            PU = OBS_WEI(J)%GEO%PAIRS(I)%PU
            PD = OBS_WEI(J)%GEO%PAIRS(I)%PD
            IF(ABS(OBS_WEI(J)%GEO%PAIRS(I)%WAVE).EQ.1) THEN
              WRITE(LU,*) 2,OBS_WEI(J)%GEO%PAIRS(I)%WAVE,J
              WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(PU),
     &                    OBS_WEI(J)%GEO%YPOIN(PU)
              WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(PD),
     &                    OBS_WEI(J)%GEO%YPOIN(PD)
            ENDIF
          ENDDO
!
        ENDDO
      ENDIF
!     __________________________________________________________________
!     WRITE the xyz STRUCTURE OF THE OBSTACLE
!
      IF(N_WEIRS.GT.0) THEN
        WRITE(LU,*) "###################################"
        DO J=1,N_WEIRS
!
          DO I=1,OBS_WEI(J)%GEO%NPOIN
            WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(I),OBS_WEI(J)%GEO%YPOIN(I),
     &                  OBS_WEI(J)%GEO%WAVES(I)
          ENDDO
!
        ENDDO
      ENDIF
!     __________________________________________________________________
!     WRITE the t3v STRUCTURE OF THE OBSTACLE
!
      IF(N_WEIRS.GT.0) THEN
        WRITE(LU,*) "###################################"
        WRITE(LU,*) ":FileType t3v  ASCII  EnSim 1.0"
        K = 0
        DO J=1,N_WEIRS
          K = K + OBS_WEI(J)%GEO%NPOIN
        ENDDO
        WRITE(LU,*) ":NodeCount ",K
        WRITE(LU,*) ":ElementCount 1"
        WRITE(LU,*) ":ElementType  T3"
        WRITE(LU,*) ":EndHeader"
        DO J=1,N_WEIRS
!
          DO I=1,OBS_WEI(J)%GEO%NPOIN
            WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(I),OBS_WEI(J)%GEO%YPOIN(I),
     &                 OBS_WEI(J)%GEO%SOURCX(I),OBS_WEI(J)%GEO%SOURCY(I)
          ENDDO
!
        ENDDO
        WRITE(LU,*) "1 2 3"
      ENDIF
!     __________________________________________________________________
!     WRITE the i2s STRUCTURE OF THE OBSTACLE (MATES)
!
      IF(N_WEIRS.GT.0) THEN
        FOUND = .FALSE.
        DO J=1,N_WEIRS
          FOUND = FOUND.OR.OBS_WEI(J)%GEO%NMATES.GT.0
        ENDDO
        IF(FOUND) THEN
          WRITE(LU,*) "###################################"
          WRITE(LU,*) ":FileType i2s  ASCII  EnSim 1.0"
          WRITE(LU,*) ":EndHeader"
!
          DO J=1,N_WEIRS
!
            DO I=1,OBS_WEI(J)%GEO%NMATES
              IF(OBS_WEI(J)%GEO%MATES(I)%DIMS.GT.0) THEN
                DO K=1,OBS_WEI(J)%GEO%MATES(I)%DIMS
                  L = OBS_WEI(J)%GEO%MATES(I)%PM
                  M = OBS_WEI(J)%GEO%MATES(I)%S(K)
                  WRITE(LU,*) 2,L
                  WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(L),
     &                        OBS_WEI(J)%GEO%YPOIN(L)
                  WRITE(LU,*) OBS_WEI(J)%GEO%XPOIN(M),
     &                        OBS_WEI(J)%GEO%YPOIN(M)
                ENDDO
              ENDIF
            ENDDO
!
          ENDDO
!
        ENDIF
      ENDIF
!     __________________________________________________________________
!     WRITE the i2s STRUCTURE OF THE CONTROL LOCATION (MATES)
!
      IF(N_CTRLLOCS.GT.0) THEN
        FOUND = .FALSE.
        DO J=1,N_CTRLLOCS
          FOUND = FOUND.OR.OBS_CTR(J)%GEO%MATES(1)%DIMS.GT.0
        ENDDO
        IF(FOUND) THEN
          WRITE(LU,*) "###################################"
          WRITE(LU,*) ":FileType i2s  ASCII  EnSim 1.0"
          WRITE(LU,*) ":EndHeader"
!
          DO J=1,N_CTRLLOCS
!
            I = OBS_CTR(J)%GEO%CTRLS%PC
            IF(I.GT.0) THEN
              IF(OBS_CTR(J)%GEO%MATES(1)%DIMS.GT.0) THEN
                DO K=1,OBS_CTR(J)%GEO%MATES(1)%DIMS
                  M = OBS_CTR(J)%GEO%MATES(1)%S(K)
                  WRITE(LU,*) 2,0
                  WRITE(LU,*) OBS_CTR(J)%GEO%XPOIN(I),
     &                        OBS_CTR(J)%GEO%YPOIN(I)
                  WRITE(LU,*) OBS_CTR(J)%GEO%XPOIN(M),
     &                        OBS_CTR(J)%GEO%YPOIN(M)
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
!-----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE WRT_OBS_INFORMATION
!
!======================================================================
!
      END MODULE OBSTACLES
