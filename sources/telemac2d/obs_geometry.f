!
!                         *******************
                          MODULE OBS_GEOMETRY
!                         *******************
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Module containing all type definitions and subroutines
!+        to do with the geometry of obstacles, defined as masked,
!+        porous or passing areas through which fluxes are computed
!+        or controlled.
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!+        This work is inspired from work done at HR Wallingford
!+        by M.S. TURNBULL together with S.E. BOURBAN
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        26/04/2023
!+        V8P5
!+        Correction to OBS_GEOMETRY to work on a shared dataset
!+        acrosss all processors, including its memory
!+        allocation and deallocation.
!+        Restructuration of where is what
!
!history  S.E. BOURBAN (EDF R&D) M.S. TURNBULL (HRW)
!+        20/06/2023
!+        V8P5
!+        Adding control locations and linkages
!
!history  S.E.BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P0
!+        Allowing for pond-to-pond connectivity
!
!history  S.E. BOURBAN (EDF R&D)
!+        13/07/2024
!+        V9P0
!+        Extending the use of obstacles from 2D to 3D.
!
!details
!+       One polyline can be used for multiple obstacle definitions
!+         for instance if weirs of different crests are placed
!+         within the same barrier, or if a range of turbines are
!+         placed within the same length of the obstacle.
!+       Only one polyline can be used to mask an aera - the area
!+         masked is set by half the epai-distance from the
!+         polyline on either side of the polyline.
!+       The upstream and downstream sides of a polyline depends on
!+         the orientation of the polyline - upstream is on the right
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE INTERFACE_PARALLEL, ONLY: P_MAX, P_MIN, P_SUM
      USE BIEF_DEF
      USE DECLARATIONS_TELEMAC2D, ONLY: SPHERI
!
      IMPLICIT NONE
!
!======================================================================
!
!       1) TYPES OF STRUCTURES
!
!     NOTE:
!
!       MSK_OBS_ID, THE LAST OBSTACLE BRUSHING OVER THE OTHERS
!       (+ID) WHERE THE POLYLINES ARE
!       (-ID) WITHIN THE INFLUENCE OF THE EPAI ZONE
!
!       MSK_OBS_SIDE IDENTIFY NODES ON THE LEFT OR RIGHT OF THE OBSTACLE
!       (+ID) ON THE RIGHT WITHIN THE EPAI ZONE
!       (-ID) ON THE LEFT WITHIN THE EPAI ZONE
!
!       MSK_OBS_WAVE HAS A FRAME THAT CORRESPONDS TO MSK_OBS_SIDE, BUILD
!       IN SUCCESSIVE WAVES MOVING AWAY FROM THE OBSTABLE
!
!       MSK_OBS_ZERO HAS A FRAME THAT CORRESPONDS TO MSK_OBS_SIDE, USED
!       TO RESET THE POINT INSIDE A MASK TO ZERO WAVE
!
!       NIPIDS = NCSIZE+1 IN PARALLEL MODE OR 2 IN SCALAR MODE
!       IPIDS(1..NIPIDS) ARE POINTERS TO BLOCKS OF DATA FOR EACH
!         PROCESSOR, FOR DATA DEFINED AT POINTS OF THE MESH
!         => IPIDS(IPID:IPID+1) DEFINES RANGE ON THE CURRENT PROCESSOR
!         IT IS SET BASED ON MSK_OBS_SIDE
!
!       UNIQS(1..IPIDS(NIPIDS)-1) ARE EITHER 1 OR 0, WHERE THE 0
!         HIGHLIGHTS THE DUPLICATED NODES
!       IPOIN(1..IPIDS(NIPIDS)-1) ARE THE LOCAL NODE NUMBER WHERE
!         SOMETHING HAPPENDS DUE TO THE PRESENCE OF THE OBSTACLE
!         IT IS SET BASED ON MSK_OBS_SIDE .NE. 0
!       IEMSK(1..IPIDS(NIPIDS)-1) ARE THE LOCAL ELEMENT NUMBER WHERE
!         SOMETHING HAPPENDS DUE TO THE PRESENCE OF THE OBSTACLE
!         IT IS SET BASED ON MSK_OBS_ID .NE. 0
!
!       WAVES(1..IPIDS(NIPIDS)-1) = MSK_OBS_WAVE%I(IPOIN)
!       XPOIN(1..IPIDS(NIPIDS)-1) = X(IPOIN)
!       YPOIN(1..IPIDS(NIPIDS)-1) = Y(IPOIN)
!       ZPOIN(1..IPIDS(NIPIDS)-1) = LOCAL CREST
!       SOURCX(1..IPIDS(NIPIDS)-1) AND SOURCY(1..IPIDS(NIPIDS)-1)
!        ARE THE DIRECTIONAL DISTANCE TO THE OBSTACLE
!       SOURCQ(1..IPIDS(NIPIDS)-1) : CUMULATIVE DISCHARGE AT A NODE
!
!       IPOLY(1..IPIDS(NIPIDS)-1) ARE THE REFERENCE TO THE CLOSEST
!         SEGMENT ON THE POLYGON
!         FOR K FROM OBS_PLY%P(IOBS) TO OBS_PLY%P(IOBS+1)-2
!
!----------------------------------------------------------------------
!
      TYPE OBJ_POLYLINES
!
!       GEOMETRY AS READ FROM THE FILE
        INTEGER :: NPOLY = 0
        LOGICAL, ALLOCATABLE, DIMENSION(:) :: ISP3D
        CHARACTER(LEN=32), ALLOCATABLE, DIMENSION(:) :: N
        INTEGER, ALLOCATABLE, DIMENSION(:) :: P,L
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: EPAI
        INTEGER :: NPOIN = 0
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) ::
     &    XPOLY,YPOLY,ZPOLY,LPOLY
!
      END TYPE OBJ_POLYLINES
!
!----------------------------------------------------------------------
!
      TYPE OBJ_VARIABLES
!
        INTEGER NPOIN,NPLAN,NTRAC,MPOIN
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: H,M
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:) :: U,V,Z
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:,:) :: T
!
      END TYPE OBJ_VARIABLES
!
!----------------------------------------------------------------------
!
!     PIPELINES OR PAIRED CONTROL LOCATIONS
      TYPE OBJ_LINKS
        INTEGER PA,PB,LID
        DOUBLE PRECISION :: XA,YA,XB,YB,ZA,ZB,RA,RB
      END TYPE OBJ_LINKS
!
!----------------------------------------------------------------------
!
!     CONTROL LOCATIONS
      TYPE OBJ_CTRLS
        INTEGER :: PC = 0
        LOGICAL :: PD = .FALSE.
        DOUBLE PRECISION :: CTRLX,CTRLY,CTRLR
      END TYPE OBJ_CTRLS
!
!----------------------------------------------------------------------
!
!     PAIRED NODES, POINTERS TO IPID NUMBERING, AND LOCAL PARAMETERS
      TYPE OBS_PAIRS
        INTEGER :: PU,PD,WAVE
        DOUBLE PRECISION :: WIDTH,DATUM
      END TYPE OBS_PAIRS
!
!----------------------------------------------------------------------
!
!     PAIRED NODES, POINTERS TO THE IPIDS NUMBERING
      TYPE OBS_MATES
        INTEGER :: PM,DIMS
        INTEGER, ALLOCATABLE, DIMENSION(:) :: S
        DOUBLE PRECISION :: SUMA
      END TYPE OBS_MATES
!
!----------------------------------------------------------------------
!
!     TIME RELAXATION OF ARBITRARY VARIABLES
      TYPE OBS_RELAX
        INTEGER :: NLAX
        DOUBLE PRECISION :: ALAX
        CHARACTER(LEN=3) :: CLAX
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: VLAX
      END TYPE OBS_RELAX
!
!----------------------------------------------------------------------
!
      TYPE OBJ_OBSTACLE
!
!       META DATA AND PARAMETERS
        CHARACTER(LEN=32) NAME
        INTEGER OID,OBJ
        INTEGER OMSK,NLAX
        DOUBLE PRECISION EPAI,EINF,WIDTH,ALAX
!
!       MASKING OF ELEMENTS (NUMBER OF ELEMENTS, ELEMENT NUMBERS)
        INTEGER :: NELMSK
        INTEGER, ALLOCATABLE, DIMENSION(:) :: IEMSK
!
!       CONNECTIONS POINTING TO ONE STORAGE POND
        INTEGER :: PONDID(2)
!
!       CONNECTIONS POINTING TO ONE CONTROL LOCATION
!        LOGICAL :: ISCTRL
!        TYPE(OBJ_CTRL), POINTER :: CTRL
!
!       CONNECTIONS BETWEEN NODES AND INFLUENCED AREAS
        INTEGER, ALLOCATABLE, DIMENSION(:) :: ROOTS
        TYPE(OBJ_CTRLS) :: CTRLS
        TYPE(OBJ_LINKS) :: LINKS
        INTEGER :: NPAIRS
        TYPE(OBS_PAIRS), ALLOCATABLE, DIMENSION(:) :: PAIRS
        INTEGER :: NMATES
        TYPE(OBS_MATES), ALLOCATABLE, DIMENSION(:) :: MATES
        INTEGER :: N1LAX,N2LAX
        TYPE(OBS_RELAX), ALLOCATABLE, DIMENSION(:,:) :: RELAX
!
!       GEOMETRY AS INTERPRETED ON OBSTACLES
        INTEGER NIPIDS,NPOIN,NUNIQS
        INTEGER, ALLOCATABLE, DIMENSION(:) :: IPIDS,IPOIN
        INTEGER, ALLOCATABLE, DIMENSION(:) :: UNIQS,IPOLY
        INTEGER :: NWAVES = 0
        INTEGER, ALLOCATABLE, DIMENSION(:) :: WAVES,IPID
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) ::
     &    XPOIN,YPOIN,SOURCX,SOURCY,SOURCQ,DPOLY,ZPOLY,SURFAC,WIDTHS
!
      END TYPE OBJ_OBSTACLE
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!       OBS_PLY STORES ALL POLYGONS SHARED FOR ALL PROCESSORS
!       OBS%VAR ARE COPIES AT ALL TIME STEPS OF ALL NECESSARY VARIABLES
!         WITHIN THE SUBSET OF THE INFLUED NODES FOR THE COMPUTATION
!         OF THE HYDRAULIC LAWS AND TRANSPORT EQUATIONS.
!         ALL PROCESSORS SHARE THE ENTIRE SUBSET FOR ALL OBSTACLES
!       MSK_OBS_**** ARE TEMPORARY VARIABLES ON THE TELEMAC MESH
!         AND ARE SHARED ACCROSS PROCESSORS USING PARCOM
!
!----------------------------------------------------------------------
!
      TYPE(OBJ_POLYLINES) :: OBS_PLY
!
!     GEOMETRY AS INTERPRETED ON THE MESH - ALLOCATED BY POINT_OBSTACLE
      INTEGER, ALLOCATABLE, DIMENSION(:) :: MSK_OBS_ID
      TYPE(BIEF_OBJ) :: MSK_OBS_SIDE,MSK_OBS_WAVE,MSK_OBS_ZERO,MSK_PND
!
      SAVE
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_OBS_PONDSWAY
!                     ***************************
!
     &( OID, MESH,IKLE,NELMAX )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    THIS SUBROUTINE OPERATES ON POLYGONS REPRESENTING PONDS
!+        IT IDENTIFIES THE ELEMENTS WITHIN THE MESH THAT ARE WITHIN
!+          THE POND, MORE PRECISELY THOSE ELEMENT WITH ALL THREE
!+          NODES WITHIN THE POND
!
!history  S.E.BOURBAN (EDF R&D)
!+        13/07/2023
!+        V8P5
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| OID            |-->| POLYGON ID ASSOCIATED TO THE POND
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!| IKLE           |-->| CONNECTIVITY MATRIX OF THE MESH (SIZE NELEMx3)
!| NELMAX         |-->| JUST TO DIMENSION IKLE AS A 2D ARRAY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: OID, NELMAX
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      INTEGER IELEM,IPOIN,J,NP
      LOGICAL INSIDE
      DOUBLE PRECISION XOA,YOA,XOB,YOB
!
      LOGICAL INPOLY
      EXTERNAL INPOLY
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     WORKING ARRAYS, FOR A GIVEN POND
      MSK_OBS_ID = 0
!
!     _________________________________________________________________
!     - DEFINES THE POND
!
      NP = OBS_PLY%P(OID+1)-OBS_PLY%P(OID)
!     ~~~> CHECK FOR DUPLICATE NODES WHEN POLYGON IS CLOSED
      XOA = OBS_PLY%XPOLY(OBS_PLY%P(OID))
      YOA = OBS_PLY%YPOLY(OBS_PLY%P(OID))
      XOB = OBS_PLY%XPOLY(OBS_PLY%P(OID+1)-1)
      YOB = OBS_PLY%YPOLY(OBS_PLY%P(OID+1)-1)
      IF( ((XOA-XOB)*(XOA-XOB)+(YOA-YOB)*(YOA-YOB)).LT.1.D-6 ) THEN
        NP = NP - 1
      ENDIF
!     _________________________________________________________________
!     - IDENTIFY ALL ELEMENTS WITHIN THE POND
!
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH
      DO IELEM = 1,MESH%NELEM
!
!     ~~~> FOR EACH NODE OF A GIVEN ELEMENT
        INSIDE = .TRUE.
        DO J = 1,3
          IPOIN = IKLE(IELEM,J)
          INSIDE = INSIDE .AND. INPOLY( MESH%X%R(IPOIN),MESH%Y%R(IPOIN),
     &      OBS_PLY%XPOLY(OBS_PLY%P(OID):),
     &      OBS_PLY%YPOLY(OBS_PLY%P(OID):), NP )
        ENDDO
!
!     ~~~> FOUND AN ELEMENT WITHIN THE POND, TAG THE NODES
        IF( INSIDE ) THEN
          MSK_OBS_ID(IELEM) = OID
          DO J = 1,3
            MSK_PND%I(IKLE(IELEM,J)) = OID
          ENDDO
        ENDIF
!
      ENDDO   ! IELEM = 1,MESH%NELEM
!
!     EXCHANGE MAXIMUMS BETWEEN PROCESSORS
      IF( NCSIZE.GT.1 ) THEN
        CALL PARCOM2I( MSK_PND%I,MSK_PND%I,MSK_PND%I,
     &                 MESH%NPOIN,1,3,1,MESH )
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_PONDSWAY
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_OBS_SIDESWAY
!                     ***************************
!
     &( O, MESH,IKLE,NELMAX )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    THIS SUBROUTINE OPERATES ON OBJ_OBSTACLE
!+        IT IDENTIFIES THE POSSIBLY MASKED ELEMENTS ON EITHER SIDE
!+          OF THE OBSTACLE, IN TWO WAVES:
!+        - FIRST IDENTIFY THOSE ELEMENTS THAT ACTUALLY CROSS THE
!+          POLYLINES, AND AT THE SAME TIME, IDENTIFY THE NODES ON
!+          THE RIGHT AND LEFT OF THAT POLYLINE.
!+        - THEN ITERATIVELY PROPAGATE THE LEFT AND RIGHT INFORMATION
!+          AWAY FROM THE SEGMENTS FOR AS LONG AS THERE ARE NODES
!+          FOUND WITHIN THE EPAI ZONE (AT LEAST ONE NODE WITHIN
!+          WITHIN THE ZONE WILL ACTIVE THE ENTIRE WAVE).
!+        THIS SUBROUTINE ALSO COMPUTES THE GEOMETRICAL PORPERTIES
!+          FOR EACH NODE ON EITHER SIDE OF THE OBSTACLE, SUCH AS
!+          DISTANCE TO THE OBSTACLE
!+          OF THE OBSTACLE, OR BOTTOM ELEVATION AT THOSE NODES
!+        IT CREATES ARRAYS THAT ARE GLOBAL TO ALL PROCESSORS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O              |-->| STRUCTURE OF THE OBJECT
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!| IKLE           |-->| CONNECTIVITY MATRIX OF THE MESH (SIZE NELEMx3)
!| NELMAX         |-->| JUST TO DIMENSION IKLE AS A 2D ARRAY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(IN) :: O
      INTEGER, INTENT(IN) :: NELMAX
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      INTEGER IELEM,IPOIN, J,K,ILR,I1,I2,I3,MINI,MAXI,WAVE,IFOUND,P(2)
      LOGICAL CROSS,FIOBS
      DOUBLE PRECISION XP,YP,XJ,YJ, XOA,YOA,XOB,YOB, DET,CSQ, DA,DB,
     &  DIST,DOST,ALPHA,GAMMA
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     WORKING ARRAYS, FOR A GIVEN OBSTACLE
      MSK_OBS_ID = 0
      MSK_OBS_SIDE%I = 0
      MSK_OBS_WAVE%I = 0
      MSK_OBS_ZERO%I = 0
!
!     _________________________________________________________________
!     FIRST PASS:
!     - IDENTIFY THE INTERSECTING ELEMENTS
!     - IDENTIFY THE HIGHLIGHTED SIDE NODES OF CROSSING SEGMENTS
!     ( AT FIRST SIDE IS JUST USED TO TRACK OID, WHILE WAVE IS SIGNED)
!
      WAVE = 1
!
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH
      DO IELEM = 1,MESH%NELEM
!
!     ~~~> FOR EACH SEGMENT AROUND THIS ELEMENT
        DO J = 1,3
          I1 = IKLE(IELEM,J)
          I2 = IKLE(IELEM,MOD(J,3)+1)
          IF( (MSK_PND%I(I1)*MSK_PND%I(I2)).NE.0 ) CYCLE
          CROSS = .FALSE.
!
!     ~~~> FOR EACH LINE OF THE POLYLINE
          DO K = OBS_PLY%P(O%OID),OBS_PLY%P(O%OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            CALL INTERSECT(MESH%X%R(I1),MESH%Y%R(I1),
     &        MESH%X%R(I2),MESH%Y%R(I2),XOA,YOA,XOB,YOB, DET,CROSS)
            IF( CROSS ) EXIT
          ENDDO
!
!     ~~~> FOUND AN INTERSECTION
          IF( CROSS ) THEN
!
            ILR = 1
            IF( DET.GT.1.D-12 ) ILR = -1
!
!           ADD-UP TO LEFT/RIGHT NODES
            CALL DIST2LINE( MESH%X%R(I1),MESH%Y%R(I1),
     &        XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
!            DIST = DA*DA+DB*DB
            IF( ABS(CSQ).LT.0.5D0 ) THEN
!              MSK_OBS_SIDE%I(I1) = ILR*O%OID
!              IF( DIST .GT. 1.D-6 ) THEN
              MSK_OBS_WAVE%I(I1) = ILR*WAVE
!              ENDIF
              MSK_OBS_ZERO%I(I1) = 1
!              WRITE(LU,*) MESH%X%R(I1),MESH%Y%R(I1),ILR*WAVE
            ENDIF
!           ADD-UP TO RIGHT/LEFT NODES
            CALL DIST2LINE( MESH%X%R(I2),MESH%Y%R(I2),
     &        XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
!           DIST = DA*DA+DB*DB
            IF( ABS(CSQ).LT.0.5D0 ) THEN
!              MSK_OBS_SIDE%I(I2) = -ILR*O%OID
!              IF( DIST .GT. 1.D-6 ) THEN
              MSK_OBS_WAVE%I(I2) = -ILR*WAVE
!              ENDIF
              MSK_OBS_ZERO%I(I2) = 1
!              WRITE(LU,*) MESH%X%R(I2),MESH%Y%R(I2),-ILR*WAVE
            ENDIF
!            WRITE(LU,*) 2,ILR
!            WRITE(LU,*) MESH%X%R(I1),MESH%Y%R(I1), ILR*WAVE
!            WRITE(LU,*) MESH%X%R(I2),MESH%Y%R(I2),-ILR*WAVE
!
          ENDIF   ! ( CROSS )
        ENDDO   ! J = 1,3
      ENDDO   ! IELEM = 1,MESH%NELEM
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) BETWEEN PROCESSORS
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,2,MESH )
!
      ENDIF
      IF( O%NWAVES.EQ.1 ) GOTO 200
!     _________________________________________________________________
!     SECOND PASS:
!     - IDENTIFY THE NODES WITHIN THE EPAI ZONE (CONSTRAINED)
!
!     ~~~> FOR EACH NODE WITHIN THIS MESH
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
!
        IF( MSK_OBS_WAVE%I(IPOIN).EQ.0 ) THEN
!
          DIST = HUGE(O%EPAI)
!     ~~~> FOR EACH LINE OF THE POLYLINE
          DO K = OBS_PLY%P(O%OID),OBS_PLY%P(O%OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            CALL DIST2LINE( MESH%X%R(IPOIN),MESH%Y%R(IPOIN),
     &        XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
            IF( CSQ.LT.-0.5D0 .AND.
     &          K.NE.OBS_PLY%P(O%OID) ) CSQ = 0.D0
            IF( CSQ.GT.0.5D0 .AND.
     &          K.NE.OBS_PLY%P(O%OID+1)-2 ) CSQ = 0.D0
            IF( ABS(CSQ).LT.0.5D0 .AND.
     &          SQRT(DA*DA+DB*DB).LT.DIST ) THEN
              DIST = SQRT(DA*DA+DB*DB)
              ILR = 1
              IF( DET.GT.1.D-12 ) ILR = -1
            ENDIF
          ENDDO
!     ~~~> IF NODE WITHIN EPAI ZONE ...
          IF( DIST.LT.O%EPAI/2.D0 ) THEN
            MSK_OBS_WAVE%I(IPOIN) = ILR*WAVE
            MSK_OBS_ZERO%I(IPOIN) = 1
!            WRITE(LU,*) MESH%X%R(IPOIN),MESH%Y%R(IPOIN),ILR*WAVE
          ENDIF
!
        ENDIF
      ENDDO  ! IPOIN = 1,MESH%NPOIN
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) BETWEEN PROCESSORS
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,2,MESH )
!
      ENDIF
!
!     FINAL COVERING OF ELEMENTS FOR WAVE = 1 (INCLUDING EPAI)
      DO IELEM = 1,MESH%NELEM
!
        I1 = MSK_OBS_WAVE%I(IKLE(IELEM,1))
        I2 = MSK_OBS_WAVE%I(IKLE(IELEM,2))
        I3 = MSK_OBS_WAVE%I(IKLE(IELEM,3))
        IF( I1*I2*I3.NE.0 ) THEN
          MSK_OBS_ID(IELEM) = O%OID
!          WRITE(LU,*) 4,ILR*WAVE
!          WRITE(LU,*) MESH%X%R(IKLE(IELEM,1)),MESH%Y%R(IKLE(IELEM,1))
!          WRITE(LU,*) MESH%X%R(IKLE(IELEM,2)),MESH%Y%R(IKLE(IELEM,2))
!          WRITE(LU,*) MESH%X%R(IKLE(IELEM,3)),MESH%Y%R(IKLE(IELEM,3))
!          WRITE(LU,*) MESH%X%R(IKLE(IELEM,1)),MESH%Y%R(IKLE(IELEM,1))
        ENDIF
!
      ENDDO   ! IELEM = 1,MESH%NELEM
!
!     _________________________________________________________________
!     THIRD PASS:
!     - COMPUTES HIGHTLIGHTED NODES' DISTANCE TO SEGMENTS
!
!     ~~~> LOOP OVER SAY 3 MORE WAVES
 100  CONTINUE
      IF( O%NWAVES.NE.0 .AND. O%NWAVES.LE.WAVE ) GOTO 200
      WAVE = WAVE + 1
      IFOUND = 0
!
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH - SEARCH AT LEAST ONE NODE
      DO IELEM = 1,MESH%NELEM
        IF( MSK_OBS_ID(IELEM).EQ.0 ) THEN
!
          FIOBS = .FALSE.
          DO J = 1,3
            K = IKLE(IELEM,J)
            IF( ABS(MSK_OBS_WAVE%I(K)).NE.0 ) FIOBS = .TRUE.
            !IF( ABS(MSK_OBS_SIDE%I(K)).EQ.O%OID ) FIOBS = .TRUE.
            MSK_OBS_ZERO%I(K) = WAVE * MSK_OBS_ZERO%I(K)
          ENDDO
          IF( FIOBS ) THEN
!
            DIST = HUGE(O%EINF)
            I1 = IKLE(IELEM,1)
            I2 = IKLE(IELEM,2)
            I3 = IKLE(IELEM,3)
            XP = ( MESH%X%R(I1) + MESH%X%R(I2) + MESH%X%R(I3) )/3.D0
            YP = ( MESH%Y%R(I1) + MESH%Y%R(I2) + MESH%Y%R(I3) )/3.D0
!     ~~~> FOR EACH LINE OF THE POLYLINE
            DO K = OBS_PLY%P(O%OID),OBS_PLY%P(O%OID+1)-2
              XOA = OBS_PLY%XPOLY(K)
              YOA = OBS_PLY%YPOLY(K)
              XOB = OBS_PLY%XPOLY(K+1)
              YOB = OBS_PLY%YPOLY(K+1)
              CALL DIST2LINE( XP,YP,XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
              DIST = MIN( DIST, SQRT(DA*DA+DB*DB) )
            ENDDO
!     ~~~> IF ELEMENT WITHIN EPAI ZONE ...
            IF( DIST.LT.O%EINF/2.D0 ) IFOUND = 1
!
          ENDIF ! ( FIOBS )
!
        ENDIF
      ENDDO   ! IELEM = 1,MESH%NELEM
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH - MARK ALL IF FOUND
      IFOUND = P_MAX(IFOUND)
      IF( IFOUND.EQ.1 ) THEN
        DO IELEM = 1,MESH%NELEM
          IF( MSK_OBS_ID(IELEM).EQ.0 ) THEN
!
            FIOBS = .FALSE.
            DO J = 1,3
              K = IKLE(IELEM,J)
              IF( ABS(MSK_OBS_WAVE%I(K)).NE.0 ) FIOBS = .TRUE.
              !IF( ABS(MSK_OBS_SIDE%I(K)).EQ.O%OID ) FIOBS = .TRUE.
            ENDDO
            IF( FIOBS ) THEN
              MSK_OBS_ID(IELEM) = -O%OID
            ENDIF
!
          ENDIF
        ENDDO   ! IELEM = 1,MESH%NELEM
      ELSE
        WAVE = WAVE - 1
      ENDIF
!
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH
      DO IELEM = 1,MESH%NELEM
        IF( MSK_OBS_ID(IELEM).LT.0 ) THEN
!
          MINI = 0
          MAXI = 0
          DO J = 1,3
            K = IKLE(IELEM,J)
            SELECT CASE ( MSK_OBS_WAVE%I(K) )
            CASE( :-1 )
              MINI = MINI - 1
            CASE( 1: )
              MAXI = MAXI + 1
            END SELECT
          ENDDO
!
          IF( MAXI.GT.0 .AND. MINI.EQ.0 ) THEN
            DO J = 1,3
              K = IKLE(IELEM,J)
              IF( MSK_OBS_WAVE%I(K).EQ.0 ) THEN
              !IF( MSK_OBS_SIDE%I(K).EQ.0 ) THEN
                MSK_OBS_WAVE%I(K) = WAVE
                !MSK_OBS_SIDE%I(K) = O%OID
!                WRITE(LU,*) MESH%X%R(K),MESH%Y%R(K),WAVE
              ENDIF
            ENDDO
          ELSEIF( MINI.LT.0 .AND. MAXI.EQ.0 ) THEN
            DO J = 1,3
              K = IKLE(IELEM,J)
              IF( MSK_OBS_WAVE%I(K).EQ.0 ) THEN
              !IF( MSK_OBS_SIDE%I(K).EQ.0 ) THEN
                MSK_OBS_WAVE%I(K) = -WAVE
                !MSK_OBS_SIDE%I(K) = -O%OID
!                WRITE(LU,*) MESH%X%R(K),MESH%Y%R(K),-WAVE
              ENDIF
            ENDDO
          ENDIF
!
        ENDIF ! MSK_OBS_ID
      ENDDO
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) BETWEEN PROCESSORS
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,2,MESH )
!
      ENDIF
!
      IF( IFOUND.EQ.1 ) GOTO 100
 200  CONTINUE
!
!     ~~~> FINAL CORRECTION FOR THE EXTREMITIES OF OBSTACLE
!
      P(1) = OBS_PLY%P(O%OID)
      P(2) = OBS_PLY%P(O%OID+1)-2
!
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
!
        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
          DO K = 1,2
!
!     ~~~> LOOKING AT THE ONE END OF THE POLYLINE
            XOA = OBS_PLY%XPOLY(P(K))
            YOA = OBS_PLY%YPOLY(P(K))
            XOB = OBS_PLY%XPOLY(P(K)+1)
            YOB = OBS_PLY%YPOLY(P(K)+1)
            CALL DIST2LINE( MESH%X%R(IPOIN),MESH%Y%R(IPOIN),
     &            XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
!
!     ~~~> COMPLETLY REMOVING THE EXTREMITIES
            IF( ABS(CSQ).GT.0.5D0 ) THEN
              MSK_OBS_WAVE%I(IPOIN) = 0
              MSK_OBS_ZERO%I(IPOIN) = 0
            ENDIF
!
          ENDDO ! ( K = 1,2 )
        ENDIF
!
      ENDDO  ! ( IPOIN = 1,MESH%NPOIN )
!
!     ~~~> FINAL CORRECTION FOR THE DUPLICATE WAVES
!
      ALPHA = 0.9740867242D0 ! 1.D0/4.D0
      ALPHA = 0.933066742D0  ! 1.D0/4.D0
!
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
!
        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
!
          DO K = 1,2
!
!     ~~~> LOOKING AT THE ONE END OF THE POLYLINE
            XOA = OBS_PLY%XPOLY(P(K))
            YOA = OBS_PLY%YPOLY(P(K))
            XOB = OBS_PLY%XPOLY(P(K)+1)
            YOB = OBS_PLY%YPOLY(P(K)+1)
            CALL DIST2LINE( MESH%X%R(IPOIN),MESH%Y%R(IPOIN),
     &            XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
!
!     ~~~> THIS DEFINES THE CONE OF VISION PI/8
!            IF( ABS(CSQ).GT.0.5D0 ) THEN
            DOST = SQRT( DA*DA+DB*DB )
            DO J = 1,MESH%NPOIN
              IF( J.EQ.IPOIN .OR. MSK_OBS_WAVE%I(J).EQ.0 ) CYCLE
              IF( MSK_OBS_WAVE%I(J).EQ.MSK_OBS_WAVE%I(IPOIN) ) THEN
                XJ = MESH%X%R(J)-MESH%X%R(IPOIN)
                YJ = MESH%Y%R(J)-MESH%Y%R(IPOIN)
                DIST = SQRT( XJ*XJ+YJ*YJ )
                GAMMA = ( DA*XJ+DB*YJ )/( DOST*DIST )
                IF( GAMMA.GE.ALPHA ) THEN
                  CALL DIST2LINE( MESH%X%R(J),MESH%Y%R(J),
     &              XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
                  DIST = SQRT( DA*DA+DB*DB )
                  IF( DOST.LT.DIST) THEN
!      WRITE(LU,*) IPOIN,J,MSK_OBS_WAVE%I(IPOIN),MSK_OBS_WAVE%I(J)
!      WRITE(LU,*) ABS(GAMMA).LE.ALPHA,DOST,DIST,GAMMA
                    MSK_OBS_WAVE%I(IPOIN) = 0
                    MSK_OBS_ZERO%I(IPOIN) = 0
                  ENDIF
                ENDIF
              ENDIF
            ENDDO ! ( J = 1,MESH%NPOIN )
!            ENDIF
          ENDDO ! ( K = 1,2 )
!
        ENDIF
!
      ENDDO ! ( IPOIN = 1,MESH%NPOIN )
!
!     FINAL COVERING OF POINTS SET FOR WAVE = 0
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_OBS_ZERO%I(IPOIN).EQ.1 .OR. MSK_PND%I(IPOIN).NE.0 ) THEN
          MSK_OBS_WAVE%I(IPOIN) = 0
        ENDIF
!        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
!          WRITE(LU,*)
!     &      MESH%X%R(IPOIN),MESH%Y%R(IPOIN),MSK_OBS_WAVE%I(IPOIN)
!        ENDIF
      ENDDO   ! IPOIN = 1,MESH%NPOIN
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) BETWEEN PROCESSORS
!
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,1,MESH )
!
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_SIDESWAY
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_CTR_LOCATION
!                     ***************************
!
     &( O, MESH,IKLE,NELMAX )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    THIS SUBROUTINE OPERATES ON THE OBJ_OBSTACLE
!+        THIS SUBROUTINE IDENTIFY THE NODE NUMBER AND ITS POSSIBLE
!+          MATES THAT WILL BE USED AS A REFERENCED LOCATION TO GATHER
!+          FLOW, LEVEL, TOTAL LOAD, ETC. TO CONTROL STRUCTURAL ASPECTS
!+          OF THE OBSTACLE.
!
!history  S.E.BOURBAN (EDF R&D)
!+        20/06/2023
!+        V8P4
!+        Initial implementation.
!
!history  S.E.BOURBAN (EDF R&D)
!+        20/06/2023
!+        V8P4
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O              |-->| STRUCTURE OF THE OBJECT
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!| IKLE           |-->| CONNECTIVITY MATRIX OF THE MESH (SIZE NELEMx3)
!| NELMAX         |-->| JUST TO DIMENSION IKLE AS A 2D ARRAY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      INTEGER, INTENT(IN) :: NELMAX
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      INTEGER IPOIN,IELEM, J,K, IA,IB
      DOUBLE PRECISION DIST, DA,DB
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     WORKING ARRAYS, FOR A GIVEN OBSTACLE
      MSK_OBS_ZERO%I = 0
!
!     _________________________________________________________________
!     SPECIAL CASE FOR JUNCTIONS:
!     - CHECK IF THE NEAREST KNOWN NODE IS WITHIN A POND
      IF( O%CTRLS%PC.GT.0 ) THEN
!
!     ~~~> YOU NEED TO FIND ONLY ONE NODE ON ONE PROCESSOR
        DO IPOIN = 1,MESH%NPOIN
          DIST = SQRT( ( MESH%X%R(IPOIN)-O%CTRLS%CTRLX )**2 +
     &               ( MESH%Y%R(IPOIN)-O%CTRLS%CTRLY )**2 )
          IF( DIST.LE.1.D-13 .AND. O%CTRLS%PC.EQ.IPOIN ) THEN
            IF( MSK_PND%I(IPOIN).NE.0 ) THEN
              O%PONDID(1) = -MSK_PND%I(IPOIN)
            ELSE
              MSK_OBS_ZERO%I(IPOIN) = 1
              O%CTRLS%PD = .TRUE.
            ENDIF
            EXIT
          ENDIF
        ENDDO  ! IPOIN = 1,MESH%NPOIN
!
!     _________________________________________________________________
!     FIRST PASS:
!     - IDENTIFY THE NEAREST NODE TO THE CONTROL LOCATION
      ELSE
!
!     ~~~> FOR EACH NODE WITHIN THIS MESH
        DA = HUGE(O%CTRLS%CTRLR)
        IA = 0
        DO IPOIN = 1,MESH%NPOIN
!         IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
!
!         DISTANCE TO THE CONTROL LOCATION
          DIST = SQRT( ( MESH%X%R(IPOIN)-O%CTRLS%CTRLX )**2 +
     &               ( MESH%Y%R(IPOIN)-O%CTRLS%CTRLY )**2 )
          IF( DIST.LE.DA ) THEN
            IA = IPOIN
            DA = DIST
          ENDIF
!
        ENDDO  ! IPOIN = 1,MESH%NPOIN
!
!     ~~~> EXCHANGE MINIMUM DISTANCE BETWEEN PROCESSORS
        DB = DA
        IF( NCSIZE.GT.1 ) THEN
          DB = P_MIN( DB )
        ENDIF
!
!     ~~~> SELECT THE FEW NODES LEFT THAT MATCH THE MINIMUM DISTANCE
        IB = 0
        IF( ABS(DB-DA).LT.1D-13 .AND. DB.LE.O%CTRLS%CTRLR ) IB = IA
!
!     ~~~> USE THE GLOBAL NODE NUMBER TO FIND AND PICK JUST ONE
        IF( NCSIZE.GT.1 ) THEN
!
!         MAX BECAUSE IB WAS INITIALLY SET TO 0
          IF( IB.NE.0 ) IB = MESH%KNOLG%I(IB)
          IB = P_MAX( IB )
          IF( IA.NE.0 ) THEN
            IF( MESH%KNOLG%I(IA).EQ.IB ) THEN
              IF( MSK_PND%I(IA).NE.0 ) THEN
                O%PONDID(1) = -MSK_PND%I(IA)
              ELSE
                MSK_OBS_ZERO%I(IA) = 1
              ENDIF
            ENDIF
          ENDIF
          CALL PARCOM2I( MSK_OBS_ZERO%I,MSK_OBS_WAVE%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,1,MESH )
!
        ELSE
          IF( IB.NE.0 ) THEN
            IF( MSK_PND%I(IA).NE.0 ) THEN
              O%PONDID(1) = -MSK_PND%I(IA)
            ELSE
              MSK_OBS_ZERO%I(IB) = 1
            ENDIF
          ENDIF
        ENDIF
!
      ENDIF ! ( O%CTRLS%PC )
      O%CTRLS%PC = 0
!
!     _________________________________________________________________
!     SECOND PASS:
!     - IDENTIFY THE NEAREST NODES AS MATES OF THE CONTROL LOCATION
      IF( O%PONDID(1).EQ.0 ) THEN
!
!     ~~~> FOR EACH NODE WITHIN THIS MESH
        DO IPOIN = 1,MESH%NPOIN
          IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
          IF( MSK_OBS_ZERO%I(IPOIN).EQ.1 ) CYCLE
!
!         DISTANCE TO THE CONTROL LOCATION
          IF( IB.NE.0 ) THEN
            DA = SQRT( ( MESH%X%R(IPOIN)-O%CTRLS%CTRLX )**2 +
     &               ( MESH%Y%R(IPOIN)-O%CTRLS%CTRLY )**2 )
            IF( DA.LE.O%CTRLS%CTRLR ) MSK_OBS_ZERO%I(IPOIN) = -1
          ENDIF
!
        ENDDO  ! IPOIN = 1,MESH%NPOIN
!
!       FINAL EXCHANGE BETWEEN PROCESSORS
!
        IF( NCSIZE.GT.1 ) THEN
          CALL PARCOM2I( MSK_OBS_ZERO%I,MSK_OBS_WAVE%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,1,MESH )
        ENDIF
!
      ENDIF ! ( O%PONDID(1) )
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_CTR_LOCATION
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_LNK_RELATION
!                     ***************************
!
     &( L, MESH,IKLE,NELMAX )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    THIS SUBROUTINE OPERATES ON THE OBJ_LINK
!+        THIS SUBROUTINE IDENTIFY THE NODE NUMBER AND ITS POSSIBLE
!+          MATES THAT WILL BE USED AS A REFERENCED LOCATION TO GATHER
!+          FLOW, LEVEL, TOTAL LOAD, ETC. TO CONTROL STRUCTURAL ASPECTS
!+          OF THE OBSTACLE.
!
!history  S.E.BOURBAN (EDF R&D)
!+        20/06/2023
!+        V8P4
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| L              |-->| STRUCTURE OF THE OBJECT
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!| IKLE           |-->| CONNECTIVITY MATRIX OF THE MESH (SIZE NELEMx3)
!| NELMAX         |-->| JUST TO DIMENSION IKLE AS A 2D ARRAY
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_LINKS), INTENT(INOUT) :: L
      INTEGER, INTENT(IN) :: NELMAX
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      INTEGER IPOIN,IELEM, J,K, IA,IB, IAP,IBP
      DOUBLE PRECISION DA,DB, DAP,DBP, DIST
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     WORKING ARRAYS, FOR A GIVEN OBSTACLE
      MSK_OBS_ZERO%I = 0
      L%PA = 0
      L%PB = 0
      IF( L%RA.LT.0.D0 .OR. L%RB.LT.0.D0 ) RETURN
!
!     _________________________________________________________________
!     - DEFINES THE ENDS OF THE LINKAGE
      L%XA = OBS_PLY%XPOLY(OBS_PLY%P(L%LID))
      L%YA = OBS_PLY%YPOLY(OBS_PLY%P(L%LID))
      L%ZA = OBS_PLY%ZPOLY(OBS_PLY%P(L%LID))
      L%XB = OBS_PLY%XPOLY(OBS_PLY%P(L%LID+1)-1)
      L%YB = OBS_PLY%YPOLY(OBS_PLY%P(L%LID+1)-1)
      L%ZB = OBS_PLY%ZPOLY(OBS_PLY%P(L%LID+1)-1)
!     _________________________________________________________________
!     - DEFINES THE MOMENTUM DIRECTIONS AT THE ENDS OF THE LINKAGE
!
!     _________________________________________________________________
!     FIRST PASS :
!     - IDENTIFY THE NEAREST NODE TO THE EACH PIPE END
!       ( NO USE FOR RA OR RB AT THIS STAGE )
!
!     ~~~> FOR EACH NODE WITHIN THIS MESH
      DA = HUGE(L%RA)
      IA = 0
      DB = HUGE(L%RB)
      IB = 0
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
!
!       DISTANCE TO EACH PIPE END
        DIST = SQRT( ( MESH%X%R(IPOIN)-L%XA )**2
     &             + ( MESH%Y%R(IPOIN)-L%YA )**2 )
        IF( DIST.LT.DA ) THEN
          IA = IPOIN
          DA = DIST
        ENDIF
        DIST = SQRT( ( MESH%X%R(IPOIN)-L%XB )**2
     &             + ( MESH%Y%R(IPOIN)-L%YB )**2 )
        IF( DIST.LT.DB ) THEN
          IB = IPOIN
          DB = DIST
        ENDIF
!
      ENDDO  ! IPOIN = 1,MESH%NPOIN
!
!     ~~~> EXCHANGE MINIMUM DISTANCE BETWEEN PROCESSORS
      DAP = DA
      DBP = DB
      IF( NCSIZE.GT.1 ) THEN
        DAP = P_MIN( DAP )
        DBP = P_MIN( DBP )
      ENDIF
!
!     ~~~> SELECT THE FEW NODES LEFT THAT MATCH THE MINIMUM DISTANCE
      IAP = 0
      IF( ABS(DA-DAP).LT.1D-15 .AND. DAP.LE.L%RA ) IAP = IA
      IBP = 0
      IF( ABS(DB-DBP).LT.1D-15 .AND. DBP.LE.L%RB ) IBP = IB
!
!     ~~~> USE THE GLOBAL NODE NUMBER TO FIND AND PICK JUST ONE
      IF( NCSIZE.GT.1 ) THEN
!
!       MAX BECAUSE WAS INITIALLY SET TO 0
        IF( IAP.NE.0 ) IAP = MESH%KNOLG%I(IAP)
        IAP = P_MAX( IAP )
        IF( IA.NE.0 ) THEN
          IF( MESH%KNOLG%I(IA).EQ.IAP ) MSK_OBS_ZERO%I(IA) = 1
        ENDIF
        IF( IBP.NE.0 ) IBP = MESH%KNOLG%I(IBP)
        IBP = P_MAX( IBP )
        IF( IB.NE.0 ) THEN
          IF( MESH%KNOLG%I(IB).EQ.IBP ) MSK_OBS_ZERO%I(IB) = 2
        ENDIF
        CALL PARCOM2I( MSK_OBS_ZERO%I,MSK_OBS_WAVE%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,1,MESH )
!
      ELSE
        IF( IAP.NE.0 ) MSK_OBS_ZERO%I(IAP) = 1
        IF( IBP.NE.0 ) MSK_OBS_ZERO%I(IBP) = 2
      ENDIF
!
      IF( IAP.EQ.IBP .AND. IAP.NE.0 ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_LNK_RELATION'
        WRITE(LU,*) '    ONE OF THE TWO ENDS OF YOUR LINK SEEMS'
        WRITE(LU,*) '    TO BE ON THE SAME NODE OF THE MESH: ',IAP
        CALL PLANTE(1)
        STOP
      ENDIF
!
!     _________________________________________________________________
!     SECOND PASS:
!     - IDENTIFY THE NEAREST MATES UNDER THE INFLUENCE
!
!     ~~~> FOR EACH NODE WITHIN THIS MESH
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_PND%I(IPOIN).NE.0 ) CYCLE
        IF( MSK_OBS_ZERO%I(IPOIN).NE.0 ) CYCLE
!
!       DISTANCE TO BETWEEN EACH PIPE END
        IF( IAP.NE.0 ) THEN
          DA = SQRT( ( MESH%X%R(IPOIN)-L%XA )**2
     &             + ( MESH%Y%R(IPOIN)-L%YA )**2 )
          IF( DA.LE.L%RA ) MSK_OBS_ZERO%I(IPOIN) = -1
        ENDIF
        IF( IBP.NE.0 ) THEN
          DB = SQRT( ( MESH%X%R(IPOIN)-L%XB )**2
     &             + ( MESH%Y%R(IPOIN)-L%YB )**2 )
          IF( DB.LE.L%RB ) MSK_OBS_ZERO%I(IPOIN) = -2
        ENDIF
!
      ENDDO  ! IPOIN = 1,MESH%NPOIN
!
!     FINAL EXCHANGE BETWEEN PROCESSORS, WHICH MIGHT NOT BE NEEDED
!
      IF( NCSIZE.GT.1 ) THEN
        CALL PARCOM2I( MSK_OBS_ZERO%I,MSK_OBS_WAVE%I,MSK_OBS_SIDE%I,
     &                 MESH%NPOIN,1,1,1,MESH )
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_LNK_RELATION
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_OBS_BLOCKAGE
!                     ***************************
!
     &( NELEM,NELMSK,IEMSK )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    THIS SUBROUTINE IDENTIFY THE POSSIBLY MASKED ELEMENTS
!+          ON EITHER SIDE OF THE OBSTACLE AND STORE THE INFORMATION
!+          ON THE OBSTACLE
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NELEM      |-->| NUMBER OF ELEMENTS IN THE MESH
!| NELMSK     |-->| NUMBER OF ELEMENTS MASKED
!| IEMSK      |-->| ELEMENT NUMBER OF THE MASKED ELEMENTS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: NELEM
      INTEGER, INTENT(INOUT) :: NELMSK
      INTEGER, ALLOCATABLE, DIMENSION(:) :: IEMSK
!
      INTEGER IELEM,NE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     _________________________________________________________________
!     COUNTING FOR MEMORY ALLOCATION
!
      NE = 0
      DO IELEM = 1,NELEM
        IF( MSK_OBS_ID(IELEM).GT.0 ) THEN
          NE = NE + 1
        ENDIF
      ENDDO
!
      NELMSK = NE
      IF( NELMSK.EQ.0 ) RETURN
!     _________________________________________________________________
!     MEMORY ALLOCATION
!
      ALLOCATE( IEMSK(NE) )
!     _________________________________________________________________
!     FILL-IN THE BLANKS
!
      NE = 0
      DO IELEM = 1,NELEM
        IF( MSK_OBS_ID(IELEM).GT.0 ) THEN
          NE = NE + 1
          IEMSK(NE) = IELEM
        ENDIF
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_BLOCKAGE
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_OBS_SURROUND
!                     ***************************
!
     &( O, MESH )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    THIS SUBROUTINE IDENTIFY THE POSSIBLY MASKED ELEMENTS
!+          ON EITHER SIDE OF THE OBSTACLE, IN TWO WAVES:
!+        - FIRST IDENTIFY THOSE ELEMENTS THAT ACTUALLY CROSS THE
!+          POLYLINES, AND AT THE SAME TIME, IDENTIFY THE NODES ON
!+          THE RIGHT AND LEFT OF THAT POLYLINE.
!+        - THEN ITERATIVELY PROPAGATE THE LEFT AND RIGHT INFORMATION
!+          AWAY FROM THE SEGMENTS FOR AS LONG AS THERE ARE NODES
!+          FOUND WITHIN THE EPAI ZONE (AT LEAST ONE NODE WITHIN
!+          WITHIN THE ZONE WILL ACTIVE THE ENTIRE WAVE).
!+        THIS SUBROUTINE ALSO COMPUTES THE GEOMETRICAL PORPERTIES
!+          FOR EACH NODE ON EITHER SIDE OF THE OBSTACLE, SUCH AS
!+          DISTANCE TO THE OBSTACLE
!+          OF THE OBSTACLE, OR BOTTOM ELEVATION AT THOSE NODES
!+        IT CREATES ARRAYS THAT ARE GLOBAL TO ALL PROCESSORS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O              |-->| STRUCTURE OF THE OBJECT
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
      INTEGER IPOIN, WAVE
      INTEGER I,J,K, ILR, IP,NP,NG,NI,NJ
      DOUBLE PRECISION XP,YP,XOA,YOA,XOB,YOB, DET,CSQ,DIST,DA,DB
      DOUBLE PRECISION XI,YI,XJ,YJ, ALPHA,GAMMA, SOX,SOY,DOST
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     TODO : DEAL WITH UNICITY FIRST SO YOU DO NOT CREATE TOO MANY
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     COUNT ALL NODES ON EACH PROCESSOR - MIGHT INCLUDE DUPLICATES
!     _________________________________________________________________
!     INITIALISATION TO SHARE INFORMATION BETWEEN PROCESSORS
!
      IF( NCSIZE.GT.1 ) THEN
        O%NIPIDS = NCSIZE+1
        IP = IPID+2
      ELSE
        O%NIPIDS = 2
        IP = 2
      ENDIF
      ALLOCATE( O%IPIDS(O%NIPIDS) )
      O%IPIDS = 0
      O%IPIDS(1) = 1
!     _________________________________________________________________
!     SEPARATED LOCAL COUNT
!
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
        !IF( MSK_OBS_SIDE%I(IPOIN).NE.0 ) THEN
!          WRITE(LU,*)
!     &      MESH%X%R(IPOIN),MESH%Y%R(IPOIN),MSK_OBS_WAVE%I(IPOIN)
          O%IPIDS(IP) = O%IPIDS(IP) + 1
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SHARED GLOBAL COUNT
!
      IF( NCSIZE.GT.1 ) THEN
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = P_MAX( O%IPIDS(I) )
        ENDDO
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = O%IPIDS(I-1) + O%IPIDS(I)
        END DO
      ELSE
        O%IPIDS(2) = O%IPIDS(1) + O%IPIDS(2)
      ENDIF
      O%NPOIN = O%IPIDS(O%NIPIDS) - 1
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SET LIST OF NODE NUMBERS, SORT THEM AND REMOVE DUPLICATES
!
!     _________________________________________________________________
!     POND TO POND CONNECTION
!
      IF( O%NPOIN.EQ.0 ) THEN
        IF( O%PONDID(1).EQ.0 .OR. O%PONDID(2).EQ.0 ) THEN
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_SURROUND'
          WRITE(LU,*) '    YOU SEEM TO HAVE NO CONNECTION BETWEEN'
          WRITE(LU,*) '    YOUR OBSTACLE AND THE TELEMAC MESH.'
          WRITE(LU,*) '    MAYBE YOUR OBSTACLE IS TOO THIN ?'
          CALL PLANTE(1)
          STOP
        ENDIF
        RETURN
      ENDIF
!     _________________________________________________________________
!     ONE OR NO POND
!
      ALLOCATE( O%UNIQS(O%NPOIN) )
      O%UNIQS = 0
      ALLOCATE( O%IPOIN(O%NPOIN) )
      O%IPOIN = 0
      ALLOCATE( O%IPID(O%NPOIN) )
      O%IPID = -1
      ALLOCATE( O%IPOLY(O%NPOIN) )
      O%IPOLY = 0
      ALLOCATE( O%WAVES(O%NPOIN) )
      O%WAVES = 0
      ALLOCATE( O%XPOIN(O%NPOIN) )
      O%XPOIN = 0.D0
      ALLOCATE( O%YPOIN(O%NPOIN) )
      O%YPOIN = 0.D0
      ALLOCATE( O%SOURCX(O%NPOIN) )
      O%SOURCX = 0.D0
      ALLOCATE( O%SOURCY(O%NPOIN) )
      O%SOURCY = 0.D0
      ALLOCATE( O%SOURCQ(O%NPOIN) )
      O%SOURCQ = 0.D0
      ALLOCATE( O%DPOLY(O%NPOIN) )
      O%DPOLY = 0.D0
      ALLOCATE( O%ZPOLY(O%NPOIN) )
      O%ZPOLY = 0.D0
!     _________________________________________________________________
!     SEPARATED LOCAL VALUES
!
      NG = O%IPIDS(IP-1)
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
          IF( NCSIZE.GT.1 ) THEN
            O%UNIQS(NG) = MESH%KNOLG%I(IPOIN)
          ELSE
            O%UNIQS(NG) = 1
          ENDIF
          XP = MESH%X%R(IPOIN)
          YP = MESH%Y%R(IPOIN)
          O%IPOIN(NG) = IPOIN
          O%IPID(NG) = IPID
          O%XPOIN(NG) = XP
          O%YPOIN(NG) = YP
          O%SOURCX(NG) = 0.D0
          O%SOURCY(NG) = 0.D0
          O%WAVES(NG) = MSK_OBS_WAVE%I(IPOIN)
          DIST = HUGE(O%EPAI)
!         SEARCH FOR THE TARGET DISTANCE FIRST
          DO K = OBS_PLY%P(O%OID),OBS_PLY%P(O%OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            CALL DIST2LINE( XP,YP,XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
            DIST = MIN( DIST, SQRT( DA*DA + DB*DB ) )
          ENDDO
!         USE THAT TARGET DISTANCE THEN
          ILR = 0
          DO K = OBS_PLY%P(O%OID),OBS_PLY%P(O%OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            CALL DIST2LINE( XP,YP,XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
            DET = SQRT( DA*DA + DB*DB )
!           SUM THE CONTRIBUTION IN CASE OF EQUIDISTANCE /!\ 3 NODES ?
            IF( ABS(DIST-DET).LT.1.D-6 ) THEN
              ILR = ILR + 1
              O%SOURCX(NG) = O%SOURCX(NG) + DA
              O%SOURCY(NG) = O%SOURCY(NG) + DB
              O%IPOLY(NG) = K
!             DO YOU NEED TO ROUND-UP THE EDGES OF DPOLY ?
              IF( CSQ.LT.-0.5D0 .AND.
     &              K.NE.OBS_PLY%P(O%OID) ) THEN
                O%DPOLY(NG) = O%DPOLY(NG) + OBS_PLY%LPOLY(K)
              ELSEIF( CSQ.GT.0.5D0 .AND.
     &              K.NE.OBS_PLY%P(O%OID+1)-2 ) THEN
                O%DPOLY(NG) = O%DPOLY(NG) + OBS_PLY%LPOLY(K+1)
              ELSE
                O%DPOLY(NG) = O%DPOLY(NG) + OBS_PLY%LPOLY(K) +
     &            ( ( XP-XOA )*( XOB-XOA ) + ( YP-YOA )*( YOB-YOA ) )
     &            / ( OBS_PLY%LPOLY(K+1)-OBS_PLY%LPOLY(K) )
              ENDIF
            ENDIF
          ENDDO
!         RENORMALISE VECTOR IF MULTIPLE COMPONENT WERE ADDED
          DET = SQRT( O%SOURCX(NG)*O%SOURCX(NG)
     &              + O%SOURCY(NG)*O%SOURCY(NG) )
          IF( DET.GT.1.D-6 ) THEN
            O%SOURCX(NG) = O%SOURCX(NG) * DIST / DET
            O%SOURCY(NG) = O%SOURCY(NG) * DIST / DET
          ENDIF
          IF( ILR.GT.0 ) O%DPOLY(NG) = O%DPOLY(NG) / ( DBLE(ILR) )
!         USE THE DIRECTION OF THE SOURCE TO GET TO THE INTERPOLED Z
          XP = O%XPOIN(NG)
          YP = O%YPOIN(NG)
          SOX = O%SOURCX(NG)
          SOY = O%SOURCY(NG)
          DO K = OBS_PLY%P(O%OID),OBS_PLY%P(O%OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            DET = ( SOX*( YOA-YP ) - SOY*( XOA-XP ) )
     &        / ( SOY*( XOB-XOA ) - SOX*( YOB-YOA ) )
            IF( DET.LT.0.D0 ) THEN
              O%ZPOLY(NG) = OBS_PLY%ZPOLY(K)
              EXIT
            ELSEIF( DET.GT.1.D0 ) THEN
              O%ZPOLY(NG) = OBS_PLY%ZPOLY(K+1)
            ELSE
              O%ZPOLY(NG) =
     &          (1.D0-DET)*OBS_PLY%ZPOLY(K) + DET*OBS_PLY%ZPOLY(K+1)
              EXIT
            ENDIF
          ENDDO
!          WRITE(LU,*) MESH%X%R(IPOIN),MESH%Y%R(IPOIN),O%ZPOLY(NG)
!     &      O%SOURCX(NG),O%SOURCY(NG)
!        WRITE(*,*) O%XPOIN(NG),O%YPOIN(NG),O%SOURCX(NG),O%SOURCY(NG)
          NG = NG + 1
        ENDIF
      ENDDO
!
!     _________________________________________________________________
!     CORRECTION FOR BOUNDARY NODES
!
!      SOURCX,SOURCY = FUNCTION OF XNEBOR,YNEBOR
!
!     _________________________________________________________________
!     SHARED GLOBAL VALUES AND MASK DUPLICATE NODES
!
      IF( NCSIZE.GT.1 ) THEN
!
        DO I = 1,O%NPOIN
!         NORMAL MAX
          O%UNIQS(I) = P_MAX( O%UNIQS(I) )
          O%IPOIN(I) = P_MAX( O%IPOIN(I) )
          O%IPOLY(I) = P_MAX( O%IPOLY(I) )
          O%IPID(I) = P_MAX( O%IPID(I) )
!         SPECIAL TREATMENT FOR (+/-)
          O%SOURCX(I) = P_MAX(O%SOURCX(I)) + P_MIN(O%SOURCX(I))
          O%SOURCY(I) = P_MAX(O%SOURCY(I)) + P_MIN(O%SOURCY(I))
          O%DPOLY(I) = P_MAX(O%DPOLY(I)) + P_MIN(O%DPOLY(I))
          O%ZPOLY(I) = P_MAX(O%ZPOLY(I)) + P_MIN(O%ZPOLY(I))
!          O%SIDES(I) = P_MAX(O%SIDES(I)) + P_MIN(O%SIDES(I))
          O%WAVES(I) = P_MAX(O%WAVES(I)) + P_MIN(O%WAVES(I))
          O%XPOIN(I) = P_MAX(O%XPOIN(I)) + P_MIN(O%XPOIN(I))
          O%YPOIN(I) = P_MAX(O%YPOIN(I)) + P_MIN(O%YPOIN(I))
        END DO
!
        DO I = 1,O%NPOIN-1
          NI = O%UNIQS(I)
          IF( NI.NE.0 ) THEN
            DO J = I+1,O%NPOIN
              NJ = O%UNIQS(J)
              IF( NI.EQ.NJ ) THEN
                O%UNIQS(J) = 0
              ENDIF
            ENDDO
            O%UNIQS(I) = 1
          ENDIF
        ENDDO
        O%UNIQS(O%NPOIN) = MIN( 1, O%UNIQS(O%NPOIN) )
        O%NUNIQS = 0
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).GT.0 ) O%NUNIQS = O%NUNIQS + 1
        ENDDO
!
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FINAL LIST OF NODE NUMBERS THAT ARE UNDER THE INFLUENCE
!
      O%NMATES = 0
      DO I = 1,O%NPOIN
        IF( ABS(O%WAVES(I)).NE.1 ) CYCLE
        O%NMATES = O%NMATES + 1
      ENDDO
!
      ALLOCATE( O%MATES(O%NMATES) )
      ALPHA = 1.D0/4.D0
!
!     COUNTING WAVES FOR MEMORY ALLOCATION
      K = 0
      DO I = 1,O%NPOIN
        IF( ABS(O%WAVES(I)).NE.1 ) CYCLE
        IF( O%UNIQS(I).EQ.0 ) CYCLE
        K = K+1
        O%MATES(K)%PM = I
        O%MATES(K)%DIMS = 1
!
        WAVE = O%WAVES(I)
        XI = O%XPOIN(I)
        YI = O%YPOIN(I)
!
!       THIS DEFINES THE CONE OF VISION PI/8
        SOX = O%SOURCX(I)
        SOY = O%SOURCY(I)
        DOST = SQRT( SOX*SOX+SOY*SOY )
!
!       NODES WITHIN SECTOR DEFINED BY SOURCE-XY AND ANGLE
        DO J = 1,O%NPOIN
          IF( O%UNIQS(J).EQ.0 ) CYCLE
          IF( (O%WAVES(J)*WAVE).GT.0 .AND.
     &        ABS(O%WAVES(J)).GT.ABS(WAVE)     ) THEN
            XJ = O%XPOIN(J)-O%XPOIN(I)
            YJ = O%YPOIN(J)-O%YPOIN(I)
            DIST = SQRT( XJ*XJ+YJ*YJ )
            GAMMA = ( SOX*YJ-XJ*SOY )/( DOST*DIST )
            IF( ABS(GAMMA).LE.ALPHA .AND. DIST.LT.O%EINF ) THEN
              O%MATES(K)%DIMS = O%MATES(K)%DIMS + 1
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!     _________________________________________________________________
!     MEMORY ALLOCATION
      DO K = 1,O%NMATES
        IF( O%MATES(K)%DIMS.GT.0 ) THEN
          ALLOCATE(O%MATES(K)%S(O%MATES(K)%DIMS))
        ENDIF
      ENDDO
!     _________________________________________________________________
!     MAKING FRIENDS
      K = 0
      DO I = 1,O%NPOIN
        IF( ABS(O%WAVES(I)).NE.1 ) CYCLE
        IF( O%UNIQS(I).EQ.0 ) CYCLE
        K = K+1
!
        WAVE = O%WAVES(I)
        XI = O%XPOIN(I)
        YI = O%YPOIN(I)
!
!       THIS DEFINES THE CONE OF VISION PI/8
        SOX = O%SOURCX(I)
        SOY = O%SOURCY(I)
        DOST = SQRT( SOX*SOX+SOY*SOY )
!
!       NODES WITHIN SECTOR DEFINED BY SOURCE-XY AND ANGLE
        O%MATES(K)%S(1) = I
        NG = 1
        DO J = 1,O%NPOIN
          IF( O%UNIQS(J).EQ.0 ) CYCLE
          IF( (O%WAVES(J)*WAVE).GT.0 .AND.
     &        ABS(O%WAVES(J)).GT.ABS(WAVE)     ) THEN
            XJ = O%XPOIN(J)-O%XPOIN(I)
            YJ = O%YPOIN(J)-O%YPOIN(I)
            DIST = SQRT( XJ*XJ+YJ*YJ )
            GAMMA = ( SOX*YJ-XJ*SOY )/( DOST*DIST )
            IF( ABS(GAMMA).LE.ALPHA .AND. DIST.LT.O%EINF ) THEN
              NG = NG + 1
              O%MATES(K)%S(NG) = J
!              WRITE(*,*) 2
!              WRITE(*,*) O%XPOIN(I),O%YPOIN(I)
!              WRITE(*,*) O%XPOIN(J),O%YPOIN(J)
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_SURROUND
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_CTR_SURROUND
!                     ***************************
!
     &( O, MESH )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    THIS SUBROUTINE GATHERS REFERENCES TO CONTROL LOCATIONS
!+          AND THEIR SUROUNDING FOR EACH OBSTACLE
!
!history  S.E.BOURBAN (EDF R&D)
!+        20/06/2023
!+        V8P4
!+        ADDING CONTROL LOCATIONS SEPARATELY FORM THE OBSTACLES AS
!+          CONTROL LOCATION CAN BE USED FOR MORE THAN ONE CONTROL.
!+        MSK_OBS_ZERO IS USED TO GATHER INFO ON CONTROL LOCATIONS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O              |-->| STRUCTURE OF THE OBJECT
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
      INTEGER IPOIN
      INTEGER I,J,K, ILR, IP,NP,NG,NI,NJ
      DOUBLE PRECISION XP,YP,XOA,YOA,XOB,YOB, DET,CSQ,DIST,DA,DB, MST
      DOUBLE PRECISION XI,YI,XJ,YJ, ALPHA,GAMMA, SOX,SOY,DOST
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     COUNT ALL NODES ON EACH PROCESSOR - MIGHT INCLUDE DUPLICATES
!     _________________________________________________________________
!     INITIALISATION TO SHARE INFORMATION BETWEEN PROCESSORS
!
      IF( NCSIZE.GT.1 ) THEN
        O%NIPIDS = NCSIZE+1
        IP = IPID+2
      ELSE
        O%NIPIDS = 2
        IP = 2
      ENDIF
      ALLOCATE( O%IPIDS(O%NIPIDS) )
      O%IPIDS = 0
      O%IPIDS(1) = 1
!     _________________________________________________________________
!     SEPARATED LOCAL COUNT
!
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_OBS_ZERO%I(IPOIN).NE.0 ) THEN
          O%IPIDS(IP) = O%IPIDS(IP) + 1
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SHARED GLOBAL COUNT
!
      IF( NCSIZE.GT.1 ) THEN
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = P_MAX( O%IPIDS(I) )
        ENDDO
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = O%IPIDS(I-1) + O%IPIDS(I)
        END DO
      ELSE
        O%IPIDS(2) = O%IPIDS(1) + O%IPIDS(2)
      ENDIF
      O%NPOIN = O%IPIDS(O%NIPIDS) - 1
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     NOW TO RELAX WITH A QUICK NUMBER 5
!
      O%N1LAX = 1
      O%N2LAX = 5
      ALLOCATE(O%RELAX(O%N1LAX,O%N2LAX))
      O%RELAX(1,1)%CLAX = 'Q  '
      O%RELAX(1,2)%CLAX = 'H  '
      O%RELAX(1,3)%CLAX = 'U  '
      O%RELAX(1,4)%CLAX = 'V  '
      O%RELAX(1,5)%CLAX = 'L  '
      DO I = 1,O%N2LAX
        O%RELAX(1,I)%NLAX = MAX( 1,O%NLAX )
        O%RELAX(1,I)%ALAX = O%ALAX
        ALLOCATE(O%RELAX(1,I)%VLAX(O%RELAX(1,I)%NLAX))
        O%RELAX(1,I)%VLAX = 0.D0
      ENDDO
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SET LIST OF NODE NUMBERS, SORT THEM AND REMOVE DUPLICATES
!
!     _________________________________________________________________
!     POND CONNECTION
!
      IF( O%NPOIN.EQ.0 ) THEN
!       ALLOWING FOR CONTROL LOCATIONS TO BE CONNECTED TO PONDS
        IF( O%PONDID(1).EQ.0 ) THEN
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_CTR_SURROUND'
          WRITE(LU,*) '    YOU SEEM TO HAVE NO CONNECTION BETWEEN'
          WRITE(LU,*) '    YOUR CONTROL POINT AND THE TELEMAC MESH.'
          WRITE(LU,*) '    MAYBE THROW IT IN A POND ?'
          CALL PLANTE(1)
          STOP
        ENDIF
        RETURN
      ENDIF
!     _________________________________________________________________
!     ONE OR NO POND
!
      ALLOCATE( O%UNIQS(O%NPOIN) )
      O%UNIQS = 0
      ALLOCATE( O%IPOIN(O%NPOIN) )
      O%IPOIN = 0
      ALLOCATE( O%IPID(O%NPOIN) )
      O%IPID = -1
      ALLOCATE( O%XPOIN(O%NPOIN) )
      O%XPOIN = 0.D0
      ALLOCATE( O%YPOIN(O%NPOIN) )
      O%YPOIN = 0.D0
      ALLOCATE( O%SOURCQ(O%NPOIN) )
      O%SOURCQ = 0.D0
!     _________________________________________________________________
!     SEPARATED LOCAL VALUES
!
      NG = O%IPIDS(IP-1)
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_OBS_ZERO%I(IPOIN).NE.0 ) THEN
          IF( NCSIZE.GT.1 ) THEN
            O%UNIQS(NG) = MESH%KNOLG%I(IPOIN)
          ELSE
            O%UNIQS(NG) = 1
          ENDIF
          IF( MSK_OBS_ZERO%I(IPOIN).GT.0 ) THEN
            O%CTRLS%PC = NG
            O%CTRLS%PD = .TRUE.
          ENDIF
          O%IPOIN(NG) = IPOIN
          O%IPID(NG) = IPID
          O%XPOIN(NG) = MESH%X%R(IPOIN)
          O%YPOIN(NG) = MESH%Y%R(IPOIN)
          NG = NG + 1
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SHARED GLOBAL VALUES AND MASK DUPLICATE NODES
!
      IF( NCSIZE.GT.1 ) THEN
!
        DO I = 1,O%NPOIN
!         NORMAL MAX
          O%UNIQS(I) = P_MAX( O%UNIQS(I) )
          O%IPOIN(I) = P_MAX( O%IPOIN(I) )
          O%IPID(I) = P_MAX( O%IPID(I) )
          O%CTRLS%PC = P_MAX( O%CTRLS%PC )
          O%CTRLS%PD = ( O%CTRLS%PC.GT.0 )
!         SPECIAL TREATMENT FOR (+/-)
          O%XPOIN(I) = P_MAX(O%XPOIN(I)) + P_MIN(O%XPOIN(I))
          O%YPOIN(I) = P_MAX(O%YPOIN(I)) + P_MIN(O%YPOIN(I))
        END DO
!
        DO I = 1,O%NPOIN-1
          NI = O%UNIQS(I)
          IF( NI.NE.0 ) THEN
            DO J = I+1,O%NPOIN
              NJ = O%UNIQS(J)
              IF( NI.EQ.NJ ) THEN
                O%UNIQS(J) = 0
              ENDIF
            ENDDO
            O%UNIQS(I) = 1
          ENDIF
        ENDDO
        O%UNIQS(O%NPOIN) = MIN( 1, O%UNIQS(O%NPOIN) )
        O%NUNIQS = 0
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).GT.0 ) O%NUNIQS = O%NUNIQS + 1
        ENDDO
!
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FINAL LIST OF NODE NUMBERS THAT ARE UNDER THE INFLUENCE
!
      O%NMATES = 0
      K = 0
      DO I = 1,O%NPOIN
        IF( O%IPID(I).NE.IPID ) CYCLE
        IF( O%UNIQS(I).EQ.0 ) CYCLE
        IPOIN = O%IPOIN(I)
        IF( MSK_OBS_ZERO%I(IPOIN).LE.0 ) CYCLE
        O%NMATES = O%NMATES + 1
        K = I
      ENDDO
      O%NMATES = P_SUM( O%NMATES )
      IF( O%NMATES.NE.1 ) THEN
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_CTR_SURROUND'
          WRITE(LU,*) '    A CONTROL LOCATION CAN ONLY BE ASSOCIATED'
          WRITE(LU,*) '    WITH ONE NODE. I FOUND : ',O%NMATES
          CALL PLANTE(1)
          STOP
      ENDIF
      K = P_MAX( K )
!
      ALLOCATE( O%MATES(1) )
      O%MATES(1)%PM = K
!     _________________________________________________________________
!     COUNTING MATES FOR MEMORY ALLOCATION
      O%MATES(1)%DIMS = 1
      DO I = 1,O%NPOIN
        IF( O%UNIQS(I).EQ.0 ) CYCLE
        O%MATES(1)%DIMS = O%MATES(1)%DIMS + 1
      ENDDO
!     _________________________________________________________________
!     MEMORY ALLOCATION AND MAKING FRIENDS
      IF( O%MATES(1)%DIMS.GT.0 ) THEN
        ALLOCATE(O%MATES(1)%S(O%MATES(1)%DIMS))
!
        O%MATES(1)%S(1) = K
        NG = 1
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).EQ.0 ) CYCLE
          NG = NG + 1
          O%MATES(1)%S(NG) = I
        ENDDO
!
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_CTR_SURROUND
!
!======================================================================
!
!                     ***************************
                      SUBROUTINE SET_LNK_SURROUND
!                     ***************************
!
     &( O, MESH )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    THIS SUBROUTINE GATHERS REFERENCES TO CONTROL LOCATIONS
!+          AND THEIR SUROUNDING FOR EACH OBSTACLE
!
!history  S.E.BOURBAN (EDF R&D)
!+        20/06/2023
!+        V8P4
!+        ADDING CONTROL LOCATIONS SEPARATELY FORM THE OBSTACLES AS
!+          CONTROL LOCATION CAN BE USED FOR MORE THAN ONE CONTROL.
!+        MSK_OBS_ZERO IS USED TO GATHER INFO ON CONTROL LOCATIONS
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O              |-->| STRUCTURE OF THE OBJECT
!| MESH           |-->| 2D MESH, WHETHER IN 2D OR 3D
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      TYPE(BIEF_MESH), INTENT(IN) :: MESH
!
      INTEGER IPOIN
      INTEGER I,J,K, ILR, IP,NP,NG,NI,NJ
      DOUBLE PRECISION XP,YP,XOA,YOA,XOB,YOB, DET,CSQ,DIST,DA,DB
      DOUBLE PRECISION XI,YI,XJ,YJ, ALPHA,GAMMA, SOX,SOY,DOST
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     COUNT ALL NODES ON EACH PROCESSOR - MIGHT INCLUDE DUPLICATES
!     _________________________________________________________________
!     INITIALISATION TO SHARE INFORMATION BETWEEN PROCESSORS
!
      IF( NCSIZE.GT.1 ) THEN
        O%NIPIDS = NCSIZE+1
        IP = IPID+2
      ELSE
        O%NIPIDS = 2
        IP = 2
      ENDIF
      ALLOCATE( O%IPIDS(O%NIPIDS) )
      O%IPIDS = 0
      O%IPIDS(1) = 1
!     _________________________________________________________________
!     SEPARATED LOCAL COUNT
!
      DO IPOIN = 1,MESH%NPOIN
        IF( MSK_OBS_ZERO%I(IPOIN).NE.0 ) THEN
          O%IPIDS(IP) = O%IPIDS(IP) + 1
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SHARED GLOBAL COUNT
!
      IF( NCSIZE.GT.1 ) THEN
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = P_MAX( O%IPIDS(I) )
        ENDDO
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = O%IPIDS(I-1) + O%IPIDS(I)
        END DO
      ELSE
        O%IPIDS(2) = O%IPIDS(1) + O%IPIDS(2)
      ENDIF
      O%NPOIN = O%IPIDS(O%NIPIDS) - 1
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SET LIST OF NODE NUMBERS, SORT THEM AND REMOVE DUPLICATES
!
!     _________________________________________________________________
!     POND TO POND CONNECTION
!
      IF( O%NPOIN.EQ.0 ) THEN
        IF( O%PONDID(1).EQ.-2 .AND. O%PONDID(2).EQ.-2 ) THEN
          O%LINKS%PA = 0
          O%LINKS%PB = 0
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_LNK_SURROUND'
          WRITE(LU,*) '    YOU SEEM TO HAVE NO CONNECTION BETWEEN'
          WRITE(LU,*) '    YOUR OBSTACLE AND THE TELEMAC MESH.'
          WRITE(LU,*) '    MAYBE YOUR OBSTACLE IS MISPLACED ?'
          CALL PLANTE(1)
          STOP
        ENDIF
      ELSEIF( O%PONDID(1).EQ.-2 .AND. O%PONDID(2).EQ.-2 ) THEN
        WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_LNK_SURROUND'
        WRITE(LU,*) '    YOU SEEM TO HAVE A POND-TO-POND CONNECTION'
        WRITE(LU,*) '    YET I FOUND A NODE ON THE TELEMAC MESH.'
        WRITE(LU,*) '    MAYBE YOUR POND IS MISPLACED ?'
        CALL PLANTE(1)
        STOP
      ELSE
!     _________________________________________________________________
!     ONE OR NO POND
!
        ALLOCATE( O%UNIQS(O%NPOIN) )
        O%UNIQS = 0
        ALLOCATE( O%IPOIN(O%NPOIN) )
        O%IPOIN = 0
        ALLOCATE( O%IPID(O%NPOIN) )
        O%IPID = -1
        ALLOCATE( O%XPOIN(O%NPOIN) )
        O%XPOIN = 0.D0
        ALLOCATE( O%YPOIN(O%NPOIN) )
        O%YPOIN = 0.D0
        ALLOCATE( O%SOURCQ(O%NPOIN) )
        O%SOURCQ = 0.D0
!     _________________________________________________________________
!     SEPARATED LOCAL VALUES
!
        NG = O%IPIDS(IP-1)
        DO IPOIN = 1,MESH%NPOIN
          IF( MSK_OBS_ZERO%I(IPOIN).NE.0 ) THEN
            IF( NCSIZE.GT.1 ) THEN
              O%UNIQS(NG) = MESH%KNOLG%I(IPOIN)
            ELSE
              O%UNIQS(NG) = 1
            ENDIF
            IF( MSK_OBS_ZERO%I(IPOIN).EQ.1 ) THEN
              O%LINKS%PA = NG
            ELSEIF( MSK_OBS_ZERO%I(IPOIN).EQ.2 ) THEN
              O%LINKS%PB = NG
            ENDIF
            O%IPOIN(NG) = IPOIN
            O%IPID(NG) = IPID
            O%XPOIN(NG) = MESH%X%R(IPOIN)
            O%YPOIN(NG) = MESH%Y%R(IPOIN)
            NG = NG + 1
          ENDIF
        ENDDO
!     _________________________________________________________________
!     SHARED GLOBAL VALUES AND MASK DUPLICATE NODES
!
        IF( NCSIZE.GT.1 ) THEN
!
          DO I = 1,O%NPOIN
!           NORMAL MAX
            O%UNIQS(I) = P_MAX( O%UNIQS(I) )
            O%IPOIN(I) = P_MAX( O%IPOIN(I) )
            O%IPID(I) = P_MAX( O%IPID(I) )
            O%LINKS%PA = P_MAX( O%LINKS%PA )
            O%LINKS%PB = P_MAX( O%LINKS%PB )
!           SPECIAL TREATMENT FOR (+/-)
            O%XPOIN(I) = P_MAX(O%XPOIN(I)) + P_MIN(O%XPOIN(I))
            O%YPOIN(I) = P_MAX(O%YPOIN(I)) + P_MIN(O%YPOIN(I))
          END DO
!
          DO I = 1,O%NPOIN-1
            NI = O%UNIQS(I)
            IF( NI.NE.0 ) THEN
              DO J = I+1,O%NPOIN
                NJ = O%UNIQS(J)
                IF( NI.EQ.NJ ) THEN
                  O%UNIQS(J) = 0
                ENDIF
              ENDDO
              O%UNIQS(I) = 1
            ENDIF
          ENDDO
          O%UNIQS(O%NPOIN) = MIN( 1, O%UNIQS(O%NPOIN) )
          O%NUNIQS = 0
          DO I = 1,O%NPOIN
            IF( O%UNIQS(I).GT.0 ) O%NUNIQS = O%NUNIQS + 1
          ENDDO
!
        ENDIF
!
      ENDIF ! O%NPOIN.NE.0
!
!     _________________________________________________________________
!     ONE POND AT LEAST
!
      IF( O%PONDID(1).EQ.-1 .OR. O%PONDID(2).EQ.-1 ) THEN
        IF( O%LINKS%PA.EQ.0 ) THEN
          O%PONDID(1) = -1
          O%PONDID(2) = 0
        ELSEIF( O%LINKS%PB.EQ.0 ) THEN
          O%PONDID(1) = 0
          O%PONDID(2) = -1
        ELSE
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_LNK_SURROUND'
          WRITE(LU,*) '    YOU SEEM TO HAVE A CONNECTION TO A POND'
          WRITE(LU,*) '    BUT BOTH SIDES OF YOUR OBSTACLE ARE'
          WRITE(LU,*) '    CONNECTED TO THE TELEMAC MESH'
          CALL PLANTE(1)
          STOP
        ENDIF
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FINAL LIST OF NODE NUMBERS THAT ARE UNDER THE INFLUENCE
!
      O%NMATES = 2
      ALLOCATE( O%MATES(O%NMATES) )
      O%MATES(1)%PM = O%LINKS%PA
      O%MATES(2)%PM = O%LINKS%PB
!     _________________________________________________________________
!     - IDENTIFY THE NEAREST MATES AND COUNTING
!
      O%MATES(1)%DIMS = 0
      O%MATES(2)%DIMS = 0
!
!     ~~~> FOR EACH NODE WITHIN THE INFLUENCED NODES
!
      IF( O%MATES(1)%PM.NE.0 ) THEN
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).EQ.0 ) CYCLE
!         DISTANCE TO EACH PIPE END
          DA = SQRT( ( O%XPOIN(I)-O%LINKS%XA )**2
     &             + ( O%YPOIN(I)-O%LINKS%YA )**2 )
          IF( DA.LE.O%LINKS%RA ) O%MATES(1)%DIMS = O%MATES(1)%DIMS + 1
        ENDDO
      ENDIF
      IF( O%MATES(2)%PM.NE.0 ) THEN
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).EQ.0 ) CYCLE
          DB = SQRT( ( O%XPOIN(I)-O%LINKS%XB )**2
     &             + ( O%YPOIN(I)-O%LINKS%YB )**2 )
          IF( DB.LE.O%LINKS%RB ) O%MATES(2)%DIMS = O%MATES(2)%DIMS + 1
        ENDDO
      ENDIF
!     _________________________________________________________________
!     MEMORY ALLOCATION AND MAKING FRIENDS
!
      IF( O%MATES(1)%DIMS.GT.0 ) THEN
        ALLOCATE(O%MATES(1)%S(O%MATES(1)%DIMS))
        O%MATES(1)%S = 0
!
        NG = 0
        IF( O%MATES(1)%PM.NE.0 ) THEN
          DO I = 1,O%NPOIN
            IF( O%UNIQS(I).EQ.0 ) CYCLE
            DA = SQRT( ( O%XPOIN(I)-O%LINKS%XA )**2
     &               + ( O%YPOIN(I)-O%LINKS%YA )**2 )
            IF( DA.LE.O%LINKS%RA ) THEN
              NG = NG + 1
              O%MATES(1)%S(NG) = I
            ENDIF
          ENDDO
        ENDIF
!
      ENDIF
      IF( O%MATES(2)%DIMS.GT.0 ) THEN
        ALLOCATE(O%MATES(2)%S(O%MATES(2)%DIMS))
        O%MATES(2)%S = 0
!
        NG = 0
        IF( O%MATES(2)%PM.NE.0 ) THEN
          DO I = 1,O%NPOIN
            IF( O%UNIQS(I).EQ.0 ) CYCLE
            DB = SQRT( ( O%XPOIN(I)-O%LINKS%XB )**2
     &               + ( O%YPOIN(I)-O%LINKS%YB )**2 )
            IF( DB.LE.O%LINKS%RB ) THEN
              NG = NG + 1
              O%MATES(2)%S(NG) = I
            ENDIF
          ENDDO
        ENDIF
!
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     NOW TO RELAX WITH A QUICK NUMBER 5
!
      O%N1LAX = 2
      O%N2LAX = 5
      ALLOCATE(O%RELAX(O%N1LAX,O%N2LAX))
      DO J = 1,O%N1LAX
        O%RELAX(J,1)%CLAX = 'Q  '
        O%RELAX(J,2)%CLAX = 'H  '
        O%RELAX(J,3)%CLAX = 'U  '
        O%RELAX(J,4)%CLAX = 'V  '
        O%RELAX(J,5)%CLAX = 'L  '
      ENDDO
      DO J = 1,O%N1LAX
        DO I = 1,O%N2LAX
          O%RELAX(J,I)%NLAX = MAX( J,O%NLAX )
          O%RELAX(J,I)%ALAX = O%ALAX
          ALLOCATE(O%RELAX(J,I)%VLAX(O%RELAX(J,I)%NLAX))
          O%RELAX(J,I)%VLAX = 0.D0
        ENDDO
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_LNK_SURROUND
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_COUPLING
!                       ***************************
!
     &( O )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    SETTING PAIRS OF UPSTREAM AND DOWNSTREAM NODES ACCORDING
!+        TO THE PROJECTED DISTANCE OF THE NODES ALONG THE OBSTACLE
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
!
      INTEGER I,J,K, NG,WAVE
      DOUBLE PRECISION DET,DIST,DJST, SUMW
!
!----------------------------------------------------------------------
!
!     _________________________________________________________________
!     POND TO POND CONNECTION
!
      IF( O%PONDID(1).EQ.-2 .AND. O%PONDID(2).EQ.-2 ) THEN
!
        O%NPAIRS = 1
!
      ELSE
!     _________________________________________________________________
!     ONE OR NO POND
!
      ALLOCATE( O%ROOTS(O%NPOIN) )
      O%NPAIRS = 0
!
      IF( O%PONDID(1).EQ.-1 .OR. O%PONDID(2).EQ.-1 ) THEN
!
        O%ROOTS = 1
!       _______________________________________________________________
!       COUNT PAIRS ON THE ABS, THERE SHOULD ONLY BE ONE SIGN VALID
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).EQ.0 ) CYCLE
          IF( ABS(O%WAVES(I)).EQ.1 ) O%NPAIRS = O%NPAIRS + 1
        ENDDO
!
      ELSE
!
        O%ROOTS = 0
!       _______________________________________________________________
!       COUNTING FOR MEMORY ALLOCATION
        DO I = 1,O%NPOIN
          IF( ABS(O%WAVES(I)).NE.1 .OR. O%UNIQS(I).EQ.0 ) CYCLE
!
          DIST = HUGE(1.D0)
          WAVE = O%WAVES(I)
!
!         FIRST, SEARCH THE TARGETTED DISTANCE FOR NODE I
          DO J = 1,O%NPOIN
            IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
              DIST = MIN( DIST,ABS(O%DPOLY(I)-O%DPOLY(J)) )
            ENDIF
          ENDDO
!
!         THEN, COUNT PAIRS, ONLY CONSIDERING UNIQS
          DO J = 1,O%NPOIN
            IF( O%WAVES(J)+WAVE.EQ.0 .AND. O%UNIQS(J).EQ.1 ) THEN
              DET = ABS(O%DPOLY(I)-O%DPOLY(J))
              IF( ABS(DET-DIST).LT.1.D-6 ) THEN
!
                IF( I.LT.J ) THEN
!                 PAIR I -> J
                  O%ROOTS(I) = O%ROOTS(I) + 1
!                 PAIR J -> I
                  O%ROOTS(J) = O%ROOTS(J) + 1
                ELSE
!                 PAIR J -> I ?
                  DJST = HUGE(1.D0)
                  DO K = 1,O%NPOIN
                    IF( O%WAVES(J)+O%WAVES(K).EQ.0 ) THEN
                      DJST = MIN( DJST,ABS(O%DPOLY(J)-O%DPOLY(K)) )
                    ENDIF
                  ENDDO
                  IF( DJST.LT.DIST ) THEN
!                   PAIR I -> J
                    O%ROOTS(I) = O%ROOTS(I) + 1
!                   PAIR J -> I
                    O%ROOTS(J) = O%ROOTS(J) + 1
                  ENDIF
                ENDIF
!
              ENDIF
            ENDIF
          ENDDO
!
        ENDDO
!       _______________________________________________________________
!       COUNT PAIRS
        DO I = 1,O%NPOIN
          IF( O%WAVES(I).GT.0 ) O%NPAIRS = O%NPAIRS + O%ROOTS(I)
        ENDDO
!
      ENDIF ! ( POND-TO-TELEMAC )
      ENDIF ! ( POND-TO-POND )
!
!----------------------------------------------------------------------
!
!     _________________________________________________________________
!     MEMORY ALLOCATION
      ALLOCATE( O%PAIRS(O%NPAIRS) )
      DO I = 1,O%NPAIRS
        O%PAIRS(I)%PU = 0
        O%PAIRS(I)%PD = 0
        O%PAIRS(I)%WAVE = 0
      ENDDO
!     _________________________________________________________________
!     NOW TO RELAX WITH PEERS
      O%N1LAX = O%NPAIRS
      O%N2LAX = 1
      ALLOCATE(O%RELAX(O%N1LAX,O%N2LAX))
      DO I = 1,O%N1LAX
        O%RELAX(I,1)%NLAX = MAX( 1,O%NLAX )
        O%RELAX(I,1)%CLAX = 'Q  '
        O%RELAX(I,1)%ALAX = O%ALAX
        ALLOCATE(O%RELAX(I,1)%VLAX(O%RELAX(I,1)%NLAX))
        O%RELAX(I,1)%VLAX = 0.D0
      ENDDO
!     _________________________________________________________________
!     POND TO POND CONNECTION
!
      IF( O%PONDID(1).EQ.-2 .AND. O%PONDID(2).EQ.-2 ) THEN
!
        O%PAIRS(1)%PU = 0
        O%PAIRS(1)%PD = 0
        O%PAIRS(1)%WAVE = 1
!
      ELSE
!     _________________________________________________________________
!     ONE OR NO POND
!
      NG = 0
!     _________________________________________________________________
!     MAKING FRIENDS (OR JUMPING INTO THE POND)
!
      IF( O%PONDID(1).EQ.-1 .OR. O%PONDID(2).EQ.-1 ) THEN
!
        J = 0
        K = 0
        DO I = 1,O%NPOIN
          IF( O%UNIQS(I).EQ.0 ) CYCLE
          IF( ABS(O%WAVES(I)).EQ.1 ) THEN
!
            NG = NG + 1
            O%PAIRS(NG)%WAVE = ABS(O%WAVES(I))
!           YOU KEEP THE ORIENTATION OF THE OBSTACLE
            IF( O%WAVES(I).GT.0 ) THEN
              O%PAIRS(NG)%PU = I
              O%PAIRS(NG)%PD = 0
              O%PONDID(1) = 0
              O%PONDID(2) = -1
              J = 1
            ELSE
              O%PAIRS(NG)%PU = 0
              O%PAIRS(NG)%PD = I
              O%PONDID(1) = -1
              O%PONDID(2) = 0
              K = 1
            ENDIF
!
          ENDIF
        ENDDO
!
        IF( J.EQ.K .AND. J.EQ.0 ) THEN
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_COUPLING'
          WRITE(LU,*) '    YOU SEEM TO HAVE A CONNECTION TO A POND'
          WRITE(LU,*) '    BUT BOTH SIDES OF YOUR OBSTACLE ARE'
          WRITE(LU,*) '    CONNECTED TO THE TELEMAC MESH'
          CALL PLANTE(1)
          STOP
        ELSEIF( J.EQ.K .AND. J.EQ.1 ) THEN
          WRITE(LU,*) '/!\ ERROR IN SUBROUTINE SET_OBS_COUPLING'
          WRITE(LU,*) '    YOUR POND SHOULD BE CONNECTED TO TELEMAC'
          WRITE(LU,*) '    BUT I COULD NOT FIND A MESH INTERSECTION'
          CALL PLANTE(1)
          STOP
        ENDIF
!
      ELSE
!
        DO I = 1,O%NPOIN
          IF( ABS(O%WAVES(I)).NE.1 .OR. O%UNIQS(I).EQ.0 ) CYCLE
!
          DIST = HUGE(1.D0)
          WAVE = O%WAVES(I)
!
!         FIRST, SEARCH THE TARGETTED DISTANCE FOR NODE I
          DO J = 1,O%NPOIN
            IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
              DIST = MIN( DIST,ABS(O%DPOLY(I)-O%DPOLY(J)) )
            ENDIF
          ENDDO
!
!         THEN, COUNT PAIRS
          DO J = 1,O%NPOIN
            IF( O%WAVES(J)+WAVE.EQ.0 .AND. O%UNIQS(J).EQ.1 ) THEN
              DET = ABS(O%DPOLY(I)-O%DPOLY(J))
              IF( ABS(DET-DIST).LT.1.D-6 ) THEN
!
                IF( I.LT.J ) THEN
!                 PAIR I <-> J
                  NG = NG + 1
                  IF( WAVE.GT.0 ) THEN
                    O%PAIRS(NG)%PU = I
                    O%PAIRS(NG)%PD = J
                  ELSE
                    O%PAIRS(NG)%PU = J
                    O%PAIRS(NG)%PD = I
                  ENDIF
!      WRITE(*,*) 2,WAVE
!      WRITE(*,*) O%XPOIN(I),O%YPOIN(I),O%ROOTS(I)
!      WRITE(*,*) O%XPOIN(J),O%YPOIN(J),O%ROOTS(J)
                  O%PAIRS(NG)%WAVE = ABS(WAVE)
                ELSE
!                 PAIR J -> I ?
                  DJST = HUGE(1.D0)
                  DO K = 1,O%NPOIN
                    IF( O%WAVES(J)+O%WAVES(K).EQ.0 ) THEN
                      DJST = MIN( DJST,ABS(O%DPOLY(J)-O%DPOLY(K)) )
                    ENDIF
                  ENDDO
                  IF( DJST.LT.DIST ) THEN
!                   PAIR I <-> J
                    NG = NG + 1
                    IF( WAVE.GT.0 ) THEN
                      O%PAIRS(NG)%PU = I
                      O%PAIRS(NG)%PD = J
                    ELSE
                      O%PAIRS(NG)%PU = J
                      O%PAIRS(NG)%PD = I
                    ENDIF
!      WRITE(*,*) 2,WAVE
!      WRITE(*,*) O%XPOIN(I),O%YPOIN(I),O%ROOTS(I)
!      WRITE(*,*) O%XPOIN(J),O%YPOIN(J),O%ROOTS(J)
                    O%PAIRS(NG)%WAVE = ABS(WAVE)
                  ENDIF
                ENDIF
!
              ENDIF
            ENDIF
          ENDDO
!
        ENDDO
!
      ENDIF ! ( POND-TO-TELEMAC )
      ENDIF ! ( POND-TO-POND )
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_COUPLING
!
!======================================================================
!
!                          *****************
          DOUBLE PRECISION FUNCTION T_SMOOTH
!                          *****************
!
     &( VADD,ILAX,WHAT,GEO )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Temporal relaxation (polynomial decrease)
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/05/2023
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| VADD         |<->| RETURNED VALUE (RELAXED)
!| ILAX         |-->| ID OF THE PAIR OR THE NODE OF THE PAIR
!| WHAT         |-->| VARIABLE TO BE EXTRACTED
!| GEO          |-->| GEOMETRY OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN)             :: ILAX
      DOUBLE PRECISION, INTENT(INOUT) :: VADD
      CHARACTER(LEN=3), INTENT(IN)    :: WHAT
      TYPE(OBJ_OBSTACLE), INTENT(INOUT)  :: GEO
!
      INTEGER I,J,J1,J2, N1,N2
      LOGICAL FOUND
      DOUBLE PRECISION V,A
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      N1 = GEO%N1LAX
      N2 = GEO%N2LAX
!     _________________________________________________________________
!     LOOKING FOR WHAT
      J1 = MAX( 1,ILAX )
      J2 = 0
      FOUND = .FALSE.
      DO I = 1,N2
        IF( WHAT(1:3).NE.GEO%RELAX(1,I)%CLAX(1:3) ) CYCLE
        FOUND = .TRUE.
        J2 = I
      ENDDO
      IF( .NOT.FOUND .AND. ILAX.LE.0 ) THEN
        WRITE(LU,*) "/!\ ERROR IN SUBROUTINE T_SMOOTH"
        WRITE(LU,*) "    COULD NOT FIND : ",WHAT
        CALL PLANTE(1)
        STOP
      ENDIF
      J2 = MAX( 1,J2 )
!     _________________________________________________________________
!     MOVE ALONG
      DO I = GEO%RELAX(J1,J2)%NLAX-1,1,-1
        GEO%RELAX(J1,J2)%VLAX(I+1) = GEO%RELAX(J1,J2)%VLAX(I)
      ENDDO
      GEO%RELAX(J1,J2)%VLAX(1) = VADD
!     _________________________________________________________________
!     2-LEVEL RELAXATION
      IF( GEO%RELAX(J1,J2)%NLAX.EQ.2 ) THEN
        GEO%RELAX(J1,J2)%VLAX(1) =
     &    ( 1.D0 - GEO%RELAX(J1,J2)%ALAX )*GEO%RELAX(J1,J2)%VLAX(1)
     &        + GEO%RELAX(J1,J2)%ALAX*GEO%RELAX(J1,J2)%VLAX(2)
!     _________________________________________________________________
!     N-LEVEL RELAXATION
      ELSEIF( GEO%RELAX(J1,J2)%NLAX.GT.2 ) THEN
        V = 0.D0
        A = 0.D0
        DO I = 1,GEO%RELAX(J1,J2)%NLAX
          V = V + GEO%RELAX(J1,J2)%VLAX(I)
     &      *( GEO%RELAX(J1,J2)%ALAX )**( GEO%RELAX(J1,J2)%NLAX-I+1 )
          A = A +
     &      ( GEO%RELAX(J1,J2)%ALAX )**( GEO%RELAX(J1,J2)%NLAX-I+1 )
        ENDDO
        GEO%RELAX(J1,J2)%VLAX(1) = V / A
!     _________________________________________________________________
      ELSE
        GEO%RELAX(J1,J2)%VLAX(1) = VADD
      ENDIF
!
      T_SMOOTH = GEO%RELAX(J1,J2)%VLAX(1)
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION T_SMOOTH
!
!======================================================================
!
!                          *****************
          DOUBLE PRECISION FUNCTION S_SMOOTH
!                          *****************
!
     &( IPOIN,VAR,NPOIN,GEO )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Spatial relaxation (uniform or otherwise)
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/05/2023
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IPOIN     |-->| REFERENCE POINT
!| VAR       |-->| VARIABLE TO BE SPATIALLY AVERAGED
!| NPOIN     |-->| TOTAL NUMBER OF POINTS OF INFLUENCE FOR THE OBSTACLE
!| GEO       |-->| STRUCTURE OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(IN) :: GEO
      INTEGER, INTENT(IN) ::  IPOIN,NPOIN
      DOUBLE PRECISION, INTENT(IN) ::  VAR(NPOIN)
!
      INTEGER KPOIN,KMATE,IMATE
      DOUBLE PRECISION V,A
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     THE PRICE OF SAVING MEMORY
      KMATE = 0
      DO KPOIN = 1,GEO%NMATES
        IF( GEO%MATES(KPOIN)%PM.EQ.IPOIN ) KMATE = KPOIN
      ENDDO
!
!     GATHERING MATES
      IF( KMATE.EQ.0 ) THEN
        S_SMOOTH = VAR(IPOIN)
      ELSEIF( GEO%MATES(KMATE)%DIMS.EQ.0 ) THEN
        S_SMOOTH = VAR(IPOIN)
      ELSE
        V = VAR(IPOIN)*GEO%SURFAC(IPOIN)
        A = GEO%SURFAC(IPOIN)
        DO KPOIN = 1,GEO%MATES(KMATE)%DIMS
          IMATE = GEO%MATES(KMATE)%S(KPOIN)
          V = V + VAR(IMATE)*GEO%SURFAC(IMATE)
          A = A + GEO%SURFAC(IMATE)
        ENDDO
        S_SMOOTH = V / A
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION S_SMOOTH
!
!======================================================================
!
!                       **************************
                        SUBROUTINE ALLOBS_GEOMERTY
!                       **************************
!
     &( NPOLY,NPOIN )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    Allocating the OBS_PLY object present within this module
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/05/2023
!+        V8P4
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| NPOLY    |-->| TOTAL NUMBER OF POLYLINES OR POLYGONS DEFINING ALL
!|          |   | OBSTACLES IN THE SIMULATION
!| NPOIN    |<->| TOTAL NUMBER OF POINTS IN ALL POLYLINES/POLYGONS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
      INTEGER NPOLY,NPOIN
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      OBS_PLY%NPOLY = NPOLY
      OBS_PLY%NPOIN = NPOIN
!
      ALLOCATE( OBS_PLY%N(NPOLY) )
      ALLOCATE( OBS_PLY%L(NPOLY) )
      OBS_PLY%L = -1
      ALLOCATE( OBS_PLY%P(NPOLY+1) )
      ALLOCATE( OBS_PLY%EPAI(NPOLY) )
      OBS_PLY%EPAI = 0.D0
      ALLOCATE( OBS_PLY%ISP3D(NPOLY) )
      OBS_PLY%ISP3D = .FALSE.
      ALLOCATE( OBS_PLY%XPOLY(NPOIN) )
      ALLOCATE( OBS_PLY%YPOLY(NPOIN) )
      ALLOCATE( OBS_PLY%ZPOLY(NPOIN) )
      OBS_PLY%ZPOLY = 0.D0
      ALLOCATE( OBS_PLY%LPOLY(NPOIN) )
      OBS_PLY%LPOLY = 0.D0
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE ALLOBS_GEOMERTY
!
!======================================================================
!
!                       **************************
                        SUBROUTINE DELOBS_GEOMERTY
!                       **************************
!
     &( )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    Deallocating the OBS_PLY object present within this module
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/05/2023
!+        V8P4
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!|          |   |
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IF( OBS_PLY%NPOLY.NE.0 ) THEN
        IF(ALLOCATED(OBS_PLY%N)) DEALLOCATE(OBS_PLY%N)
        IF(ALLOCATED(OBS_PLY%L)) DEALLOCATE(OBS_PLY%L)
        IF(ALLOCATED(OBS_PLY%P)) DEALLOCATE(OBS_PLY%P)
        IF(ALLOCATED(OBS_PLY%EPAI)) DEALLOCATE(OBS_PLY%EPAI)
      ENDIF
      IF( OBS_PLY%NPOIN.NE.0 ) THEN
        IF(ALLOCATED(OBS_PLY%XPOLY)) DEALLOCATE(OBS_PLY%XPOLY)
        IF(ALLOCATED(OBS_PLY%YPOLY)) DEALLOCATE(OBS_PLY%YPOLY)
        IF(ALLOCATED(OBS_PLY%LPOLY)) DEALLOCATE(OBS_PLY%LPOLY)
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE DELOBS_GEOMERTY
!
!======================================================================
!
!                       **************************
                        SUBROUTINE DELOBS_VARIABLE
!                       **************************
!
     &( VAR )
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
!| VAR      |<->| VARIABLES TO BE ALLOCATED
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IF( VAR%NPOIN.EQ.0 ) RETURN
!
      IF(ALLOCATED(VAR%H)) DEALLOCATE(VAR%H)
      IF(ALLOCATED(VAR%U)) DEALLOCATE(VAR%U)
      IF(ALLOCATED(VAR%V)) DEALLOCATE(VAR%V)
      IF(ALLOCATED(VAR%Z)) DEALLOCATE(VAR%Z)
      IF(ALLOCATED(VAR%T)) DEALLOCATE(VAR%T)
      IF(ALLOCATED(VAR%M)) DEALLOCATE(VAR%M)
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE DELOBS_VARIABLE
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBJ_PROPERTY
!                       ***************************
!
     &( GEO,VAR,SURF,MESH,NPLAN,NTRAC,ISCROSS )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Copy the surfaces form the TELEMAC onto the obstacles.
!+        Computes the Width for crossing obstacles.
!+        Allocate principal variables
!
!history  S.E. BOURBAN (EDF R&D)
!+        11/11/2023
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O        |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| SURF     |-->| 2D SURFACE AROUND NODE
!| MESH     |-->| TELEMAC 2D MESH
!| ISCROSS  |-->| WHETHER O IS CROSSING OR CONDUCTING THE FLOW
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      TYPE(BIEF_OBJ), INTENT(IN)    :: SURF
      TYPE(BIEF_MESH), INTENT(IN)   :: MESH
      INTEGER, INTENT(IN) :: NPLAN,NTRAC
      LOGICAL, INTENT(IN) :: ISCROSS
!
      INTEGER I,IP,JP,IPOIN,N1,N2, J,K,KMATE,IMATE
      DOUBLE PRECISION DET, SUMA,SUMW,MST
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      VAR%NPOIN = GEO%NPOIN
      VAR%MPOIN = MESH%NPOIN
      VAR%NPLAN = NPLAN
      VAR%NTRAC = NTRAC
!
!     _________________________________________________________________
!     POND TO POND CONNECTION
!
      IF( GEO%NPOIN.EQ.0 ) THEN
        IF( ISCROSS ) THEN
          GEO%PAIRS(1)%WIDTH = GEO%WIDTH
          GEO%PAIRS(1)%DATUM = 0.D0
        ENDIF
        RETURN
      ENDIF
!
!     _________________________________________________________________
!     ALLOCATION OF PRINCIPAL VARIABLES
!
      ALLOCATE( VAR%H(VAR%NPOIN) )
      VAR%H = 0.D0
      ALLOCATE( VAR%Z(VAR%NPOIN,NPLAN) )
      VAR%Z = 0.D0
      ALLOCATE( VAR%U(VAR%NPOIN,NPLAN) )
      VAR%U = 0.D0
      ALLOCATE( VAR%V(VAR%NPOIN,NPLAN) )
      VAR%V = 0.D0
      ALLOCATE( VAR%T(NTRAC,VAR%NPOIN,NPLAN) )
      VAR%T = 0.D0
      ALLOCATE( VAR%M(VAR%NPOIN) )
      VAR%M = 0.D0
!
!     _________________________________________________________________
!     ONE OR NO POND
!
      IF( NCSIZE.GT.1 ) THEN
        IP = IPID+2
      ELSE
        IP = 2
      ENDIF
!
!     _________________________________________________________________
!     SURFACES - VALID FOR ALL OBSTACLES
!
      ALLOCATE( GEO%SURFAC(GEO%NPOIN) )
      GEO%SURFAC = 0.D0
!
      N1 = GEO%IPIDS(IP-1)
      N2 = GEO%IPIDS(IP)-1
      DO I = N1,N2
        IPOIN = GEO%IPOIN(I)
        GEO%SURFAC(I) = SURF%R(IPOIN)
      ENDDO
!
      IF( NCSIZE.GT.1 ) THEN
        DO I = 1,GEO%NPOIN
!         MAXIMUM
          GEO%SURFAC(I) = P_MAX( GEO%SURFAC(I) )
        ENDDO
      ENDIF
!
!     _________________________________________________________________
!     SUM OF SURFACES FOR MATES
      IF( GEO%NMATES.GT.0 ) THEN
        DO K = 1,GEO%NMATES
          IF( GEO%MATES(K)%PM.NE.0 ) THEN
            GEO%MATES(K)%SUMA = 0.D0
            DO KMATE = 1,GEO%MATES(K)%DIMS
              I = GEO%MATES(K)%S(KMATE)
              IF( GEO%UNIQS(I).EQ.0 ) CYCLE
              GEO%MATES(K)%SUMA = GEO%MATES(K)%SUMA + GEO%SURFAC(I)
            ENDDO
          ENDIF
        ENDDO
      ENDIF
!
!     _________________________________________________________________
!     WIDTHS/DATUM - ONLY VALID FOR OBSTACLES CROSSING
!
      IF( ISCROSS ) THEN
!
        ALLOCATE( GEO%WIDTHS(GEO%NPOIN) )
        GEO%WIDTHS = 0.D0
        MST = 2.D0 / ( 3.D0**0.25D0 )    ! MICHAEL'S TERM
!
        N1 = GEO%IPIDS(IP-1)
        N2 = GEO%IPIDS(IP)-1
        DO I = N1,N2
          IPOIN = GEO%IPOIN(I)
          GEO%WIDTHS(I) = MST*SQRT(SURF%R(IPOIN))
          IF( SPHERI ) THEN
            GEO%WIDTHS(I) = MESH%COSLAT%R(IPOIN)*GEO%WIDTHS(I)
          ENDIF
        ENDDO
!
        IF( NCSIZE.GT.1 ) THEN
          DO I = 1,GEO%NPOIN
!           MAXIMUM
            GEO%WIDTHS(I) = P_MAX( GEO%WIDTHS(I) )
          ENDDO
        ENDIF
!
!       _______________________________________________________________
!       CORRECTION OF WIDTHS - ALL PROCESSORS ARE EQUALS
!
        SUMW = 0.D0
        DO I = 1,GEO%NPAIRS
          J = GEO%PAIRS(I)%PU
          IF( J.NE.0 ) THEN
            IF( ABS(GEO%WAVES(J)).EQ.1 .AND. GEO%UNIQS(J).EQ.1 ) THEN
              SUMW = SUMW + GEO%WIDTHS(J)/GEO%ROOTS(J)
            ENDIF
          ENDIF
          K = GEO%PAIRS(I)%PD
          IF( K.NE.0 ) THEN
            IF( ABS(GEO%WAVES(K)).EQ.1 .AND. GEO%UNIQS(K).EQ.1 ) THEN
              SUMW = SUMW + GEO%WIDTHS(K)/GEO%ROOTS(K)
            ENDIF
          ENDIF
        ENDDO
        SUMW = GEO%WIDTH / SUMW
!
        DO I = 1,GEO%NPAIRS
          DET = 0.D0
          J = GEO%PAIRS(I)%PU
          IF( J.NE.0 ) THEN
            IF( ABS(GEO%WAVES(J)).EQ.1 .AND. GEO%UNIQS(J).EQ.1 ) THEN
              DET = DET + GEO%WIDTHS(J)/GEO%ROOTS(J)
            ENDIF
          ENDIF
!          DET = DET + GEO%WIDTHS(J)/GEO%ROOTS(J)
          K = GEO%PAIRS(I)%PD
          IF( K.NE.0 ) THEN
            IF( ABS(GEO%WAVES(K)).EQ.1 .AND. GEO%UNIQS(K).EQ.1 ) THEN
              DET = DET + GEO%WIDTHS(K)/GEO%ROOTS(K)
            ENDIF
          ENDIF
          GEO%PAIRS(I)%WIDTH = SUMW * DET
!      WRITE(*,*) 2,GEO%PAIRS(I)%WIDTH
!      WRITE(*,*) GEO%XPOIN(J),GEO%YPOIN(J),GEO%ROOTS(J)
!      WRITE(*,*) GEO%XPOIN(K),GEO%YPOIN(K),GEO%ROOTS(K)
        ENDDO
!
!       _______________________________________________________________
!       AVERAGING DATUMS - ALL PROCESSORS ARE EQUALS
!
        DO I = 1,GEO%NPAIRS
          GEO%PAIRS(I)%DATUM = 0.D0
          JP = 0
          J = GEO%PAIRS(I)%PU
          IF( J.NE.0 ) THEN
            GEO%PAIRS(I)%DATUM = GEO%PAIRS(I)%DATUM + GEO%ZPOLY(J)
            JP = JP + 1
          ENDIF
          K = GEO%PAIRS(I)%PD
          IF( K.NE.0 ) THEN
            GEO%PAIRS(I)%DATUM = GEO%PAIRS(I)%DATUM + GEO%ZPOLY(K)
            JP = JP + 1
          ENDIF
          IF( JP.NE.0 ) GEO%PAIRS(I)%DATUM =
     &      GEO%PAIRS(I)%DATUM / DBLE(JP)
        ENDDO
!
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBJ_PROPERTY
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBJ_VARIABLE
!                       ***************************
!
     &( GEO,VAR,H,U,V,T,Z,M )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Copy the relevant variables from the TELEMAC MESH
!+        onto the obstacles
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO     |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| VAR     |<->| VARIABLES JELD BY THE OBSTACLES
!| H       |-->| WATER DEPTH (DEFINED ON THE LOCAL TELEMAC MESH)
!| U       |-->| U-VELOCITY COMPONENT
!| V       |-->| V-VELOCITY COMPONENT
!| T       |-->| TRACERS
!| Z       |-->| BED LEVEL IN 2D AND Z PLANES IN 3D ( Z(1)=ZF )
!| M       |-->| MASSES / VOLUMES IN 3D
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      TYPE(BIEF_OBJ), INTENT(IN)    :: H,U,V,T,Z,M
!
      INTEGER I,J,K,IP,IPOIN,N1,N2,ITRAC,IPLAN,IPOIN3
      INTEGER NPLAN,NTRAC,NPOIN,MPOIN
      DOUBLE PRECISION DET
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IF( VAR%NPOIN.EQ.0 ) RETURN
!
      NPOIN = VAR%NPOIN
      MPOIN = VAR%MPOIN
      NTRAC = VAR%NTRAC
      NPLAN = VAR%NPLAN
!
      VAR%H = 0.D0
      VAR%U = 0.D0
      VAR%V = 0.D0
      VAR%T = 0.D0
      VAR%Z = 0.D0
      VAR%M = 0.D0
!
      IF( NCSIZE.GT.1 ) THEN
        IP = IPID+2
      ELSE
        IP = 2
      ENDIF
!
      N1 = GEO%IPIDS(IP-1)
      N2 = GEO%IPIDS(IP)-1
      DO I = N1,N2
        IPOIN = GEO%IPOIN(I)
        VAR%H(I) = H%R(IPOIN)
        DO J = 1,NPLAN
          VAR%U(I,J) = U%R( IPOIN+(J-1)*MPOIN )
          VAR%V(I,J) = V%R( IPOIN+(J-1)*MPOIN )
          VAR%Z(I,J) = Z%R( IPOIN+(J-1)*MPOIN )
          VAR%M(I) = VAR%M(I) + M%R( IPOIN+(J-1)*MPOIN )
          DO K = 1,NTRAC
            VAR%T(K,I,J) = T%ADR(K)%P%R( IPOIN+(J-1)*MPOIN )
          ENDDO
        ENDDO
      ENDDO
!
      IF (NCSIZE.GT.1) THEN
        DO I = 1,GEO%NPOIN
          VAR%H(I) = P_MAX(VAR%H(I)) + P_MIN(VAR%H(I))
          DO J = 1,NPLAN
            VAR%U(I,J) = P_MAX(VAR%U(I,J)) + P_MIN(VAR%U(I,J))
            VAR%V(I,J) = P_MAX(VAR%V(I,J)) + P_MIN(VAR%V(I,J))
            VAR%Z(I,J) = P_MAX(VAR%Z(I,J)) + P_MIN(VAR%Z(I,J))
            VAR%M(I) = P_MAX(VAR%M(I)) + P_MIN(VAR%M(I))
            DO K = 1,NTRAC
              VAR%T(K,I,J) = P_MAX(VAR%T(K,I,J)) + P_MIN(VAR%T(K,I,J))
            ENDDO
          ENDDO
        ENDDO
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBJ_VARIABLE
!
!======================================================================
!
!                     ********************
                      SUBROUTINE INTERSECT
!                     ********************
!
     &( X1,Y1,X2,Y2,X3,Y3,X4,Y4,DET,CROSS )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    Computes the intersection between two segments
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X1,Y1,X2,Y2  |-->| NODES DEFINING THE FIRST SEGMENT
!| X3,Y3,X4,Y4  |-->| NODES DEFINING THE SECOND SEGMENT
!| DET          |<->| RESULTING VECTOR PRODUCT
!| CROSS        |<->| RESULTING INTERSECTION TEST
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN) :: X1,Y1,X2,Y2,X3,Y3,X4,Y4
      DOUBLE PRECISION, INTENT(OUT) :: DET
      LOGICAL, INTENT(OUT) ::  CROSS
!
      DOUBLE PRECISION M1,M2,M3,M4, B1,B2,B3,B4, D1,D2,D3,D4
      DOUBLE PRECISION ALPHA1, ALPHA2
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      M1 = X1-X3
      M2 = Y3-Y4
      M3 = Y1-Y3
      M4 = X3-X4
      B1 = X2-X1
      B2 = Y1-Y3
      B3 = Y2-Y1
      B4 = X1-X3
      D1 = X1-X2
      D2 = Y3-Y4
      D3 = Y1-Y2
      D4 = X3-X4
!
      DET = D1*D2-D3*D4
!
      IF( ABS(DET).LT.1.D-6 ) THEN
        CROSS = .FALSE.
      ELSE
        ALPHA1 = ( M1*M2-M3*M4 )/DET
        ALPHA2 = ( B1*B2-B3*B4 )/DET
        IF( (ALPHA1.GT.-1D-6).AND.(ALPHA1.LT.1.D0+1.D-6).AND.
     &      (ALPHA2.GT.-1D-6).AND.(ALPHA2.LT.1.D0+1.D-6) ) THEN
          CROSS = .TRUE.
        ELSE
          CROSS = .FALSE.
        ENDIF
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE INTERSECT
!
!======================================================================
!
!                       ********************
                        SUBROUTINE DIST2LINE
!                       ********************
!
     &( XP,YP,XL1,YL1,XL2,YL2,DX,DY,DET,CSQ )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief    RETURN THE DISTANCE (IN THE FORM OF A VECTOR) BETWEEN A
!+          POINT (XP,YP) AND THE SEMENT DEFINED BY THE TWO POINTS
!+          (XL1,YL1) AND (XL2,YL2).
!+        COMMENTED IS THE CASE FOR A SIGNED DISTANCE,
!+          (+) ON THE RIGHT, (-) ON THE LEFT
!+
!+        IF THE TWO POINTS OF THE LINE ARE THE SAME, THEN THE
!+          DISTANCE IS THAT OF THE TWO POINTS (XP,YP) AND (XL1,YL1)
!+        IF THE POINT (XP,YP) IS BEYOND THAT OF THE PROJECTION ON
!+          THE SEGMENT, THEN IT RETURN THE DISTANCE TO THE NEAREST
!+          END OF THE SEGMENT.
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| XP,XP          |-->| COORDINATES OF THE POINT
!| XL1,YL1        |-->| COORDINATE OF THE FIRST POINT OF THE LINE
!| XL2,YL2        |-->| COORDINATE OF THE SECOND POINT OF THE LINE
!| DX,DY          |<->| DISTANCE TO THE LINE AS A VECTOR COMPONENT
!| DET            |<->| RESULTING VECTOR PRODUCT
!| CSQ            |<->| SIGNING THE LEFT OR RIGHT SIDE OF THE LINE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION, INTENT(IN)    :: XP,YP, XL1,YL1, XL2,YL2
      DOUBLE PRECISION, INTENT(INOUT) :: DX,DY,DET,CSQ
!
      DOUBLE PRECISION CSQ1,CSQ2
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!     ~~~> JUST THE DISTANCE (SIGNED)
      CSQ = ( XL2-XL1 )*( XL2-XL1 ) + ( YL2-YL1 )*( YL2-YL1 )
      DET = (XL1-XP)*(YL2-YL1) - (XL2-XL1)*(YL1-YP)
      IF( CSQ.LT.1D-6 ) THEN
        DX = ( XP-XL1 )
        DX = ( YP-YL1 )
      ELSE
        DX = - ( YL2-YL1 ) * DET / CSQ
        DY = ( XL2-XL1 ) * DET / CSQ
      ENDIF
!     ~~~> DOUBLE CHECK THE PROJECTION ON THE SEGMENT
      CSQ = 0.D0
      CSQ1 = ( XP-XL1 )*( XL2-XL1 ) + ( YP-YL1 )*( YL2-YL1 )
      IF( CSQ1.LT.0.D0 ) THEN
        DX = ( XP-XL1 )
        DY = ( YP-YL1 )
        CSQ = -1.D0
      ENDIF
      CSQ2 = ( XP-XL2 )*( XL1-XL2 ) + ( YP-YL2 )*( YL1-YL2 )
      IF( CSQ2.LT.0.D0 ) THEN
        DX = ( XP-XL2 )
        DY = ( YP-YL2 )
        CSQ = 1.D0
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE DIST2LINE
!
!======================================================================
!
      END MODULE OBS_GEOMETRY
