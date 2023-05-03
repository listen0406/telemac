!
! /!\   TODO : CHECK ON USEFULLNESS OF UNIQS AND IPOLY
! /!\   TODO : DEALLOCATE MEMORY
! /!\   TODO : YOU COUD SPREAD THE SMH LOAD (+/-) OVER THE MATES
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
!+        to do with the geometry of obstacles, defined as masked or
!+        porous areas through which fluxes are computed or
!+        controlled.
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
!details
!+       One polyline can be used by multiple obstacle definitions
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
      USE BIEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC2D, ONLY: SPHERI,MESH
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
!       SOURCX(1..IPIDS(NIPIDS)-1) AND SOURCY(1..IPIDS(NIPIDS)-1)
!        ARE THE DIRECTIONAL DISTANCE TO THE OBSTACLE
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
        INTEGER NPOLY
        CHARACTER(LEN=32), ALLOCATABLE, DIMENSION(:) :: N
        INTEGER, ALLOCATABLE, DIMENSION(:) :: P,L
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: EPAI
        INTEGER NPOIN
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: XPOLY,YPOLY,LPOLY
!
      END TYPE OBJ_POLYLINES
!
!----------------------------------------------------------------------
!
      TYPE OBJ_VARIABLES
!
        INTEGER NPOIN
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: H,U,V,ZF
! TODO        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:) :: T
!
      END TYPE OBJ_VARIABLES
!
!----------------------------------------------------------------------
!
!     PAIRED NODES, POINTERS TO THE IPIDS NUMBERING
      TYPE OBS_PAIRS
        INTEGER :: PU,PD,WAVE
        DOUBLE PRECISION :: WIDTH
        INTEGER :: DIMR
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: Q
      END TYPE OBS_PAIRS
!
!----------------------------------------------------------------------
!
!     PAIRED NODES, POINTERS TO THE IPIDS NUMBERING
      TYPE OBS_MATES
        INTEGER :: DIMS
        INTEGER, ALLOCATABLE, DIMENSION(:) :: S
        DOUBLE PRECISION :: SUMA
      END TYPE OBS_MATES
!
!----------------------------------------------------------------------
!
      TYPE OBJ_OBSTACLE
!
        CHARACTER(LEN=32) NAME
        INTEGER OID
        INTEGER OMSK,NLAX
        DOUBLE PRECISION EPAI,EINF,WIDTH,MINL,ALAX
!
!       MASKING OF ELEMENTS (NUMBER OF ELEMENTS, ELEMENT NUMBERS)
        INTEGER :: NELMSK
        INTEGER, ALLOCATABLE, DIMENSION(:) :: IEMSK
!
!       CONNECTIONS BETWEEN NODES AND INFLUENCED AREAS
        INTEGER :: NPAIRS
        INTEGER, ALLOCATABLE, DIMENSION(:) :: ROOTS
        TYPE(OBS_PAIRS), ALLOCATABLE, DIMENSION(:) :: PAIRS
        TYPE(OBS_MATES), ALLOCATABLE, DIMENSION(:) :: MATES
!
!       GEOMETRY AS INTERPRETED ON OBSTACLES
        INTEGER NIPIDS,NPOIN
        INTEGER, ALLOCATABLE, DIMENSION(:) :: IPIDS,IPOIN
        INTEGER, ALLOCATABLE, DIMENSION(:) :: UNIQS,IPOLY
        INTEGER, ALLOCATABLE, DIMENSION(:) :: WAVES,IPID
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) ::
     &    XPOIN,YPOIN,SOURCX,SOURCY,DPOLY,SURFAC,WIDTHS
!
      END TYPE OBJ_OBSTACLE
!
!======================================================================
!
!       2) COMMON VARIABLES
!
!     NOTE:
!       OBS_PLY STORES ALL POLYGONS SHARED FOR ALL PROCESSORS
!       OBS_VAR ARE COPIES AT ALL TIME STEPS OF ALL NECESSARY VARIABLES
!         WITHIN THE SUBSET OF THE INFLUED NODES FOR THE COMPUTATION
!         OF THE HYDRAULIC LAWS AND TRANSPORT EQUATIONS.
!         ALL PROCESSORS SHARE THE ENTIRE SUBSET FOR ALL OBSTACLES
!       MSK_OBS_**** ARE TEMPORARY VARIABLES ON THE TELEMAC MESH
!         AND ARE SHARED ACCROSS PROCESSORS USING PARCOM
!
!----------------------------------------------------------------------
!
      TYPE(OBJ_POLYLINES) :: OBS_PLY
      TYPE(OBJ_VARIABLES) :: OBS_VAR
!
!     GEOMETRY AS INTERPRETED ON THE MESH - ALLOCATED BY OBS_CONDIN
      INTEGER, ALLOCATABLE, DIMENSION(:) :: MSK_OBS_ID
      TYPE(BIEF_OBJ) :: MSK_OBS_SIDE, MSK_OBS_WAVE, MSK_OBS_ZERO
      TYPE(BIEF_OBJ) :: MSK_OBS_SURF
!
      SAVE
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                    ***************************
                     SUBROUTINE SET_OBS_SIDESWAY
!                    ***************************
!
     &( OID,EPAI,EINF, X,Y,IKLE,SURFAC,NELEM,NELMAX,NPOIN )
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
!+          DISTANCE TO THE OBSTACLE, LOCAL WIDTH AND TOTAL WIDTH
!+          OF THE OBSTACLE, OR BOTTOM ELEVATION AT THOSE NODES
!+        IT CREATES ARRAYS THAT ARE GLOBAL TO ALL PROCESSORS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y            |-->| COORDINATES OF THE MESH (SIZE NPOIN)
!| IKLE           |-->| CONNECTIVITY MATRIX OF THE MESH (SIZE NELEMx3)
!| NELEM          |-->| NUMBER OF ELEMENTS IN THE MESH
!| NPOIN          |-->| NUMBER OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN) :: OID
      INTEGER, INTENT(IN) :: NELEM, NPOIN, NELMAX
      INTEGER, INTENT(IN) :: IKLE(NELMAX,*)
!
      DOUBLE PRECISION, INTENT(IN) :: EPAI,EINF
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),SURFAC(NELEM)
!
      INTEGER IELEM,IPOIN
      INTEGER I,J,K, ILR,I1,I2,I3
      INTEGER MINI,MAXI,WAVE
      INTEGER IFOUND
      LOGICAL CROSS,FIOBS
      DOUBLE PRECISION XP,YP, XOA,YOA,XOB,YOB, DET,CSQ, DIST, DA,DB
!
      INTEGER P_IMAX
      EXTERNAL P_IMAX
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
      DO IELEM = 1,NELEM
!
!     ~~~> FOR EACH SEGMENT AROUND THIS ELEMENT
        DO J = 1,3
          I1 = IKLE(IELEM,J)
          I2 = IKLE(IELEM,MOD(J,3)+1)
          CROSS = .FALSE.
!
!     ~~~> FOR EACH LINE OF THE POLYLINE
          DO K = OBS_PLY%P(OID),OBS_PLY%P(OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            CALL INTERSECT(X(I1),Y(I1),X(I2),Y(I2),
     &                     XOA,YOA,XOB,YOB, DET,CROSS)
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
            CALL DIST2LINE( X(I1),Y(I1),XOA,YOA,XOB,YOB,
     &                      DA,DB,DET,CSQ )
!            DIST = DA*DA+DB*DB
            IF( ABS(CSQ).LT.0.5D0 ) THEN
!              MSK_OBS_SIDE%I(I1) = ILR*OID
!              IF( DIST .GT. 1.D-6 ) THEN
              MSK_OBS_WAVE%I(I1) = ILR*WAVE
!              ENDIF
              MSK_OBS_ZERO%I(I1) = 1
              !WRITE(LU,*) X(I1),Y(I1),ILR*WAVE
            ENDIF
!           ADD-UP TO RIGHT/LEFT NODES
            CALL DIST2LINE( X(I2),Y(I2),XOA,YOA,XOB,YOB,
     &                      DA,DB,DET,CSQ )
!           DIST = DA*DA+DB*DB
            IF( ABS(CSQ).LT.0.5D0 ) THEN
!              MSK_OBS_SIDE%I(I2) = -ILR*OID
!              IF( DIST .GT. 1.D-6 ) THEN
              MSK_OBS_WAVE%I(I2) = -ILR*WAVE
!              ENDIF
              MSK_OBS_ZERO%I(I2) = 1
              !WRITE(LU,*) X(I2),Y(I2),-ILR*WAVE
            ENDIF
!            WRITE(LU,*) 2,ILR
!            WRITE(LU,*) X(I1),Y(I1), ILR*WAVE
!            WRITE(LU,*) X(I2),Y(I2),-ILR*WAVE
!
          ENDIF   ! ( CROSS )
        ENDDO   ! J = 1,3
      ENDDO   ! IELEM = 1,NELEM
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) BETWEEN PROCESSORS
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 NPOIN,1,1,2,MESH )
!
      ENDIF
!     _________________________________________________________________
!     SECOND PASS:
!     - IDENTIFY THE NODES WITHIN THE EPAI ZONE (CONSTRAINED)
!
!     ~~~> FOR EACH NODE WITHIN THIS MESH
      DO IPOIN = 1,NPOIN
        IF( MSK_OBS_WAVE%I(IPOIN).EQ.0 ) THEN
!
          DIST = HUGE(EPAI)
!     ~~~> FOR EACH LINE OF THE POLYLINE
          DO K = OBS_PLY%P(OID),OBS_PLY%P(OID+1)-2
            XOA = OBS_PLY%XPOLY(K)
            YOA = OBS_PLY%YPOLY(K)
            XOB = OBS_PLY%XPOLY(K+1)
            YOB = OBS_PLY%YPOLY(K+1)
            CALL DIST2LINE( X(IPOIN),Y(IPOIN),XOA,YOA,XOB,YOB,
     &                      DA,DB,DET,CSQ )
            IF( CSQ.LT.-0.5D0 .AND.
     &          K.NE.OBS_PLY%P(OID) ) CSQ = 0.D0
            IF( CSQ.GT.0.5D0 .AND.
     &          K.NE.OBS_PLY%P(OID+1)-2 ) CSQ = 0.D0
            IF( ABS(CSQ).LT.0.5D0 .AND.
     &          SQRT(DA*DA+DB*DB).LT.DIST ) THEN
              DIST = SQRT(DA*DA+DB*DB)
              ILR = 1
              IF( DET.GT.1.D-12 ) ILR = -1
            ENDIF
          ENDDO
!     ~~~> IF NODE WITHIN EPAI ZONE ...
          IF( DIST.LT.EPAI/2.D0 ) THEN
!            MSK_OBS_SIDE%I(IPOIN) = ILR*OID
            MSK_OBS_WAVE%I(IPOIN) = ILR*WAVE
            MSK_OBS_ZERO%I(IPOIN) = 1
            !WRITE(LU,*) WAVE,OID,OBS_PLY%EPAI(OID)/2.D0,DIST
            !WRITE(LU,*) X(IPOIN),Y(IPOIN),ILR*WAVE
          ENDIF
!
        ENDIF
      ENDDO  ! IPOIN = 1,NPOIN
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) BETWEEN PROCESSORS
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 NPOIN,1,1,2,MESH )
!
      ENDIF
!
!     FINAL COVERING OF ELEMENTS FOR WAVE = 1 (INCLUDING EPAI)
      DO IELEM = 1,NELEM
!
        I1 = MSK_OBS_WAVE%I(IKLE(IELEM,1))
        I2 = MSK_OBS_WAVE%I(IKLE(IELEM,2))
        I3 = MSK_OBS_WAVE%I(IKLE(IELEM,3))
        IF( I1*I2*I3.NE.0 ) THEN
          MSK_OBS_ID(IELEM) = OID
        ENDIF
!
      ENDDO   ! IELEM = 1,NELEM
!
!     _________________________________________________________________
!     THIRD PASS:
!     - COMPUTES HIGHTLIGHTED NODES' DISTANCE TO SEGMENTS
!
!     ~~~> LOOP OVER SAY 3 MORE WAVES
 100  CONTINUE
      WAVE = WAVE + 1
      IFOUND = 0
!
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH - SEARCH AT LEAST ONE NODE
      DO IELEM = 1,NELEM
        IF( MSK_OBS_ID(IELEM).EQ.0 ) THEN
!
          FIOBS = .FALSE.
          DO J = 1,3
            K = IKLE(IELEM,J)
            IF( ABS(MSK_OBS_WAVE%I(K)).NE.0 ) FIOBS = .TRUE.
            !IF( ABS(MSK_OBS_SIDE%I(K)).EQ.OID ) FIOBS = .TRUE.
            MSK_OBS_ZERO%I(K) = WAVE * MSK_OBS_ZERO%I(K)
          ENDDO
          IF( FIOBS ) THEN
!
            DIST = HUGE(EINF)
            I1 = IKLE(IELEM,1)
            I2 = IKLE(IELEM,2)
            I3 = IKLE(IELEM,3)
            XP = ( X(I1) + X(I2) + X(I3) )/3.D0
            YP = ( Y(I1) + Y(I2) + Y(I3) )/3.D0
!     ~~~> FOR EACH LINE OF THE POLYLINE
            DO K = OBS_PLY%P(OID),OBS_PLY%P(OID+1)-2
              XOA = OBS_PLY%XPOLY(K)
              YOA = OBS_PLY%YPOLY(K)
              XOB = OBS_PLY%XPOLY(K+1)
              YOB = OBS_PLY%YPOLY(K+1)
              CALL DIST2LINE( XP,YP,XOA,YOA,XOB,YOB,DA,DB,DET,CSQ )
              DIST = MIN( DIST, SQRT(DA*DA+DB*DB) )
            ENDDO
!     ~~~> IF ELEMENT WITHIN EPAI ZONE ...
            IF( DIST.LT.EINF ) IFOUND = 1
!
          ENDIF ! ( FIOBS )
!
        ENDIF
      ENDDO   ! IELEM = 1,NELEM
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH - MARK ALL IF FOUND
      IFOUND = P_IMAX(IFOUND)
      IF( IFOUND.EQ.1 ) THEN
        DO IELEM = 1,NELEM
          IF( MSK_OBS_ID(IELEM).EQ.0 ) THEN
!
            FIOBS = .FALSE.
            DO J = 1,3
              K = IKLE(IELEM,J)
              IF( ABS(MSK_OBS_WAVE%I(K)).NE.0 ) FIOBS = .TRUE.
              !IF( ABS(MSK_OBS_SIDE%I(K)).EQ.OID ) FIOBS = .TRUE.
            ENDDO
            IF( FIOBS ) THEN
              MSK_OBS_ID(IELEM) = -OID
              !I1 = IKLE(IELEM,1)
              !I2 = IKLE(IELEM,2)
              !I3 = IKLE(IELEM,3)
              !XP = ( X(I1) + X(I2) + X(I3) )/3.D0
              !YP = ( Y(I1) + Y(I2) + Y(I3) )/3.D0
              !WRITE(LU,*) XP,YP,WAVE
            ENDIF
!
          ENDIF
        ENDDO   ! IELEM = 1,NELEM
      ELSE
        WAVE = WAVE - 1
      ENDIF
!
!     ~~~> FOR EACH ELEMENT WITHIN THIS MESH
      DO IELEM = 1,NELEM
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
          IF( MAXI.GT.0 ) THEN
            DO J = 1,3
              K = IKLE(IELEM,J)
              IF( MSK_OBS_WAVE%I(K).EQ.0 ) THEN
              !IF( MSK_OBS_SIDE%I(K).EQ.0 ) THEN
                MSK_OBS_WAVE%I(K) = WAVE
                !MSK_OBS_SIDE%I(K) = OID
                !WRITE(LU,*) X(K),Y(K),WAVE
              ENDIF
            ENDDO
          ELSEIF( MINI.LT.0 ) THEN
            DO J = 1,3
              K = IKLE(IELEM,J)
              IF( MSK_OBS_WAVE%I(K).EQ.0 ) THEN
              !IF( MSK_OBS_SIDE%I(K).EQ.0 ) THEN
                MSK_OBS_WAVE%I(K) = -WAVE
                !MSK_OBS_SIDE%I(K) = -OID
                !WRITE(LU,*) X(K),Y(K),-WAVE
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
     &                 NPOIN,1,1,2,MESH )
!
      ENDIF
!
      IF( IFOUND.EQ.1 ) GOTO 100
!      WRITE(LU,*) WAVE,EINF
!
!     FINAL COVERING OF POINTS SET FOR WAVE = 0
      DO IPOIN = 1,NPOIN
        IF( MSK_OBS_ZERO%I(IPOIN).EQ.1 ) THEN
          MSK_OBS_WAVE%I(IPOIN) = 0
        ENDIF
!        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
!          WRITE(LU,*) X(IPOIN),Y(IPOIN),MSK_OBS_WAVE%I(IPOIN)
!        ENDIF
        MSK_OBS_SURF%R(IPOIN) = 0.D0
      ENDDO   ! IPOIN = 1,NPOIN
!
      DO IELEM = 1,NELEM
        DO J = 1,3
          K = IKLE(IELEM,J)
          MSK_OBS_SURF%R(K) = MSK_OBS_SURF%R(K) + SURFAC(IELEM)/3.D0
        ENDDO
!          I1 = IKLE(IELEM,1)
!          I2 = IKLE(IELEM,2)
!          I3 = IKLE(IELEM,3)
!          XP = ( X(I1) + X(I2) + X(I3) )/3.D0
!          YP = ( Y(I1) + Y(I2) + Y(I3) )/3.D0
!          WRITE(LU,*) XP,YP,0.
      ENDDO   ! IELEM = 1,NELEM
!
!     EXCHANGE MAXIMUMS (IN ABSOLUTE VALUE) AND SUM THE SURFACE
!     BETWEEN PROCESSORS
!
      IF( NCSIZE.GT.1 ) THEN
!
        CALL PARCOM(MSK_OBS_SURF,2,MESH)
        CALL PARCOM2I( MSK_OBS_WAVE%I,MSK_OBS_ZERO%I,MSK_OBS_SIDE%I,
     &                 NPOIN,1,1,1,MESH )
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
!                    ***************************
                     SUBROUTINE SET_OBS_BLOCKAGE
!                    ***************************
!
     &( O,NELEM )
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
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O          |-->| OBSTACLE
!| NELEM      |-->| NUMBER OF ELEMENTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      INTEGER, INTENT(IN) :: NELEM
!
      INTEGER IELEM,NE
!      INTEGER I,J, IP,NE,NG
!
!      INTEGER P_IMAX,P_IMIN
!      EXTERNAL P_IMAX,P_IMIN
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
!     _________________________________________________________________
!     MEMORY ALLOCATION
!
      O%NELMSK = NE
      ALLOCATE( O%IEMSK(NE) )
!     _________________________________________________________________
!     FILL-IN THE BLANKS
!
      NE = 0
      DO IELEM = 1,NELEM
        IF( MSK_OBS_ID(IELEM).GT.0 ) THEN
          NE = NE + 1
          O%IEMSK(NE) = IELEM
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
!                    ***************************
                     SUBROUTINE SET_OBS_SURROUND
!                    ***************************
!
     &( O, X,Y,XNEBOR,YNEBOR,NELEM,NPOIN,NPTFR )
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
!+          DISTANCE TO THE OBSTACLE, LOCAL WIDTH AND TOTAL WIDTH
!+          OF THE OBSTACLE, OR BOTTOM ELEVATION AT THOSE NODES
!+        IT CREATES ARRAYS THAT ARE GLOBAL TO ALL PROCESSORS
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/02/2021
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| X,Y            |-->| COORDINATES OF THE MESH (SIZE NPOIN)
!| NELEM          |-->| NUMBER OF ELEMENTS IN THE MESH
!| NPOIN          |-->| NUMBER OF POINTS IN THE MESH
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      INTEGER, INTENT(IN) :: NELEM, NPOIN, NPTFR
!
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),
     &  XNEBOR(NPTFR,2),YNEBOR(NPTFR,2)
!
      INTEGER IPOIN, MINI,MAXI,WAVE
      INTEGER I,J,K, ILR,I1,I2,I3, IP,NP,NG,NI,NJ
      LOGICAL CROSS,FOUND,FLOOP,FIOBS, EXPAND
      DOUBLE PRECISION XP,YP,XOA,YOA,XOB,YOB, DET,CSQ,DIST,DA,DB, MST
      DOUBLE PRECISION XI,YI,XJ,YJ, ALPHA,GAMMA, SOX,SOY,DOST
!
      INTEGER P_IMAX,P_IMIN
      EXTERNAL P_IMAX,P_IMIN
      DOUBLE PRECISION P_DMAX,P_DMIN,P_DSUM
      EXTERNAL P_DMAX,P_DMIN,P_DSUM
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
      DO IPOIN = 1,NPOIN
        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
        !IF( MSK_OBS_SIDE%I(IPOIN).NE.0 ) THEN
          O%IPIDS(IP) = O%IPIDS(IP) + 1
        ENDIF
      ENDDO
!     _________________________________________________________________
!     SHARED GLOBAL COUNT
!
      IF( NCSIZE.GT.1 ) THEN
        DO I = 2,NCSIZE+1
          O%IPIDS(I) = P_IMAX( O%IPIDS(I) )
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
      ALLOCATE( O%UNIQS(O%NPOIN) )
      O%UNIQS = 0
      ALLOCATE( O%IPOIN(O%NPOIN) )
      O%IPOIN = 0
      ALLOCATE( O%IPID(O%NPOIN) )
      O%IPID = -1
      ALLOCATE( O%IPOLY(O%NPOIN) )
      O%IPOLY = 0
!      ALLOCATE( O%SIDES(O%NPOIN) )
!      O%SIDES = 0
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
      ALLOCATE( O%DPOLY(O%NPOIN) )
      O%DPOLY = 0.D0
      ALLOCATE( O%SURFAC(O%NPOIN) )
      O%SURFAC = 0.D0
      ALLOCATE( O%WIDTHS(O%NPOIN) )
      O%WIDTHS = 0.D0
!     _________________________________________________________________
!     SEPARATED LOCAL VALUES
!
      MST = 2.D0 / ( 3.D0**0.25D0 )    ! MICHAEL'S TERM
!
      NG = O%IPIDS(IP-1)
      DO IPOIN = 1,NPOIN
        IF( MSK_OBS_WAVE%I(IPOIN).NE.0 ) THEN
        !IF( O%OID.NE.0 ) THEN
          IF( NCSIZE.GT.1 ) THEN
            O%UNIQS(NG) = MESH%KNOLG%I(IPOIN)
          ELSE
            O%UNIQS(NG) = 1
          ENDIF
          XP = X(IPOIN)
          YP = Y(IPOIN)
          O%IPOIN(NG) = IPOIN
          O%IPID(NG) = IPID
          !O%SIDES(NG) = MSK_OBS_SIDE%I(IPOIN)
          O%WAVES(NG) = MSK_OBS_WAVE%I(IPOIN)
          !WRITE(LU,*) X(IPOIN),Y(IPOIN),O%WAVES(NG)
          O%XPOIN(NG) = XP
          O%YPOIN(NG) = YP
          O%SOURCX(NG) = 0.D0
          O%SOURCY(NG) = 0.D0
          O%SURFAC(NG) = MSK_OBS_SURF%R(IPOIN)
          IF( SPHERI ) THEN
            O%WIDTHS(NG) = MESH%COSLAT%R(IPOIN)*MST*SQRT(O%SURFAC(NG))
          ELSE
            O%WIDTHS(NG) = MST*SQRT(O%SURFAC(NG))
          ENDIF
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
            IF( DABS(DIST-DET).LT.1.D-6 ) THEN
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
            O%DPOLY(NG) = O%DPOLY(NG) / ( 1.D0*ILR )
          ENDIF
!          WRITE(LU,*) X(IPOIN),Y(IPOIN),
!     &       O%SURFAC(NG)
!     &      O%DPOLY(NG)
!     &      O%SOURCX(NG),O%SOURCY(NG)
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
          O%UNIQS(I) = P_IMAX( O%UNIQS(I) )
          O%IPOIN(I) = P_IMAX( O%IPOIN(I) )
          O%IPOLY(I) = P_IMAX( O%IPOLY(I) )
          O%IPID(I) = P_IMAX( O%IPID(I) )
          O%SURFAC(I) = P_DMAX( O%SURFAC(I) )
          O%WIDTHS(I) = P_DMAX( O%WIDTHS(I) )
!         SPECIAL TREATMENT FOR (+/-)
          DET = O%SOURCX(I)
          DET = P_DMIN( DET )
          O%SOURCX(I) = P_DMAX( O%SOURCX(I) )
          O%SOURCX(I) = O%SOURCX(I) + DET
          DET = O%SOURCY(I)
          DET = P_DMIN( DET )
          O%SOURCY(I) = P_DMAX( O%SOURCY(I) )
          O%SOURCY(I) = O%SOURCY(I) + DET
          DET = O%DPOLY(I)
          DET = P_DMIN( DET )
          O%DPOLY(I) = P_DMAX( O%DPOLY(I) )
          O%DPOLY(I) = O%DPOLY(I) + DET
!          J = O%SIDES(I)
!          J = P_IMIN( J )
!          O%SIDES(I) = P_IMAX( O%SIDES(I) )
!          O%SIDES(I) = O%SIDES(I) + J
          J = O%WAVES(I)
          J = P_IMIN( J )
          O%WAVES(I) = P_IMAX( O%WAVES(I) )
          O%WAVES(I) = O%WAVES(I) + J
          DET = O%XPOIN(I)
          DET = P_DMIN( DET )
          O%XPOIN(I) = P_DMAX( O%XPOIN(I) )
          O%XPOIN(I) = O%XPOIN(I) + DET
          DET = O%YPOIN(I)
          DET = P_DMIN( DET )
          O%YPOIN(I) = P_DMAX( O%YPOIN(I) )
          O%YPOIN(I) = O%YPOIN(I) + DET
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
!
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     FINAL LIST OF NODE NUMBERS THAT ARE UNDER THE INFLUENCE
!
      ALLOCATE( O%MATES(O%NPOIN) )
      ALPHA = 1.D0/4.D0
!     _________________________________________________________________
!     COUNTING FOR MEMORY ALLOCATION
      DO I = 1,O%NPOIN
        O%MATES(I)%DIMS = 0
        IF( ABS(O%WAVES(I)).NE.1 ) CYCLE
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
          IF( (O%WAVES(J)*WAVE).GT.0 .AND.
     &        ABS(O%WAVES(J)).GT.ABS(WAVE)     ) THEN
            XJ = O%XPOIN(J)-O%XPOIN(I)
            YJ = O%YPOIN(J)-O%YPOIN(I)
            DIST = SQRT( XJ*XJ+YJ*YJ )
            GAMMA = ( SOX*YJ-XJ*SOY )/( DOST*DIST )
            IF( ABS(GAMMA).LE.ALPHA .AND. DIST.LT.O%EINF ) THEN
              O%MATES(I)%DIMS = O%MATES(I)%DIMS + 1
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!     _________________________________________________________________
!     MEMORY ALLOCATION
      DO I = 1,O%NPOIN
        IF( O%MATES(I)%DIMS.GT.0 ) THEN
          ALLOCATE(O%MATES(I)%S(O%MATES(I)%DIMS))
        ENDIF
      ENDDO
!     _________________________________________________________________
!     MAKING FRIENDS
      DO I = 1,O%NPOIN
        IF( O%MATES(I)%DIMS.EQ.0 ) CYCLE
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
        NG = 0
        DO J = 1,O%NPOIN
          IF( (O%WAVES(J)*WAVE).GT.0 .AND.
     &        ABS(O%WAVES(J)).GT.ABS(WAVE)     ) THEN
            XJ = O%XPOIN(J)-O%XPOIN(I)
            YJ = O%YPOIN(J)-O%YPOIN(I)
            DIST = SQRT( XJ*XJ+YJ*YJ )
            GAMMA = ( SOX*YJ-XJ*SOY )/( DOST*DIST )
            IF( ABS(GAMMA).LE.ALPHA .AND. DIST.LT.O%EINF ) THEN
              NG = NG + 1
              O%MATES(I)%S(NG) = J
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
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
!
      INTEGER I,J,K, WAVE
      DOUBLE PRECISION DET,DIST,DJST, SUMW
!
!----------------------------------------------------------------------
!
      ALLOCATE( O%ROOTS(O%NPOIN) )
      DO I = 1,O%NPOIN
        O%ROOTS(I) = 0
      ENDDO
!     _________________________________________________________________
!     COUNTING FOR MEMORY ALLOCATION
      DO I = 1,O%NPOIN
        IF( O%WAVES(I).EQ.0 ) CYCLE
!
        DIST = HUGE(1.D0)
        WAVE = O%WAVES(I)
!
!       FIRST, SEARCH THE TARGETTED DISTANCE FOR NODE I
        DO J = 1,O%NPOIN
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DIST = MIN( DIST,ABS(O%DPOLY(I)-O%DPOLY(J)) )
          ENDIF
        ENDDO
!
!       THEN, COUNT PAIRS
        DO J = 1,O%NPOIN
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DET = ABS(O%DPOLY(I)-O%DPOLY(J))
            IF( ABS(DET-DIST).LT.1.D-6 ) THEN
!
              IF( I.LT.J ) THEN
!               PAIR I -> J
                O%ROOTS(I) = O%ROOTS(I) + 1
!               PAIR J -> I
                O%ROOTS(J) = O%ROOTS(J) + 1
              ELSE
!               PAIR J -> I ?
                DJST = HUGE(1.D0)
                DO K = 1,O%NPOIN
                  IF( O%WAVES(J)+O%WAVES(K).EQ.0 ) THEN
                    DJST = MIN( DJST,ABS(O%DPOLY(J)-O%DPOLY(K)) )
                  ENDIF
                ENDDO
                IF( DJST.LT.DIST ) THEN
!                 PAIR I -> J
                  O%ROOTS(I) = O%ROOTS(I) + 1
!                 PAIR J -> I
                  O%ROOTS(J) = O%ROOTS(J) + 1
                ENDIF
              ENDIF
!
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!     _________________________________________________________________
!     MEMORY ALLOCATION
      O%NPAIRS = 0
      DO I = 1,O%NPOIN
        IF( O%WAVES(I).GT.0 ) O%NPAIRS = O%NPAIRS + O%ROOTS(I)
      ENDDO
      ALLOCATE( O%PAIRS(O%NPAIRS) )
!     RELAXATION
      DO I = 1,O%NPAIRS
        O%PAIRS(I)%DIMR = O%NLAX
        ALLOCATE(O%PAIRS(I)%Q(O%PAIRS(I)%DIMR))
        O%PAIRS(I)%Q = 0.D0
      ENDDO
      O%NPAIRS = 0
!     _________________________________________________________________
!     MAKING FRIENDS
      DO I = 1,O%NPOIN
        IF( ABS(O%WAVES(I)).EQ.0 ) CYCLE
!
        DIST = HUGE(1.D0)
        WAVE = O%WAVES(I)
!
!       FIRST, SEARCH THE TARGETTED DISTANCE FOR NODE I
        DO J = 1,O%NPOIN
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DIST = MIN( DIST,ABS(O%DPOLY(I)-O%DPOLY(J)) )
          ENDIF
        ENDDO
!
!       THEN, COUNT PAIRS
        DO J = 1,O%NPOIN
          IF( O%WAVES(J)+WAVE.EQ.0 ) THEN
            DET = ABS(O%DPOLY(I)-O%DPOLY(J))
            IF( ABS(DET-DIST).LT.1.D-6 ) THEN
!
              IF( I.LT.J ) THEN
!               PAIR I <-> J
                O%NPAIRS = O%NPAIRS + 1
                IF( WAVE.GT.0 ) THEN
                  O%PAIRS(O%NPAIRS)%PU = I
                  O%PAIRS(O%NPAIRS)%PD = J
                ELSE
                  O%PAIRS(O%NPAIRS)%PU = J
                  O%PAIRS(O%NPAIRS)%PD = I
                ENDIF
                O%PAIRS(O%NPAIRS)%WAVE = ABS(WAVE)
              ELSE
!               PAIR J -> I ?
                DJST = HUGE(1.D0)
                DO K = 1,O%NPOIN
                  IF( O%WAVES(J)+O%WAVES(K).EQ.0 ) THEN
                    DJST = MIN( DJST,ABS(O%DPOLY(J)-O%DPOLY(K)) )
                  ENDIF
                ENDDO
                IF( DJST.LT.DIST ) THEN
!                 PAIR I <-> J
                  O%NPAIRS = O%NPAIRS + 1
                  IF( WAVE.GT.0 ) THEN
                    O%PAIRS(O%NPAIRS)%PU = I
                    O%PAIRS(O%NPAIRS)%PD = J
                  ELSE
                    O%PAIRS(O%NPAIRS)%PU = J
                    O%PAIRS(O%NPAIRS)%PD = I
                  ENDIF
                  O%PAIRS(O%NPAIRS)%WAVE = ABS(WAVE)
                ENDIF
              ENDIF
!
            ENDIF
          ENDIF
        ENDDO
!
      ENDDO
!
!     _________________________________________________________________
!     CORRECTION WIDTH
!
      IF( O%WIDTH.GT.0.D0 ) THEN
!
        SUMW = 0.D0
        DO I = 1,O%NPAIRS
          J = O%PAIRS(I)%PU
          K = O%PAIRS(I)%PD
          IF( O%WAVES(J).EQ.1 ) THEN
            SUMW = SUMW +
     &        ( O%WIDTHS(J)/O%ROOTS(J) + O%WIDTHS(K)/O%ROOTS(K) )
          ENDIF
        ENDDO
        SUMW = O%WIDTH / SUMW
!
        DO I = 1,O%NPAIRS
          J = O%PAIRS(I)%PU
          K = O%PAIRS(I)%PD
          IF( O%WAVES(J).EQ.1 ) THEN
            O%PAIRS(I)%WIDTH = SUMW *
     &        ( O%WIDTHS(J)/O%ROOTS(J) + O%WIDTHS(K)/O%ROOTS(K) )
          ENDIF
        ENDDO
!
      ENDIF
!
!     _________________________________________________________________
!     PRINTING
!      DO I = 1,O%NPAIRS
!        J = O%PAIRS(I)%PU
!        K = O%PAIRS(I)%PD
!        IF( O%WAVES(J).EQ.1 ) THEN
!          WRITE(LU,*) 2,O%WAVES(J)
!          WRITE(LU,*) O%XPOIN(J),O%YPOIN(J)
!          WRITE(LU,*) O%XPOIN(K),O%YPOIN(K)
!        ENDIF
!      ENDDO
!      CALL PLANTE(1)
!      STOP
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE SET_OBS_COUPLING
!
!======================================================================
!
!                         *****************
         DOUBLE PRECISION FUNCTION T_SMOOTH
!                         *****************
!
     &( VADD,VLAX,NLAX,ALAX )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E.BOURBAN (EDF R&D)
!+        02/05/2023
!+        V8P3
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| O             |<->| AN OBSTACLE' GEOMETRY, FOR ANY OBSTACLE
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: NLAX
      DOUBLE PRECISION, INTENT(IN)    :: ALAX,VADD
      DOUBLE PRECISION, INTENT(INOUT) :: VLAX(NLAX)
!
      INTEGER I
      DOUBLE PRECISION V,R
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     MOVE ALONG
      DO I = NLAX-1,1,-1
        VLAX(I+1) = VLAX(I)
      ENDDO
      VLAX(1) = VADD
!     _________________________________________________________________
!     2-LEVEL RELAXATION
      IF( NLAX.EQ.2 ) THEN
        VLAX(1) = ( 1.D0 - ALAX )*VLAX(1) + ALAX*VLAX(2)
!     _________________________________________________________________
!     N-LEVEL RELAXATION
      ELSEIF( NLAX.GT.2 ) THEN
        V = 0.D0
        R = 0.D0
        DO I = 1,NLAX
          V = V + VLAX(I) * ( ALAX )**( NLAX-I+1 )
          R = R + ( ALAX )**( NLAX-I+1 )
        ENDDO
        VLAX(1) = V / R
!     _________________________________________________________________
!     ELSE VLAX(1) = VADD
      ENDIF
!
      T_SMOOTH = VLAX(1)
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
     &( O,IPOIN,VAR,NPOIN )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!     YOU NEED TO SORT OUT PARALLELISM
!     - EITHER YOU STORE THE VAR VALUE ON EACH HEAD-PAIR OR
!     - YOU GO GET THE ACTUAL VALUE FROM THE ASSOCIATED PROCESSOR
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(IN) :: O
      INTEGER, INTENT(IN) ::  IPOIN,NPOIN
      DOUBLE PRECISION, INTENT(IN) ::  VAR(NPOIN)
!
      INTEGER KPOIN
      DOUBLE PRECISION V,A
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IF( O%MATES(IPOIN)%DIMS.GT.0 ) THEN
        V = VAR(IPOIN)*O%SURFAC(IPOIN)
        A = O%SURFAC(IPOIN)
        DO KPOIN = 1,O%MATES(IPOIN)%DIMS
          V = V + VAR(KPOIN)*O%SURFAC(KPOIN)
          A = A + O%SURFAC(KPOIN)
        ENDDO
        S_SMOOTH = V / A
      ELSE
        S_SMOOTH = VAR(IPOIN)
      ENDIF
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION S_SMOOTH
!
!======================================================================
!
!                        **************************
                         SUBROUTINE ALLOBS_GEOMERTY
!                        **************************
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
      ALLOCATE( OBS_PLY%XPOLY(NPOIN) )
      ALLOCATE( OBS_PLY%YPOLY(NPOIN) )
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
!                        **************************
                         SUBROUTINE DELOBS_GEOMERTY
!                        **************************
!
     &( NPOLY,NPOIN )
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
      IF( NPOLY.NE.0 ) THEN
        IF(ALLOCATED(OBS_PLY%N)) DEALLOCATE(OBS_PLY%N)
        IF(ALLOCATED(OBS_PLY%L)) DEALLOCATE(OBS_PLY%L)
        IF(ALLOCATED(OBS_PLY%P)) DEALLOCATE(OBS_PLY%P)
        IF(ALLOCATED(OBS_PLY%EPAI)) DEALLOCATE(OBS_PLY%EPAI)
      ENDIF
      IF( NPOIN.NE.0 ) THEN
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
!                        **************************
                         SUBROUTINE ALLOBS_VARIABLE
!                        **************************
!
     &( O,VAR )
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
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     
      ALLOCATE( VAR%H(O%NPOIN) )
      VAR%H = 0.D0
      ALLOCATE( VAR%U(O%NPOIN) )
      VAR%U = 0.D0
      ALLOCATE( VAR%V(O%NPOIN) )
      VAR%V = 0.D0
      ALLOCATE( VAR%ZF(O%NPOIN) )
      VAR%ZF = 0.D0
!      ALLOCATE( VAR%T( number of tracers, O%NPOIN) )
!      VAR%T = 0.D0
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE ALLOBS_VARIABLE
!
!======================================================================
!
!                        **************************
                         SUBROUTINE DELOBS_VARIABLE
!                        **************************
!
     &( O )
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
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE DELOBS_VARIABLE
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE SET_OBS_VARIABLE
!                       ***************************
!
     &( O,VAR,H,U,V,ZF,NPOIN )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
!brief
!
!history  S.E. BOURBAN (EDF R&D)
!+        01/02/2021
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
      INTEGER LNG,LU
      COMMON/INFO/LNG,LU
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: O
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN
      DOUBLE PRECISION, INTENT(IN)    :: H(NPOIN),ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: U(NPOIN),V(NPOIN)
!
      INTEGER I,IP,IPOIN,N1,N2
      DOUBLE PRECISION DET
!
      DOUBLE PRECISION P_DMAX,P_DMIN,P_DSUM
      EXTERNAL P_DMAX,P_DMIN,P_DSUM
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      VAR%H = 0.D0
      VAR%U = 0.D0
      VAR%V = 0.D0
      VAR%ZF = 0.D0
!
      IF( NCSIZE.GT.1 ) THEN
        IP = IPID+2
      ELSE
        IP = 2
      ENDIF
!
      N1 = O%IPIDS(IP-1)
      N2 = O%IPIDS(IP)-1
      DO I = N1,N2
        IPOIN = O%IPOIN(I)
        VAR%H(I) = H(IPOIN)
        VAR%U(I) = U(IPOIN)
        VAR%V(I) = V(IPOIN)
        VAR%ZF(I) = ZF(IPOIN)
      ENDDO
!
      IF (NCSIZE.GT.1) THEN
        DO I = 1,O%NPOIN
!          
          DET = VAR%H(I)
          DET = P_DMIN( DET )
          VAR%H(I) = P_DMAX( VAR%H(I) )
          VAR%H(I) = VAR%H(I) + DET
!          
          DET = VAR%U(I)
          DET = P_DMIN( DET )
          VAR%U(I) = P_DMAX( VAR%U(I) )
          VAR%U(I) = VAR%U(I) + DET
!          
          DET = VAR%V(I)
          DET = P_DMIN( DET )
          VAR%V(I) = P_DMAX( VAR%V(I) )
          VAR%V(I) = VAR%V(I) + DET
!   
          DET = VAR%ZF(I)
          DET = P_DMIN( DET )
          VAR%ZF(I) = P_DMAX( VAR%ZF(I) )
          VAR%ZF(I) = VAR%ZF(I) + DET
!   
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
!                    ********************
                     SUBROUTINE INTERSECT
!                    ********************
!
     &( X1,Y1,X2,Y2,X3,Y3,X4,Y4,DET,CROSS )
!
!**********************************************************************
! BIEF   V8P3
!**********************************************************************
!
      IMPLICIT NONE
!
!-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION X1,Y1,X2,Y2,X3,Y3,X4,Y4, DET
      LOGICAL CROSS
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
!                      ********************
                       SUBROUTINE DIST2LINE
!                      ********************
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
!+        FIRST IMPLEMENTATION
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| XP,XP          |-->| COORDINATES OF THE POINT
!| XL1,YL1        |-->| COORDINATE OF THE FIRST POINT OF THE LINE
!| XL2,YL2        |-->| COORDINATE OF THE SECOND POINT OF THE LINE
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
