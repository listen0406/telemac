!                       *******************
                        MODULE OBS_MASCARET
!                       *******************
!
!**********************************************************************
! BIEF   V9P1
!**********************************************************************
!
!brief
!+      Principal module to link MASCARET as an obstacle.
!
!history  S.E.BOURBAN (EDF), Z.YUE, F.LIAO, E.MAI (YUANSUAN)
!+        20/01/2025
!+        V9P1
!+    First implementation within the obstacle structure.
!
!details
!+      Principal module to couple MASCARET simulation with TELEMAC,
!+        in the same way obstacles are used for connectivity
!+      MASCARET is part of the TELEMAC system. Its Fortran API is
!+        used for communication and action triggers.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!      USE MASCARET API +++++
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY: P_MAX, P_MIN, P_SUM
      USE BIEF_DEF !, ONLY : IPID, MESH ...
      USE OBS_GEOMETRY, ONLY :
     &  OBJ_OBSTACLE, OBJ_VARIABLES, S_SMOOTH, T_SMOOTH
!
      IMPLICIT NONE
!
!======================================================================
!
!     STRUCTURE OBJ_REACH
!      > KWORD and parameters, GEO and VAR
!
!----------------------------------------------------------------------
!
      TYPE OBJ_PROFILES
!
        INTEGER :: NPOIN = 0
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: LPOIN,
     &    XPOIN,YPOIN,ZPOIN
!
      END TYPE OBJ_PROFILES
!
!----------------------------------------------------------------------
!
      TYPE OBJ_POLYPROFS
!
!       GEOMETRY AS READ FROM THE FILE
        INTEGER :: NPROF = 0
        CHARACTER(LEN=32), ALLOCATABLE, DIMENSION(:) :: N,ID
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:) :: EPAIL,EPAIR,
     &    LTWEG, XPOLY,YPOLY,ZPOLY,LPOLY
        DOUBLE PRECISION, ALLOCATABLE, DIMENSION(:,:) ::
     &    XTWEG,YTWEG,ZTWEG
!
        TYPE(OBJ_PROFILES), ALLOCATABLE, DIMENSION(:) :: PRF
!
      END TYPE OBJ_POLYPROFS
!
!----------------------------------------------------------------------
!
      TYPE OBJ_REACH
!
        INTEGER :: OLAW = 1   ! TYPE OF LINKAGES ?
        DOUBLE PRECISION :: ALPHA = 0.4D0
!
        INTEGER :: NWORD = 5
        CHARACTER(LEN=32) :: KWORD(5) = (/
     &    'TYPE OF HYDRAULIC LAW           ' ,    !   1: OLAW
     &    'DISCHARGE COEFFICIENT           ' ,    !   2: ALPHA
     &    'TIME RELAXATION FACTOR          ' ,    !   3: GEO%ALAX
     &    'NUMBER OF RELAXATION STEPS      ' ,    !   4: GEO%NLAX
     &    'DISTANCE OF INFLUENCE           ' /)   !   5: GEO%CTRLR
!
        TYPE(OBJ_OBSTACLE) :: GEO
        TYPE(OBJ_POLYPROFS) :: PLY
        TYPE(OBJ_VARIABLES) :: VAR
!
      END TYPE OBJ_REACH
!
!======================================================================
!
!     SAVED ARRAY OF 1D BIEFS (SIMILAR TO OBJ_MASCARET)
!
      INTEGER N_REACHES
      TYPE(OBJ_REACH), ALLOCATABLE, DIMENSION(:) :: OBS_MCT
!
!
!======================================================================
!
      CONTAINS
!
!======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_MCT_GEOMETRY
!                     ********************************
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
      INTEGER, INTENT(IN) :: IFIC
!
      INTEGER, PARAMETER :: SIZELIGN = 30000
      CHARACTER(LEN=SIZELIGN) :: LIGNE
      CHARACTER(LEN=3) :: STMP
      INTEGER :: IDEB,IFIN,ILIN,NPROF,NPOIN,IPROF,IPOIN,IMIN,IMXL,IMXR
      DOUBLE PRECISION :: ALPHA,THETA,D12,D34,D13,D24,MINZ,MAXL,MAXR,
     &  X1,X2,X3,X4,X5,X6,X7,Y1,Y2,Y3,Y4,Y5,Y6,Y7,W1,W2,D5
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     FOR NOW: ASSUMES NUMBER OF MCT REACHES IS 1
!     LATER: WILL NEED TO READ THE "Profil" NAMES, COUNT AND SORT THEM
      N_REACHES = 1
      ALLOCATE(OBS_MCT(1))
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     NUMBER OF MCT PROFILES
      NPROF = -1
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
!       ________________________________________________________________
!       READ THE FILE ONE TIME IN FULL TO SIZE UP ITS CONTENT
        REWIND(IFIC)
!
 101    CONTINUE
        READ(IFIC,FMT='(A)',ERR=103,END=104) LIGNE
        CALL MAJUS(LIGNE)
        IF( LIGNE(1:6).EQ.'PROFIL' ) NPROF = NPROF + 1
        GOTO 101
!
 103    CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE GEO-REFERENCED GEOMETRY'
        WRITE(LU,*) 'FILE FOR MASCARET. GUILTY LINE:'
        WRITE(LU,*) LIGNE
        CALL PLANTE(1)
        STOP
!
 104    CONTINUE
      ENDIF ! ( IPID.EQ.0 .OR. NCSIZE.LE.1 )
      IF( NCSIZE.GE.1 ) NPROF = P_MAX( NPROF )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     ALLOCATE MEMORY FOR OBS_MCT(1)%PLY
!
      OBS_MCT(1)%PLY%NPROF = NPROF
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        WRITE(*,130) NPROF
 130    FORMAT(/,1X,'NUMBER OF PROFILES FOUND: ',I8)
      ENDIF
      ALLOCATE(OBS_MCT(1)%PLY%N(NPROF))
      ALLOCATE(OBS_MCT(1)%PLY%ID(NPROF))
      ALLOCATE(OBS_MCT(1)%PLY%EPAIL(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%EPAIR(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%LTWEG(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%XTWEG(2*NPROF-1,2))
      ALLOCATE(OBS_MCT(1)%PLY%YTWEG(2*NPROF-1,2))
      ALLOCATE(OBS_MCT(1)%PLY%ZTWEG(2*NPROF-1,2))
      ALLOCATE(OBS_MCT(1)%PLY%XPOLY(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%YPOLY(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%ZPOLY(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%LPOLY(2*NPROF-1))
      ALLOCATE(OBS_MCT(1)%PLY%PRF(NPROF))
!
!     INITIALISE REACH AND PROFILE NAMES FOR THE ONE PROCESSOR
!
      DO ILIN = 1,NPROF
        OBS_MCT(1)%PLY%N(ILIN) = ''
        OBS_MCT(1)%PLY%ID(ILIN) = ''
      ENDDO
!
!     INITIALISE COORDINATES SO YOU CAN SUM THEM UP FOR ALL PROCESSORS
!
      OBS_MCT(1)%PLY%EPAIL = 0.D0
      OBS_MCT(1)%PLY%EPAIR = 0.D0
      OBS_MCT(1)%PLY%XTWEG = 0.D0
      OBS_MCT(1)%PLY%YTWEG = 0.D0
      OBS_MCT(1)%PLY%ZTWEG = 0.D0
      OBS_MCT(1)%PLY%LTWEG = 0.D0
      OBS_MCT(1)%PLY%XPOLY = 0.D0
      OBS_MCT(1)%PLY%YPOLY = 0.D0
      OBS_MCT(1)%PLY%ZPOLY = 0.D0
      OBS_MCT(1)%PLY%LPOLY = 0.D0
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARSE THE FILE A SECOND TIME TO ALLOCATE INDIVIDUAL PROFILES
!     _________________________________________________________________
!     NUMBER OF POINTS IN EACH MCT PROFILE
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
        IPROF = 0
!       ________________________________________________________________
!       READ THE FILE ONE TIME IN FULL TO SIZE UP ITS CONTENT
        REWIND(IFIC)
!
 201    CONTINUE
        READ(IFIC,FMT='(A)',END=204) LIGNE
        CALL MAJUS(LIGNE)
        IF( LIGNE(1:6).EQ.'PROFIL' ) THEN
          ILIN = 0
          IPROF = IPROF + 1
          GOTO 201
        ENDIF
        ILIN = ILIN + 1
        OBS_MCT(1)%PLY%PRF(IPROF)%NPOIN = ILIN
        GOTO 201
!
 204    CONTINUE
      ENDIF ! ( IPID.EQ.0 .OR. NCSIZE.LE.1 )
      IF( NCSIZE.GE.1 ) THEN 
        OBS_MCT(1)%PLY%PRF(ILIN)%NPOIN = 
     &     P_MAX( OBS_MCT(1)%PLY%PRF(ILIN)%NPOIN )
      ENDIF
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     ALLOCATE MEMORY FOR OBS_MCT(1)%PLY%PRF(ILIN)
!
      DO ILIN = 1, NPROF
        NPOIN = OBS_MCT(1)%PLY%PRF(ILIN)%NPOIN
!       ________________________________________________________________
!       ALLOCATE MEMORY FOR OBS_MCT(1)%PLY%PRF(ILIN)
        ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%LPOIN(NPOIN))
        ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%XPOIN(NPOIN))
        ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%YPOIN(NPOIN))
        ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(NPOIN))
!       ________________________________________________________________
!       INITIALISE COORDINATES SO YOU CAN SUM THEM UP FOR ALL PROCESSORS
        OBS_MCT(1)%PLY%PRF(ILIN)%LPOIN(NPOIN) = 0.D0
        OBS_MCT(1)%PLY%PRF(ILIN)%XPOIN(NPOIN) = 0.D0
        OBS_MCT(1)%PLY%PRF(ILIN)%YPOIN(NPOIN) = 0.D0
        OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(NPOIN) = 0.D0
      ENDDO      
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     PARSE THE FILE YET ANOTHER TIME TO STORE ITS COORDIATES
!
      IF( IPID.EQ.0 .OR. NCSIZE.LE.1 ) THEN
!       ________________________________________________________________
!       PARSE RELEVANT LIGNES
!
        REWIND(IFIC)
        DO ILIN = 1,NPROF
!
          READ(IFIC,FMT='(A)',END=305) LIGNE
          CALL MAJUS(LIGNE)
          IF( LIGNE(1:6).EQ.'PROFIL' ) THEN
!         ______________________________________________________________
!         FOR ONE ENTRY: PARSE NAME, ID-NAME AND ASSOCIATED COORDINATES
!
!           SKIP 'PROFIL'            
            IFIN = 7
!
!           IDENTIFY FIRST CHARACTER OF NAME
            IDEB = IFIN
 312        IF((LIGNE(IDEB:IDEB).EQ.' '.OR.LIGNE(IDEB:IDEB).EQ.CHAR(9))
     &         .AND.IDEB.LT.SIZELIGN) THEN
              IDEB = IDEB + 1
              GOTO 312
            ENDIF
!           IDENTIFY LAST CHARACTER OF NAME
            IFIN = IDEB
 313        IF( LIGNE(IFIN:IFIN).NE.' '.AND.LIGNE(IFIN:IFIN).NE.CHAR(9)
     &         .AND.IFIN.LT.SIZELIGN) THEN
              IFIN = IFIN + 1
              GOTO 313
            ENDIF
            IF( IDEB.EQ.IFIN ) GOTO 303  ! IDEB .EQ. IFIN .EQ. SIZELIGN
!
            OBS_MCT(1)%PLY%N(ILIN) = LIGNE(IDEB:IFIN-1)
!
!           IDENTIFY FIRST CHARACTER OF ID-NAME
            IDEB = IFIN
 314        IF((LIGNE(IDEB:IDEB).EQ.' '.OR.LIGNE(IDEB:IDEB).EQ.CHAR(9))
     &         .AND.IDEB.LT.SIZELIGN) THEN
              IDEB = IDEB + 1
              GOTO 314
            ENDIF
!           IDENTIFY LAST CHARACTER OF ID-NAME
            IFIN = IDEB
 315        IF( LIGNE(IFIN:IFIN).NE.' '.AND.LIGNE(IFIN:IFIN).NE.CHAR(9)
     &         .AND.IFIN.LT.SIZELIGN) THEN
              IFIN = IFIN + 1
              GOTO 315
            ENDIF
            IF( IDEB.EQ.IFIN ) GOTO 303  ! IDEB .EQ. IFIN .EQ. SIZELIGN
!
            OBS_MCT(1)%PLY%ID(ILIN) = LIGNE(IDEB:IFIN-1)
!
!           PARSE THE LENGTH AND THE REST OF THE LIGNE
            READ(LIGNE(IFIN:SIZELIGN),*,ERR=354)
     &        OBS_MCT(1)%PLY%LPOLY(2*ILIN-1),
     &        OBS_MCT(1)%PLY%XTWEG(2*ILIN-1,1),
     &        OBS_MCT(1)%PLY%YTWEG(2*ILIN-1,1),
     &        OBS_MCT(1)%PLY%XTWEG(2*ILIN-1,2),
     &        OBS_MCT(1)%PLY%YTWEG(2*ILIN-1,2),
     &        STMP,
     &        OBS_MCT(1)%PLY%XPOLY(2*ILIN-1),
     &        OBS_MCT(1)%PLY%YPOLY(2*ILIN-1)
            WRITE(*,331) OBS_MCT(1)%PLY%N(ILIN)(1:16),
     &        OBS_MCT(1)%PLY%XPOLY(2*ILIN-1),
     &        OBS_MCT(1)%PLY%YPOLY(2*ILIN-1)
!
 331        FORMAT(2X,'> ',A16,F13.2,F13.2)
!
 303        CYCLE
 354        CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE GEO-REFERENCED GEOMETRY'
        WRITE(LU,*) 'FILE FOR MASCARET. GUILTY LINE:'
        WRITE(LU,*) LIGNE
        CALL PLANTE(1)
        STOP
!
          ELSE
!         ______________________________________________________________
!         THE ACUAL PROFILE
!
!         1. ALLOCATE EXTRA MEMORY TO STORE PROFILES
!            NPOIN = OBS_MCT(1)%PLY%PRF(ILIN)%NPOIN
!            ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%LPOIN(NPOIN))
!            ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%XPOIN(NPOIN))
!            ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%YPOIN(NPOIN))
!            ALLOCATE(OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(NPOIN))
!
!         2. READ EACH PROFILE POINT
!           BACK TO LAST LINE - THE FIRST POINT OF PROFIL
            BACKSPACE(IFIC)
            DO IPOIN = 1,NPOIN
              READ(IFIC,*,ERR=355)
     &          OBS_MCT(1)%PLY%PRF(ILIN)%LPOIN(IPOIN),
     &          OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN),
     &          STMP(1:1),
     &          OBS_MCT(1)%PLY%PRF(ILIN)%XPOIN(IPOIN),
     &          OBS_MCT(1)%PLY%PRF(ILIN)%YPOIN(IPOIN)
              WRITE(LU,*) "    x=",OBS_MCT(1)%PLY%PRF(ILIN)%LPOIN(IPOIN)
            ENDDO
!
!         3. SEPARATE THE HIGHEST FROM THE LOWEST POINTS
            MINZ = OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(1)
            IMIN = 1
            DO IPOIN = 1,NPOIN
              IF( MINZ.GT.OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN) ) THEN
                MINZ = OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN)
                IMIN = IPOIN
              ENDIF
            ENDDO
            MAXL = MINZ
            IMXL = IMIN
            MAXR = MINZ
            IMXR = IMIN
            DO IPOIN = IMIN+1,NPOIN
              IF( MAXR.LT.OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN) ) THEN
                MAXR = OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN)
                IMXR = IPOIN
              ENDIF
            ENDDO
            DO IPOIN = 1,IMIN-1
              IF( MAXR.LT.OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN) ) THEN
                MAXL = OBS_MCT(1)%PLY%PRF(ILIN)%ZPOIN(IPOIN)
                IMXL = IPOIN
              ENDIF
            ENDDO
!
 304        CYCLE
 355        CONTINUE
        WRITE(LU,*) 'ERROR WHILE READING THE GEO-REFERENCED GEOMETRY'
        WRITE(LU,*) 'FILE FOR MASCARET. GUILTY LINE:'
        WRITE(LU,*) LIGNE
        CALL PLANTE(1)
        STOP
!
          ENDIF ! ( LIGNE(1:6).EQ.'PROFIL' )
!
        ENDDO ! (ILIN = 1,NPROF)
!
 305    CONTINUE
      ENDIF ! ( IPID.EQ.0 .OR. NCSIZE.LE.1 )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     SHARE THE INFO AND INITIALISE VALUES FOR ALL PROFILES
!
      WRITE(LU,*) "share info in all processors ..."
      IF( NCSIZE.GE.1 ) THEN
        DO IPROF = 1,NPROF
          OBS_MCT(1)%PLY%XTWEG(2*IPROF-1,1) =
     &      P_SUM( OBS_MCT(1)%PLY%XTWEG(2*IPROF-1,1) )
          OBS_MCT(1)%PLY%XTWEG(2*IPROF-1,2) =
     &      P_SUM( OBS_MCT(1)%PLY%XTWEG(2*IPROF-1,2) )
          OBS_MCT(1)%PLY%YTWEG(2*IPROF-1,1) =
     &      P_SUM( OBS_MCT(1)%PLY%YTWEG(2*IPROF-1,1) )
          OBS_MCT(1)%PLY%YTWEG(2*IPROF-1,2) =
     &      P_SUM( OBS_MCT(1)%PLY%YTWEG(2*IPROF-1,2) )

          DO IPOIN = 1,OBS_MCT(1)%PLY%PRF(IPROF)%NPOIN
            OBS_MCT(1)%PLY%PRF(IPROF)%LPOIN(IPOIN) =
     &        P_SUM( OBS_MCT(1)%PLY%PRF(IPROF)%LPOIN(IPOIN) )
            OBS_MCT(1)%PLY%PRF(IPROF)%XPOIN(IPOIN) =
     &        P_SUM( OBS_MCT(1)%PLY%PRF(IPROF)%XPOIN(IPOIN) )
            OBS_MCT(1)%PLY%PRF(IPROF)%YPOIN(IPOIN) =
     &        P_SUM( OBS_MCT(1)%PLY%PRF(IPROF)%YPOIN(IPOIN) )
            OBS_MCT(1)%PLY%PRF(IPROF)%ZPOIN(IPOIN) =
     &        P_SUM( OBS_MCT(1)%PLY%PRF(IPROF)%ZPOIN(IPOIN) )
          ENDDO
        ENDDO
      ENDIF
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     COMPUTES THE SEGMENTATION OF THE OBSTACLE (POLYPROFILE)
!
      WRITE(LU,*) "computes the segmentation of obstacle ..."
      DO ILIN = 1,NPROF-1
!
!       THROUGH VECTORS' ANGLES
        X1 = OBS_MCT(1)%PLY%XTWEG(ILIN,1)
        Y1 = OBS_MCT(1)%PLY%YTWEG(ILIN,1)
        X2 = OBS_MCT(1)%PLY%XTWEG(ILIN,2)
        Y2 = OBS_MCT(1)%PLY%YTWEG(ILIN,2)
        ALPHA = ATAN2( X2-X1, Y2-Y1 )
        D12 = (X1+X2)**2 + (Y1+Y2)**2
        W1 = ( ( OBS_MCT(1)%PLY%XPOLY(2*ILIN)-X2 )**2 +
     &    ( OBS_MCT(1)%PLY%YPOLY(2*ILIN)-Y2 )**2 ) / D12
        X3 = OBS_MCT(1)%PLY%XTWEG(ILIN+1,1)
        Y3 = OBS_MCT(1)%PLY%YTWEG(ILIN+1,1)
        X4 = OBS_MCT(1)%PLY%XTWEG(ILIN+1,2)
        Y4 = OBS_MCT(1)%PLY%YTWEG(ILIN+1,2)
        THETA = ATAN2( X4-X3, Y4-Y3 )
        D34 = (X3+X4)**2 + (Y3+Y4)**2
        W2 = ( ( OBS_MCT(1)%PLY%XPOLY(2*ILIN+1)-X4 )**2 +
     &    ( OBS_MCT(1)%PLY%YPOLY(2*ILIN+1)-Y4 )**2 ) / D34
!       BALANCE AWAY FROM CLOSEST NODES
        D13 = (X1+X3)**2 + (Y1+Y3)**2
        D24 = (X2+X4)**2 + (Y2+Y4)**2
        D5 = ( D13+D24 )/2.D0
        IF( D13.LT.D24 ) THEN
          X5 = ( X1+X3 )/2.D0
          Y5 = ( Y1+Y3 )/2.D0
        ELSE
          X5 = ( X2+X4 )/2.D0
          Y5 = ( Y2+Y4 )/2.D0
        ENDIF
!       COMPLETE THE MID-PROFILE
        IF( D13.LT.D24 ) THEN
          X6 = X5 + D5 * COS( (ALPHA+THETA)/2.D0 )
          Y6 = Y5 + D5 * SIN( (ALPHA+THETA)/2.D0 )
        ELSE
          X6 = X5 - D5 * COS( (ALPHA+THETA)/2.D0 )
          Y6 = Y5 - D5 * SIN( (ALPHA+THETA)/2.D0 )
        ENDIF
        X7 = X5*W1+X6*(1.D0-W2)
        Y7 = Y5*W1+Y6*(1.D0-W2)
!
      ENDDO
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_MCT_GEOMETRY
!
!======================================================================
!
!                        ***************************
        DOUBLE PRECISION FUNCTION GET_MCT_HYDRAULICS
!                        ***************************
     &( AT,LT,GRAV,J,DT,HS )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    This will should be replaced by the appropriate hydraulics
!+          from the other obstacles (weirs, culverts, breaches, etc.).
!
!history  S.E.BOURBAN (EDF), Z.YUE, F.LIAO, E.MAI (YUANSUAN)
!+        20/01/2025
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| LT            |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| AT            |-->| CURRENT TIME IN SECOND
!| GRAV          |-->| GRAVITY
!| J             |-->| ID NUMBER OF THE OBSTACLE
!| DT            |-->| TIME STEP IN SECONDS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: LT, J
      DOUBLE PRECISION, INTENT(IN) :: AT,GRAV,DT,HS
!
!      DOUBLE PRECISION ::
!      DOUBLE PRECISION ::
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!     GET
!
!     _________________________________________________________________
!     DISCHARGE LAWS FOR MANHOLE
!
!     ~~> STATE: TOTALLY IMMERGE AND FLOW GO INTO JUNCTIONS
!     ~~> STATE: SUBMERGE BUT FLOW GO INTO MANHOLE
!     ~~> STATE: ZERO INFLOW TO SWMM - ONLY OVERFLOW OUT OF MANHOLE
!
!----------------------------------------------------------------------
!
      RETURN
      END FUNCTION GET_MCT_HYDRAULICS
!
!======================================================================
!
!                     ********************************
                      SUBROUTINE READ_FIC_MCT_SETTINGS
!                     ********************************
!
     &( IFIC,J )
!
!**********************************************************************
! BIEF   V8P5
!**********************************************************************
!
!brief    Set a default value for all parameters defining the linkages
!+        between MASCARET and TELEMAC, by default defined as
!+        longitudinal or as lateral weirs.
!+        Then reads and set these with the values read from the user
!+        control file : FILE OF SETTINGS FOR THE OBSTACLES
!
!history  S.E.BOURBAN (EDF), Z.YUE, F.LIAO, E.MAI (YUANSUAN)
!+        20/01/2025
!+        V9P1
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| IFIC    |-->| UNIT DEFINING FILE OF SETTINGS FOR THE OBSTACLES
!| J       |-->| ID NUMBER OF THE OBSTACLE
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) ::  IFIC, J
      INTEGER I, K, K0, K1, K2, K3, K4, K5
!
      CHARACTER(LEN=2500) :: STRING,FIELDS
      DOUBLE PRECISION :: PI
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      PI = 4.D0 * ATAN( 1.D0 )
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!     _________________________________________________________________
!     READ NUMBER OF OBSTACLES FOR MEMORY ALLOCATION
!
 100  CONTINUE
!
      READ(IFIC,'(A)',END=201) STRING
!
      K1 = VERIFY(STRING, ' ')
      IF( K1.EQ.0 ) THEN
        GO TO 100
      ELSEIF( STRING(K1:K1).EQ.'#' ) THEN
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
!     SAFEGUARD LOWER CASE REFERENCES BEFORE SWITCHING
      FIELDS = STRING
      CALL MAJUS(STRING)
!     _________________________________________________________________
!     FIND THE ASSOCIATED KEYWORD
!
      K = 0
      DO I = 1,OBS_MCT(J)%NWORD
        K5 = VERIFY(OBS_MCT(J)%KWORD(I), ' ', BACK=.TRUE.)
        IF (OBS_MCT(J)%KWORD(I)(1:K5).EQ.STRING(K1:K2) ) THEN
          K = I
        ENDIF
      END DO
!     _________________________________________________________________
!     SET THE VALUE OF THAT KEYWORD
!
      IF( K.EQ.1 ) THEN
!        READ(FIELDS(K3:K4),*) OBS_MCT(J)%OLAW
      ELSEIF( K.EQ.2 ) THEN
!        READ(FIELDS(K3:K4),*) OBS_MCT(J)%ALPHA
      ELSEIF( K.EQ.3 ) THEN
!        READ(FIELDS(K3:K4),*) OBS_MCT(J)%GEO%ALAX
      ELSEIF( K.EQ.4 ) THEN
!        READ(FIELDS(K3:K4),*) OBS_MCT(J)%GEO%NLAX
      ELSEIF( K.EQ.5 ) THEN
!        READ(FIELDS(K3:K4),*) OBS_MCT(J)%GEO%CTRLS%CTRLR
      ELSE
        GOTO 201
      ENDIF
!
      GOTO 100
!
 101  CONTINUE
      WRITE(LU,*) '/!\ ERROR IN SUBROUTINE READ_FIC_MCT_SETTINGS'
      WRITE(LU,*) '    I HAVE TROUBLE INTERPRETING THIS KEYWORD:'
      WRITE(LU,*) '    ',FIELDS(K3:K4)
      CALL PLANTE(1)
      STOP
!
 201  CONTINUE
      BACKSPACE(IFIC)
!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE READ_FIC_MCT_SETTINGS
!
!======================================================================
!
!                       ***************************
                        SUBROUTINE GET_MCT_FLOWSRCE
!                       ***************************
!
     &( GEO,VAR,SMH,FU,FV,GRAV,AT,LT,DT,NPOIN,ENTET )
!
!**********************************************************************
! BIEF   V8P4
!**********************************************************************
!
!brief    Set flow exchange to the applied junction, calling on
!+        GET_MCT_HYDRAULICS by the ID of junction.
!+        This subroutine will be called multiple times in OBSTACLES.
!
!history  S.E.BOURBAN (EDF R&D), D.TINGYU, Z.YUE, Z.LU (YUANSUAN)
!+        08/08/2024
!+        V9P0
!+        Initial implementation.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| GEO      |<->| GEOMETRY ASSOCIATED TO AN OBSTACLE
!| VAR      |<->| TELEMAC VARIABLES ASSOCIATED TO AN OBSTACLE
!| SMH      |<->| SOURCE TERM FOR THE CONTINUITY EQUATION
!| FU       |<->| SOURCE TERM FOR THE U-MOMENTUM EQUATION
!| FV       |<->| SOURCE TERM FOR THE V-MOMENTUM EQUATION
!| GRAV     |-->| GRAVITATIONAL CONSTANT
!| AT       |-->| CURRENT TIME IN SECONDS
!| DT       |-->| TIME STEP IN SECONDS
!| LT       |-->| CURRENT TIME ITERATION (FROM 0 AT THE START)
!| NPOIN    |-->| NUMBER OF NODES ASSOCIATED TO AN OBSTACLE
!| ENTETE   |-->| WHETHER OR NOT TO PARTICIPATE IN THE PRINTOUT LISTING
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      IMPLICIT NONE
!
      TYPE(OBJ_OBSTACLE), INTENT(INOUT) :: GEO
      TYPE(OBJ_VARIABLES), INTENT(INOUT) :: VAR
      INTEGER, INTENT(IN) :: NPOIN,LT
      LOGICAL, INTENT(IN) :: ENTET
      DOUBLE PRECISION, INTENT(IN) :: AT,DT, GRAV
      DOUBLE PRECISION, INTENT(INOUT) :: FU(NPOIN),FV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: SMH(NPOIN)
!
      INTEGER PC,NT,JPOIN,KPOIN,IMATE
      DOUBLE PRECISION HS,US,VS,UVS,QIJ, OVERFLW
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      NT = GEO%NPOIN
      JPOIN = 0
      KPOIN = 0
!
!
!     _________________________________________________________________
!
!     ~~~> APPLY CHANGES TO THE MOMENTUM SOURCE TERMS
!
!     ~~~> SUMS UP FOR WRITE UP
!

!
!----------------------------------------------------------------------
!
      RETURN
      END SUBROUTINE GET_MCT_FLOWSRCE
!
!======================================================================
!
      END MODULE OBS_MASCARET
