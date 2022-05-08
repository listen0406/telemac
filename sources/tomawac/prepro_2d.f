!                   ********************
                    SUBROUTINE PREPRO_2D
!                   ********************
!
     &( CX    , CY    , IKLE2 , IFABOR, ELT   , ETA   , FRE   ,
     &  XK    , CG    , ITR01 , NPOIN3, NPOIN2, NELEM2, NDIRE ,
     &  NF    , COURAN)
!
!***********************************************************************
! TOMAWAC   V6P3                                   25/06/2012
!***********************************************************************
!
!brief    PREPARES ADVECTION.
!+
!+            COMPUTES THE ADVECTION FIELD; TRACES BACK THE
!+                CHARACTERISTICS.
!
!history  F. MARCOS (LNH)
!+        04/12/95
!+        V1P0
!+
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        13/07/2010
!+        V6P0
!+   Translation of French comments within the FORTRAN sources into
!+   English comments
!
!history  N.DURAND (HRW), S.E.BOURBAN (HRW)
!+        21/08/2010
!+        V6P0
!+   Creation of DOXYGEN tags for automated documentation and
!+   cross-referencing of the FORTRAN sources
!
!history  G.MATTAROLO (EDF - LNHE)
!+        23/06/2011
!+        V6P1
!+   Translation of French names of the variables in argument
!
!history  G.MATTAROLO (EDF - LNHE)
!+        23/06/2012
!+        V6P2
!+   Modifications : possibility of taking into account diffraction
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CG             |-->| DISCRETIZED GROUP VELOCITY
!| COURAN         |-->| LOGICAL INDICATING IF THERE IS A CURRENT
!| CX             |<->| ADVECTION FIELD ALONG X(OR PHI)
!| CY             |<->| ADVECTION FIELD ALONG Y(OR LAMBDA)
!| ELT            |<->| NUMBERS OF THE ELEMENTS 2D OF THE
!|                |   | POINTS TO BE ADVECTED
!| ETA            |<->| NUMBERS OF THE LAYERS OF THE
!|                |   | POINTS TO BE ADVECTED
!| FRE            |<->| NUMBER OF THE FREQUENCIES OF THE
!|                |   | POINTS TO BE ADVECTED
!| IFABOR         |-->| ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!|                |   | IF NEGATIVE OR ZERO, THE EDGE IS A LIQUID,
!|                |   | SOLID OR PERIODIC BOUNDARY
!| IKLE2          |-->| TRANSITION BETWEEN LOCAL AND GLOBAL NUMBERING
!|                |   | OF THE 2D MESH
!| ISUB           |<->| ARRIVAL SUB-DOMAIN OF CHARACTERISTICS
!| ITR01          |<->| WORK TABLE
!| MESH           |-->| 2D MESH
!| MESH3D         |-->| 3D MESH
!| NELEM2         |-->| NUMBER OF ELEMENTS IN 2D MESH
!| NF             |-->| NUMBER OF FREQUENCIES
!| NDIRE          |-->| NUMBER OF DIRECTIONS
!| NPOIN2         |-->| NUMBER OF POINTS IN 2D MESH
!| NPOIN3         |-->| NPOIN2*NDIRE
!| SHF            |<->| BARYCENTRIC COORDINATES ALONG F OF THE
!|                |   | NODES IN THEIR ASSOCIATED FREQUENCIES "FRE"
!| SHP            |<->| BARYCENTRIC COORDINATES OF THE NODES IN
!|                |   | THEIR ASSOCIATED 2D ELEMENT "ELT"
!| SHZ            |<->| BARYCENTRIC COORDINATES ALONG TETA OF THE
!|                |   | NODES IN THEIR ASSOCIATED LAYER "ETA"
!| XK             |-->| DISCRETIZED WAVE NUMBER
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE INTERFACE_TOMAWAC, EX_PREPRO => PREPRO
      USE DECLARATIONS_TOMAWAC, ONLY : PROMIN, DEPTH, DT, STETA,
     &   SCT,SCF, SSHP1, SSHZ,  IELM2, TB, MESH , MESH3D, SISUB,
     &   SHOALING,NSPROP,NSADV
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_TELEMAC, ONLY: KENT
      IMPLICIT NONE
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)    :: NPOIN3,NPOIN2,NELEM2,NDIRE,NF
      DOUBLE PRECISION, INTENT(IN) :: XK(NPOIN2,NF),CG(NPOIN2,NF)
      INTEGER, INTENT(INOUT) :: ELT(NPOIN3,NF),ETA(NPOIN3,NF)
      INTEGER, INTENT(INOUT) :: FRE(*)
      INTEGER, INTENT(IN)    :: IKLE2(NELEM2,3)
      INTEGER, INTENT(INOUT) :: ITR01(NPOIN3,3),IFABOR(NELEM2,7)
      LOGICAL, INTENT(IN)    :: COURAN
      TYPE(BIEF_OBJ), INTENT(INOUT) :: CX,CY
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER JF,IEL,I1,I2,I3,IPOIN2,IPOIN3,IDIRE
      INTEGER IERR
      TYPE(BIEF_OBJ) :: BID
      TYPE(SLVCFG) :: SLVBID
      INTEGER :: SIZ_ISUB, JF_ISUB
      INTEGER, ALLOCATABLE :: TMP_ISUB(:)
      DOUBLE PRECISION :: DTLOC
      DOUBLE PRECISION, DIMENSION(:), POINTER :: CT
      TYPE(BIEF_OBJ), SAVE :: CX2D,CY2D,TMP,CX2,CY2
      LOGICAL, SAVE :: DEJA = .FALSE.
      INTEGER, DIMENSION(1) :: NELEM_ARR
      INTEGER, DIMENSION(:), ALLOCATABLE, SAVE :: ALLNELEM2

      IF (.NOT.DEJA) THEN
         DEJA = .TRUE.
         CALL BIEF_ALLVEC(1,CX2D   ,'CX2D  ',IELM2 , 1 , 1 ,MESH)
         CALL BIEF_ALLVEC(1,CY2D   ,'CY2D  ',IELM2 , 1 , 1 ,MESH)
         CALL BIEF_ALLVEC(1,TMP    ,'TMP   ',IELM2 , 1 , 1 ,MESH)
         !NUMBER OF ELEMENTS FOR EACH PROCESS
         IF (NCSIZE.GT.1) THEN
           N ELEM_ARR(1) = NELEM2
            ALLOCATE(ALLNELEM2(NCSIZE),STAT=IERR)
            CALL CHECK_ALLOCATE(IERR,'ALLNELEM2')
            CALL P_ALLGATHER_I(NELEM_ARR,1,ALLNELEM2,NCSIZE,IERR)
            write (lu,*) 'ALLNELEM2: ',ALLNELEM2
         ENDIF
      ENDIF




!----------------------------------------------------------------------
!
!         DRYING-FLOODING

          DO IEL=1,NELEM2
            I1=IKLE2(IEL,1)
            I2=IKLE2(IEL,2)
            I3=IKLE2(IEL,3)
            IF(DEPTH(I1).LT.PROMIN.AND.DEPTH(I2).LT.PROMIN.AND.
     &         IFABOR(IEL,1).GT.0) IFABOR(IEL,1)=-1
            IF(DEPTH(I2).LT.PROMIN.AND.DEPTH(I3).LT.PROMIN.AND.
     &         IFABOR(IEL,2).GT.0) IFABOR(IEL,2)=-1
            IF(DEPTH(I3).LT.PROMIN.AND.DEPTH(I1).LT.PROMIN.AND.
     &         IFABOR(IEL,3).GT.0) IFABOR(IEL,3)=-1
          ENDDO

!
!----------------------------------------------------------------------
!

      IF(COURAN) THEN
        DO JF=1,NF
          CALL CONW4D(CX%R,CY%R,SCT%R,SCF%R, XK,CG,NPOIN2,NDIRE,
     &                JF,NF)
        ENDDO
        !ONLY FIELD THAT IS USED IN CHARAC (COPIED HERE TO PREVENT ALLOCATING CX2 AND CY2)
      ENDIF

      DTLOC = DT/DBLE(NSPROP*NSADV)
      !MAKE SURE 2D DISCRETIZATION IS USED
      CX2%ELM =11
      CY2%ELM =11

      DO JF=1,NF
!
!   -------------------------------------------------------------------
!
!   RELATIVE = ABSOLUTE => ADVECTION IN 3D
!   SEPARATES OUT THE FREQUENCIES
!
!      ---------------------------------------------------------------
!


!
          IF (.NOT.COURAN) THEN
            CT=>SCT%R((JF-1)*NPOIN3+1:JF*NPOIN3)
            CALL CONWAC
     &         ( CX%R, CY%R, CT, XK, CG, NPOIN2, NDIRE, JF, NF)
               CX2%R=>CX%R
               CY2%R=>CY%R
            ELSE
               CX2%R=>CX%R((JF-1)*NPOIN3+1:JF*NPOIN3)
               CY2%R=>CY%R((JF-1)*NPOIN3+1:JF*NPOIN3)
          ENDIF


!      ---------------------------------------------------------------!
!COMPARE WAVE CELERYITY TO SEE WHICH TO UPDATE
              !TODO
!      ---------------------------------------------------------------
!
!
!
          IF(NCSIZE.GT.1) THEN
            SIZ_ISUB = NPOIN3
            JF_ISUB = JF
          ELSE
            SIZ_ISUB = 1
            JF_ISUB = 1
          ENDIF
          ! Manually creating contiguous temporary array
          ALLOCATE(TMP_ISUB(SIZ_ISUB))
          TMP_ISUB = SISUB%I((JF_ISUB-1)*SIZ_ISUB+1:JF_ISUB*SIZ_ISUB)
          !SET NUBER OF THE DIRECTION
          DO IDIRE = 1,NDIRE
            DO IPOIN2 = 1,NPOIN2
               IPOIN3 = IPOIN2+(IDIRE-1)*NPOIN2
               ETA(IPOIN3,JF) = IDIRE
            ENDDO
          ENDDO
          CALL CHARAC(SSHZ%ADR(JF)%P,SSHZ%ADR(JF)%P,0,
     &            CX2,CY2,SCT,SCT,STETA,STETA,DTLOC,MESH3D%IFABOR,IELM2,
     &            NPOIN2,NDIRE,1,1,.FALSE.,SSHP1%ADR(JF)%P,
     &            SSHZ%ADR(JF)%P,SSHZ%ADR(JF)%P,TB,
     &            ELT(1:NPOIN3,JF),ETA(1:NPOIN3,JF),ETA(1:NPOIN3,JF),
     &            ITR01(1:NPOIN3,1),
     &            TMP_ISUB,
     &            ITR01(1:NPOIN3,2),MESH3D,NELEM2,NELEM2,
     &            MESH%IKLE,
     &            MESH%SURDET,
     &            BID,BID,SLVBID,0.D0,.FALSE.,3,BID,1,
!                 A POSTERIORI INTERPOLATION
     &            .TRUE.,
!                 AND PERIODICITY
     &            .TRUE.,
     &             ATHREEDIM = .TRUE.)
          SISUB%I((JF_ISUB-1)*SIZ_ISUB+1:JF_ISUB*SIZ_ISUB) = TMP_ISUB

          !CONVERT2D NUMBERING TO 3D NUMBERING (No need to convert for frequencies)
          IF  (NCSIZE.GT.1) THEN
            DO IDIRE = 2,NDIRE
               DO IPOIN2 = 1,NPOIN2
                  IPOIN3 = IPOIN2+(IDIRE-1)*NPOIN2
                  !note p[rocess couting starts at 0
                  ELT(IPOIN3,JF) = ELT(IPOIN3,JF) +
     &              (IDIRE-1)*ALLNELEM2(TMP_ISUB(IPOIN3)+1)
               ENDDO
            ENDDO
          ELSE
            DO IDIRE = 2,NDIRE
               DO IPOIN2 = 1,NPOIN2
                  IPOIN3 = IPOIN2+(IDIRE-1)*NPOIN2
                  ELT(IPOIN3,JF) = ELT(IPOIN3,JF)+(IDIRE-1)*NELEM2
               ENDDO
            ENDDO
          ENDIF
          DEALLOCATE(TMP_ISUB)



!----------------------------------------------------------------------
!
!         ADD SOURCE TERM FOR SHOALING
          IF (SHOALING) THEN
            CALL PRESHOALING(NDIRE,NPOIN2,CX2,CY2,
     &        CX2D,CY2D,TMP,DTLOC,JF)
          ENDIF
!
!----------------------------------------------------------------------
        ENDDO ! JF
!
!----------------------------------------------------------------------
!
      RETURN
      END
