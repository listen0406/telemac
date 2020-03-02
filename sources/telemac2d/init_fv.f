!                       ******************
                        SUBROUTINE INIT_FV
!                       ******************
!
     & (RECONSTRUCT,GPRDTIME,LEOPRD,DTINI,OPTVF,ICIN,NORDRE,WINF,H,
     &  U,V,QU,QV,HN,NPOIN,FLUX_OLD,W,IVIS,DIFVIT,ITURB,NELMAX,NSEG,
     &  IKLE,NUBO,X,Y,AIRE,AIRS,CMI,JMI,ZF,DPX,DPY,DSZ,BETA,AIRST,
     &  T1,T2,T3,T4,T5,MESH,NTRAC,MASSOU,FLUTENT,FLUTSOR,HTN,TN,T,
     &  LOGFR,NPTFR,LIMPRO,LT,EPS,NEISEG,NVMAX,NELEM,NBOR,CORR_I,CORR_J,
     &  CORR_HL,CORR_HR,CORR_UL,CORR_UR,CORR_VL,CORR_VR,CORR_ZL,CORR_ZR)
!
!***********************************************************************
! TELEMAC2D   V8P1
!***********************************************************************
!
!brief    Initializes variables for finite volume computation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AIRE           |-->| ELEMENT AREA
!| AIRS           |-->| CELL AREA
!| AIRST          |-->| AREA OF SUB-TRIANGLES (SECOND ORDER)
!| BETA           |-->|  EXTRAPOLATION COEFFICIENT
!| CMI            |-->| COORDINATES OF MIDDLE PONTS OF EDGES
!| DIFVIT         |-->|  LOGICAL: DIFFUSION FOR VELOCITY OR NOT
!| DTINI          |-->| INITIAL TIME STEP
!| DPX,DPY        |-->| GRADIENT OF P1 BASE FUNCTIONS
!| DSZ            |-->| VARIATION OF Z FOR ORDRE 2
!| EPS            |-->| TOLERENCE FOR WATER DEPTH
!| FLUTENT,FLUTSOR|<--| TRACER FLUX AT THE INLET AND OUTLET
!| FLUX_OLD       |-->|  FLUX AT TN
!| GPRDTIME       |-->| TEST IF TIME STEP BIGGER THAN GRAPHIC OUTPUT
!| H              |-->| WATER DEPTH AT TIME N+1
!| HN             |-->| WATER DEPTH AT TIME N
!| HTN,TN         |-->| HT, T  AT TIME N
!| ICIN           |<--| WHICH SCHEME
!| IKLE           |-->| INDICES OF NODES FOR TRIANGLE
!| ITURB          |-->| MODEL OF TURBULENCE  1 : LAMINAIRE
!| IVIS           |-->| OPTION FOR THE DIFFUSION OF VELOCITIES
!| JMI            |-->| NUMBER OF THE TRIANGLE IN WHICH IS LOCATED
!| LEOPRD         |-->| GRAPHIC PRINTOUT PERIOD
!| LIMPRO         |-->| TYPES OF BOUNDARY CONDITION
!| LOGFR          |<->| REFERENCE OF BOUNDARY NODES
!| LT             |-->| NUMBER OF TIME STEP
!| MASSOU         |-->| ADDED TRACER MASS BY SOURCE TERM
!| NBOR           |-->| GLOBAL INDICES FOR BORD NODES
!| NEISEG         |-->| NEIGHBORS OF SEGMENT (FOR LIMITER)
!| NELEM          |-->| NUMBER OF ELEMENTS
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS
!| NORDRE         |-->| SCHEME ORDER
!| NPOIN          |-->| TOTAL NUMBER OF NODES
!| NPTFR          |-->| TOTAL NUMBER OF BOUNDARY NODES
!| NSEG           |-->| NUMBER OF EDGES
!| NUBO           |-->| GLOBAL INDICES OF EDGE EXTREMITIES
!| NVMAX          |-->| MAX NUMBER OF NEIGHBOR FOR A NODE
!| OPTVF          |-->| OPTION OF THE SCHEME
!| QU,QV          |-->| FLOW COMPOENENTS AT TIME N THEN AT TIME  N+1
!| RECONSTRUCT    |<--| LOGICAL = TRUE IF ORDER 2
!| T              |<--| TRACER UPDATED
!| T1,T2,T3,T4,T5 |---| WORKING TABLES
!| U,V            |-->| VELOCITY COMPONENTS AT TIME N+1
!| W              |<->| WORKING TABLE
!| WINF           |-->| BOUNDARY CONDITIONS COMPUTED BY BORD
!| X,Y            |-->| COORDINATES FOR MESH NODES
!| ZF             |-->| BED TOPOGRAPHY (BATHYMETRY)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE BIEF
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN) :: DIFVIT
      LOGICAL, INTENT(INOUT) :: RECONSTRUCT
      INTEGER, INTENT(IN) :: LEOPRD,OPTVF,NPOIN,ITURB,NELMAX,NSEG
      INTEGER, INTENT(IN) :: IKLE(NELMAX,3),NUBO(2,*),JMI(*),NELEM
      INTEGER, INTENT(IN) :: NTRAC,NPTFR,LIMPRO(NPTFR,6),LT,NVMAX
      INTEGER, INTENT(IN) :: NBOR(NPTFR)
      INTEGER, INTENT(INOUT) :: ICIN,NORDRE,IVIS,LOGFR(*),NEISEG(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: DTINI,H(NPOIN),U(NPOIN),V(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: HN(NPOIN),X(NPOIN),Y(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: AIRS(NPOIN),AIRE(NELEM),ZF(NPOIN)
      DOUBLE PRECISION, INTENT(IN) :: CMI(NSEG,2),DPX(3,NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: DPY(3,NELMAX),AIRST(2,NSEG),EPS
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME,WINF(3,*),DSZ(2,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: QU(NPOIN),QV(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUX_OLD(NPOIN,3),W(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: BETA,MASSOU(*),CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: T1(*),T2(*),T3(*),T4(*),T5(*)
      DOUBLE PRECISION, INTENT(INOUT) :: FLUTENT(*),FLUTSOR(*)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_J(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_HL(NSEG),CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_UL(NSEG),CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_ZL(NSEG),CORR_ZR(NSEG)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
      TYPE(BIEF_OBJ) , INTENT(IN)     :: TN
      TYPE(BIEF_OBJ) , INTENT(INOUT)  :: T,HTN
!
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      RECONSTRUCT=.FALSE.
      GPRDTIME=LEOPRD*DTINI
!
      IF(OPTVF.EQ.0) THEN
        ICIN = 0
        NORDRE = 1
      ELSEIF(OPTVF.EQ.1) THEN
        ICIN = 1
        NORDRE = 1
      ELSEIF(OPTVF.EQ.2) THEN
        ICIN = 1
        NORDRE = 2
        RECONSTRUCT=.TRUE.
      ELSEIF(OPTVF.EQ.3) THEN
        ICIN = 2
        NORDRE=1
      ELSEIF(OPTVF.EQ.4) THEN
        ICIN = 3
        NORDRE = 1
      ELSEIF(OPTVF.EQ.5) THEN
        ICIN = 4
        NORDRE = 1
      ELSEIF(OPTVF.EQ.6) THEN
        ICIN = 5
        NORDRE = 1
      ELSE
        WRITE(LU,*) 'UNKNOWN SCHEME: ',OPTVF
        CALL PLANTE(1)
        STOP
      ENDIF
!
!  * WINF CONTAINS BC COMPUTED BY BORD
!
!      DO K=1,NPTFR
!        IF(LIMPRO(K,1).EQ.KDIR) THEN
!          WINF(1,K) =  HBOR(K)
!          WINF(2,K) =  HBOR(K)*UBOR(K)
!          WINF(3,K) =  HBOR(K)*VBOR(K)
!        ELSE
!          WINF(1,K) =  H(NBOR(K))
!          WINF(2,K) =  H(NBOR(K))*UBOR(K)
!          WINF(3,K) =  H(NBOR(K))*VBOR(K)
!        ENDIF
!       ENDDO
!     ==================================================================
!     VALUES COMPUTED BY BORD ARE GOOD
!     ==================================================================
      DO K=1,NPTFR
        WINF(1,K) =  H(NBOR(K))
        WINF(2,K) =  H(NBOR(K))*U(NBOR(K))
        WINF(3,K) =  H(NBOR(K))*V(NBOR(K))
      ENDDO
!     ==================================================================
!     INITIALIZE QU AND QV AND FLUX_OLD
!     ==================================================================
      IF(LT.EQ.1) THEN
        CALL OV('X=YZ    ', X=QU, Y=HN, Z=U, DIM1=NPOIN)
        CALL OV('X=YZ    ', X=QV, Y=HN, Z=V, DIM1=NPOIN)
        DO I=1,NPOIN
          FLUX_OLD(I,1) = 0.0D0
          FLUX_OLD(I,2) = 0.0D0
          FLUX_OLD(I,3) = 0.0D0
        ENDDO
      ENDIF
!     ==================================================================
!     LISTING FOR 1ST TIME STEP
!     ==================================================================
      IF(LT.EQ.1) CALL ENTETE(1,AT,LT,ICIN,NORDRE)
!
      IF(ICIN.NE.1.AND.ICIN.NE.5) THEN
!      COPY  VARIABLES INTO W
!
        DO I=1,NPOIN
          W(1,I)= HN(I)
          W(2,I)= QU(I)
          W(3,I)= QV(I)
        ENDDO ! I
!
      ELSEIF(ICIN.EQ.1) THEN
!
!-----------------------------------------------------------------------
!            KINETIC SCHEME
!-----------------------------------------------------------------------
!
        IVIS=0
        IF(DIFVIT.AND.ITURB.EQ.1) IVIS=1
!!
!        IF(LT.EQ.1) THEN
!!
!!     COMPUTE GRADIENT OF ZF FOR ORDRE2
!!
!          IF(NORDRE.EQ.2) THEN
!            CALL GRADZ(NPOIN,NELMAX,NSEG,IKLE,NUBO,X,Y,AIRE,AIRS,CMI,
!     &               JMI,ZF,DPX,DPY,DSZ,BETA,AIRST,T1,T2,T3,T4,T5,
!     &               MESH)
!          ENDIF
!!
!!    INITIALIZATION FOR TRACER
!!
!!
!!          DEFINITION OF A REFERENCE TO DISTINGUISH INTERIOR
!!          AND BOUNDARY NODES FOR TRACER ORDRE 2
!!
!          DO IS=1,NPOIN
!            LOGFR(IS)=0
!          ENDDO
!!
!          IF(NPTFR.GT.0)THEN !FOR PARALLLEL CASES
!            DO K=1,NPTFR
!              IS=NBOR(K)
!              IF(LIMPRO(K,2).EQ.KDIR) LOGFR(IS)=1
!              IF(LIMPRO(K,1).EQ.KDIR) LOGFR(IS)=3
!              IF(LIMPRO(K,1).EQ.KNEU) LOGFR(IS)=2
!            ENDDO
!          ENDIF
!        ENDIF
!-----------------------------------------------------------------------
!
!       REWRITE VARIABLES IN W
!
        DO I=1,NPOIN
          W(1,I)= HN(I)
          W(2,I) = QU(I)
          W(3,I) = QV(I)
        ENDDO
        DO I=1,NSEG
          CORR_I(I) = 0.D0
          CORR_J(I) = 0.D0
          CORR_HL(I) = 0.D0
          CORR_HR(I) = 0.D0
          CORR_UL(I) = 0.D0
          CORR_UR(I) = 0.D0
          CORR_VL(I) = 0.D0
          CORR_VR(I) = 0.D0
          CORR_ZL(I) = 0.D0
          CORR_ZR(I) = 0.D0
        ENDDO
!
      ELSEIF(ICIN.EQ.5) THEN
!
!-----------------------------------------------------------------------
!             WAF SCHEME
!-----------------------------------------------------------------------
!
!
        IF(LT.EQ.1) THEN
!
! INITIALIZATION OF NEISEG
          DO I=1,NSEG
            NEISEG(1,I) = 0
            NEISEG(2,I) = 0
          ENDDO
! SEARCH FOR NEIGHBORS OF SEGMENT (FOR LIMITER)
!       CALL SEG_NEIGHBORS
!    &       (X,Y,NPOIN,NVMAX,NELEM,NSEG,
!    &        ELTSEG,NUBO,IFABOR,KNOLG,NEISEG)
          CALL SEG_NEIGHBORS
     &        (X,Y,IKLE,NPOIN,NVMAX,NELEM,NELMAX,NSEG,NEISEG)
        ENDIF
!-----------------------------------------------------------------------
!     COPY VARIABLES INTO W
!
        DO I=1,NPOIN
          W(1,I)= HN(I)
          W(2,I)= QU(I)
          W(3,I)= QV(I)
        ENDDO
!
      ENDIF
!
!-----------------------------------------------------------------------
!
!
      RETURN
      END
!
