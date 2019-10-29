!                ************************
                 SUBROUTINE DERIVE_KHIONE
!                ************************
!
     &( U,V,H,DT,AT,LT,X,Y,IKLE,IFABOR,IELM,IELMU,NPOIN,
     &  NELEM,NELMAX,SURDET,XFLOT,YFLOT,
     &  SHPFLO,TAGFLO,CLSFLO,ELTFLO,
     &  NFLOT,NFLOT_MAX,MESH,
     &  ISUB,DX,DY,DZ,ELTBUF,SHPBUF,SHZBUF,SIZEBUF,STOCHA,VISC )
!
!***********************************************************************
! KHIONE
!***********************************************************************
!
!brief    - COMPUTES THE SPATIAL EVOLUTION OF ICE COVER PARTICLES
!+           IN THE MESH, DRIVEN BY EXTERNAL FORCES
!
!history  R.ATA (EDF-R&D), S.E.BOURBAN (HRW)
!+        18/12/2018
!+        V8P1
!+   Original version inspired from DERIVE.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| DT             |-->| TIME STEP (I.E. TIME INTERVAL).
!| DX             |<->| WORK ARRAY (DISPLACEMENTS ALONG X)
!| DY             |<->| WORK ARRAY (DISPLACEMENTS ALONG Y)
!| ELTBUF         |<->| WORK ARRAY
!| ELTFLO         |<->| NUMBERS OF ELEMENTS WHERE ARE THE FLOATS
!| IELM           |-->| TYPE OF ELEMENT.
!| IELMU          |-->| TYPE OF ELEMENT FOR VELOCITIES.
!| IFABOR         |-->| ELEMENTS BEHIND THE EDGES OF ANOTHER ELEMENT
!|                |   | IF IFABOR NEGATIVE OR 0, THE EDGE IS A
!|                |   | LIQUID OR PERIODIC BOUNDARY
!| IKLE           |-->| CONNECTIVITY TABLE.
!| ISUB           |<->| ARRIVAL SUB-DOMAIN OF PARTICLES.
!| LT             |-->| TIME STEP NUMBER.
!| MESH           |<->| MESH STRUCTURE.
!| NELEM          |-->| NUMBER OF ELEMENTS
!| NELMAX         |-->| MAXIMUM NUMBER OF ELEMENTS IN 2D
!| NPOIN          |-->| NUMBER OF POINTS
!| SHPBUF         |<->| WORK ARRAY
!| SHPFLO         |<->| BARYCENTRIC COORDINATES OF FLOATS IN THEIR
!|                |   | ELEMENTS.
!| SHZBUF         |<->| WORK ARRAY
!| SHZFLO         |<->| BARYCENTRIC COORDINATE ON VERTICAL
!| SIZEBUF        |-->| DILMENSION OF SOME WORK ARRAYS
!| SURDET         |-->| 1/DETERMINANT, USED IN ISOPARAMETRIC
!|                |   | TRANSFORMATION.
!| TAGFLO         |-->| TAGS OF FLOATS
!| U              |-->| X-COMPONENT OF VELOCITY
!| V              |-->| Y-COMPONENT OF VELOCITY
!| X              |-->| ABSCISSAE OF POINTS IN THE MESH
!| Y              |-->| ORDINATES OF POINTS IN THE MESH
!| XFLOT          |<->| ABSCISSAE OF FLOATS
!| YFLOT          |<->| ORDINATES OF FLOATS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF ! /!\ TODO: , EX_DERIVE_KHIONE => DERIVE_KHIONE
      USE DECLARATIONS_TELEMAC, ONLY : DEJA_DERIVE, SVOID_DERIVE,
     &                                 INIT_ALG, SIZEBUF2_D,BUFF_1D_D,
     &                                 BUFF_2D_D
      USE STREAMLINE, ONLY : SCARACT,DEL_PARTICLE, SEND_PARTICLES,
     &  SEND_INFO_ICE,DEL_INFO_ICE, BIEF_INTERP
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_ISUM
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER         , INTENT(IN)    :: NPOIN,LT,IELM,IELMU,NELEM
      INTEGER         , INTENT(IN)    :: NELMAX,SIZEBUF
      INTEGER         , INTENT(IN)    :: NFLOT_MAX,STOCHA
      INTEGER         , INTENT(INOUT) :: NFLOT
      DOUBLE PRECISION, INTENT(IN)    :: DT,AT
      DOUBLE PRECISION, INTENT(IN)    :: U(NPOIN),V(NPOIN),H(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: X(NPOIN),Y(NPOIN)
      INTEGER         , INTENT(IN)    :: IKLE(NELMAX,3)
      INTEGER         , INTENT(IN)    :: IFABOR(*)
      DOUBLE PRECISION, INTENT(IN)    :: SURDET(NELEM)
      DOUBLE PRECISION, INTENT(INOUT) :: XFLOT(NFLOT_MAX),DX(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: YFLOT(NFLOT_MAX),DY(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: DZ(NFLOT_MAX)
      INTEGER         , INTENT(INOUT) :: TAGFLO(NFLOT_MAX)
      INTEGER         , INTENT(INOUT) :: CLSFLO(NFLOT_MAX)
      INTEGER         , INTENT(INOUT) :: ELTFLO(NFLOT_MAX)
      INTEGER         , INTENT(INOUT) :: ELTBUF(SIZEBUF)
      INTEGER         , INTENT(INOUT) :: ISUB(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHPFLO(3,NFLOT_MAX)
!      DOUBLE PRECISION, INTENT(INOUT) :: SHZFLO(NFLOT_MAX)
      DOUBLE PRECISION, INTENT(INOUT) :: SHPBUF(3,SIZEBUF)
      DOUBLE PRECISION, INTENT(INOUT) :: SHZBUF(SIZEBUF)
      TYPE(BIEF_OBJ)  , INTENT(IN)    :: VISC
      TYPE(BIEF_MESH) , INTENT(INOUT) :: MESH
!      DOUBLE PRECISION, OPTIONAL, INTENT(IN) :: AK(*),EPS(*)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IFLOT,FRE(1),FREBUF(1),ELT,ETF
      INTEGER N1,N2,N3,N4,N5,N6,NOMB,SENS,NRK
!
      INTEGER          :: IVOID(1)
      DOUBLE PRECISION :: RVOID(1)
!
!-----------------------------------------------------------------------
!
!     PARAMETERISING THE CALL TO SCARACT
!
!     HARDCODED NUMBER OF SUB-STEPS FOR COMPUTING THE PATH-LINES
      NRK=3
!
!     NO VARIABLE TO INTERPOLATE AT THE FOOT OF CHARACTERISTICS
      NOMB=0
!     FORWARD TRACKING
      SENS=1
!
!     FOR NOW, KHIONE IS ONLY VALID IN 2D
      IF(IELM.NE.11) THEN
        WRITE(LU,124) IELM
124     FORMAT(1X,'DERIVE_KHIONE : UNEXPECTED TYPE OF ELEMENT: ',1I6)
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
!     INITIALISING SVOID_DERIVE
!
      IF( .NOT.DEJA_DERIVE ) THEN
!
!       THOUGH NOMB = 0, THESE COMPONENTS WILL BE USED IN SCARACT
!
        SVOID_DERIVE%TYPE = 2
        SVOID_DERIVE%NAT = 1
        SVOID_DERIVE%DIM1 = 1
        ALLOCATE(SVOID_DERIVE%R(1))
!
        DEJA_DERIVE=.TRUE.
!
      ENDIF
!
      SVOID_DERIVE%ELM = IELM
!
!-----------------------------------------------------------------------
!
!     TRAJECTORIES COMPUTED FOR ALL POINTS / PARCELS
!
!     ALLOCATE THE ICE VARIABLES IF NEEDED
!
!     INTERPOLATION FROM NODE VALUES TO PARCELS' POSITIONS
!
!     U,V (INSTANT N-1)
!      CALL BIEF_INTERP( U,UPX0%R,SHPICE%R,3,SHPICE%R,ELTICE%I,
!     &  SHZBUF,FRE,
!     &  ELTICE%I,NPICE,NPOIN,1,IELMU,IKLE,NELMAX,.FALSE.,.FALSE. )
!      CALL BIEF_INTERP( V,UPY0%R,SHPICE%R,3,SHPICE%R,ELTICE%I,
!     &  SHZBUF,FRE,
!     &  ELTICE%I,NPICE,NPOIN,1,IELMU,IKLE,NELMAX,.FALSE.,.FALSE. )
!
!     U,V (INSTANT N)
!      CALL BIEF_INTERP( U,UPX%R,SHPICE%R,3,SHPICE%R,ELTICE%I,SHZBUF,FRE,
!     &  ELTICE%I,NPICE,NPOIN,1,IELMU,IKLE,NELMAX,.FALSE.,.FALSE. )
!      CALL BIEF_INTERP( V,UPY%R,SHPICE%R,3,SHPICE%R,ELTICE%I,SHZBUF,FRE,
!     &  ELTICE%I,NPICE,NPOIN,1,IELMU,IKLE,NELMAX,.FALSE.,.FALSE. )
!
!     K, EPS (INSTANT N-1)
!      CALL BIEF_INTERP( AK%R,K_AV,SSHPFLO,3,SHPICE%R,ELTFLO,SHZBUF,FRE,
!     &  ELTFLO,NFLOT,NPOIN,1,IELM,IKLE,NELMAX,.FALSE.,.FALSE. )
!      CALL BIEF_INTERP(EP,EPS_AV,SSHPFLO,3,SHPICE%R,ELTFLO,SHZBUF,FRE,
!     &  ELTFLO,NFLOT,NPOIN,1,IELM,IKLE,NELMAX,.FALSE.,.FALSE. )
!
!     H
!      CALL BIEF_INTERP( H,HHPK%R,SHPICE%R,3,SHPICE%R,ELTICE%I,
!     &  SHZBUF,FRE,
!     &  ELTICE%I,NPICE,NPOIN,1,IELM,IKLE,NELMAX,.FALSE.,.FALSE. )
      CALL SCARACT(SVOID_DERIVE,SVOID_DERIVE,U,V,RVOID,RVOID,
     &  X,Y,RVOID,RVOID, XFLOT,YFLOT,RVOID,RVOID,
     &  DX,DY,RVOID,RVOID,RVOID,SHPFLO,RVOID,RVOID,SURDET,DT,
     &  IKLE,IFABOR,ELTFLO,IVOID,
     &               FRE,ELTBUF,ISUB,IELM,IELMU,NELEM,NELMAX,
     &               NOMB,NPOIN,NPOIN,3,NRK,
     &               1,1,MESH,NFLOT,NPOIN,SENS,
     &               SHPBUF,SHZBUF,SHZBUF,FREBUF,SIZEBUF,
     &               APOST=.TRUE.,ASIGMA=.FALSE.,ASTOCHA=STOCHA,
!                    APOST=.TRUE. OTHERWISE ISUB IS NOT FILLED
     &               AVISC=VISC)
!
!-----------------------------------------------------------------------
!
      IF(NCSIZE.GT.1.AND.NFLOT.GT.0) THEN
!
!       IN // XFLOT AND YFLOT MAY HAVE BEEN DESTROYED BY SCARACT
!       BECAUSE RE-USED FOR GENERATIONS OF LOST PARTICLES
!       THEY ARE REDONE HERE FOR PARTICLES WHICH ARE STILL IN THE
!       SUB-DOMAIN
!
        IF(IELM.EQ.11) THEN
          DO IFLOT=1,NFLOT
            IF(ISUB(IFLOT).EQ.IPID) THEN
              ELT=ELTFLO(IFLOT)
              IF(ELT.GT.0) THEN
                N1=IKLE(ELT,1)
                N2=IKLE(ELT,2)
                N3=IKLE(ELT,3)
                XFLOT(IFLOT)=SHPFLO(1,IFLOT)*X(N1)
     &                      +SHPFLO(2,IFLOT)*X(N2)
     &                      +SHPFLO(3,IFLOT)*X(N3)
                YFLOT(IFLOT)=SHPFLO(1,IFLOT)*Y(N1)
     &                      +SHPFLO(2,IFLOT)*Y(N2)
     &                      +SHPFLO(3,IFLOT)*Y(N3)
              ENDIF
            ENDIF
          ENDDO
        ENDIF
!
      ENDIF
!
!     SEND THE ALGAE INFORMATION IF IT IS NECESSARY
!
!      IF(NCSIZE.GT.1) THEN
!        CALL SEND_INFO_ICE()
!      ENDIF
!
!     SENDING THE PARTICLES THAT MIGRATED TO ANOTHER SUB-DOMAIN
!
      IF(NCSIZE.GT.1) THEN
          CALL SEND_PARTICLES(XFLOT,YFLOT,DZ,SHPFLO,DZ,ELTFLO,
     &                 ELTFLO,ISUB,TAGFLO,CLSFLO,3,NFLOT,NFLOT_MAX,
     &                 MESH,1)
      ENDIF
!
!-----------------------------------------------------------------------
!
!     CASE OF LOST FLOATS (EXITED OR NOW REMOVED AFTER BEING SENT TO
!                          ANOTHER SUB-DOMAIN)
!
      IFLOT=1
      IF(NCSIZE.GT.1) THEN
!
!       IN // MODE
!
11      CONTINUE
!       LOST OR MIGRATED FLOATS
        IF(NFLOT.GT.0.AND.NCSIZE.GT.1) THEN
          IF(ELTFLO(IFLOT).LE.0.OR.ISUB(IFLOT).NE.IPID) THEN
!
!           REMOVE ALGAE INFORMATION FROM A SUB DOMAIN IF IT IS NECESSARY
!
!              CALL DEL_INFO_ICE()
!
              CALL DEL_PARTICLE(TAGFLO(IFLOT),NFLOT,NFLOT_MAX,XFLOT,
     &                   YFLOT,DZ,TAGFLO,CLSFLO,SHPFLO,DZ,ELTFLO,
     &                   ELTFLO,MESH%TYPELM,
     &                   ISUB=ISUB)
!
!           THE SAME IFLOT IS NOW A NEW PARTICLE AND MUST BE CHECKED AGAIN!
            IF(IFLOT.LE.NFLOT) GO TO 11
          ENDIF
!
          IFLOT=IFLOT+1
          IF(IFLOT.LE.NFLOT) GO TO 11
        ENDIF
!
      ELSE
!
!       IN SCALAR MODE
!
10      CONTINUE
!       LOST FLOATS ONLY
        IF(NFLOT.GT.0) THEN
          IF(ELTFLO(IFLOT).LE.0) THEN
!
!           REMOVE INFORMATION FROM A SUB DOMAIN IF NECESSARY
!
!              CALL DEL_INFO_ICE()
              CALL DEL_PARTICLE(TAGFLO(IFLOT),NFLOT,NFLOT_MAX,XFLOT,
     &                 YFLOT,DZ,TAGFLO,CLSFLO,SHPFLO,DZ,ELTFLO,
     &                 ELTFLO,MESH%TYPELM)
!
!           THE SAME IFLOT IS NOW A NEW PARTICLE AND MUST BE CHECKED AGAIN!
            IF(IFLOT.LE.NFLOT) GO TO 10
          ENDIF
!
          IFLOT=IFLOT+1
          IF(IFLOT.LE.NFLOT) GO TO 10
        ENDIF
!
      ENDIF
!
!=======================================================================
!
!      CONTAINS
      RETURN
      END SUBROUTINE DERIVE_KHIONE
