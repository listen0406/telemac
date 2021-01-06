!                   *******************
                    SUBROUTINE GRADNODT
!                   *******************
!
     &(NS,NT,NU,AIRT,AIRS,H,T,DPX,DPY,DJX,DJY,DX,DY,DIFT,CVIST,CE,DT,
     & MESH,MVIST,VNOCL,ELTSEG,NUBO,IFABOR,LEO,GPRDTIME)
!
!!***********************************************************************
! TELEMAC2D   V6P3                                   21/07/2013
!***********************************************************************
!
!brief    COMPUTES THE GRADIENTS BY TRIANGLES AND NODE
!+                AND THE DIFFUSION TERM FOR TRACER.
!
!history  INRIA
!+
!+        V5P4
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
!history  R. ATA (EDF R&D-LNHE)
!+        13/04/2013
!+        V6P3
!+   Optimization and parallel implementation
!+   More explicit english comments
!+   Adaptation for new data structure
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| AIRS           |-->| CELL'S AREAS
!| AIRT           |-->| TRIANGLES' AREAS
!| CE             |<--| DIFFUSION TERM
!| CVIST          |-->| COEFFICIENT OF TRACER DIFFUSION
!| DIFT           |-->| LOGICAL TO SAY IF THERE IS TRACER DIFFUSION OR NO
!| DJX,DJY        |<--| GRADIENTS PER TRIANGLE
!| DT             |<->| TIME STEP
!| DX,DY          |<--| GRADIENTS AT NODES
!| H              |-->| WATER DEPTH
!| MVIST          |-->| MODEL FOR TRACER DIFFUSION
!| NS             |-->| TOTAL NUMER OF NODES IN THE MESH
!| NT             |-->| TOTAL NUMBER OF ELEMENTS IN THE MESH
!| NU             |-->| NUMBERING OF NODES IN THE TRIANGLE
!| T              |-->| TRACERS
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF_DEF
      USE INTERFACE_TELEMAC2D, EX_GRADNODT => GRADNODT
      USE DECLARATIONS_TELEMAC2D, ONLY:NPOIN,NSEG,X,Y,V2DPAR,AT,TMAX,LT,
     &                                 PTINIG,CFLWTD
      USE INTERFACE_PARALLEL, ONLY : P_MIN
      USE DECLARATIONS_SPECIAL
      USE BIEF, ONLY: OV
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(IN)             :: DIFT
      LOGICAL, INTENT(INOUT)          :: LEO
      INTEGER, INTENT(IN)             :: NS,NT,MVIST
      INTEGER, INTENT(IN)             :: NU(NT,3)
      INTEGER, INTENT(IN)             :: ELTSEG(NT,3)
      INTEGER, INTENT(IN)             :: NUBO(2,NSEG)
      INTEGER, INTENT(IN)             :: IFABOR(NT,3)
      DOUBLE PRECISION, INTENT(IN)    :: DPX(3,NT),DPY(3,NT)
      DOUBLE PRECISION, INTENT(IN)    :: AIRT(NT),AIRS(NS),H(NS),T(NS)
      DOUBLE PRECISION, INTENT(INOUT) :: DJX(NT),DJY(NT),DX(NS),DY(NS)
      DOUBLE PRECISION, INTENT(INOUT) :: CE(NS)
      DOUBLE PRECISION, INTENT(INOUT) :: DT
      DOUBLE PRECISION, INTENT(IN)    :: CVIST
      DOUBLE PRECISION, INTENT(IN)    :: VNOCL(3,NSEG)
      DOUBLE PRECISION, INTENT(IN)    :: GPRDTIME
      TYPE(BIEF_MESH), INTENT(INOUT)  :: MESH
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL YESNO(NSEG),THEEND
      INTEGER IS,JT,NUBO1,NUBO2,NUBO3,IEL,I,NSG
      DOUBLE PRECISION AIRJ,UA1,UA2,UA3,AIS,HTT,AUX,TEMPOR,TIERS
      DOUBLE PRECISION RNN,DIST,DEMI,DTD,RESTE
      DOUBLE PRECISION SAUX(NPOIN)
!
      TIERS = 1.0D0/3.0D0
      DEMI = 0.5D0
!-----------------------------------------------------------------------
!
!     INITIALISES THE HERMITIAN NODAL GRADIENTS
!
      CALL OV('X=0     ',X=CE, DIM1=NS)
      CALL OV('X=0     ',X=DX, DIM1=NS)
      CALL OV('X=0     ',X=DY, DIM1=NS)
      CALL OV('X=0     ',X=SAUX, DIM1=NS)
!
!     LOOP ON GLOBAL LIST OF TRIANGLES
!
      DO JT=1,NT
!
        NUBO1 = NU(JT,1)
        NUBO2 = NU(JT,2)
        NUBO3 = NU(JT,3)
!
        AIRJ = AIRT(JT)
!
!       COMPUTES THE P1-GRADIENTS
!
        UA1=T(NUBO1)
        UA2=T(NUBO2)
        UA3=T(NUBO3)
!
!       GRADIENTS BY TRIANGLES
!
        DJX(JT) = UA1*DPX(1,JT) +
     &            UA2*DPX(2,JT) + UA3*DPX(3,JT)
        DJY(JT) = UA1*DPY(1,JT) +
     &            UA2*DPY(2,JT) + UA3*DPY(3,JT)
!
!       GRADIENTS BY NODES
!
        TEMPOR    = AIRJ*DJX(JT)
        DX(NUBO1) = DX(NUBO1) + TEMPOR
        DX(NUBO2) = DX(NUBO2) + TEMPOR
        DX(NUBO3) = DX(NUBO3) + TEMPOR
!
        TEMPOR    = AIRJ*DJY(JT)
        DY(NUBO1) = DY(NUBO1) + TEMPOR
        DY(NUBO2) = DY(NUBO2) + TEMPOR
        DY(NUBO3) = DY(NUBO3) + TEMPOR
!
      ENDDO ! RA: SEPARATION OF LOOPS TO EXECUTE PARCOM
!
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(DX,DY,DY,NS,1,2,2,MESH)
      ENDIF
!
!     DIFFUSION TERM
!
!     LEGACY SCHEME
      IF(DIFT.AND.CVIST.NE.0.) THEN
        IF(MVIST.EQ.1) THEN
          DO JT=1,NT
!
            NUBO1 = NU(JT,1)
            NUBO2 = NU(JT,2)
            NUBO3 = NU(JT,3)
!
            AIRJ = AIRT(JT)
            HTT  = (H(NUBO1)+H(NUBO2)+H(NUBO3))/3.D0
            AUX  = 2.D0*CVIST*AIRJ*HTT
!
            CE(NUBO1)       = CE(NUBO1) -AUX*
     &      (DJX(JT)*DPX(1,JT)+DJY(JT)*DPY(1,JT))
            CE(NUBO2)       = CE(NUBO2) -AUX*
     &      (DJX(JT)*DPX(2,JT)+DJY(JT)*DPY(2,JT))
            CE(NUBO3)       = CE(NUBO3) -AUX*
     &      (DJX(JT)*DPX(3,JT)+DJY(JT)*DPY(3,JT))
          ENDDO
!
!       TWO POINT FLUX SCHEME
        ELSEIF(MVIST.EQ.2) THEN
          DO NSG=1,NSEG
            YESNO(NSG)=.FALSE.
          ENDDO
          DO IEL=1,NT
            DO I = 1,3
              IF(.NOT.YESNO(ELTSEG(IEL,I)))THEN
                NSG = ELTSEG(IEL,I)
                YESNO(NSG) = .TRUE.
!
!               RECUPERATE NODES OF THE EDGE WITH THE GOOD ORIENTATION
!               WITH RESPECT TO THE NORMAL
                NUBO1 = NUBO(1,NSG)
                NUBO2 = NUBO(2,NSG)
                RNN = VNOCL(3,NSG)
!
                DIST = SQRT((X(NUBO2)-X(NUBO1))**2) +
     &                 SQRT((Y(NUBO2)-Y(NUBO1))**2)
                AUX = 2.D0*CVIST*RNN/DIST
!
!               INTERFACE EDGES
                IF(NCSIZE.GT.1)THEN
                  IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                    AUX = DEMI*AUX
                  ENDIF
                ENDIF
!
                CE(NUBO1) = CE(NUBO1) +
     &                      AUX*(H(NUBO2)*T(NUBO2)-H(NUBO1)*T(NUBO1))
                CE(NUBO2) = CE(NUBO2) +
     &                      AUX*(H(NUBO1)*T(NUBO1)-H(NUBO2)*T(NUBO2))
!
!               FOR LIMITATION OF THE TIME STEP
                SAUX(NUBO1) = SAUX(NUBO1) + AUX
                SAUX(NUBO2) = SAUX(NUBO2) + AUX
!
              ENDIF
            ENDDO
          ENDDO
!
!         LIMITATION OF THE TIME STEP
          IF(NCSIZE.GT.1)THEN
            CALL PARCOM2(SAUX,SAUX,SAUX,NS,1,2,1,MESH)
          ENDIF
          DO I=1,NPOIN
            DTD = CFLWTD*V2DPAR%R(I)/SAUX(I)
            DT = MIN(DT, DTD)
          ENDDO
!         FOR PARALLELISM
          IF(NCSIZE.GT.1) DT=P_MIN(DT)
!
!         GRAPHICAL PRINTOUT ADAPTATION
          THEEND =.FALSE.
          LEO    =.FALSE.
          IF((TMAX-AT).LE.DT)THEEND=.TRUE. !LAST TIME STEP
!         ADAPT DT TO TAKE INTO ACCOUNT GRAPHIC OUTPUT
          IS=CEILING(AT/GPRDTIME)
          RESTE=IS*GPRDTIME-AT
!
          IF(THEEND.OR.
     &      (RESTE.LE.DT.AND.
     &       RESTE.GT.EPSILON(RESTE).AND.LT.GT.PTINIG))THEN
!           HERE THERE IS GRAPHICAL OUTPUT
            LEO = .TRUE.
            DT=MIN(RESTE,DT)
          ENDIF
!
        ELSE
          WRITE(LU,*)'MODEL FOR VELOCITY DIFFUSION',MVIST
          WRITE(LU,*)'NOT IMPLEMENTED'
          CALL PLANTE(1)
          STOP
!
        ENDIF
!
!       FOR PARALLELILSM
        IF(NCSIZE.GT.1)THEN
          CALL PARCOM2(CE,CE,CE,NS,1,2,1,MESH)
        ENDIF
      ENDIF
!
!     COMPLETES THE COMPUTATION OF THE NODAL GRADIENTS
!
      DO IS=1,NS
        AIS     = TIERS/AIRS(IS)
        DX(IS)  = DX(IS)*AIS
        DY(IS)  = DY(IS)*AIS
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
