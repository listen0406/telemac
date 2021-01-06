!                   ******************
                    SUBROUTINE GRADNOD
!                   ******************
!
     &(IKLE,UA,DPX,DPY,DJX,DJY,DX,DY,IVIS,CE,
     & VNOCL,ELTSEG,NUBO,IFABOR,DT,LEO,GPRDTIME)
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    COMPUTES THE GRADIENTS BY TRIANGLES AND NODE
!+                AND THE DIFFUSION TERMS.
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
!
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| CE             |<--| DIFFUSION TERM
!| DJX,DJY        |<--| GRADIENTS PER TRIANGLE
!| IVIS           |-->| OPTION FOR DIFFUSION OF VELOCITY
!| DX,DY          |<--| GRADIENTS AT NODES
!| IKLE           |-->| NUMBERING OF NODES IN THE TRIANGLE
!| UA             |-->| UA(1,IS) = H,  UA(2,IS)=U  ,UA(3,IS)=V
!| DT             |<->| TIME STEP
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE BIEF_DEF, ONLY: NCSIZE
      USE DECLARATIONS_TELEMAC2D, ONLY:NPOIN,NELEM,MESH,V2DPAR,ZF,
     &                                 V2DPAR,PROPNU,EPS_FV,MVISUV,NSEG,
     &                                 X,Y,AT,LT,PTINIG,TMAX,CFLWTD
      USE INTERFACE_PARALLEL, ONLY : P_MIN
      USE INTERFACE_TELEMAC2D, EX_GRADNOD => GRADNOD
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(INOUT)          :: LEO
      INTEGER, INTENT(IN)             :: IVIS
      INTEGER, INTENT(IN)             :: IKLE(NELEM,3)
      INTEGER, INTENT(IN)             :: ELTSEG(NELEM,3)
      INTEGER, INTENT(IN)             :: NUBO(2,NSEG)
      INTEGER, INTENT(IN)             :: IFABOR(NELEM,3)
      DOUBLE PRECISION, INTENT(INOUT) :: DJX(3,NELEM),DJY(3,NELEM)
      DOUBLE PRECISION, INTENT(INOUT) :: DX(3,NPOIN),DY(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: CE(NPOIN,3)
      DOUBLE PRECISION, INTENT(INOUT) :: DT
      DOUBLE PRECISION, INTENT(IN)    :: UA(3,NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: DPX(3,NELEM),DPY(3,NELEM)
      DOUBLE PRECISION, INTENT(IN)    :: VNOCL(3,NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL YESNO(NSEG),THEEND
      INTEGER IS,JT,NUBO1,NUBO2,NUBO3,IVAR,IEL,I,NSG
      DOUBLE PRECISION AIRJ,UA1,UA2,UA3,AIS,HTT,AUX,TIERS,TEMPOR
      DOUBLE PRECISION PROD_SCAL,RNN,DIST,DEMI,DTD,RESTE
      DOUBLE PRECISION SAUX(NPOIN)
      DOUBLE PRECISION, ALLOCATABLE :: TMP1(:), TMP2(:), TMP3(:)
!
      TIERS = 1.0D0/3.0D0
      DEMI = 0.5D0
!
!-----------------------------------------------------------------------
!
!     INITIALISES THE HERMITIAN NODAL GRADIENTS
!
      DO IS=1,NPOIN
        DO IVAR=1,3
          DX(IVAR,IS) = 0.D0
          DY(IVAR,IS) = 0.D0
        ENDDO
      ENDDO
!
!     LOOP ON GLOBAL LIST OF TRIANGLES
!
      DO JT=1,NELEM
!
        NUBO1 = IKLE(JT,1)
        NUBO2 = IKLE(JT,2)
        NUBO3 = IKLE(JT,3)
!
        AIRJ=   MESH%SURFAC%R(JT)
!
!       COMPUTES THE P1-GRADIENTS
!
!   COMPUTES THE H+Z GRADIENT
!
        IVAR=1
        UA1=UA(IVAR,NUBO1) + ZF%R(NUBO1)
        UA2=UA(IVAR,NUBO2) + ZF%R(NUBO2)
        UA3=UA(IVAR,NUBO3) + ZF%R(NUBO3)
!
        DJX(IVAR,JT) = UA1*DPX(1,JT)+UA2*DPX(2,JT)+UA3*DPX(3,JT) ! GRAD_X(H+Z)|_Tk
        DJY(IVAR,JT) = UA1*DPY(1,JT)+UA2*DPY(2,JT)+UA3*DPY(3,JT) ! GRAD_Y(H+Z)|_Tk
!
        TEMPOR = AIRJ*DJX(IVAR,JT)
        DX(IVAR,NUBO1) = DX(IVAR,NUBO1) + TEMPOR ! SUM( |C_k|*GRAD_X(H+Z)|_Tk )
        DX(IVAR,NUBO2) = DX(IVAR,NUBO2) + TEMPOR ! SAME AS FOR NUBO1
        DX(IVAR,NUBO3) = DX(IVAR,NUBO3) + TEMPOR ! SAME AS FOR NUBO1
!
        TEMPOR = AIRJ*DJY(IVAR,JT)
        DY(IVAR,NUBO1) = DY(IVAR,NUBO1) + TEMPOR ! SUM( |C_k|*GRAD_Y(H+Z)|_Tk )
        DY(IVAR,NUBO2) = DY(IVAR,NUBO2) + TEMPOR ! SAME AS FOR NUBO1
        DY(IVAR,NUBO3) = DY(IVAR,NUBO3) + TEMPOR ! SAME AS FOR NUBO2
!
!    COMPUTES THE VELOCITY GRADIENTS
!
        DO IVAR=2,3
!
          IF(UA(1,NUBO1).GE.EPS_FV) THEN
            UA1=UA(IVAR,NUBO1)/UA(1,NUBO1) ! U OR V
          ELSE
            UA1 = 0.D0
          ENDIF
          IF(UA(1,NUBO2).GE.EPS_FV) THEN
            UA2=UA(IVAR,NUBO2)/UA(1,NUBO2) ! U OR V
          ELSE
            UA2 = 0.D0
          ENDIF
          IF(UA(1,NUBO3).GE.EPS_FV) THEN
            UA3=UA(IVAR,NUBO3)/UA(1,NUBO3) ! U OR V
          ELSE
            UA3 = 0.D0
          ENDIF
!
          DJX(IVAR,JT) = UA1*DPX(1,JT)+UA2*DPX(2,JT)+UA3*DPX(3,JT)! GRAD_X(U)|_Tk
          DJY(IVAR,JT) = UA1*DPY(1,JT)+UA2*DPY(2,JT)+UA3*DPY(3,JT)! GRAD_Y(U)|_Tk
!
          TEMPOR = AIRJ*DJX(IVAR,JT)
          DX(IVAR,NUBO1) = DX(IVAR,NUBO1) + TEMPOR ! SUM( |C_k|*GRAD_Y(U)|_Tk )
          DX(IVAR,NUBO2) = DX(IVAR,NUBO2) + TEMPOR ! SAME AS FOR NUBO1
          DX(IVAR,NUBO3) = DX(IVAR,NUBO3) + TEMPOR ! SAME AS FOR NUBO1
!
          TEMPOR = AIRJ*DJY(IVAR,JT)
          DY(IVAR,NUBO1) = DY(IVAR,NUBO1) + TEMPOR ! SUM( |C_k|*GRAD_Y(U)|_Tk )
          DY(IVAR,NUBO2) = DY(IVAR,NUBO2) + TEMPOR ! SAME AS FOR NUBO1
          DY(IVAR,NUBO3) = DY(IVAR,NUBO3) + TEMPOR ! SAME AS FOR NUBO1
        ENDDO
      ENDDO ! RA: SEPARATION OF LOOPS TO EXECUTE PARCOMS

!     FOR PARALLELILSM
      IF(NCSIZE.GT.1)THEN                 ! NPON,NPLAN,ICOM,IAN
        ALLOCATE(TMP1(NPOIN))
        ALLOCATE(TMP2(NPOIN))
        ALLOCATE(TMP3(NPOIN))
        TMP1 = DX(1,:)
        TMP2 = DX(2,:)
        TMP3 = DX(3,:)
        CALL PARCOM2(TMP1,TMP2,TMP3,NPOIN,1,2,3,MESH )
        DX(1,:) = TMP1
        DX(2,:) = TMP2
        DX(3,:) = TMP3
        TMP1 = DY(1,:)
        TMP2 = DY(2,:)
        TMP3 = DY(3,:)
        CALL PARCOM2(TMP1,TMP2,TMP3,NPOIN,1,2,3,MESH )
        DY(1,:) = TMP1
        DY(2,:) = TMP2
        DY(3,:) = TMP3
        DEALLOCATE(TMP1)
        DEALLOCATE(TMP2)
        DEALLOCATE(TMP3)
      ENDIF
!
      IF(IVIS.EQ.0.OR.PROPNU.EQ.0.) GOTO 10 ! IF THERE IS NO VISCOSITY OR NO VELOCITY DIFFUSISION
!
!     INITIALISES CE
      CALL OV('X=0     ' ,X=CE(:,1), DIM1=NPOIN)
      CALL OV('X=0     ' ,X=CE(:,2), DIM1=NPOIN)
      CALL OV('X=0     ' ,X=CE(:,3), DIM1=NPOIN)
      CALL OV('X=0     ',X=SAUX, DIM1=NPOIN)
!
!     COMPUTES THE VELOCITY DIFFUSION TERMS
!
!     LEGACY SCHEME
      IF(MVISUV.EQ.1) THEN
        DO JT=1,NELEM
!
          NUBO1 = IKLE(JT,1)
          NUBO2 = IKLE(JT,2)
          NUBO3 = IKLE(JT,3)
!
          AIRJ=   MESH%SURFAC%R(JT)
          HTT = (UA(1,NUBO1)+UA(1,NUBO2)+UA(1,NUBO3))/3.D0
          AUX = 2.D0*PROPNU*AIRJ*HTT
!
          CE(NUBO1,2)       = CE(NUBO1,2) -AUX*
     &    (DJX(2,JT)*DPX(1,JT)+DJY(2,JT)*DPY(1,JT))
          CE(NUBO2,2)       = CE(NUBO2,2) -AUX*
     &    (DJX(2,JT)*DPX(2,JT)+DJY(2,JT)*DPY(2,JT))
          CE(NUBO3,2)       = CE(NUBO3,2) -AUX*
     &    (DJX(2,JT)*DPX(3,JT)+DJY(2,JT)*DPY(3,JT))
!
          CE(NUBO1,3)       = CE(NUBO1,3) -AUX*
     &    (DJX(3,JT)*DPX(1,JT)+DJY(3,JT)*DPY(1,JT))
          CE(NUBO2,3)       = CE(NUBO2,3) -AUX*
     &    (DJX(3,JT)*DPX(2,JT)+DJY(3,JT)*DPY(2,JT))
          CE(NUBO3,3)       = CE(NUBO3,3) -AUX*
     &    (DJX(3,JT)*DPX(3,JT)+DJY(3,JT)*DPY(3,JT))
        ENDDO
!
!     TWO POINT FLUX SCHEME
      ELSEIF(MVISUV.EQ.2) THEN
        DO NSG=1,NSEG
          YESNO(NSG)=.FALSE.
        ENDDO
        DO IEL=1,NELEM
          DO I = 1,3
            IF(.NOT.YESNO(ELTSEG(IEL,I)))THEN
              NSG = ELTSEG(IEL,I)
              YESNO(NSG) = .TRUE.
!
!             RETRIEVE NODES OF THE EDGE WITH THE GOOD ORIENTATION
!             WITH RESPECT TO THE NORMAL
              NUBO1 = NUBO(1,NSG)
              NUBO2 = NUBO(2,NSG)
              PROD_SCAL= ((X(NUBO2)-X(NUBO1))*VNOCL(1,NSG)+
     &                   (Y(NUBO2)-Y(NUBO1))*VNOCL(2,NSG))
              IF(PROD_SCAL.LT.0.D0)THEN
                NUBO1 = NUBO(2,NSG)
                NUBO2 = NUBO(1,NSG)
              ENDIF
              RNN = VNOCL(3,NSG)
!
              DIST = SQRT((X(NUBO2)-X(NUBO1))**2) +
     &               SQRT((Y(NUBO2)-Y(NUBO1))**2)
              AUX = 2.D0*PROPNU*RNN/DIST
!
              IF(NCSIZE.GT.1)THEN
                IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                  AUX = DEMI*AUX
                ENDIF
              ENDIF
!
              CE(NUBO1,2) = CE(NUBO1,2) + AUX*(UA(2,NUBO2)-UA(2,NUBO1))
              CE(NUBO2,2) = CE(NUBO2,2) + AUX*(UA(2,NUBO1)-UA(2,NUBO2))
!
              CE(NUBO1,3) = CE(NUBO1,3) + AUX*(UA(3,NUBO2)-UA(3,NUBO1))
              CE(NUBO2,3) = CE(NUBO2,3) + AUX*(UA(3,NUBO1)-UA(3,NUBO2))

!             FOR LIMITATION OF THE TIME STEP
              SAUX(NUBO1) = SAUX(NUBO1) + AUX
              SAUX(NUBO2) = SAUX(NUBO2) + AUX

            ENDIF
          ENDDO
        ENDDO

!       LIMITATION OF THE TIME STEP
        IF(NCSIZE.GT.1)THEN
          CALL PARCOM2(SAUX,SAUX,SAUX,NPOIN,1,2,1,MESH)
        ENDIF
        DO I=1,NPOIN
          DTD = CFLWTD*V2DPAR%R(I)/SAUX(I)
          DT = MIN(DT, DTD)
        ENDDO
!       FOR PARALLELISM
        IF(NCSIZE.GT.1) DT=P_MIN(DT)
!
!       GRAPHIC PRINTOUT ADAPTATION
        THEEND =.FALSE.
        LEO    =.FALSE.
        IF((TMAX-AT).LE.DT)THEEND=.TRUE. !LAST TIME STEP
!       ADAPT DT TO TAKE INTO ACCOUNT GRAPHIC OUTPUT
        IS=CEILING(AT/GPRDTIME)
        RESTE=IS*GPRDTIME-AT
!
        IF(THEEND.OR.
     &    (RESTE.LE.DT.AND.
     &     RESTE.GT.EPSILON(RESTE).AND.LT.GT.PTINIG))THEN
!         HERE THERE IS GRAPHICAL OUTPUT
          LEO = .TRUE.
          DT=MIN(RESTE,DT)
        ENDIF

      ELSE
        WRITE(LU,*)'MODEL FOR VELOCITY DIFFUSION',MVISUV
        WRITE(LU,*)'NOT IMPLEMENTED'
        CALL PLANTE(1)
        STOP
!
      ENDIF
!     FOR PARALLELILSM
      IF(NCSIZE.GT.1)THEN                 ! NPON,NPLAN,ICOM,IAN
        CALL PARCOM2(CE(:,1),CE(:,2),CE(:,3),NPOIN,1,2,3,MESH )
      ENDIF
!
10       CONTINUE
!
!     COMPLETES THE COMPUTATION OF THE NODAL GRADIENTS
!
      DO IS=1,NPOIN
!
        AIS = TIERS/V2DPAR%R(IS)
!
        DO IVAR=1,3
          DX(IVAR,IS) = DX(IVAR,IS)*AIS
          DY(IVAR,IS) = DY(IVAR,IS)*AIS
        ENDDO
!
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
