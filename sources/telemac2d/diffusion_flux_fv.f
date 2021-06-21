!                   ****************************
                    SUBROUTINE DIFFUSION_FLUX_FV
!                   ****************************
!
     &(IKLE,VAR,DPX,DPY,CE,VNOCL,ELTSEG,NUBO,IFABOR,DT,LEO,GPRDTIME,
     & MVIS,VISC,COORD_G,COORD_S,LIVAR,VBORD)
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    COMPUTES THE DIFFUSION TERMS.
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      IKLE       NUMBERING OF NODES IN THE TRIANGLE
!>@param  [in]      VAR        PRIMITIVE VARIABLE FOR DIFFUSION
!>@param  [in]      DPX        GRADIENTS OF AT NODES
!>@param  [in]      DPY        GRADIENTS OF AT NODES
!>@param  [in,out]  CE         FLUX AT TIME N
!>@param  [in]      VNOCL
!>@param  [in]      ELTSEG
!>@param  [in]      NUBO
!>@param  [in]      IFABOR
!>@param  [in,out]  DT         TIME STEP
!>@param  [in,out]  LEO        LOGICAL FOR GRAPHICAL OUTPUT
!>@param  [in,out]  GPRDTIME   TEST TIME STEP BIGGER THAN GRAPHIC OUTPUT
!>@param  [in]      MVIS       DIFFUSION SCHEME
!>@param  [in]      VISC       DIFFUSIVITY
!>@param  [in]      COORD_G    COORDONATES OF TRIANGLES CENTERS
!>@param  [in]      COORD_S    COORDONATES OF OPPOSITE NODES
!>@param  [in]      LIVAR      TYPE OF BOUNDARY CONDITIONS
!>@param  [in]      VBORD      IMPOSED BOUNDARY VALUE FOR DIRICHLET BC
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE BIEF_DEF, ONLY: NCSIZE
      USE DECLARATIONS_TELEMAC2D, ONLY:NPOIN,NELEM,MESH,V2DPAR,NSEG,
     &                                 NPTFR,X,Y,AT,LT,PTINIG,TMAX,
     &                                 FWTD,H,EPS_FV,BNDTYP,OPTRTPF
      USE INTERFACE_PARALLEL, ONLY : P_MIN
      USE INTERFACE_TELEMAC2D, EX_DIFFUSION_FLUX_FV => DIFFUSION_FLUX_FV
      USE DECLARATIONS_TELEMAC, ONLY: KDIR
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL, INTENT(INOUT)          :: LEO
      INTEGER, INTENT(IN)             :: MVIS
      INTEGER, INTENT(IN)             :: IKLE(NELEM,3)
      INTEGER, INTENT(IN)             :: ELTSEG(NELEM,3)
      INTEGER, INTENT(IN)             :: NUBO(2,NSEG)
      INTEGER, INTENT(IN)             :: IFABOR(NELEM,3)
      INTEGER, INTENT(IN)             :: LIVAR(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: CE(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DT
      DOUBLE PRECISION, INTENT(IN)    :: COORD_G(NSEG,4),COORD_S(NSEG,4)
      DOUBLE PRECISION, INTENT(IN)    :: DPX(3,NELEM),DPY(3,NELEM)
      DOUBLE PRECISION, INTENT(IN)    :: VNOCL(3,NSEG)
      DOUBLE PRECISION, INTENT(IN)    :: VAR(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: VISC(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: VBORD(NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL :: YESNO(NSEG),THEEND
      INTEGER :: IS,JT,NUBO1,NUBO2,NUBO3,IEL,I,NSG,K
      DOUBLE PRECISION :: AIRJ,HTT,AUX,VISCTT
      DOUBLE PRECISION :: RNN,DIST,DEMI,DTD,RESTE
      DOUBLE PRECISION :: SAUX(NPOIN),DJX,DJY
      DOUBLE PRECISION :: XIP,XJP,YIP,YJP,VAR_IP,VAR_JP,GRDREC
      DOUBLE PRECISION :: XA,YA,XB,YB,XM,YM,XE,YE,XF,YF,AD,BD,CD
      DOUBLE PRECISION :: XTEMP1,YTEMP1,XTEMP2,YTEMP2,DIST1,DIST2
      DOUBLE PRECISION :: ALPHAI,ALPHAJ,VARIPP,VARJPP,XM0,YM0
      DOUBLE PRECISION :: OPP_VAR1(NSEG),OPP_VAR2(NSEG)
      DOUBLE PRECISION :: OPP_DJX1(NSEG),OPP_DJX2(NSEG)
      DOUBLE PRECISION :: OPP_DJY1(NSEG),OPP_DJY2(NSEG)
      DOUBLE PRECISION :: VNX,VNY,VNL(NPTFR)
      DOUBLE PRECISION :: VARD(NPOIN),TMPF(NPOIN)
      DOUBLE PRECISION, PARAMETER :: DM = 0.1D0
      DOUBLE PRECISION, PARAMETER :: EPS_DTD = 1.D-8
!     RELAXATION PARAMETER FOR WEAK IMPOSITION OF DIRICHLET BC:
      DOUBLE PRECISION, PARAMETER :: RELAX = 0.25D0
!     NEUMANN BND CONDITION AT DRY/WET INTERFACES:
      LOGICAL, PARAMETER :: DRYNEU = .TRUE.
!     OPTION FOR FIELD RECONSTRUCTION IN RTPF2 SCHEME
!     1: RECONSTRUCTION USING CELL GRADIENTS
!     2: RECONSTRUCTION USING FACE GRADIENT
      INTEGER, PARAMETER :: OPTGRD = 1
!
!-----------------------------------------------------------------------
!
      DEMI = 0.5D0
!
!     INITIALISATIONS
      CALL OV('X=0     ',X=CE, DIM1=NPOIN)
      CALL OV('X=0     ',X=SAUX, DIM1=NPOIN)
      VARD(:) = VAR(:)
      TMPF(:) = 1.D0
!
!-----------------------------------------------------------------------
!
!     BOUNDARY CONDITIONS (STRONG)
      IF(BNDTYP.EQ.2)THEN
        IF(NPTFR.GT.0)THEN ! FOR PARALLEL CASES
        DO K=1,NPTFR
          IS = MESH%NBOR%I(K)
!         IF DIRICHLET
          IF(LIVAR(K).EQ.KDIR) THEN
            VARD(IS) = VBORD(K)
            TMPF(IS) = 0.D0
!         IF NEUMANN
          ELSE
            VARD(IS) = VAR(IS)
            TMPF(IS) = 1.D0
          ENDIF
        ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
!     EXPLICIT P1 FINITE ELEMENT WITH MASS LUMPING
!     ********************************************
!
      IF(MVIS.EQ.1) THEN
!
!     LOOP ON GLOBAL LIST OF TRIANGLES
!
        DO JT=1,NELEM
!
          NUBO1 = IKLE(JT,1)
          NUBO2 = IKLE(JT,2)
          NUBO3 = IKLE(JT,3)
!
!         DIFFUSION ONLY ON WET CELLS
          IF (((H%R(NUBO1).GT.EPS_FV).AND.
     &         (H%R(NUBO2).GT.EPS_FV).AND.
     &         (H%R(NUBO3).GT.EPS_FV)).OR.
     &         (DRYNEU.EQV..FALSE.)) THEN

            AIRJ = MESH%SURFAC%R(JT)
!
!           COMPUTES THE GRADIENTS
            DJX = VARD(NUBO1)*DPX(1,JT)+VARD(NUBO2)*DPX(2,JT)+
     &                     VARD(NUBO3)*DPX(3,JT)! GRAD_X(U)|_Tk
            DJY = VARD(NUBO1)*DPY(1,JT)+VARD(NUBO2)*DPY(2,JT)+
     &                     VARD(NUBO3)*DPY(3,JT)! GRAD_Y(U)|_Tk
!
!           COMPUTES THE DIFFUSION FLUX
            AUX = ((H%R(NUBO1) +H%R(NUBO2) )*
     &             (VISC(NUBO1)+VISC(NUBO2))+
     &             (H%R(NUBO2) +H%R(NUBO3) )*
     &             (VISC(NUBO2)+VISC(NUBO3))+
     &             (H%R(NUBO3) +H%R(NUBO1) )*
     &             (VISC(NUBO3)+VISC(NUBO1)))*AIRJ/12.D0

            VISCTT = (VISC(NUBO1)+VISC(NUBO2)+VISC(NUBO3))/3.D0
!            HTT = (H%R(NUBO1)+H%R(NUBO2)+H%R(NUBO3))/3.D0
!            AUX = VISCTT*HTT*AIRJ
!
            CE(NUBO1) = CE(NUBO1) - TMPF(NUBO1)*AUX*
     &                     (DJX*DPX(1,JT)+DJY*DPY(1,JT))
            CE(NUBO2) = CE(NUBO2) - TMPF(NUBO2)*AUX*
     &                     (DJX*DPX(2,JT)+DJY*DPY(2,JT))
            CE(NUBO3) = CE(NUBO3) - TMPF(NUBO3)*AUX*
     &                     (DJX*DPX(3,JT)+DJY*DPY(3,JT))
!
!           FOR LIMITATION OF THE TIME STEP
            SAUX(NUBO1) = SAUX(NUBO1) + VISCTT
            SAUX(NUBO2) = SAUX(NUBO2) + VISCTT
            SAUX(NUBO3) = SAUX(NUBO3) + VISCTT
          ENDIF
!
        ENDDO
!
!-----------------------------------------------------------------------
!
!     TWO POINT FLUX SCHEME
!     *********************
!
      ELSEIF(MVIS.EQ.2) THEN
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
              RNN = VNOCL(3,NSG)
!
!             DIFFUSION ONLY ON WET CELLS
              IF (((H%R(NUBO1).GT.EPS_FV).AND.
     &             (H%R(NUBO2).GT.EPS_FV)).OR.
     &             (DRYNEU.EQV..FALSE.)) THEN
!
!             COMPUTES THE DIFFUSION FLUX
              DIST = SQRT((X(NUBO2)-X(NUBO1))**2 +
     &                    (Y(NUBO2)-Y(NUBO1))**2)
              VISCTT = (VISC(NUBO2)+VISC(NUBO1))/2.D0
              AUX = VISCTT*RNN/DIST
              HTT = (H%R(NUBO2)+H%R(NUBO1))/2.D0
!
              IF(NCSIZE.GT.1)THEN
                IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                  AUX = DEMI*AUX
                ENDIF
              ENDIF
!
              CE(NUBO1) = CE(NUBO1) + TMPF(NUBO1)*AUX*HTT*
     &                               (VARD(NUBO2)-VARD(NUBO1))
              CE(NUBO2) = CE(NUBO2) + TMPF(NUBO2)*AUX*HTT*
     &                               (VARD(NUBO1)-VARD(NUBO2))
!
!             FOR LIMITATION OF THE TIME STEP
              IF ((H%R(NUBO1).GT.EPS_FV).AND.
     &            (H%R(NUBO2).GT.EPS_FV)) THEN
                SAUX(NUBO1) = SAUX(NUBO1) + AUX*HTT/H%R(NUBO1)
                SAUX(NUBO2) = SAUX(NUBO2) + AUX*HTT/H%R(NUBO2)
              ELSE
                SAUX(NUBO1) = SAUX(NUBO1) + AUX
                SAUX(NUBO2) = SAUX(NUBO2) + AUX
              ENDIF
!
              ENDIF ! WET CELL
            ENDIF
          ENDDO
        ENDDO
!
!-----------------------------------------------------------------------
!
!     RECONSTRUCTED TWO POINT FLUX SCHEME  (OPTION 1)
!     ***********************************************
!
      ELSEIF(MVIS.EQ.3) THEN  ! RTPF SCHEME
!
      IF(OPTRTPF.EQ.1) THEN ! OPT FOR RTPF SCHEME
!
        CALL OPP_VAR(VARD,OPP_VAR1,OPP_VAR2,IKLE,ELTSEG,MESH%ORISEG%I,
     &               NUBO)
!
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
              RNN = VNOCL(3,NSG)
!
!             DIFFUSION ONLY ON WET CELLS
              IF (((H%R(NUBO1).GT.EPS_FV).AND.
     &             (H%R(NUBO2).GT.EPS_FV)).OR.
     &             (DRYNEU.EQV..FALSE.)) THEN
!
              IF(IFABOR(IEL,I).EQ.-1.OR. IFABOR(IEL,I).EQ. 0) THEN
!               BOUNDARY EDGE, STANDARD TWO POINT FLUX
!               --------------------------------------
                XIP = X(NUBO1)
                YIP = Y(NUBO1)
                XJP = X(NUBO2)
                YJP = Y(NUBO2)
                VAR_IP = VARD(NUBO1)
                VAR_JP = VARD(NUBO2)
!
              ELSE
!               RECONSTRUCTED TWO POINT FLUX
!               ----------------------------
!
! TODO!
!                IF(LT.EQ.1) THEN ! ONLY AT FIRST ITERATION
! TODO!
!               COORDONATES OF FV CELL INTERFACE POINTS (A,B)
                XA = COORD_G(NSG,1)
                YA = COORD_G(NSG,2)
                XB = COORD_G(NSG,3)
                YB = COORD_G(NSG,4)

!               COORDONATES OF FLUX IMPOSITION M (BETWEEN A AND B)
!               INTERSECTION OF IJ AND AB
                CALL INTERSECT_SEG(X(NUBO1),Y(NUBO1),
     &                                X(NUBO2),Y(NUBO2),
     &                                XA,YA,XB,YB,XM,YM)

!               COORDONATES OF TRIANGLES OPOSITE POINTS
!               (POINTS E AND F OF IJE AND IJF TRIANGLES)
                XF = COORD_S(NSG,1)
                YF = COORD_S(NSG,2)
                XE = COORD_S(NSG,3)
                YE = COORD_S(NSG,4)

!               COMPUTE COEF OF LINE (D)
                AD = XB-XA
                BD = YB-YA
                CD = -AD*XM-BD*YM

                IF(BD.EQ.0.D0) THEN
                  XM0 = XM
                  YM0 = YM + DM
                ELSE IF(AD.EQ.0.D0) THEN
                  XM0 = XM + DM
                  YM0 = YM
                ELSE
                  XM0 = XM + DM
                  YM0 = (-AD*XM0-CD)/BD
                ENDIF

!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               COMPUTE INTERSECTION OF LINE (DM)
!               WITH JE OR JF -> JP
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                ! INTERSECTION OF (DM) AND JE
                CALL INTERSECT_SEG(X(NUBO2),Y(NUBO2),XE,YE,
     &                                XM,YM,XM0,YM0,XTEMP1,YTEMP1)

                ! INTERSECTION OF (DM) AND JF
                CALL INTERSECT_SEG(X(NUBO2),Y(NUBO2),XF,YF,
     &                                XM,YM,XM0,YM0,XTEMP2,YTEMP2)
!
                ! INTERSECT POINT CLOSEST TO M
                DIST1 = SQRT((XTEMP1-XM)**2 + (YTEMP1-YM)**2)
                DIST2 = SQRT((XTEMP2-XM)**2 + (YTEMP2-YM)**2)
!
                IF (DIST1.LE.DIST2) THEN
                  XJP = XTEMP1
                  YJP = YTEMP1
                  ALPHAJ = SQRT((XJP-X(NUBO2))**2 + (YJP-Y(NUBO2))**2)
     &                   / SQRT((XE -X(NUBO2))**2 + (YE -Y(NUBO2))**2)
                  VARJPP = OPP_VAR2(NSG)
                ELSE
                  XJP = XTEMP2
                  YJP = YTEMP2
                  ALPHAJ = SQRT((XJP-X(NUBO2))**2 + (YJP-Y(NUBO2))**2)
     &                   / SQRT((XF -X(NUBO2))**2 + (YF -Y(NUBO2))**2)
                  VARJPP = OPP_VAR1(NSG)
                ENDIF
!
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               COMPUTE INTERSECTION OF LINE (DM)
!               WITH IE OR IF -> IP
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                ! INTERSECTION OF (DM) AND IE
                CALL INTERSECT_SEG(X(NUBO1),Y(NUBO1),XE,YE,
     &                                XM,YM,XM0,YM0,XTEMP1,YTEMP1)
!
                ! INTERSECTION OF (DM) AND IF
                CALL INTERSECT_SEG(X(NUBO1),Y(NUBO1),XF,YF,
     &                                XM,YM,XM0,YM0,XTEMP2,YTEMP2)

                ! INTERSECT POINT CLOSEST TO M
                DIST1 = SQRT((XTEMP1-XM)**2 + (YTEMP1-YM)**2)
                DIST2 = SQRT((XTEMP2-XM)**2 + (YTEMP2-YM)**2)
!
                IF (DIST1.LE.DIST2) THEN
                  XIP = XTEMP1
                  YIP = YTEMP1
                  ALPHAI = SQRT((XIP-X(NUBO1))**2 + (YIP-Y(NUBO1))**2)
     &                   / SQRT((XE -X(NUBO1))**2 + (YE -Y(NUBO1))**2)
                  VARIPP = OPP_VAR2(NSG)
                ELSE
                  XIP = XTEMP2
                  YIP = YTEMP2
                  ALPHAI = SQRT((XIP-X(NUBO1))**2 + (YIP-Y(NUBO1))**2)
     &                   / SQRT((XF -X(NUBO1))**2 + (YF -Y(NUBO1))**2)
                  VARIPP = OPP_VAR1(NSG)
                ENDIF
!
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               INTERPOLATE VAR ON IP AND JP POINTS
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                VAR_IP = ALPHAI*VARIPP+(1.D0-ALPHAI)*VARD(NUBO1)
                VAR_JP = ALPHAJ*VARJPP+(1.D0-ALPHAJ)*VARD(NUBO2)
!
              ENDIF
!
!             COMPUTES THE DIFFUSION FLUX
              DIST = SQRT((XJP-XIP)**2 + (YJP-YIP)**2)
              VISCTT = (VISC(NUBO2)+VISC(NUBO1))/2.D0
              AUX = VISCTT*RNN/DIST
              HTT = (H%R(NUBO2)+H%R(NUBO1))/2.D0
!
              IF(NCSIZE.GT.1)THEN
                IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                  AUX = DEMI*AUX
                ENDIF
              ENDIF
!
              CE(NUBO1) = CE(NUBO1) + TMPF(NUBO1)*AUX*HTT*
     &                                (VAR_JP-VAR_IP)
              CE(NUBO2) = CE(NUBO2) + TMPF(NUBO2)*AUX*HTT*
     &                                (VAR_IP-VAR_JP)
!
!             FOR LIMITATION OF THE TIME STEP
              IF ((H%R(NUBO1).GT.EPS_FV).AND.
     &            (H%R(NUBO2).GT.EPS_FV)) THEN
                SAUX(NUBO1) = SAUX(NUBO1) + AUX*HTT/H%R(NUBO1)
                SAUX(NUBO2) = SAUX(NUBO2) + AUX*HTT/H%R(NUBO2)
              ELSE
                SAUX(NUBO1) = SAUX(NUBO1) + AUX
                SAUX(NUBO2) = SAUX(NUBO2) + AUX
              ENDIF
!
              ENDIF ! WET CELL
            ENDIF
          ENDDO
        ENDDO
!
!-----------------------------------------------------------------------
!
!     RECONSTRUCTED TWO POINT FLUX SCHEME (OPTION 2)
!     **********************************************
!
      ELSEIF(OPTRTPF.EQ.2) THEN ! OPT FOR RTPF SCHEME
!
!       GRADIENTS COMPUTATION
        CALL OPP_GRD(VARD,OPP_DJX1,OPP_DJY1,OPP_DJX2,OPP_DJY2,
     &               IKLE,ELTSEG,MESH%ORISEG%I,NUBO,DPX,DPY)
!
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
              RNN = VNOCL(3,NSG)
!
!             DIFFUSION ONLY ON WET CELLS
              IF (((H%R(NUBO1).GT.EPS_FV).AND.
     &             (H%R(NUBO2).GT.EPS_FV)).OR.
     &             (DRYNEU.EQV..FALSE.)) THEN
!
              IF(IFABOR(IEL,I).EQ.-1.OR. IFABOR(IEL,I).EQ. 0) THEN
!               BOUNDARY EDGE, STANDARD TWO POINT FLUX
!               --------------------------------------
                XIP = X(NUBO1)
                YIP = Y(NUBO1)
                XJP = X(NUBO2)
                YJP = Y(NUBO2)
                GRDREC = 0.D0
!
              ELSE
!               RECONSTRUCTED TWO POINT FLUX
!               ----------------------------
!
!               COORDONATES OF FV CELL INTERFACE POINTS (A,B)
                XA = COORD_G(NSG,1)
                YA = COORD_G(NSG,2)
                XB = COORD_G(NSG,3)
                YB = COORD_G(NSG,4)

!               COORDONATES OF FLUX IMPOSITION M (BETWEEN A AND B)
!               INTERSECTION OF IJ AND AB
                CALL INTERSECT_SEG(X(NUBO1),Y(NUBO1),
     &                                X(NUBO2),Y(NUBO2),
     &                                XA,YA,XB,YB,XM,YM)

!               COORDONATES OF TRIANGLES OPOSITE POINTS
!               (POINTS E AND F OF IJE AND IJF TRIANGLES)
                XF = COORD_S(NSG,1)
                YF = COORD_S(NSG,2)
                XE = COORD_S(NSG,3)
                YE = COORD_S(NSG,4)

!               COMPUTE COEF OF LINE (D)
                AD = XB-XA
                BD = YB-YA
                CD = -AD*XM-BD*YM

                IF(BD.EQ.0.D0) THEN
                  XM0 = XM
                  YM0 = YM + DM
                ELSE IF(AD.EQ.0.D0) THEN
                  XM0 = XM + DM
                  YM0 = YM
                ELSE
                  XM0 = XM + DM
                  YM0 = (-AD*XM0-CD)/BD
                ENDIF

!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               COMPUTE INTERSECTION OF LINE (DM)
!               WITH JE OR JF -> JP
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                ! INTERSECTION OF (DM) AND JE
                CALL INTERSECT_SEG(X(NUBO2),Y(NUBO2),XE,YE,
     &                                XM,YM,XM0,YM0,XTEMP1,YTEMP1)

                ! INTERSECTION OF (DM) AND JF
                CALL INTERSECT_SEG(X(NUBO2),Y(NUBO2),XF,YF,
     &                                XM,YM,XM0,YM0,XTEMP2,YTEMP2)
!
                ! INTERSECT POINT CLOSEST TO M
                DIST1 = SQRT((XTEMP1-XM)**2 + (YTEMP1-YM)**2)
                DIST2 = SQRT((XTEMP2-XM)**2 + (YTEMP2-YM)**2)
!
                IF (DIST1.LE.DIST2) THEN
                  XJP = XTEMP1
                  YJP = YTEMP1
                ELSE
                  XJP = XTEMP2
                  YJP = YTEMP2
                ENDIF
!
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               COMPUTE INTERSECTION OF LINE (DM)
!               WITH IE OR IF -> IP
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                ! INTERSECTION OF (DM) AND IE
                CALL INTERSECT_SEG(X(NUBO1),Y(NUBO1),XE,YE,
     &                                XM,YM,XM0,YM0,XTEMP1,YTEMP1)
!
                ! INTERSECTION OF (DM) AND IF
                CALL INTERSECT_SEG(X(NUBO1),Y(NUBO1),XF,YF,
     &                                XM,YM,XM0,YM0,XTEMP2,YTEMP2)

                ! INTERSECT POINT CLOSEST TO M
                DIST1 = SQRT((XTEMP1-XM)**2 + (YTEMP1-YM)**2)
                DIST2 = SQRT((XTEMP2-XM)**2 + (YTEMP2-YM)**2)
!
                IF (DIST1.LE.DIST2) THEN
                  XIP = XTEMP1
                  YIP = YTEMP1
                ELSE
                  XIP = XTEMP2
                  YIP = YTEMP2
                ENDIF
!
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               RECONSTRUCTIONS WITH VAR GRADIENTS
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                IF (OPTGRD.EQ.1) THEN
                  GRDREC = OPP_DJX2(NSG)*(XJP-X(NUBO2))
     &                   + OPP_DJY2(NSG)*(YJP-Y(NUBO2))
     &                   - OPP_DJX1(NSG)*(XIP-X(NUBO1))
     &                   - OPP_DJY1(NSG)*(YIP-Y(NUBO1))
                ELSE IF (OPTGRD.EQ.2) THEN
                  GRDREC = DEMI*(OPP_DJX2(NSG)+OPP_DJX1(NSG))
     &                         *(XJP-X(NUBO2)-(XIP-X(NUBO1)))
     &                    +DEMI*(OPP_DJY2(NSG)+OPP_DJY1(NSG))
     &                         *(YJP-Y(NUBO2)-(YIP-Y(NUBO1)))
                ENDIF
              ENDIF
!
!             COMPUTES THE DIFFUSION FLUX
              DIST = SQRT((XJP-XIP)**2 + (YJP-YIP)**2)
              VISCTT = (VISC(NUBO2)+VISC(NUBO1))/2.D0
              AUX = VISCTT*RNN/DIST
              HTT = (H%R(NUBO2)+H%R(NUBO1))/2.D0
!
              IF(NCSIZE.GT.1)THEN
                IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                  AUX = DEMI*AUX
                ENDIF
              ENDIF
!
              CE(NUBO1) = CE(NUBO1) + TMPF(NUBO1)*AUX*HTT*
     &                    (VARD(NUBO2)-VARD(NUBO1)+GRDREC)
              CE(NUBO2) = CE(NUBO2) + TMPF(NUBO2)*AUX*HTT*
     &                    (VARD(NUBO1)-VARD(NUBO2)-GRDREC)
!
!             FOR LIMITATION OF THE TIME STEP
              IF ((H%R(NUBO1).GT.EPS_FV).AND.
     &            (H%R(NUBO2).GT.EPS_FV)) THEN
                SAUX(NUBO1) = SAUX(NUBO1) + AUX*HTT/H%R(NUBO1)
                SAUX(NUBO2) = SAUX(NUBO2) + AUX*HTT/H%R(NUBO2)
              ELSE
                SAUX(NUBO1) = SAUX(NUBO1) + AUX
                SAUX(NUBO2) = SAUX(NUBO2) + AUX
              ENDIF
!
              ENDIF ! WET CELL
            ENDIF
          ENDDO
        ENDDO
!
!-----------------------------------------------------------------------
!
      ENDIF ! OPT FOR RTPF SCHEME
      ELSE
        WRITE(LU,*)'MODEL FOR DIFFUSION',MVIS
        WRITE(LU,*)'NOT IMPLEMENTED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!
!     BOUNDARY CONDITIONS (WEAK)
      IF(BNDTYP.EQ.1)THEN
        IF(NPTFR.GT.0)THEN ! FOR PARALLEL CASES
        DO K=1,NPTFR
          IS=MESH%NBOR%I(K)
!
!         IF DIRICHLET
          IF(LIVAR(K).EQ.KDIR) THEN
            VNX=MESH%XNEBOR%R(K+NPTFR)
            VNY=MESH%YNEBOR%R(K+NPTFR)
            VNL(K)=SQRT(VNX**2+VNY**2)
!  
            AUX = VISC(K)*VNL(K)/(SQRT(V2DPAR%R(IS))*RELAX)
            CE(IS) = CE(IS) + AUX*H%R(IS)*(VBORD(K)-VARD(IS))
!           FOR LIMITATION OF THE TIME STEP
            SAUX(IS) = SAUX(IS) + AUX
          ENDIF
!         IF NEUMANN -> NULL FLUX, NO UPDATE NEEDED
!
        ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
!     LIMITATION OF THE TIME STEP
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(SAUX,SAUX,SAUX,NPOIN,1,2,1,MESH)
      ENDIF
      DO I=1,NPOIN
        DTD = FWTD*V2DPAR%R(I)/MAX(SAUX(I), EPS_DTD)
        DT = MIN(DT, DTD)
      ENDDO
!     FOR PARALLELISM
      IF(NCSIZE.GT.1) DT=P_MIN(DT)
!
!     GRAPHIC PRINTOUT ADAPTATION
      THEEND =.FALSE.
      LEO    =.FALSE.
      IF((TMAX-AT).LE.DT)THEEND=.TRUE. !LAST TIME STEP
!     ADAPT DT TO TAKE INTO ACCOUNT GRAPHIC OUTPUT
      IS=CEILING(AT/GPRDTIME)
      RESTE=IS*GPRDTIME-AT
!
      IF(THEEND.OR.
     &  (RESTE.LE.DT.AND.
     &   RESTE.GT.EPSILON(RESTE).AND.LT.GT.PTINIG))THEN
!         HERE THERE IS GRAPHICAL OUTPUT
        LEO = .TRUE.
        DT=MIN(RESTE,DT)
      ENDIF

!     FOR PARALLELILSM
      IF(NCSIZE.GT.1)THEN                 ! NPON,NPLAN,ICOM,IAN
        CALL PARCOM2(CE,CE,CE,NPOIN,1,2,1,MESH )
      ENDIF
!
!-----------------------------------------------------------------------
!
      RETURN
      END
!
!-----------------------------------------------------------------------
!
      SUBROUTINE  INTERSECT_SEG
!
     &( X_A1,Y_A1,X_A2,Y_A2,  X_B1,Y_B1,X_B2,Y_B2,  X_S,Y_S )
!
      IMPLICIT NONE
!
      DOUBLE PRECISION,INTENT(IN)  :: X_A1,Y_A1, X_A2,Y_A2 ! POINTS: A1,A2
      DOUBLE PRECISION,INTENT(IN)  :: X_B1,Y_B1, X_B2,Y_B2 ! POINTS: B1,B2
      DOUBLE PRECISION,INTENT(OUT) :: X_S,Y_S              ! POINT:  S  

      DOUBLE PRECISION::  AAX, AAy, AAC ! EQUATION COEFFICIENTS A1A2
      DOUBLE PRECISION::  BBX, BBy, BBC ! EQUATION COEFFICIENTS B1B2
!
!       \       /
!        \     * A2  WE HAVE TWO LINES EACH GIVEN BY TWO POINTS
!      B2 *   /      BUT WE NEED THE EQUATION OF A LINE IN
!          \ /       GENERAL (OR STANDARD) FORM WHICH IS   "A*X+B*Y=C"
!           S        THUS WE CALCULATE THE COEFFICIENTS    "A   B   C"
!          / \
!         /   \
!     A1 *     \
!       /       * B1
!      /         \
!
      AAX = Y_A1 - Y_A2           ! COEFFICIENT  "A" OF LINE A1A2
      AAY = X_A2 - X_A1           ! COEFFICIENT  "B" OF LINE A1A2
      AAC = X_A2*Y_A1 - X_A1*Y_A2 ! COEFFICIENT  "C" OF LINE A1A2
!
      BBX = Y_B1 - Y_B2           ! COEFFICIENT  "A" OF LINE B1B2
      BBY = X_B2 - X_B1           ! COEFFICIENT  "B" OF LINE B1B2
      BBC = X_B2*Y_B1 - X_B1*Y_B2 ! COEFFICIENT  "C" OF LINE B1B2
!
      CALL INTERSECT( AAX,AAY,AAC, BBX,BBY,BBC, X_S,Y_S )

      RETURN

      END SUBROUTINE INTERSECT_SEG
!
!-----------------------------------------------------------------------
!
      SUBROUTINE  INTERSECT
!
     &( AAX,AAY,AAC, BBX,BBY,BBC, X_S,Y_S )
!
      IMPLICIT NONE
!
      DOUBLE PRECISION,INTENT(IN)  :: AAX, AAY, AAC
      DOUBLE PRECISION,INTENT(IN)  :: BBX, BBY, BBC
      DOUBLE PRECISION,INTENT(OUT) :: X_S,Y_S  ! POINT:  S
      DOUBLE PRECISION::  DD, DX, DY           ! DETERMINANTS
!
!     WE WRITE THE SYSTEM OF EQUATIONS
!     AAX + AAY = AAC   
!     BBX + BBY = BBC
!     DETERMINANT DD: |AAX AAY|  DX: |AAC AAY|  DY: |AAX AAC|
!                     |BBX BBY|      |BBC BBY|      |BBX BBC|
!
      DD = AAX*BBY - AAY*BBX
      DX = AAC*BBY - AAY*BBC
      DY = AAX*BBC - AAC*BBX

      IF (DD .EQ. 0.D0) THEN
        WRITE(*,*) "ABORT INTERSECTION: COLINEAR SEGMENTS"
        CALL PLANTE(1)
      ENDIF
!
      X_S = DX / DD ! X COORDONATE OF INTERSECTION  S
      Y_S = DY / DD ! Y COORDONATE OF INTERSECTION  S
!
      RETURN

      END SUBROUTINE INTERSECT
!
!-----------------------------------------------------------------------
