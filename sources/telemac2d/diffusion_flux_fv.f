!                   ****************************
                    SUBROUTINE DIFFUSION_FLUX_FV
!                   ****************************
!
     &(IKLE,VAR,DPX,DPY,CE,VNOCL,ELTSEG,NUBO,IFABOR,DT,LEO,GPRDTIME,
     & MVIS,PROPNU,COORD_G,COORD_S)
!
!***********************************************************************
! TELEMAC2D   V6P1                                   21/08/2010
!***********************************************************************
!
!brief    COMPUTES THE DIFFUSION TERMS.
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
     &                                 V2DPAR,EPS_FV,NSEG,
     &                                 X,Y,AT,LT,PTINIG,TMAX,CFLWTD,H
      USE INTERFACE_PARALLEL, ONLY : P_MIN
      USE INTERFACE_TELEMAC2D, EX_DIFFUSION_FLUX_FV => DIFFUSION_FLUX_FV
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
      DOUBLE PRECISION, INTENT(INOUT) :: CE(NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: DT
      DOUBLE PRECISION, INTENT(IN)    :: COORD_G(NSEG,4),COORD_S(NSEG,4)
      DOUBLE PRECISION, INTENT(IN)    :: DPX(3,NELEM),DPY(3,NELEM)
      DOUBLE PRECISION, INTENT(IN)    :: VNOCL(3,NSEG)
      DOUBLE PRECISION, INTENT(IN)    :: VAR(NPOIN)
      DOUBLE PRECISION, INTENT(IN)    :: PROPNU
      DOUBLE PRECISION, INTENT(INOUT) :: GPRDTIME
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      LOGICAL YESNO(NSEG),THEEND
      INTEGER IS,JT,NUBO1,NUBO2,NUBO3,IEL,I,NSG
      DOUBLE PRECISION AIRJ,UA1,UA2,UA3,AIS,HTT,AUX
      DOUBLE PRECISION PROD_SCAL,RNN,DIST,DEMI,DTD,RESTE
      DOUBLE PRECISION SAUX(NPOIN),DJX,DJY,DIS1,DIS2,DIS3
      DOUBLE PRECISION XIP,XJP,YIP,YJP,VAR_IP,VAR_JP
      DOUBLE PRECISION XA,YA,XB,YB,XM,YM,XE,YE,XF,YF,AD,BD,CD
      DOUBLE PRECISION XTEMP1,YTEMP1,XTEMP2,YTEMP2,DIST1,DIST2
      DOUBLE PRECISION ALPHAI,ALPHAJ,VARIPP,VARJPP,XM0,YM0
      DOUBLE PRECISION OPP_VAR1(NSEG),OPP_VAR2(NSEG)
      DOUBLE PRECISION, ALLOCATABLE :: TMP1(:), TMP2(:), TMP3(:)
!
      DOUBLE PRECISION, PARAMETER :: DM = 0.5D0
      LOGICAL, PARAMETER :: DEBUG = .FALSE.
!
      DEMI = 0.5D0
!
!     INITIALISES CE
      CALL OV('X=0     ',X=CE, DIM1=NPOIN)
      CALL OV('X=0     ',X=SAUX, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!     INRIA LEGACY SCHEME (FRESHKISS)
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
          AIRJ = MESH%SURFAC%R(JT)
!
!         COMPUTES THE GRADIENTS
          DJX = VAR(NUBO1)*DPX(1,JT)+VAR(NUBO2)*DPX(2,JT)+
     &                   VAR(NUBO3)*DPX(3,JT)! GRAD_X(U)|_Tk
          DJY = VAR(NUBO1)*DPY(1,JT)+VAR(NUBO2)*DPY(2,JT)+
     &                   VAR(NUBO3)*DPY(3,JT)! GRAD_Y(U)|_Tk
!
!         COMPUTES THE DIFFUSION TERMS
          HTT = (H%R(NUBO1)+H%R(NUBO2)+H%R(NUBO3))/3.D0
          AUX = PROPNU*AIRJ*HTT
!
          CE(NUBO1)       = CE(NUBO1) -AUX*
     &    (DJX*DPX(1,JT)+DJY*DPY(1,JT))
          CE(NUBO2)       = CE(NUBO2) -AUX*
     &    (DJX*DPX(2,JT)+DJY*DPY(2,JT))
          CE(NUBO3)       = CE(NUBO3) -AUX*
     &    (DJX*DPX(3,JT)+DJY*DPY(3,JT))
!
!         FOR LIMITATION OF THE TIME STEP
          SAUX(NUBO1) = SAUX(NUBO1) + AUX/(HTT*AIRJ)
          SAUX(NUBO2) = SAUX(NUBO2) + AUX/(HTT*AIRJ)
          SAUX(NUBO3) = SAUX(NUBO3) + AUX/(HTT*AIRJ)
!
        ENDDO
!
!-----------------------------------------------------------------------
!     TWO POINT FLUX SCHEME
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
              DIST = SQRT((X(NUBO2)-X(NUBO1))**2 +
     &                    (Y(NUBO2)-Y(NUBO1))**2)
              AUX = PROPNU*RNN/DIST
!
              IF(NCSIZE.GT.1)THEN
                IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                  AUX = DEMI*AUX
                ENDIF
              ENDIF
!
              CE(NUBO1) = CE(NUBO1) + AUX*(H%R(NUBO2)*VAR(NUBO2)-
     &                                     H%R(NUBO1)*VAR(NUBO1))
              CE(NUBO2) = CE(NUBO2) + AUX*(H%R(NUBO1)*VAR(NUBO1)-
     &                                     H%R(NUBO2)*VAR(NUBO2))
!
!             FOR LIMITATION OF THE TIME STEP
              SAUX(NUBO1) = SAUX(NUBO1) + AUX
              SAUX(NUBO2) = SAUX(NUBO2) + AUX

            ENDIF
          ENDDO
        ENDDO

!-----------------------------------------------------------------------
!     ORTHOGONAL TWO POINT FLUX SCHEME (TODO)
      ELSEIF(MVIS.EQ.3) THEN
!
        CALL OPP_VAR(VAR,OPP_VAR1,OPP_VAR2,IKLE,ELTSEG,MESH%ORISEG%I,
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
              IF(IFABOR(IEL,I).EQ.-1.OR. IFABOR(IEL,I).EQ. 0) THEN
!               BOUNDARY EDGE, STANDARD TWO POINT FLUX
!               --------------------------------------
                XIP = X(NUBO1)
                YIP = Y(NUBO1)
                XJP = X(NUBO2)
                YJP = Y(NUBO2)
                VAR_IP = H%R(NUBO1)*VAR(NUBO1)
                VAR_JP = H%R(NUBO2)*VAR(NUBO2)
!
              ELSE
!               ORTHOGONAL TWO POINT FLUX
!               -------------------------
!
!               COORDONATES OF FV CELL INTERFACE POINTS (A,B)
                XA = COORD_G(NSG,1)
                YA = COORD_G(NSG,2)
                XB = COORD_G(NSG,3)
                YB = COORD_G(NSG,4)

!               COORDONATES OF FLUX IMPOSITION M (BETWEEN A AND B)
!               INTERSECTION OF IJ AND AB
                CALL INTERCECTION_SEG(X(NUBO1),Y(NUBO1),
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
!               WITH JE OR JF
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                ! TODO
                IF (DEBUG.EQV..TRUE.) THEN
                  WRITE(*,*) "======================="
                  WRITE(*,*) "DD = [",AD,",",BD,",",CD,"]"
                  WRITE(*,*) "I =[", X(NUBO1),",", Y(NUBO1), "]"
                  WRITE(*,*) "J =[", X(NUBO2),",", Y(NUBO2), "]"
                  WRITE(*,*) "A =[", XA,",", YA, "]"
                  WRITE(*,*) "B =[", XB,",", YB, "]"
                  WRITE(*,*) "E =[", XE,",", YE, "]"
                  WRITE(*,*) "F =[", XF,",", YF, "]"
                  WRITE(*,*) "M =[", XM,",", YM, "]"
                ENDIF

                ! INTERSECTION OF (DM) AND JE  
                CALL INTERCECTION_SEG(X(NUBO2),Y(NUBO2),XE,YE,
     &                                XM,YM,XM0,YM0,XTEMP1,YTEMP1)
!                CALL INTERSECTION(Y(NUBO2)-YE, XE-X(NUBO2),
!     &                            XE*Y(NUBO2)-X(NUBO2)*YE,
!     &                            AD,BD,CD,XTEMP1,YTEMP1)

                ! INTERSECTION OF (DM) AND JF
                CALL INTERCECTION_SEG(X(NUBO2),Y(NUBO2),XF,YF,
     &                                XM,YM,XM0,YM0,XTEMP2,YTEMP2)
!                CALL INTERSECTION(Y(NUBO2)-YF, XF-X(NUBO2),
!     &                            XF*Y(NUBO2)-X(NUBO2)*YF,
!     &                            AD,BD,CD,XTEMP2,YTEMP2)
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
                  VARJPP = OPP_VAR1(NSG)
                  ! TODO
                  IF (DEBUG.EQV..TRUE.) THEN
                    WRITE(*,*) "JP =[", XJP,",", YJP, "]"
                    WRITE(*,*) "ALPHAJ =[",ALPHAJ,"]"
                  ENDIF

                ELSE
                  XJP = XTEMP2
                  YJP = YTEMP2
                  ALPHAJ = SQRT((XJP-X(NUBO2))**2 + (YJP-Y(NUBO2))**2)
     &                   / SQRT((XF -X(NUBO2))**2 + (YF -Y(NUBO2))**2)
                  VARJPP = OPP_VAR2(NSG)
                  ! TODO
                  IF (DEBUG.EQV..TRUE.) THEN
                    WRITE(*,*) "JP =[", XJP,",", YJP, "]"
                    WRITE(*,*) "ALPHAJ =[",ALPHAJ,"]"
                  ENDIF

                ENDIF
!
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               COMPUTE INTERSECTION OF LINE (DM)
!               WITH IE OR IF
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                ! INTERSECTION OF (DM) AND IE
                CALL INTERCECTION_SEG(X(NUBO1),Y(NUBO1),XE,YE,
     &                                XM,YM,XM0,YM0,XTEMP1,YTEMP1)
!                CALL INTERSECTION(Y(NUBO1)-YE, XE-X(NUBO1),
!     &                            XE*Y(NUBO1)-X(NUBO1)*YE,
!     &                            AD,BD,CD,XTEMP1,YTEMP1)
!
               ! INTERSECTION OF (DM) AND IF
                CALL INTERCECTION_SEG(X(NUBO1),Y(NUBO1),XF,YF,
     &                                XM,YM,XM0,YM0,XTEMP2,YTEMP2)
!                CALL INTERSECTION(Y(NUBO1)-YF, XF-X(NUBO1),
!     &                            XF*Y(NUBO1)-X(NUBO1)*YF,
!     &                            AD,BD,CD,XTEMP2,YTEMP2)

                ! INTERSECT POINT CLOSEST TO M
                DIST1 = SQRT((XTEMP1-XM)**2 + (YTEMP1-YM)**2)
                DIST2 = SQRT((XTEMP2-XM)**2 + (YTEMP2-YM)**2)
!
                IF (DIST1.LE.DIST2) THEN
                  XIP = XTEMP1
                  YIP = YTEMP1
                  ALPHAI = SQRT((XIP-X(NUBO1))**2 + (YIP-Y(NUBO1))**2)
     &                   / SQRT((XE -X(NUBO1))**2 + (YE -Y(NUBO1))**2)
                  VARIPP = OPP_VAR1(NSG)
                  ! TODO
                  IF (DEBUG.EQV..TRUE.) THEN
                    WRITE(*,*) "IP =[", XIP,",", YIP, "]"
                    WRITE(*,*) "ALPHAI =[",ALPHAI,"]"
                  ENDIF

                ELSE
                  XIP = XTEMP2
                  YIP = YTEMP2
                  ALPHAI = SQRT((XIP-X(NUBO1))**2 + (YIP-Y(NUBO1))**2)
     &                   / SQRT((XF -X(NUBO1))**2 + (YF -Y(NUBO1))**2)
                  VARIPP = OPP_VAR2(NSG)
                  ! TODO
                  IF (DEBUG.EQV..TRUE.) THEN
                    WRITE(*,*) "IP =[", XIP,",", YIP, "]"
                    WRITE(*,*) "ALPHAI =[",ALPHAI,"]"
                  ENDIF
                ENDIF
!
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!               INTERPOLATE VAR ON IP AND JP POINTS
!               ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
                VARIPP = H%R(NUBO1)*VAR(NUBO1)
                VARJPP = H%R(NUBO2)*VAR(NUBO2)
!
                VAR_IP = ALPHAI*H%R(NUBO1)*VAR(NUBO1)
     &                 + (1.D0-ALPHAI)*VARIPP
                VAR_JP = ALPHAJ*H%R(NUBO2)*VAR(NUBO2)
     &                 + (1.D0-ALPHAJ)*VARJPP
!
              ENDIF
!
              DIST = SQRT((XJP-XIP)**2 + (YJP-YIP)**2)
              AUX = PROPNU*RNN/DIST

              IF(NCSIZE.GT.1)THEN
                IF(IFABOR(IEL,I).EQ.-2)THEN !THIS IS INTERFACE EDGE
                  AUX = DEMI*AUX
                ENDIF
              ENDIF
!
              CE(NUBO1) = CE(NUBO1) + AUX*(VAR_JP-VAR_IP)
              CE(NUBO2) = CE(NUBO2) + AUX*(VAR_IP-VAR_JP)
!
!             FOR LIMITATION OF THE TIME STEP
              SAUX(NUBO1) = SAUX(NUBO1) + AUX
              SAUX(NUBO2) = SAUX(NUBO2) + AUX
            ENDIF
          ENDDO
        ENDDO

      ELSE
        WRITE(LU,*)'MODEL FOR VELOCITY DIFFUSION',MVIS
        WRITE(LU,*)'NOT IMPLEMENTED'
        CALL PLANTE(1)
        STOP
      ENDIF
!
!-----------------------------------------------------------------------
!     LIMITATION OF THE TIME STEP
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(SAUX,SAUX,SAUX,NPOIN,1,2,1,MESH)
      ENDIF
      DO I=1,NPOIN
        DTD = CFLWTD*V2DPAR%R(I)/SAUX(I)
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
      SUBROUTINE  INTERCECTION_SEG
!
     &( xA1,yA1,xA2,yA2,  xB1,yB1,xB2,yB2,  xS,yS )
!
      IMPLICIT NONE
!
      DOUBLE PRECISION,INTENT(IN)  :: xA1,yA1, xA2,yA2 ! points: A1,A2
      DOUBLE PRECISION,INTENT(IN)  :: xB1,yB1, xB2,yB2 ! points: B1,B2
      DOUBLE PRECISION,INTENT(OUT) :: xS,yS            ! point:  S  (intesection)

      DOUBLE PRECISION::  AAx, AAy, AAC ! equation coefficients   A1A2
      DOUBLE PRECISION::  BBx, BBy, BBC ! equBtion coefficients   B1B2
!
      !       \       /
      !        \     * A2    we have two lines each given by two points
      !      B2 *   /        but we need the equation of a line in
      !          \ /         general (or standard) form which is   "Ax + By = C"
      !           S          thus we calculate the coefficients    "A    B    C"
      !          / \
      !         /   \
      !     A1 *     \
      !       /       * B1
      !      /         \
!
      AAx = yA1 - yA2             ! coefficient  "A" of line A1A2
      AAy = xA2 - xA1             ! coefficient  "B" of line A1A2
      AAC = xA2*yA1 - xA1*yA2     ! coefficient  "C" of line A1A2
!
      BBx = yB1 - yB2             ! coefficient  "A" of line B1B2
      BBy = xB2 - xB1             ! coefficient  "B" of line B1B2
      BBC = xB2*yB1 - xB1*yB2     ! coefficient  "C" of line B1B2
!
      CALL INTERSECTION( AAx,AAy,AAC, BBx,BBy,BBC, xS,yS )

      RETURN

      END SUBROUTINE INTERCECTION_SEG
!
!-----------------------------------------------------------------------
!
      SUBROUTINE  INTERSECTION
!
     &( AAx,AAy,AAC, BBx,BBy,BBC, xS,yS )
!
      IMPLICIT NONE
!
      DOUBLE PRECISION,INTENT(IN)  :: AAx, AAy, AAC
      DOUBLE PRECISION,INTENT(IN)  :: BBx, BBy, BBC
      DOUBLE PRECISION,INTENT(OUT) :: xS,yS  ! point:  S  (intesection)
      DOUBLE PRECISION::  DD, Dx, Dy         ! determinants
!
      ! we write the system of equations
      ! AAx + AAy = AAC   determinant DD: |AAx AAy|  Dx: |AAC AAy|  Dy: |AAx AAC|
      ! BBx + BBy = BBC                   |BBx BBy|      |BBC BBy|      |BBx BBC|
      DD = AAx*BBy - AAy*BBx
      Dx = AAC*BBy - AAy*BBC
      Dy = AAx*BBC - AAC*BBx

      IF (DD .EQ. 0.D0) THEN
        WRITE(*,*) "ABORT INTERSECTION: COLINEAR SEGMENTS"
        CALL PLANTE(1)
      ENDIF
!
      xS = Dx / DD    ! x coordinate of intersection  S
      yS = Dy / DD    ! y coordinate of intersection  S
!
      RETURN

      END SUBROUTINE INTERSECTION
!
!-----------------------------------------------------------------------
