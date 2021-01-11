!                   ****************************
                    SUBROUTINE DIFFUSION_FLUX_FV
!                   ****************************
!
     &(IKLE,VAR,DPX,DPY,CE,VNOCL,ELTSEG,NUBO,IFABOR,DT,LEO,GPRDTIME,
     & MVIS,PROPNU)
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
      DOUBLE PRECISION, ALLOCATABLE :: TMP1(:), TMP2(:), TMP3(:)
!
      DEMI = 0.5D0
!
!     INITIALISES CE
      CALL OV('X=0     ',X=CE, DIM1=NPOIN)
      CALL OV('X=0     ',X=SAUX, DIM1=NPOIN)
!
!-----------------------------------------------------------------------
!     LEGACY SCHEME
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
!     TWO POINT FLUX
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

!     IMPROVED TWO POINT FLUX
      ELSEIF(MVIS.EQ.3) THEN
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
              ! TODO COMPUTE GOOD COORDINATES FOR IP AN JP NEW POINTS
              XIP = X(NUBO1)
              YIP = Y(NUBO1)
              XJP = X(NUBO2)
              YJP = Y(NUBO2)
!
              ! TODO INTERPOLATE VAR ON IP AND JP POINTS
              VAR_IP = H%R(NUBO1)*VAR(NUBO1)
              VAR_JP = H%R(NUBO2)*VAR(NUBO2)
!
              DIST = SQRT((XJP-XIP)**2 + (YJP-YIP)**2)
              AUX = PROPNU*RNN/DIST
!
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
