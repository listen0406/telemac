!                    ***********************
                     SUBROUTINE SECOND_ORDER
!                    ***********************
!
     &(LT,NPOIN,NELMAX,NSEG,NU,NUBO,X,Y,AIRE,AIRS,CMI,JMI,ZF,DPX,DPY,
     & DSZ0,BETA,AIRST,T1,T2,T3,T4,T5,MESH,LOGFR,NBOR,NPTFR,KDIR,KNEU,
     & LIMPRO,NELEM,UA,DJX,DJY,DX,DY,IVIS,CVIS,CE,ELTSEG,CFL,DT,G,VNOCL,
     & XNEBOR,YNEBOR,IFABOR,CORR_I,CORR_J,CORR_HL,CORR_HR,CORR_UL,
     & CORR_UR,CORR_VL,CORR_VR,CORR_ZL,CORR_ZR,ILIMHZ,ILIMUV)
!
!***********************************************************************
! TELEMAC2D
!***********************************************************************
!
!>@brief  Computes the corrections of water depth, velocity, bottom and
!!        slope source term for spatial second order computation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param  [in]      AIRE       ELEMENT AREA
!>@param  [in]      AIRS       CELL AREA
!>@param  [in]      AIRST      AREA OF SUB-TRIANGLES
!>@param  [in,out]  BETA       EXTRAPOLATION COEFFICIENT FOR ORDRE 2
!>@param  [in,out]  CE         FLUX INCREMENT AT INTERFACES
!>@param  [in]      CFL        DESIRED COURANT NUMBER
!>@param  [in]      CMI        COORDINATES OF MIDDLE PONTS OF EDGES
!>@param  [in,out]  CORR_HL    2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in,out]  CORR_HR    2ND ORDER CORRECTION FOR WATER DEPTH
!>@param  [in,out]  CORR_I     2ND ORDER CORRECTION FOR SLOPE TERM
!>@param  [in,out]  CORR_J     2ND ORDER CORRECTION FOR SLOPE TERM
!>@param  [in,out]  CORR_UL    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_UR    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_VL    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_VR    2ND ORDER CORRECTION FOR VELOCITY
!>@param  [in,out]  CORR_ZL    2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in,out]  CORR_ZR    2ND ORDER CORRECTION FOR BOTTOM
!>@param  [in]      CVIS       COEFFICIENT OF TRACER DIFFUSION
!>@param  [in,out]  DJX        GRADIENT PER TRIANGLE
!>@param  [in,out]  DJY        GRADIENT PER TRIANGLE
!>@param  [in]      DT         TIME STEP
!>@param  [in,out]  DX         GRADIENTS AT NODES
!>@param  [in,out]  DY         GRADIENTS AT NODES
!>@param  [in]      DPX        GRADIENTS OF P1 BASE FUNCTIONS
!>@param  [in]      DPY        GRADIENTS OF P1 BASE FUNCTIONS
!>@param  [in,out]  DSZ0       VARIATION OF Z FOR ORDER 2
!>@param  [in]      ELTSEG     SEGMENT NUMBERS PER ELEMENT
!>@param  [in]      G          GRAVITY CONSTANT
!>@param  [in]      IFABOR     ELEMENTS BEHIND THE EDGES OF A TRIANGLE
!>@param  [in]      IVIS       OPTION FOR THE DIFFUSION OF VELOCITIES
!>@param  [in]      JMI        NUMBER OF THE TRIANGLE IN WHICH IS
!!                             LOCATED THE MIDPOINT OF THE INTERFACE
!>@param  [in]      KDIR       CONVENTION FOR DIRICHLET POINTS
!>@param  [in]      KNEU       CONVENTION NEUMANN POINTS
!>@param  [in]      LIMPRO     TYPES OF BOUNDARY CONDITION
!>@param  [in,out]  LOGFR      REFERENCE OF BOUNDARY NODES
!>@param  [in]      LT         NUMBER OF TIME STEP
!>@param  [in]      NBOR       GLOBAL INDICES FOR BORD NODES
!>@param  [in]      NELMAX     MAXIMUM NUMBER OF ELEMENTS
!>@param  [in]      NELEM      NUMBER OF ELEMENTS
!>@param  [in]      NPOIN      TOTAL NUMBER OF NODES
!>@param  [in]      NPTFR      TOTAL NUMBER OF BOUNDARY NODES
!>@param  [in]      NSEG       TOTAL NUMBER OF SEGMENTS
!>@param  [in]      NU         INDICES OF NODES FOR TRIANGLE
!>@param  [in]      NUBO       GLOBAL INDICES OF EDGE EXTREMITIES
!>@param  [in,out]  T1         WORKING TABLE
!>@param  [in,out]  T2         WORKING TABLE
!>@param  [in,out]  T3         WORKING TABLE
!>@param  [in,out]  T4         WORKING TABLE
!>@param  [in,out]  T5         WORKING TABLE
!>@param  [in,out]  UA         STATES VARIABLE 1:H 2:HU 3:HV
!>@param  [in]      VNOCL      NORMAL TO THE INTERFACE
!!                             (2 FIRS COMPOSANTES) AND
!!                             SEGMENT LENGTH (3RD COMPONENT)
!>@param  [in]      X          COORDINATES OF MESH NODES
!>@param  [in]      XNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      YNEBOR     NORMAL TO BOUNDARY POINTS
!>@param  [in]      Y          COORDINATES OF MESH NODES
!>@param  [in]      ZF         BED TOPOGRAPHY (BATHYMETRY)
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D , ONLY : DSH_FC,DSU_FC,DSV_FC,
     &                                    DSP_FC,DSM_FC,DSZ_FC,CORR_FC,
     &                                    DTLL_FC,GRADI_FC,GRADJ_FC,
     &                                    GRADIJ_FC,GRADJI_FC,DEJA_FC
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_DMIN
      USE INTERFACE_TELEMAC2D, EX_SECOND_ORDER => SECOND_ORDER
      USE BIEF_DEF
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      IMPLICIT NONE
!
      INTEGER, INTENT(IN) :: LT,NPOIN,NELMAX,NELEM,NSEG,NU(NELMAX,3)
      INTEGER, INTENT(IN) :: NUBO(2,NSEG),NBOR(NPTFR),NPTFR,KDIR,KNEU
      INTEGER, INTENT(IN) :: LIMPRO(NPTFR,6),IVIS,JMI(*)
      INTEGER, INTENT(IN) :: IFABOR(NELEM,3),ELTSEG(NELEM,3)
      INTEGER, INTENT(IN) :: ILIMHZ,ILIMUV
      INTEGER, INTENT(INOUT) :: LOGFR(*)
!
      DOUBLE PRECISION, INTENT(IN) :: X(NPOIN),Y(NPOIN),AIRE(NELEM)
      DOUBLE PRECISION, INTENT(IN) :: AIRS(NPOIN),CMI(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: ZF(NPOIN),DPX(3,NELMAX)
      DOUBLE PRECISION, INTENT(IN) :: DPY(3,NELMAX),AIRST(2,NSEG)
      DOUBLE PRECISION, INTENT(IN) :: CVIS,G
      DOUBLE PRECISION, INTENT(IN) :: VNOCL(3,NSEG),CFL
      DOUBLE PRECISION, INTENT(IN) :: XNEBOR(2*NPTFR),YNEBOR(2*NPTFR)
      DOUBLE PRECISION, INTENT(INOUT) :: DSZ0(2,NSEG),BETA,UA(3,NPOIN)
      DOUBLE PRECISION, INTENT(INOUT) :: T1(*),T2(*),T3(*),T4(*),T5(*)
      DOUBLE PRECISION, INTENT(INOUT) :: DJX(3,*),DJY(3,*)
      DOUBLE PRECISION, INTENT(INOUT) :: CE(NPOIN,3),CORR_I(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: DT,CORR_J(NSEG),DX(3,*),DY(3,*)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_HL(NSEG),CORR_HR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_UL(NSEG),CORR_UR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_VL(NSEG),CORR_VR(NSEG)
      DOUBLE PRECISION, INTENT(INOUT) :: CORR_ZL(NSEG),CORR_ZR(NSEG)
      TYPE(BIEF_MESH), INTENT(INOUT) :: MESH
!
      INTEGER ERR,I,IEL,IS,IVAR,J,K,NSG,NUBO1,NUBO2
      DOUBLE PRECISION AIX,AJX,AIY,AJY,DEMI,DSZ1,DSZ2,DTL,GRADI2
      DOUBLE PRECISION GRADIJ2,GRADJ2,GRADJI2,HI0,HJ0,PROD_SCAL
      DOUBLE PRECISION RA3,RNN,SIGMAX,UAS11,UAS12,UAS21,UAS22
      DOUBLE PRECISION UAS31,UAS32,UAS210,UAS220,UNORM,VNL,VNX
      DOUBLE PRECISION VNY,XNN,YNN,ZF1,ZF2,AMDS,AUX,AUX1,EPS,U,V
      DOUBLE PRECISION CORR_TMP
      LOGICAL, ALLOCATABLE ::   YESNO(:)
!
!      DOUBLE PRECISION EXLIM
!      EXTERNAL         EXLIM
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DEMI = 0.5D0
      EPS = 1.D-6
!
      IF(LT.EQ.1) THEN
        CALL GRADZ(NPOIN,NELMAX,NSEG,NU,NUBO,X,Y,AIRE,AIRS,CMI,
     &             JMI,ZF,DPX,DPY,DSZ0,BETA,AIRST,T1,T2,T3,T4,T5,
     &             MESH)
!        DEFINITION OF A REFERENCE TO DISTINGUISH INTERIOR
!        AND BOUNDARY NODES FOR TRACER ORDRE 2
!
        DO IS=1,NPOIN
          LOGFR(IS)=0
        ENDDO
!
        IF(NPTFR.GT.0)THEN !FOR PARALLLEL CASES
          DO K=1,NPTFR
            IS=NBOR(K)
            IF(LIMPRO(K,2).EQ.KDIR) LOGFR(IS)=1
            IF(LIMPRO(K,1).EQ.KDIR) LOGFR(IS)=3
            IF(LIMPRO(K,1).EQ.KNEU) LOGFR(IS)=2
          ENDDO
        ENDIF
      ENDIF
!
!-----------------------------------------------------------------------
!
      CE(:,1)=(/(0.D0,IS=1,NPOIN)/)
      CE(:,2)=(/(0.D0,IS=1,NPOIN)/)
      CE(:,3)=(/(0.D0,IS=1,NPOIN)/)
!
      CALL GRADNOD(NPOIN,NELEM,NU,AIRE,AIRS,
     &             UA,DPX,DPY,DJX,DJY,DX,DY,IVIS,CVIS,CE,ZF,MESH)
!
!-----------------------------------------------------------------------
!
      IF(.NOT.DEJA_FC) THEN
        ALLOCATE(DSH_FC(2,NSEG),STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(DSU_FC(2,NSEG),STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(DSV_FC(2,NSEG),STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(DSP_FC(NPOIN)    ,STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(DSM_FC(NPOIN)    ,STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(DSZ_FC(2,NSEG),STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(CORR_FC(NPOIN)   ,STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(DTLL_FC(NPOIN)   ,STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(GRADI_FC(3,NSEG),GRADJ_FC(3,NSEG),STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        ALLOCATE(GRADIJ_FC(3,NSEG),GRADJI_FC(3,NSEG),STAT=ERR)
        IF(ERR.NE.0) GO TO 1001
        GO TO 1002
1001    CONTINUE
        WRITE(LU,2000) ERR
2000    FORMAT(1X,'SECONDORDER ERROR DURING ALLOCATION OF MEMORY:',/,1X,
     &        'ERROR CODE: ',1I6)
        CALL PLANTE(1)
        STOP
1002    CONTINUE
        DEJA_FC=.TRUE.
      ENDIF
!
!
      ALLOCATE(YESNO(NSEG),STAT=ERR)
      RA3 = SQRT(1.5D0*G)
      IF(ERR.NE.0)THEN
        WRITE(LU,2000) ERR
        CALL PLANTE(1)
        STOP
      ENDIF
!
! INITIALIZATION OF YESNO
      DO I=1,NSEG
        YESNO(I)=.FALSE.
      ENDDO
!
!  2ND ORDER RECONSTRUCTION
!  ************************
!
!    INITIALIZATION
      DTLL_FC(:)=(/(1.D10,I=1,NPOIN)/)
      DSP_FC (:)=(/(0.D0,I=1,NPOIN)/)
      DSM_FC (:)=(/(0.D0,I=1,NPOIN)/)
      DSH_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      DSH_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      DSU_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      DSU_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      DSV_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      DSV_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      DSZ_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      DSZ_FC(2,:)=(/(0.D0,I=1,NSEG)/)
!GIVES ERROR WITH INTEL COMPILER IF WRITTEN LIKE THIS
!       CALL OV( 'X=C     ' ,X=DSH_FC(1,1:NSEG), C=0.D0, DIM1=NSEG)
!
!    INITIALIZATION  OF GRADIENTS
      GRADI_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      GRADI_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      GRADI_FC(3,:)=(/(0.D0,I=1,NSEG)/)
!
      GRADJ_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      GRADJ_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      GRADJ_FC(3,:)=(/(0.D0,I=1,NSEG)/)
!
      GRADIJ_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      GRADIJ_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      GRADIJ_FC(3,:)=(/(0.D0,I=1,NSEG)/)
!
      GRADJI_FC(1,:)=(/(0.D0,I=1,NSEG)/)
      GRADJI_FC(2,:)=(/(0.D0,I=1,NSEG)/)
      GRADJI_FC(3,:)=(/(0.D0,I=1,NSEG)/)
!
      DO IEL=1, NELEM
        DO I = 1,3
          IF(.NOT.YESNO(ELTSEG(IEL,I)))THEN
            NSG = ELTSEG(IEL,I)
!     RECUPERATE JMI
            J   = JMI(NSG) ! THIS THE TRIANGLE IN WHICH IS LOCATED CMI
            IF(NCSIZE.GT.1.AND.J.EQ.0)CYCLE  ! THAT MEANS CMI IS NOT LOCATED IN TRIANGLE J
!
!    RECUPERATE NODES OF THE EDGE WITH THE GOOD ORIENTATION
!     WITH RESPECT TO THE NORMAL
            NUBO1 = NUBO(1,NSG)
            NUBO2 = NUBO(2,NSG)
            PROD_SCAL= ((X(NUBO2)-X(NUBO1))*VNOCL(1,NSG)+
     &                  (Y(NUBO2)-Y(NUBO1))*VNOCL(2,NSG))
            IF(PROD_SCAL.LT.0.D0)THEN
              NUBO1 = NUBO(2,NSG)
              NUBO2 = NUBO(1,NSG)
            ENDIF
!
            ZF1        = ZF(NUBO1)
            ZF2        = ZF(NUBO2)
            IF(PROD_SCAL.LT.0.D0)THEN
              DSZ_FC(1,NSG) = DSZ0(2,NSG)
              DSZ_FC(2,NSG) = DSZ0(1,NSG)
            ELSE
              DSZ_FC(1,NSG) = DSZ0(1,NSG)
              DSZ_FC(2,NSG) = DSZ0(2,NSG)
            ENDIF
!
            HI0=UA(1,NUBO1)
            HJ0=UA(1,NUBO2)
!
!   FOR AN EDGE BEING RECOVERED, ONE WILL REMAIN 1ST ORDER
!
            IF(ZF1.GE. (HJ0+ZF2) .OR. ZF2.GE. (HI0+ZF1)
     &     .OR. 2.*ABS(DSZ_FC(1,NSG)).GE.HI0
     &     .OR. 2.*ABS(DSZ_FC(1,NSG)).GE.HJ0
     &     .OR. 2.*ABS(DSZ_FC(2,NSG)).GE.HI0
     &     .OR. 2.*ABS(DSZ_FC(2,NSG)).GE.HJ0)  THEN
!ra02/05/2013 FOR OPTIMIZATION
              YESNO(NSG)=.TRUE.
              CYCLE
!           DSH_FC(1,NSG) =0.D0
!           DSH_FC(2,NSG) =0.D0
!           DSU_FC(1,NSG) =0.D0
!           DSU_FC(2,NSG) =0.D0
!           DSV_FC(1,NSG) =0.D0
!           DSV_FC(2,NSG) =0.D0
!           DSZ_FC(1,NSG) =0.D0
!           DSZ_FC(2,NSG) =0.D0
            ELSE
!
              AIX = CMI(1,NSG)-X(NUBO1) ! THESE ARE COORDINATES OF
              AIY = CMI(2,NSG)-Y(NUBO1) !  VECTOR PM (EQ 5.1)
              AJX = CMI(1,NSG)-X(NUBO2) ! P: NUBO1 OR NUBO2
              AJY = CMI(2,NSG)-Y(NUBO2) ! M: CMI(NSG)
!
              DO IVAR=1,3
                GRADI_FC(IVAR,NSG) =
     &                 AIX*DX(IVAR,NUBO1)+AIY*DY(IVAR,NUBO1)!NODE GRADIENT (PM.GRADZ)
                GRADJ_FC(IVAR,NSG) =
     &                 AJX*DX(IVAR,NUBO2)+AJY*DY(IVAR,NUBO2)!eq 5.1 of audusse paper)
!
                GRADIJ_FC(IVAR,NSG) = AIX*DJX(IVAR,J) + AIY*DJY(IVAR,J)
                GRADJI_FC(IVAR,NSG) = AJX*DJX(IVAR,J) + AJY*DJY(IVAR,J)
              ENDDO
!
            ENDIF
            YESNO(NSG)=.TRUE.
          ENDIF
        ENDDO
      ENDDO
!
!    EXTRAPOLATES THE GRADIENTS AND USES OF SLOPE LIMITERS
!
!
! INITIALIZATION OF YESNO
      DO I=1,NSEG
        YESNO(I)=.FALSE.
      ENDDO
      DO IEL=1, NELEM
        DO I = 1,3
          IF(.NOT.YESNO(ELTSEG(IEL,I)))THEN
            NSG = ELTSEG(IEL,I)
!    RECUPERATE NODES OF THE EDGE WITH THE GOOD ORIENTATION
!     WITH RESPECT TO THE NORMAL
            NUBO1 = NUBO(1,NSG)
            NUBO2 = NUBO(2,NSG)
            PROD_SCAL= ((X(NUBO2)-X(NUBO1))*VNOCL(1,NSG)+
     &                  (Y(NUBO2)-Y(NUBO1))*VNOCL(2,NSG))
            IF(PROD_SCAL.LT.0.D0)THEN
              NUBO1 = NUBO(2,NSG)
              NUBO2 = NUBO(1,NSG)
            ENDIF
!
            ZF1        = ZF(NUBO1)
            ZF2        = ZF(NUBO2)
            IF(PROD_SCAL.LT.0.D0)THEN
              DSZ_FC(1,NSG) = DSZ0(2,NSG)
              DSZ_FC(2,NSG) = DSZ0(1,NSG)
            ELSE
              DSZ_FC(1,NSG) = DSZ0(1,NSG)
              DSZ_FC(2,NSG) = DSZ0(2,NSG)
            ENDIF
!
            HI0=UA(1,NUBO1)
            HJ0=UA(1,NUBO2)
!
!   FOR AN EDGE BEING RECOVERED, ONE WILL REMAIN 1ST ORDER
!
            IF(ZF1.GE. (HJ0+ZF2) .OR. ZF2.GE. (HI0+ZF1)
     &     .OR. 2.*ABS(DSZ_FC(1,NSG)).GE.HI0
     &     .OR. 2.*ABS(DSZ_FC(1,NSG)).GE.HJ0
     &     .OR. 2.*ABS(DSZ_FC(2,NSG)).GE.HI0
     &     .OR. 2.*ABS(DSZ_FC(2,NSG)).GE.HJ0)  THEN
!ra02/05/2013 FOR APTIMIZATION
              YESNO(NSG)=.TRUE.
              CYCLE
            ELSE
!
!     NORMALIZED UNIT NORMAL (VNOCL), RNN LENGTH OF LIJ
!
              XNN = VNOCL(1,NSG)
              YNN = VNOCL(2,NSG)
              RNN = VNOCL(3,NSG)
! ROTATION OF THE GRADIENTS
!
              GRADI2       = GRADI_FC(2,NSG)
              GRADI_FC(2,NSG) = XNN*GRADI2+YNN*GRADI_FC(3,NSG)
              GRADI_FC(3,NSG) =-YNN*GRADI2+XNN*GRADI_FC(3,NSG)
!
              GRADIJ2      = GRADIJ_FC(2,NSG)
              GRADIJ_FC(2,NSG)= XNN*GRADIJ2+YNN*GRADIJ_FC(3,NSG)
              GRADIJ_FC(3,NSG)=-YNN*GRADIJ2+XNN*GRADIJ_FC(3,NSG)
!
              GRADJ2       = GRADJ_FC(2,NSG)
              GRADJ_FC(2,NSG) = XNN*GRADJ2+YNN*GRADJ_FC(3,NSG)
              GRADJ_FC(3,NSG) =-YNN*GRADJ2+XNN*GRADJ_FC(3,NSG)
!
              GRADJI2      = GRADJI_FC(2,NSG)
              GRADJI_FC(2,NSG)= XNN*GRADJI2+YNN*GRADJI_FC(3,NSG)
              GRADJI_FC(3,NSG)=-YNN*GRADJI2+XNN*GRADJI_FC(3,NSG)
!
!   ONE REBUILDS H+Z, DSH_FC = VARIATION OF H+Z
!
              BETA=1.D0
!
              DSH_FC(1,NSG) =
     &          EXLIM(ILIMHZ,BETA,GRADI_FC(1,NSG),GRADIJ_FC(1,NSG))
              DSH_FC(2,NSG) =
     &          EXLIM(ILIMHZ,BETA,GRADJ_FC(1,NSG),GRADJI_FC(1,NSG))
!
              !   FOR PARALLELILSM
              IF(NCSIZE.GT.1.AND.IFABOR(IEL,I).EQ.-2)THEN ! THIS IS AN INTERFACE EDGE
                IF(DSH_FC(1,NSG).GE.0.D0) THEN
                  DSP_FC(NUBO1) =
     &                DSP_FC(NUBO1)+DEMI*AIRST(1,NSG)*DSH_FC(1,NSG) ! WE CONSIDER ONLY
                ELSE                                                  ! 0.5 AIRST
                  DSM_FC(NUBO1) = DSM_FC(NUBO1)
     &                            -DEMI*AIRST(1,NSG)*DSH_FC(1,NSG) ! PARCOM2 WILL ADD
                ENDIF                                                 ! CONTRIBUTIONS
                IF(DSH_FC(2,NSG).GE.0.D0) THEN
                  DSP_FC(NUBO2) =
     &                DSP_FC(NUBO2)+DEMI*AIRST(2,NSG)*DSH_FC(2,NSG)
                ELSE
                  DSM_FC(NUBO2) =
     &                DSM_FC(NUBO2)-DEMI*AIRST(2,NSG)*DSH_FC(2,NSG)
                ENDIF
              ELSE ! NO PARALLELILSM OR NO INTERFACE EDGE
                IF(DSH_FC(1,NSG).GE.0.D0) THEN
                  DSP_FC(NUBO1) = DSP_FC(NUBO1)
     &                + AIRST(1,NSG)*DSH_FC(1,NSG)
                ELSE
                  DSM_FC(NUBO1) = DSM_FC(NUBO1)
     &                - AIRST(1,NSG)*DSH_FC(1,NSG)
                ENDIF
                IF(DSH_FC(2,NSG).GE.0.D0) THEN
                  DSP_FC(NUBO2) = DSP_FC(NUBO2)
     &                + AIRST(2,NSG)*DSH_FC(2,NSG)
                ELSE
                  DSM_FC(NUBO2) = DSM_FC(NUBO2)
     &                - AIRST(2,NSG)*DSH_FC(2,NSG)
                ENDIF
              ENDIF
!
              BETA=0.3333D0 ! THESE ARE CHOICES OF INRIA 1/3 FOR
                            ! VELOCITIES AND 1 FOR H
!
              DSU_FC(1,NSG) =
     &          EXLIM(ILIMUV,BETA,GRADI_FC(2,NSG),GRADIJ_FC(2,NSG))
              DSU_FC(2,NSG) =
     &          EXLIM(ILIMUV,BETA,GRADJ_FC(2,NSG),GRADJI_FC(2,NSG))
!
              DSV_FC(1,NSG) =
     &          EXLIM(ILIMUV,BETA,GRADI_FC(3,NSG),GRADIJ_FC(3,NSG))
              DSV_FC(2,NSG) =
     &          EXLIM(ILIMUV,BETA,GRADJ_FC(3,NSG),GRADJI_FC(3,NSG))
!
            ENDIF
            YESNO(NSG)=.TRUE.
          ENDIF
        ENDDO
      ENDDO
      !  FOR PARALLELILSM
      IF(NCSIZE.GT.1)THEN
        CALL PARCOM2(DSP_FC,DSM_FC,DSM_FC,NPOIN,1,2,2,MESH)
      ENDIF
!
!  ONE CALCULATES THE CORRECTIONS TO ENSURE THE CONSERVATION OF H
!
      DO IS=1,NPOIN
        CORR_FC(IS) =  DSM_FC(IS) - DSP_FC(IS)
        AMDS =MAX(DSP_FC(IS),DSM_FC(IS))
        IF(AMDS.GT.0.D0) THEN
          CORR_FC(IS) = CORR_FC(IS)/AMDS
        ENDIF
      ENDDO
! IF ORDER 2 REINITIALIZATION OF YESNO
      DO I=1,NSEG
        YESNO(I)=.FALSE.
      ENDDO

      DO IEL=1, NELEM
        DO I = 1,3
          IF(.NOT.YESNO(ELTSEG(IEL,I)))THEN
            NSG = ELTSEG(IEL,I)
!
!    RECUPERATE NODES OF THE EDGE WITH THE GOOD ORIENTATION
!     WITH RESPECT TO THE NORMAL
            NUBO1 = NUBO(1,NSG)
            NUBO2 = NUBO(2,NSG)
            PROD_SCAL= ((X(NUBO2)-X(NUBO1))*VNOCL(1,NSG)+
     &                  (Y(NUBO2)-Y(NUBO1))*VNOCL(2,NSG))
            IF(PROD_SCAL.LT.0.D0)THEN
             NUBO1 = NUBO(2,NSG)
             NUBO2 = NUBO(1,NSG)
            ENDIF
!
            ZF1  = ZF(NUBO1)
            ZF2  = ZF(NUBO2)
            DSZ1 = 0.D0
            DSZ2 = 0.D0
!
            XNN  = VNOCL(1,NSG)
            YNN  = VNOCL(2,NSG)
            RNN  = VNOCL(3,NSG)
!
            UAS11 = UA(1,NUBO1)
            UAS12 = UA(1,NUBO2)
            IF (UAS11.GE.EPS) THEN
              UAS21 = UA(2,NUBO1)/UAS11
              UAS31 = UA(3,NUBO1)/UAS11
            ELSE
              UAS21 = 0.D0
              UAS31 = 0.D0
            ENDIF
            IF (UAS12.GE.EPS) THEN
              UAS22 = UA(2,NUBO2)/UAS12
              UAS32 = UA(3,NUBO2)/UAS12
            ELSE
              UAS22 = 0.D0
              UAS32 = 0.D0
            ENDIF
!
            HI0 = UAS11
            HJ0 = UAS12
!
! ROTATION
!
            UAS210 = UAS21
            UAS21  = XNN*UAS210+YNN*UAS31
            UAS31  =-YNN*UAS210+XNN*UAS31
!
            UAS220 = UAS22
            UAS22  = XNN*UAS220+YNN*UAS32
            UAS32  =-YNN*UAS220+XNN*UAS32
!
!    REBUILDING FOR 2ND ORDER
!    ***************************
!
!   FOR AN EDGE BEING RECOVERED, ONE REMAINS 1ST ORDER
!
            IF(ZF1.GE. (HJ0+ZF2) .OR. ZF2.GE. (HI0+ZF1)
     &     .OR. 2.*ABS(DSZ_FC(1,NSG)).GE.HI0
     &     .OR. 2.*ABS(DSZ_FC(1,NSG)).GE.HJ0
     &     .OR. 2.*ABS(DSZ_FC(2,NSG)).GE.HI0
     &     .OR. 2.*ABS(DSZ_FC(2,NSG)).GE.HJ0)  GOTO 1234
!
!
            CORR_HL(NSG) = DSH_FC(1,NSG) - DSZ_FC(1,NSG) +
     &        MIN(0.D0,CORR_FC(NUBO1))*MAX(0.D0,DSH_FC(1,NSG))+
     &        MAX(0.D0,CORR_FC(NUBO1))*MAX(0.D0,-DSH_FC(1,NSG))
            UAS11 = UAS11 + CORR_HL(NSG)
!
            CORR_UL(NSG) = DSU_FC(1,NSG)
            UAS21 = UAS21 + CORR_UL(NSG)
            CORR_VL(NSG) = DSV_FC(1,NSG)
            UAS31 = UAS31 + CORR_VL(NSG)
            DSZ1   = DSZ_FC(1,NSG)
            CORR_ZL(NSG) = DSZ1
!
            CORR_HR(NSG) = DSH_FC(2,NSG) - DSZ_FC(2,NSG) +
     &        MIN(0.D0,CORR_FC(NUBO2))*MAX(0.D0,DSH_FC(2,NSG))+
     &        MAX(0.D0,CORR_FC(NUBO2))*MAX(0.D0,-DSH_FC(2,NSG))
            UAS12 = UAS12 + CORR_HR(NSG)
!
            CORR_UR(NSG) = DSU_FC(2,NSG)
            UAS22 = UAS22 + CORR_UR(NSG)
            CORR_VR(NSG) = DSV_FC(2,NSG)
            UAS32 = UAS32 + CORR_VR(NSG)
            DSZ2   = DSZ_FC(2,NSG)
            CORR_ZR(NSG) = DSZ2
!
!    INVERSE ROTATION
!
            CORR_TMP = CORR_UL(NSG)
            CORR_UL(NSG) = XNN*CORR_TMP - YNN*CORR_VL(NSG)
            CORR_VL(NSG) = YNN*CORR_TMP + XNN*CORR_VL(NSG)
!
            CORR_TMP = CORR_UR(NSG)
            CORR_UR(NSG) = XNN*CORR_TMP - YNN*CORR_VR(NSG)
            CORR_VR(NSG) = YNN*CORR_TMP + XNN*CORR_VR(NSG)
!
!
            IF(UAS11.LE.0.D0) THEN
              UAS11 = 0.D0
              UAS21 = 0.D0
              UAS31 = 0.D0
            ENDIF
            IF(UAS12.LE.0.D0)  THEN
              UAS12 = 0.D0
              UAS22 = 0.D0
              UAS32 = 0.D0
            ENDIF
!
!
!    LIMITATION OF THE TIME STEP
!    ***************************
!
!
            SIGMAX=MAX( 1.D-2, RA3* SQRT(UAS11) + ABS(UAS21) )
            DTL    = CFL*AIRST(1,NSG)/(RNN*SIGMAX)
            DTLL_FC(NUBO1) = MIN (DTL,DTLL_FC(NUBO1))
            DT          = MIN(DT, DTL)
!
            SIGMAX=MAX( 1.D-2, RA3* SQRT(UAS12) + ABS(UAS22) )
            DTL    = CFL*AIRST(2,NSG)/(RNN*SIGMAX)
            DTLL_FC(NUBO2) = MIN (DTL,DTLL_FC(NUBO2))
            DT          = MIN(DT, DTL)
! PARALLEL: TAKE MIN DT OF ALL SUBDOMAINS
!          IF(NCSIZE.GT.1)DT = P_DMIN(DT) !WILL BE PLACED AT THE END (SEE BELOW)
!
!
1234        CONTINUE
!
            CORR_I(NSG)= - DEMI*RNN*(HI0+UAS11)*DSZ1
            CORR_J(NSG)= - DEMI*RNN*(HJ0+UAS12)*DSZ2
            YESNO(NSG)=.TRUE.
!
          ENDIF
        ENDDO
      ENDDO

      IF(NPTFR.GT.0)THEN  ! USEFUL FOR PARALLEL CASE
        DO K=1,NPTFR
          IS = NBOR(K)
          VNX= XNEBOR(K+NPTFR)
          VNY= YNEBOR(K+NPTFR)
          VNL= SQRT(VNX**2+VNY**2)
          IF(UA(1,IS).GE.EPS) THEN
            U = UA(2,IS)/UA(1,IS)
            V = UA(3,IS)/UA(1,IS)
          ELSE
            U = 0.D0
            V = 0.D0
          ENDIF
          SIGMAX= SQRT(UA(1,IS))
          UNORM=SQRT(U*U + V*V)
          SIGMAX=MAX( 1.D-2, RA3*SIGMAX +UNORM )
          DTL   = CFL*AIRS(IS)/(VNL*SIGMAX)
          AUX   = DTL/DTLL_FC(IS)
          AUX1  =AUX/(1.D0+AUX)
          DT    =MIN(DT, AUX1*DTLL_FC(IS))
        ENDDO
      ENDIF

!     FOR PARALLELISME
      IF(NCSIZE.GT.1) DT=P_DMIN(DT)
!
      DEALLOCATE(YESNO)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
