!> @brief ADDS THE DRAG FORCE OF FINE GRIDS IN THE MOMENTUM EQUATION.
!!
!! @param[in,out] FUDRAG         DRAG FORCE ALONG X
!! @param[in,out] FVDRAG         DRAG FORCE ALONG X
!! @details
!!  FU IS THEN USED IN THE EQUATION AS FOLLOWS :
!!
!!  DU/DT + U GRAD(U) = - G * GRAD(FREE SURFACE) +..... + FU_IMP * U
!!
!!  AND THE TERM FU_IMP * U IS TREATED IMPLICITLY.
      SUBROUTINE GRID_HEADLOSSES
     &(FUDRAG,FVDRAG)
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY: X, Y, XGRID, YGRID, PTS_GRD,
     &  PROFBAR, ANGGRD, HAUGRD, NBAR, LRGBAR, AT, MESH,NELEM,UN,VN,
     &  T1, S, NGRID, LONGGRD, IUPGRD, HN, FU, IKLE, NPOIN, LT,
     &  NELMAX, FMLGRD, VERTIC, LISPRD, T2DGRO, TITCAS, LNG, T2D_FILES,
     &  CTSHGRD, DIAMSP, BEXTSP, NUMSPC, IDWNGRD, GRAV, ZF, AUTOANG
      
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM, P_MAX, P_MIN
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: FUDRAG,FVDRAG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM, I, IGRD
      DOUBLE PRECISION UNORM, AIRE, SOM, U_UP, V_UP, ANGLE, SCAL, TX, TY
      DOUBLE PRECISION U_AM, V_AM, U_DWN, V_DWN
      LOGICAL, SAVE :: INIT_SORGRID = .TRUE.
      DOUBLE PRECISION COEFF_A, COEFF_C, K, PI, H_AM
      DOUBLE PRECISION UNORM_UP, H_UP, SL_UP, UNORM_DWN, H_DWN, SL_DWN
      DOUBLE PRECISION O_B, O_SP ,O_G, SPC_HOR_BAR, HEAD_DWN, HEAD_UP
      INTEGER N_SP_IM, NSORGRD
      LOGICAL USE_DOWN
!
!-----------------------------------------------------------------------
!
!     COMPUTES THE MASS INTEGRALS
!
      CALL VECTOR (T1,'=','MASBAS          ',UN%ELM,1.D0,
     &             S,S,S,S,S,S,MESH,.FALSE.,S)
!
!     INITIALISING FUDRAG, FVDRAG IF NOT DONE ALREADY BY DRAGFO
      IF(.NOT.VERTIC)THEN

        CALL OS('X=C     ',X=FUDRAG,C=0.D0)
        CALL OS('X=C     ',X=FVDRAG,C=0.D0)
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(FMLGRD.EQ.1)THEN
        PI = ATAN(1.D0) * 4.D0
        DO IGRD = 1,NGRID
!         COEFFICIENTS ACCORDING TO BAR PROFILE
          IF(PROFBAR(IGRD).EQ.'PH')THEN
!         HYDRODYNAMIC PROFILE
            COEFF_A = 1.7
            COEFF_C = 2.78
          ELSEIF(PROFBAR(IGRD).EQ.'PR')THEN
!           RECTANGULAR PROFILE
            COEFF_A = 2.89
            COEFF_C = 1.69
          ELSE
            WRITE(LU,*) 'PROBLEM WITH GRID NUMBER ',IGRD
            WRITE(LU,*) 'BAR PROFILE NOT IMPLEMENTED YET ',PROFBAR(IGRD)
            CALL PLANTE(1)
          ENDIF
!        
!         RETRIEVING UPSTREAM VALUES
!
          AIRE=0.D0
          UNORM_UP = 0.D0
          H_UP = 0.D0
          SL_UP = 0.D0
          H_DWN = 0.D0
          SL_DWN = 0.D0
          UNORM_DWN = 0.D0
          U_UP = 0.D0
          V_UP = 0.D0
          U_DWN = 0.D0
          V_DWN = 0.D0
          U_AM = 0.D0
          V_AM = 0.D0

          IF(IUPGRD%I(IGRD).GT.0)THEN
            UNORM_UP = SQRT(UN%R(IUPGRD%I(IGRD))**2+
     &                     VN%R(IUPGRD%I(IGRD))**2)
            !U_UP = UN%R(IUPGRD%I(IGRD))
            !V_UP = VN%R(IUPGRD%I(IGRD))
            H_UP = HN%R(IUPGRD%I(IGRD))
            SL_UP = ZF%R(IUPGRD%I(IGRD)) + H_UP
          ENDIF
          IF(IDWNGRD%I(IGRD).GT.0)THEN
            UNORM_DWN = SQRT(UN%R(IDWNGRD%I(IGRD))**2+
     &                     VN%R(IDWNGRD%I(IGRD))**2)
            H_DWN = HN%R(IDWNGRD%I(IGRD))
            SL_DWN = ZF%R(IDWNGRD%I(IGRD)) + H_DWN
            !U_DWN = UN%R(IDWNGRD%I(IGRD))
            !V_DWN = VN%R(IDWNGRD%I(IGRD))
          ENDIF
          
          ! GATHERING PARALLEL VALUES
          UNORM_UP = P_MAX(UNORM_UP)
          H_UP = P_MAX(H_UP)
          UNORM_DWN = P_MAX(UNORM_DWN)
          H_DWN = P_MAX(H_DWN)
          SL_DWN = P_MAX(SL_DWN)
          SL_UP = P_MAX(SL_UP)
          
          ! COMPUTING HEAD UPSTREAM AND DOWNSTREAM
          HEAD_UP = UNORM_UP ** 2 / (2 * GRAV) + SL_UP
          HEAD_DWN = UNORM_DWN ** 2 / (2 * GRAV) + SL_DWN
          
          IF(HEAD_DWN.GT.HEAD_UP)THEN
            UNORM = UNORM_DWN
            !U_AM = U_DWN
            !V_AM = V_DWN
            H_AM = H_DWN
            USE_DOWN = .TRUE.
          ELSE
            UNORM = UNORM_UP
            !U_AM = U_UP
            !V_AM = V_UP
            H_AM = H_UP
            USE_DOWN = .FALSE.
          ENDIF

          ! LATERAL OBSTRUCTION OB
          O_B = (NBAR%I(IGRD) * LRGBAR%R(IGRD) + 2 * BEXTSP%R(IGRD)) /
     &           LONGGRD%R(IGRD)

          SPC_HOR_BAR = HAUGRD%R(IGRD) / (NUMSPC%I(IGRD) - 1)
          N_SP_IM = FLOOR(H_AM / SPC_HOR_BAR) + 1
          O_SP = (1 - O_B) * (N_SP_IM * DIAMSP%R(IGRD)) / (H_AM)
          O_G = O_B + O_SP
          
          ! ACCOUNTING FOR ADDITIONAL TRASH COEFFICIENT
          IF(CTSHGRD%R(IGRD).GT.0.D0) THEN
            IF(CTSHGRD%R(IGRD).GT.1.D0) THEN
              WRITE(LU,*) 'PROBLEM WITH TRASH COEFFICIENT ON GRID', IGRD
              WRITE(LU,*) 'TRASH COEFFICIENT SHOULD BE LOWER THAN 1'
              WRITE(LU,*) 'TRASH COEFFICIENT IS', CTSHGRD%R(IGRD)
              CALL PLANTE(1)
            ENDIF
            O_G = O_G + (1-O_G) * CTSHGRD%R(IGRD)
          ENDIF
          
          ANGLE = -999.D0
          ! AUTOMATIC CALCULATION OF GRID ANGLE WITH FLOW DIRECTION
          IF(AUTOANG%I(IGRD).GT.0)THEN
            ! ANGGRD CONTAINS ANGLE WITH X AXIS
            ! WE NEED ANGLE BETWEEN FLOW AND X AXIS
            ! TANGENTIAL VECTOR OF THE GRID
            TX = COS(PI/180 * ANGGRD%R(IGRD))
            TY = SIN(PI/180 * ANGGRD%R(IGRD))
            ! SCALAR PRODUCT BETWEEN VELOCITY AND TANGENTIAL VECTOR
            ! WRITE(LU,*) 'USE DOWN', USE_DOWN
            IF(USE_DOWN.AND.IDWNGRD%I(IGRD).GT.0)THEN
              U_AM = UN%R(IDWNGRD%I(IGRD))
              V_AM = VN%R(IDWNGRD%I(IGRD))
              SCAL = U_AM * TX + V_AM * TY
              ! ANGLE
              IF(UNORM.GT.1.D-6)THEN
                ANGLE = 180/PI * ACOS(SCAL/UNORM)
              ELSE
                ANGLE = ANGGRD%R(IGRD)
              ENDIF
              ! WRITE(LU,*) 'ANGLE DOWN', ANGLE
            ELSEIF((.NOT.USE_DOWN).AND.IUPGRD%I(IGRD).GT.0)THEN
              U_AM = UN%R(IUPGRD%I(IGRD))
              V_AM = VN%R(IUPGRD%I(IGRD))
              SCAL = U_AM * TX + V_AM * TY
              ! ANGLE
              IF(UNORM.GT.1.D-6)THEN
                ANGLE = 180/PI * ACOS(SCAL/UNORM)
              ELSE
                ANGLE = ANGGRD%R(IGRD)
              ENDIF
              ! WRITE(LU,*) 'ANGLE UP', ANGLE
            ENDIF
            ANGLE = P_MAX(ANGLE)
          ELSE
            ANGLE = ANGGRD%R(IGRD)
          ENDIF
          ! STAYING WITHIN VALIDITY RANGE OF LAB EXPERIMENT
          ANGLE = MIN(ANGLE, 90.D0)
          ANGLE = MAX(ANGLE, 30.D0)
          
          !FINAL COMPUTATION OF HEADLOSS COEFFICENT
          K = COEFF_A*((O_G/(1-O_G))**1.6)*(1+COEFF_C*
     &    ( ( (90-ANGLE) / 90)**2.35)*( (1-O_G) / O_G )**3)
        
          DO I=1,BIEF_NBPTS(11,MESH)
            IF(INPOLY(X(I),Y(I),XGRID(1:PTS_GRD(IGRD),IGRD),
     &           YGRID(1:PTS_GRD(IGRD),IGRD),PTS_GRD(IGRD))) THEN
              FUDRAG%R(I) = FUDRAG%R(I) - 
     &                      0.5D0 * K * UNORM * LONGGRD%R(IGRD)
              FVDRAG%R(I) = FVDRAG%R(I) - 
     &                      0.5D0 * K * UNORM * LONGGRD%R(IGRD)            
              AIRE = AIRE + T1%R(I)
            ENDIF
          ENDDO

          IF(NCSIZE.GT.1) AIRE=P_SUM(AIRE)
          IF(AIRE.GT.1.D-6) THEN
            SOM = 1.D0 / AIRE
          ELSE
            WRITE(LU,*) 'DRAGFO: AREA OF ZONE EQUAL TO ZERO'
            CALL PLANTE(1)
            STOP
          ENDIF
!
!     DIVIDING BY THE AREA
!
          CALL OS('X=CX    ',X=FUDRAG,C=SOM)
          CALL OS('X=CX    ',X=FVDRAG,C=SOM)
          
          IF(MOD(LT,LISPRD).EQ.0)THEN
            NSORGRD=T2D_FILES(T2DGRO)%LU
            IF((NCSIZE.GT.1 .AND. IPID.EQ.0).OR.(NCSIZE.LE.1))THEN
              IF (TRIM(T2D_FILES(T2DGRO)%NAME).NE.'')THEN
                IF (INIT_SORGRID) THEN
                  INIT_SORGRID=.FALSE.
                  ! IF((NCSIZE.GT.1 .AND. IPID.EQ.0).OR.(NCSIZE.LE.1))THEN
                  IF(LNG.EQ.LNG_FR) THEN
                    WRITE(NSORGRD,*) 'SORTIE GRILLES POUR ',
     &                                  TRIM(TITCAS),'"'
                  ELSEIF(LNG.EQ.LNG_EN) THEN
                    WRITE(NSORGRD,*) 'GRIDS OUTPUT FOR ',
     &                                    TRIM(TITCAS),'"'
                  ENDIF
                  WRITE(NSORGRD,*)
     &'TIME,NUM,NBAR,K,O_B,O_G,UP_V,UP_H,ANG,NSP'
                ELSE
                  WRITE(LU,*) 'WRITING IN OUTPUT GRID FILE'
                  WRITE(NSORGRD,1026) AT, IGRD, NBAR%I(IGRD), K, O_B, 
     &            O_G, UNORM, H_AM, ANGLE, N_SP_IM
                ENDIF
              ENDIF
            ENDIF
            WRITE(LU,*) 'GRID ',IGRD,' DISCHARGE COEFFICIENT OF ',
     &      K,' M3/S', 'LATERAL OBSTRUCTION OF', O_B,
     &      'GLOBAL OBSTRUCTION OF', O_G
            WRITE(LU,*) 'ANGLE WITH FLOW', ANGLE
            WRITE(LU,*) 'AIRE RETENUE', AIRE
          ENDIF
          
        ENDDO !NGRIDS
        
      ELSEIF(FMLGRD.EQ.0)THEN
        CALL USER_GRID_HEADLOSSES(FUDRAG, FVDRAG)
      ELSE
          WRITE(LU,*) 'POSSIBLE CHOICES FOR GRID FORMULA ARE 0 OR 1'
          WRITE(LU,*) '0: USER DEFINED IN USER_GRID_HEADLOSSES.f'
          WRITE(LU,*) 
     &       '1: RAYNAL/CHATELIER FORMULA IN GRID_HEADLOSSES.f'
          CALL PLANTE(1)
      ENDIF
1026  FORMAT(F8.1, 3X, 1I4, 3X, 1I5, 3X, 6(F7.2,3X),1I4)
!
!-----------------------------------------------------------------------
!
      RETURN
      END
