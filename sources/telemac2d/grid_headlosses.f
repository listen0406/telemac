!                   **************************
                    SUBROUTINE GRID_HEADLOSSES
!                   **************************
!
     &(FUDRAG,FVDRAG)
!
!***********************************************************************
! TELEMAC2D   V8P4
!***********************************************************************
!
!brief    ADDS THE DRAG FORCE OF VERTICAL STRUCTURES IN THE
!+                MOMENTUM EQUATION.
!code
!+  FU IS THEN USED IN THE EQUATION AS FOLLOWS :
!+
!+  DU/DT + U GRAD(U) = - G * GRAD(FREE SURFACE) +..... + FU_IMP * U
!+
!+  AND THE TERM FU_IMP * U IS TREATED IMPLICITLY.
!
!warning  USER SUBROUTINE
!
!history  J-M HERVOUET
!+        01/03/1990
!+        V5P2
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
!history  J,RIEHME (ADJOINTWARE)
!+        November 2016
!+        V7P2
!+   Replaced EXTERNAL statements to parallel functions / subroutines
!+   by the INTERFACE_PARALLEL
!
!history  C.-T. PHAM (LNHE)
!+        14/05/2022
!+        V8P4
!+   Creation of user subroutine from old DRAGFO subroutine to provide
!+   an example of implementation
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!| FUDRAG         |<--| DRAG FORCE ALONG X
!| FVDRAG         |<--| DRAG FORCE ALONG Y
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_TELEMAC2D, ONLY: X, Y, XGRID, YGRID, PTS_GRD,
     &  PROFBAR, ANGGRD, HAUGRD, NBAR, LRGBAR, AT, MESH,NELEM,UN,VN,
     &  T1, S, NGRID, LONGGRD, IUPGRD, HN, FU, IKLE, NPOIN, LT,
     &  NELMAX, FMLGRD, VERTIC, LISPRD, T2DGRO, TITCAS, LNG, T2D_FILES
      
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_PARALLEL, ONLY : P_SUM, P_MAX
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      TYPE(BIEF_OBJ), INTENT(INOUT) :: FUDRAG,FVDRAG
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER IELEM,I,I4,NSOM,DISCLIN,IGRD
      DOUBLE PRECISION UNORM,AIRE,SOM,XSOM(4),YSOM(4),X4,Y4
!     DOUBLE PRECISION, PARAMETER :: CD=1.56D0,DIAM=2.D0
      DOUBLE PRECISION, PARAMETER :: CD=1.34D0,DIAM=0.03D0
      DOUBLE PRECISION, PARAMETER :: D_sp=0.03,b_ext=0.015
      DOUBLE PRECISION, PARAMETER :: OBSTRU=0.58
      INTEGER, PARAMETER :: N=10, N_sp=3
      LOGICAL, SAVE :: FIRST_DRAG = .TRUE.
      LOGICAL, SAVE :: INIT_SORGRID = .TRUE.
      DOUBLE PRECISION COEFF_A, COEFF_C, K, PI
      DOUBLE PRECISION UNORM_UP, H_UP
!      INTEGER, SAVE :: I_PT_amont(1)
      DOUBLE PRECISION O_B,O_SP,O_G, SPC_HOR_BAR
      INTEGER N_sp_im,N_b,NSORGRD
!
!-----------------------------------------------------------------------
!
!     COMPUTES THE MASSE INTEGRALS
!
      CALL VECTOR (T1,'=','MASBAS          ',UN%ELM,1.D0,
     &             S,S,S,S,S,S,MESH,.FALSE.,S)
!
      ! INITIALISING FUDRAG, FVDRAG IF NOT DONE ALREADY BY DRAGFO
      IF(.NOT.VERTIC)THEN
        CALL CPSTVC(UN,FUDRAG)
        CALL CPSTVC(VN,FVDRAG)
        CALL OS('X=C     ',X=FUDRAG,C=0.D0)
        CALL OS('X=C     ',X=FVDRAG,C=0.D0)
      ENDIF
!
!-----------------------------------------------------------------------
!
      IF(FMLGRD.EQ.1)THEN
        NSOM = 4
        PI = ATAN(1.D0) * 4.D0
        DO IGRD = 1,NGRID
          ! Coefficients values according to bar profile
          IF(PROFBAR(IGRD).EQ.'PH')THEN
          ! Hydrodynamic Profile
            COEFF_A = 1.7
            COEFF_C = 2.78
          ELSEIF(PROFBAR(IGRD).EQ.'PR')THEN
          ! Ractangular Profile
            COEFF_A = 2.89
            COEFF_C = 1.69
          ELSE
            WRITE(LU,*) 'PROBLEM WITH GRID NUMBER ',IGRD
            WRITE(LU,*) 'BAR PROFILE NOT IMPLEMENTED YET ',PROFBAR(IGRD)
            CALL PLANTE(1)
          ENDIF
        
          ! RETRIEVING UPSTREAM VALUES
          AIRE=0.D0
          UNORM_UP = 0.D0
          H_UP = 0.D0
        
          IF(IUPGRD%I(IGRD).GT.0)THEN
            UNORM_UP = SQRT(UN%R(IUPGRD%I(IGRD))**2+
     &                     VN%R(IUPGRD%I(IGRD))**2)
            H_UP = HN%R(IUPGRD%I(IGRD))
          ENDIF
          UNORM_UP = P_MAX(UNORM_UP)
          H_UP = P_MAX(H_UP)
        
        
          ! Lateral obstruction Ob
          O_B = (NBAR%I(IGRD) * LRGBAR%R(IGRD) + 2 * b_ext) /
     &           LONGGRD%R(IGRD)

          SPC_HOR_BAR = HAUGRD%R(IGRD) / (N_sp - 1)
          N_SP_IM = FLOOR(H_UP / SPC_HOR_BAR) + 1
          O_SP = (1 - O_B) * (N_SP_IM * D_sp) / (H_UP)
          O_G = O_B + O_SP
          K = COEFF_A*((O_G/(1-O_G))**1.6)*(1+COEFF_C*
     &    ( ( (90-ANGGRD%R(IGRD)) / 90)**2.35)*( (1-O_G) / O_G )**3)
        
          DO I=1,BIEF_NBPTS(11,MESH)
            IF(INPOLY(X(I),Y(I),XGRID(1:PTS_GRD(IGRD),IGRD),
     &           YGRID(1:PTS_GRD(IGRD),IGRD),PTS_GRD(IGRD))) THEN
              !UNORM = SQRT(UN%R(I)**2+VN%R(I)**2)
              !WRITE(LU,*) 'COEFF K', K
              !FUDRAG%R(I) =  - 0.5D0 * N * DIAM * CD * UNORM
              !FVDRAG%R(I) =  - 0.5D0 * N * DIAM * CD * UNORM
              ! TEST formule grilles fines
              ! FUDRAG%R(I) = FUDRAG%R(I) - 0.5D0 * K * UNORM_amont * (1+COS(alpha_2))
              ! FVDRAG%R(I) = FVDRAG%R(I) - 0.5D0 * K * UNORM_amont * (1+SIN(alpha_2))
              
              FUDRAG%R(I) = FUDRAG%R(I) - 0.5D0 * K * UNORM_UP
              FVDRAG%R(I) = FVDRAG%R(I) - 0.5D0 * K * UNORM_UP
            
              !WRITE(LU,*) 'FX', FUDRAG%R(I)
              !WRITE(LU,*) 'FY', FVDRAG%R(I)
              !WRITE(LU,*) 'COS ALPHA2', COS(alpha_2)
              !WRITE(LU,*) 'SIN ALPHA2', SIN(alpha_2)

              AIRE = AIRE + T1%R(I)
            ENDIF
          ENDDO
          IF(NCSIZE.GT.0) AIRE=P_SUM(AIRE)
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
                    WRITE(NSORGRD,*) 'TITRE="SORTIE GRILLES POUR ',
     &                                  TRIM(TITCAS),'"'
                  ELSEIF(LNG.EQ.LNG_EN) THEN
                    WRITE(NSORGRD,*) 'TITLE="GRIDS OUTPUT FOR ',
     &                                    TRIM(TITCAS),'"'
                  ENDIF
                  WRITE(NSORGRD,*)
     &  'TIME,NUMGRID,COEFF,LAT OBSTR,GLOB OBSTR,UP_VEL,UP_H'
                ELSE
                  WRITE(LU,*) 'WRITING IN OUTPUT GRID FILE'
                  WRITE(NSORGRD,*) AT, IGRD, K, O_B, O_G, UNORM_UP, 
     &            H_UP
                ENDIF
              ENDIF
            ENDIF
            WRITE(LU,*) 'GRID ',IGRD,' DISCHARGE COEFFICIENT OF ',
     &      K,' M3/S', 'LATERAL OBSTRUCTION OF', O_B,
     &      'GLOBAL OBSTRUCTION OF', O_G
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
!
!-----------------------------------------------------------------------
!
      RETURN
      END
