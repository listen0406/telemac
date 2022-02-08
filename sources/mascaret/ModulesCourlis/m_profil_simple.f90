MODULE M_PROFIL_SIMPLE
  USE M_PROFIL_UTILS
  !------------------------------
  IMPLICIT NONE
  !------------------------------
  TYPE PROFIL_SIMPLE_T
     CHARACTER(255) :: LIMIT ! limit of erosion
     REAL(DOUBLE), POINTER :: CV(:) ! volume of erosion/depot
     REAL(DOUBLE), POINTER :: DZ(:) ! thickness
     REAL(DOUBLE), POINTER :: HE(:), HD(:) ! height (E = erosion, D = deposition)
     REAL(DOUBLE), POINTER :: BE(:), BD(:) ! width
     REAL(DOUBLE), POINTER :: SE(:), SD(:) ! area
     REAL(DOUBLE), POINTER :: PE(:), PD(:) ! perimeter
     REAL(DOUBLE), POINTER :: XL(:,:) ! x-limit of erosion
     REAL(DOUBLE), POINTER :: YL(:,:) ! y-limit of erosion
     INTEGER, POINTER      :: IL(:,:), IE(:,:), ID(:,:) ! associated index of limit
  END TYPE PROFIL_SIMPLE_T
  !-----------------------
CONTAINS
  !------------------------------------
  SUBROUTINE INIT_PROFIL_SIMPLE(PROF_SIMP, &
       NOYAU, PROF_PAS, PROF_COORD, PROF_INIT)
    TYPE(PROFIL_SIMPLE_T), INTENT(OUT) :: PROF_SIMP
    INTEGER, INTENT(IN)                :: NOYAU
    REAL(DOUBLE), INTENT(IN)           :: PROF_PAS(:)
    TYPE(ARRAY_POINTER_T), INTENT(IN)  :: PROF_COORD(:)
    TYPE(PROFIL_PLAN_T), INTENT(IN)    :: PROF_INIT
    INTEGER :: MSG, UI, IPROF, IPOIN, NPOIN, IPAS, POS, IL, I1, I2
    CHARACTER(LEN=80) :: CHAINE, MOTCLE, NOMBIEF, NOMPROF
    REAL(DOUBLE) :: ABSCPROF, WL, W1, W2, XL, X1, X2, YL, Y1, Y2, &
         HE, HD, PAS, ZREF
    LOGICAL :: PRESENT
    !---------------------
    ALLOCATE( &
         PROF_SIMP%XL(NPROF,2), &
         PROF_SIMP%YL(NPROF,2), &
         PROF_SIMP%IL(NPROF,2), &
         STAT = MSG)
    IF(MSG /= 0) STOP "ERROR: CAN NOT ALLOCATE PROF_SIMP%XL"
    ! 1- read the file for limit of erosion
    CALL GET_FREE_UNIT(UI)
    OPEN(UNIT = UI, FILE = PROF_SIMP%LIMIT, ACTION = 'READ', &
         STATUS = 'OLD', POSITION = 'REWIND', IOSTAT = MSG)
    IF(MSG /= 0) STOP "ERROR: CAN NOT OPEN" // TRIM(PROF_SIMP%LIMIT)
    ! format: Profil Bief_1 Profil_1 x XG XD
    IPROF = 0 ! init
    LOOP_IPROF: DO WHILE (IPROF < NPROF .AND. MSG == 0)
       READ(UI, '(A)', IOSTAT = MSG) CHAINE
       DO WHILE (MSG == 0 .AND. INDEX(CHAINE, "#") == 1)
          READ(UI, '(A)', IOSTAT = MSG) CHAINE
       END DO
       ! check the present of the mot-cle "PROFIL", "Profil", "profil
       PRESENT = INDEX(CHAINE, "PROFIL") > 0 &
            .OR. INDEX(CHAINE, "Profil") > 0 &
            .OR. INDEX(CHAINE, "profil") > 0
       IF(.NOT. PRESENT) STOP "ERROR: MOT-CLE NOT FOUND"
       IPROF = IPROF + 1
       SELECT CASE(STRING_ARGUMENT_COUNT(CHAINE))
       CASE(6) ! FORMAT: Profil Bief_1 Profil_1 x XG XD (i.e. given XG XD)
          READ(CHAINE, * , IOSTAT = MSG) MOTCLE, NOMBIEF, NOMPROF, ABSCPROF, &
               PROF_SIMP%XL(IPROF, 1:2)
       CASE(5) ! FORMAT: Profil Bief_1 Profil_1 x WIDTH (i.e. given W = WIDTH)
          READ(CHAINE, * , IOSTAT = MSG) MOTCLE, NOMBIEF, NOMPROF, ABSCPROF, &
               WL ! = WIDTH
          ! find XG, XD such that WL = XG - XD
          IF(WL < ZERO) STOP "ERROR: WIDTH MUST BE POSITIVE"
          ! first find the corresponding elevation on the B1 
          IPAS = 1 ! init
          LOOP_IPAS: DO WHILE (IPAS < NPAS)
             W1 = PROF_INIT%B1(IPROF, IPAS)
             W2 = PROF_INIT%B1(IPROF, IPAS+1)
             IF((WL - W1)*(WL - W2) < ZERO) EXIT LOOP_IPAS
             IPAS = IPAS+1
          END DO LOOP_IPAS
          PAS = PROF_PAS(IPROF)
          ZREF = MINVAL(PROF_COORD(IPROF)%R(:, 2))
          YL = ZREF + (IPAS - 1)*PAS + PAS*(WL - W1)/(W2 - W1)
          ! IL starts at ZREF location
          IL = MINLOC(PROF_COORD(IPROF)%R(:, 2), DIM=1)
          ! search from the lowest point to the left bank
          LOOP_IL: DO WHILE (IL > 1)
             Y1 = PROF_COORD(IPROF)%R(IL,   2)
             Y2 = PROF_COORD(IPROF)%R(IL-1, 2)
             IF((YL - Y1)*(YL - Y2) < ZERO) EXIT LOOP_IL
             IL = IL-1
          END DO LOOP_IL
          X1 = PROF_COORD(IPROF)%R(IL,   1)
          X2 = PROF_COORD(IPROF)%R(IL-1, 1)
          XL = X1 + (X2 - X1)*(YL - Y1)/(Y2 - Y1)
          IF(ABS(XL - X1) < EPS2) THEN
             XL = X1
          ELSE IF(ABS(XL - X2) < EPS2) THEN
             XL = X2
          END IF
          PROF_SIMP%XL(IPROF, 1) = XL
          PROF_SIMP%XL(IPROF, 2) = XL + WL
          !WRITE(*,*) "PROF ", IPROF, "WIDTH = ", WL, &
          !     "X1 = ", X1, "X2 = ", X2, "XG = ", XL
       CASE DEFAULT
          STOP "ERROR: WRONG FORMAT FOUND IN " // TRIM(PROF_SIMP%LIMIT)
       END SELECT
       ! compute YG, YD by interpolation
       IPOIN = 1; NPOIN = PROF_COORD(IPROF)%DIM1
       DO POS = 1, 2 ! XG and XD
          XL = PROF_SIMP%XL(IPROF, POS)
          X1 = PROF_COORD(IPROF)%R(IPOIN,   1)
          X2 = PROF_COORD(IPROF)%R(IPOIN+1, 1)
          ! find X(I) < XL < X(I+1)
          LOOP_IPOIN: DO WHILE (IPOIN < NPOIN)
             X1 = PROF_COORD(IPROF)%R(IPOIN,   1)
             X2 = PROF_COORD(IPROF)%R(IPOIN+1, 1)
             IF((XL - X1)*(XL - X2) < ZERO) EXIT LOOP_IPOIN
             IPOIN = IPOIN+1
          END DO LOOP_IPOIN
          ! compute YL
          Y1 = PROF_COORD(IPROF)%R(IPOIN,   2)
          Y2 = PROF_COORD(IPROF)%R(IPOIN+1, 2)
          IF(ABS(XL - X1) < ZERO) THEN
             YL = Y1
             IL = IPOIN
          ELSE IF(ABS(XL - X2) < ZERO) THEN
             YL = Y2
             IL = IPOIN + 1
          ELSE
             YL = Y1 + (Y2 - Y1)*(XL - X1)/(X2 - X1)
             IL = IPOIN + MOD(POS,2) ! = I + 1 if J = 1, = I ELSE
          END IF
          PROF_SIMP%YL(IPROF, POS) = YL
          PROF_SIMP%IL(IPROF, POS) = IL
       END DO
       IF(PROF_SIMP%IL(IPROF, 1) > PROF_SIMP%IL(IPROF, 2)) &
            STOP "ERROR: IL(IPROF, 1) > IL(IPROF, 2)"
    END DO LOOP_IPROF
    IF(IPROF /= NPROF) STOP "ERROR: IPROF /= NPROF"
    CLOSE(UI)
    ! 2- compute H0, B0, S0, P0
    ALLOCATE( &
         PROF_SIMP%CV(NPROF), &
         PROF_SIMP%DZ(NPROF), &
         PROF_SIMP%HE(NPROF), PROF_SIMP%HD(NPROF), &
         PROF_SIMP%BE(NPROF), PROF_SIMP%BD(NPROF), &
         PROF_SIMP%SE(NPROF), PROF_SIMP%SD(NPROF), &
         PROF_SIMP%PE(NPROF), PROF_SIMP%PD(NPROF), &
         PROF_SIMP%IE(NPROF,2), PROF_SIMP%ID(NPROF,2), &
         STAT = MSG)
    IF(MSG /= 0) STOP "ERROR: CAN NOT ALLOCATE PROF_SIMP%H0"
    DO IPROF = 1, NPROF
       PAS = PROF_PAS(IPROF)
       Y1  = PROF_SIMP%YL(IPROF, 1)
       Y2  = PROF_SIMP%YL(IPROF, 2)
       I1  = PROF_SIMP%IL(IPROF, 1)
       I2  = PROF_SIMP%IL(IPROF, 2)
       ZREF = MINVAL(PROF_COORD(IPROF)%R(:, 2))
       ! define IE, ID
       IF(Y1 < Y2) THEN !
          HE = Y1 - ZREF
          HD = Y2 - ZREF
          PROF_SIMP%IE(IPROF, 1) = I1
          PROF_SIMP%ID(IPROF, 2) = I2 
          DO WHILE(I2 > I1 .AND. &
               PROF_COORD(IPROF)%R(I2, 2) - Y1 > ZERO)
             I2 = I2 - 1
          END DO
          PROF_SIMP%IE(IPROF, 2) = I2
          DO WHILE(I1 > 1 .AND. &
               Y2 - PROF_COORD(IPROF)%R(I1, 2) > ZERO)
             I1 = I1 - 1
          END DO
          PROF_SIMP%ID(IPROF, 1) = I1
       ELSE ! Y1 > Y2
          HD = Y1 - ZREF
          HE = Y2 - ZREF
          PROF_SIMP%ID(IPROF, 1) = I1 
          PROF_SIMP%IE(IPROF, 2) = I2
          DO WHILE(I1 < I2 .AND. &
               PROF_COORD(IPROF)%R(I1, 2) - Y2 > ZERO)
             I1 = I1 + 1
          END DO
          PROF_SIMP%IE(IPROF, 1) = I1
          NPOIN = PROF_COORD(IPROF)%DIM1
          DO WHILE(I2  <  NPOIN .AND. &
               Y1 - PROF_COORD(IPROF)%R(I2, 2) > ZERO)
             I2 = I2 + 1
          END DO
          PROF_SIMP%ID(IPROF, 2) = I2
       END IF
       ! height defined for erosion case
       PROF_SIMP%HE(IPROF) = HE
       PROF_SIMP%BE(IPROF) = INTERPROFIL(PROF_INIT%B1(IPROF,:), HE, PAS)
       PROF_SIMP%PE(IPROF) = INTERPROFIL(PROF_INIT%P1(IPROF,:), HE, PAS)
       PROF_SIMP%SE(IPROF) = INTERPROFIL(PROF_INIT%S1(IPROF,:), HE, PAS)
       ! height defined for deposition case
       PROF_SIMP%HD(IPROF) = HD
       PROF_SIMP%BD(IPROF) = INTERPROFIL(PROF_INIT%B1(IPROF,:), HD, PAS)
       PROF_SIMP%PD(IPROF) = INTERPROFIL(PROF_INIT%P1(IPROF,:), HD, PAS)
       PROF_SIMP%SD(IPROF) = INTERPROFIL(PROF_INIT%S1(IPROF,:), HD, PAS)
       !
       PROF_SIMP%CV(IPROF) = 0.D0
    END DO
    ! for MASCARET
    IF(NOYAU == NOYAU_MASCARET) THEN
       ! to be implemented
    END IF
  END SUBROUTINE INIT_PROFIL_SIMPLE
  !------------------------------------
  SUBROUTINE FREE_PROFIL_SIMPLE(PROF_SIMP)
    TYPE(PROFIL_SIMPLE_T), INTENT(INOUT) :: PROF_SIMP
    DEALLOCATE( &
         PROF_SIMP%CV, &
         PROF_SIMP%DZ, &
         PROF_SIMP%HE, PROF_SIMP%HD, &
         PROF_SIMP%BE, PROF_SIMP%BD, &
         PROF_SIMP%SE, PROF_SIMP%SD, &
         PROF_SIMP%PE, PROF_SIMP%PD, &
         PROF_SIMP%XL, &
         PROF_SIMP%YL, &
         PROF_SIMP%IL, &
         PROF_SIMP%IE, PROF_SIMP%ID)
  END SUBROUTINE FREE_PROFIL_SIMPLE
  !------------------------------------
  SUBROUTINE UPDATE_PROFIL_SIMPLE (PROF_SIMP, &
       PROF_PAS, PROF_COORD, PROF_INIT, PROF_COURLIS, VSED)
    TYPE(PROFIL_SIMPLE_T), INTENT(INOUT) :: PROF_SIMP
    REAL(DOUBLE), INTENT(IN)             :: PROF_PAS(:)
    TYPE(ARRAY_POINTER_T), INTENT(IN)    :: PROF_COORD(:)
    TYPE(PROFIL_PLAN_T), INTENT(IN)      :: PROF_INIT
    TYPE(PROFIL_COURLIS_T), INTENT(INOUT):: PROF_COURLIS(:)
    REAL(DOUBLE), INTENT(IN)             :: VSED(:)
    INTEGER :: IPROF, NPOIN, IPOIN, IPAS, I1, I2 
    REAL(DOUBLE) :: PAS, H0, B0, S0, Y1, Y2, YM, CV, DZ, ZREF, &
         S1Z0, Z0, S1Z1, Z1, S1Z2, Z2, Z0Z1 
    ! loop on the profil
    LOOP_PROFIL: DO IPROF = 1, NPROF
       PAS = PROF_PAS(IPROF)
       Y1  = PROF_SIMP%YL(IPROF, 1)
       Y2  = PROF_SIMP%YL(IPROF, 2)
       ! profil courlis
       NPOIN = PROF_COURLIS(IPROF)%NBPOINT
       ! cummulate volume of sediment
       CV  = PROF_SIMP%CV(IPROF) + VSED(IPROF)
       IF (ABS(VSED(IPROF)) < ZERO) THEN ! evolution can be neglected
          DZ = W0
       ELSE IF (CV < W0) THEN ! erosion
          H0  = PROF_SIMP%HE(IPROF)
          B0  = PROF_SIMP%BE(IPROF)
          S0  = PROF_SIMP%SE(IPROF)
          I1  = PROF_SIMP%IE(IPROF, 1)
          I2  = PROF_SIMP%IE(IPROF, 2)
          DZ = ABS(CV)/B0
          ! update the geometry of profil courlis
          LOOP_ERO_CENTER: DO IPOIN = I1, I2
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = PROF_COORD(IPROF)%R(IPOIN,2) - DZ
          END DO LOOP_ERO_CENTER
          LOOP_ERO_LEFT: DO IPOIN = 1, I1-1
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = PROF_COORD(IPROF)%R(IPOIN,2)
          END DO LOOP_ERO_LEFT
          LOOP_ERO_RIGHT: DO IPOIN = I2+1, NPOIN
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = PROF_COORD(IPROF)%R(IPOIN,2)
          END DO LOOP_ERO_RIGHT
       ELSE ! deposition
          H0  = PROF_SIMP%HD(IPROF)
          B0  = PROF_SIMP%BD(IPROF)
          S0  = PROF_SIMP%SD(IPROF)
          I1  = PROF_SIMP%ID(IPROF, 1)
          I2  = PROF_SIMP%ID(IPROF, 2)
          ! we find Z0 such that S1(Z0) = S0 + CV
          S1Z0 = S0 + CV
          ! first, we compute IPAS such that Z0 locate between IPAS and IPAS +1
          ! we notice that S1(H0) = S0 < S0 + D, so H0 < Z0
          ! and we can initialize IPAS with:
          IPAS = INT( H0/PAS ) + 1
          DO WHILE (PROF_INIT%S1(IPROF, IPAS+1) < S1Z0)
             IPAS = IPAS + 1
             IF (IPAS >= NPAS) STOP "ERROR PLANIM: IPAS >= NPAS"
          END DO
          Z1   = (IPAS - 1)*PAS
          S1Z1 = PROF_INIT%S1(IPROF, IPAS)
          Z2   = Z1 + PAS
          S1Z2 = PROF_INIT%S1(IPROF, IPAS+1)
          ! next, we calculate Z0 by interpolation: 
          ! S1(Z0) =  S1(Z1) + (S1(Z2) - S1(Z1))*(Z0-Z1)/PAS
          ! we denote Z0Z1 = (Z0-Z1)/PAS 
          Z0Z1 = (S1Z0 - S1Z1)/(S1Z2 - S1Z1)
          ! so we deduce Z0 
          Z0 = Z0Z1*PAS + Z1
          ! by definition Z0 = H0 + DZ 
          DZ = Z0 - H0; IF(DZ < W0) STOP "ERROR PLANIM: DZ < 0"
          ! update the geometry of profil courlis
          LOOP_DEP_CENTER: DO IPOIN = I1, I2
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = PROF_COORD(IPROF)%R(IPOIN,2) + DZ
          END DO LOOP_DEP_CENTER
          YM = MAX(Y1, Y2)
          LOOP_DEP_LEFT: DO IPOIN = 1, I1-1
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = MAX( &
                  PROF_COORD(IPROF)%R(IPOIN,2), YM + DZ)
          END DO LOOP_DEP_LEFT
          LOOP_DEP_RIGHT: DO IPOIN = I2+1, NPOIN
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = MAX( &
                  PROF_COORD(IPROF)%R(IPOIN,2), YM + DZ)
          END DO LOOP_DEP_RIGHT
       END IF
       ! update ZREF of PROF_COURLIS
       ZREF = MINVAL(PROF_COURLIS(IPROF)%Z(1, :))
       PROF_COURLIS(IPROF)%ZREF(1) = ZREF
       ! update CV and DZ of PROF_SIMP
       PROF_SIMP%CV(IPROF) = CV
       PROF_SIMP%DZ(IPROF) = DZ
    END DO LOOP_PROFIL
  END SUBROUTINE UPDATE_PROFIL_SIMPLE
  !------------------------------------  
  SUBROUTINE PLANIM_PROFIL_SIMPLE (PROF_SIMP, &
       NOYAU, PROF_PAS, PROF_INIT, PROF_PLAN)
    TYPE(PROFIL_SIMPLE_T), INTENT(INOUT) :: PROF_SIMP
    INTEGER, INTENT(IN)                  :: NOYAU
    REAL(DOUBLE), INTENT(IN)             :: PROF_PAS(:)
    TYPE(PROFIL_PLAN_T), INTENT(IN)      :: PROF_INIT
    TYPE(PROFIL_PLAN_T), INTENT(INOUT)   :: PROF_PLAN
    INTEGER :: IPROF, IPAS
    REAL(DOUBLE) :: PAS, DZ, CV, H0, B0, P0, S0, Z
    ! update the PROF_PLAN
    LOOP_PROFIL: DO IPROF = 1, NPROF
       PAS  = PROF_PAS(IPROF)
       CV   = PROF_SIMP%CV(IPROF)
       DZ   = PROF_SIMP%DZ(IPROF)
       ! check whatever the re-planimetrage is needed
       IF(DZ < CFPL*PAS) CYCLE LOOP_PROFIL
       ! modify the planimetrage for the MINOR BED (LIT MINEUR)
       IF (CV < W0) THEN ! erosion
          H0   = PROF_SIMP%HE(IPROF)
          S0   = PROF_SIMP%SE(IPROF)
          B0   = PROF_SIMP%BE(IPROF)
          P0   = PROF_SIMP%PE(IPROF)
          LOOP_ERO_PLANIM: DO IPAS = 1, NPAS
             Z = (IPAS - 1) * PAS
             IF (Z < H0) THEN
                PROF_PLAN%B1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%B1(IPROF,:), Z, PAS)
                PROF_PLAN%P1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%P1(IPROF,:), Z, PAS)
                PROF_PLAN%S1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%S1(IPROF,:), Z, PAS)
             ELSEIF (Z < H0 + DZ) THEN
                PROF_PLAN%B1(IPROF, IPAS) = B0 
                PROF_PLAN%P1(IPROF, IPAS) = P0 + 2*(Z - H0)
                PROF_PLAN%S1(IPROF, IPAS) = S0 + B0*(Z - H0)
             ELSE ! H0 + DZ < Z
                PROF_PLAN%B1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%B1(IPROF,:), Z - DZ, PAS)
                PROF_PLAN%P1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%P1(IPROF,:), Z - DZ, PAS) + 2*DZ
                PROF_PLAN%S1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%S1(IPROF,:), Z - DZ, PAS) + B0*DZ
             END IF
          END DO LOOP_ERO_PLANIM
       ELSE ! deposition
          H0   = PROF_SIMP%HD(IPROF)
          S0   = PROF_SIMP%SD(IPROF)
          B0   = PROF_SIMP%BD(IPROF)
          P0   = PROF_SIMP%PD(IPROF)
          LOOP_DEP_PLANIM: DO IPAS = 1, NPAS
             Z = (IPAS - 1) * PAS
             IF (Z < H0) THEN
                PROF_PLAN%B1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%B1(IPROF,:), Z, PAS)
                PROF_PLAN%P1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%P1(IPROF,:), Z, PAS)
                PROF_PLAN%S1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%S1(IPROF,:), Z, PAS)
             ELSE ! H0 < Z
                PROF_PLAN%B1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%B1(IPROF,:), Z + DZ, PAS)
                PROF_PLAN%P1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%P1(IPROF,:), Z + DZ, PAS) &
                     + INTERPROFIL(PROF_INIT%B1(IPROF,:), H0 + DZ, PAS) - B0 &
                     - INTERPROFIL(PROF_INIT%P1(IPROF,:), H0 + DZ, PAS) + P0
                PROF_PLAN%S1(IPROF, IPAS) = &
                     INTERPROFIL(PROF_INIT%S1(IPROF,:), Z + DZ, PAS) - CV
             END IF
          END DO LOOP_DEP_PLANIM
       END IF
       ! increase the compter for planim
       CPT_PLANIM(IPROF) = CPT_PLANIM(IPROF) + 1
    END DO LOOP_PROFIL
    ! for MASCARET
    IF(NOYAU == NOYAU_MASCARET) THEN
       ! to be implemented
    END IF
  END SUBROUTINE PLANIM_PROFIL_SIMPLE
  !------------------------------------  
END MODULE M_PROFIL_SIMPLE
