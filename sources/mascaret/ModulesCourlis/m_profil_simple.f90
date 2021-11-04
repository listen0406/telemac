MODULE M_PROFIL_SIMPLE
  USE M_PROFIL_UTILS
  !------------------------------
  IMPLICIT NONE
  !------------------------------
  TYPE PROFIL_SIMPLE_T
     CHARACTER(255) :: LIMIT ! limit of erosion
     REAL(DOUBLE), POINTER :: CV(:) ! volume of erosion/depot
     REAL(DOUBLE), POINTER :: DZ(:) ! thickness
     REAL(DOUBLE), POINTER :: H0(:) ! height
     REAL(DOUBLE), POINTER :: B0(:) ! width
     REAL(DOUBLE), POINTER :: S0(:) ! area
     REAL(DOUBLE), POINTER :: P0(:) ! perimeter
     REAL(DOUBLE), POINTER :: XLIM(:,:) ! x-limit of erosion
     REAL(DOUBLE), POINTER :: YLIM(:,:) ! y-limit of erosion
     INTEGER, POINTER      :: ILIM(:,:) ! associated index of limit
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
    INTEGER :: MSG, UI, IPROF, IPOIN, NPOIN, POS
    CHARACTER(LEN=80) :: CHAINE, MOTCLE, NOMBIEF, NOMPROF
    REAL(DOUBLE) :: ABSCPROF, X, X1, X2, Y1, Y2, H0, PAS, ZREF
    LOGICAL :: PRESENT
    !---------------------
    ALLOCATE( &
         PROF_SIMP%XLIM(NPROF,2), &
         PROF_SIMP%YLIM(NPROF,2), &
         PROF_SIMP%ILIM(NPROF,2), &
         STAT = MSG)
    IF(MSG /= 0) STOP "ERROR: CAN NOT ALLOCATE PROF_SIMP%XLIM"
    ! 1- read the file for limit of erosion
    LOOP_UI: DO UI = 10, 99 ! find a free lecture unit
       INQUIRE(UNIT = UI, OPENED = PRESENT)
       IF(.NOT.PRESENT) EXIT LOOP_UI
    END DO LOOP_UI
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
       READ(CHAINE, * , IOSTAT = MSG) MOTCLE, NOMBIEF, NOMPROF, ABSCPROF, &
            PROF_SIMP%XLIM(IPROF, 1:2)
       ! compute YG, YD by interpolation
       IPOIN = 1; NPOIN = PROF_COORD(IPROF)%DIM1
       DO POS = 1, 2 ! XG and XD
          X = PROF_SIMP%XLIM(IPROF, POS)
          X1 = PROF_COORD(IPROF)%R(IPOIN,   1)
          X2 = PROF_COORD(IPROF)%R(IPOIN+1, 1)
          ! find X(I) < X < X(I+1)
          LOOP_IPOIN: DO WHILE (IPOIN < NPOIN)
             X1 = PROF_COORD(IPROF)%R(IPOIN,   1)
             X2 = PROF_COORD(IPROF)%R(IPOIN+1, 1)
             IF((X - X1)*(X - X2) < ZERO) EXIT LOOP_IPOIN
             IPOIN = IPOIN+1
          END DO LOOP_IPOIN
          ! compute Y
          Y1 = PROF_COORD(IPROF)%R(IPOIN,   2)
          Y2 = PROF_COORD(IPROF)%R(IPOIN+1, 2)
          IF(ABS(X - X1) < ZERO) THEN
             PROF_SIMP%YLIM(IPROF, POS) = Y1
             PROF_SIMP%ILIM(IPROF, POS) = IPOIN
          ELSE IF(ABS(X - X2) < ZERO) THEN
             PROF_SIMP%YLIM(IPROF, POS) = Y2
             PROF_SIMP%ILIM(IPROF, POS) = IPOIN + 1
          ELSE
             PROF_SIMP%YLIM(IPROF, POS) = Y2 + (X - X1)*(Y2 - Y1)/(X2 - X1)
             PROF_SIMP%ILIM(IPROF, POS) = IPOIN + MOD(POS,2) ! = I + 1 if J = 1, = I ELSE
          END IF
       END DO
       IF(PROF_SIMP%ILIM(IPROF, 1) > PROF_SIMP%ILIM(IPROF, 2)) &
            STOP "ERROR: ILIM(IPROF, 1) > ILIM(IPROF, 2)"
    END DO LOOP_IPROF
    IF(IPROF /= NPROF) STOP "ERROR: IPROF /= NPROF"
    CLOSE(UI)
    ! 2- compute H0, B0, S0, P0
    ALLOCATE( &
         PROF_SIMP%CV(NPROF), &
         PROF_SIMP%DZ(NPROF), &
         PROF_SIMP%H0(NPROF), &
         PROF_SIMP%B0(NPROF), &
         PROF_SIMP%S0(NPROF), &
         PROF_SIMP%P0(NPROF), &
         STAT = MSG)
    IF(MSG /= 0) STOP "ERROR: CAN NOT ALLOCATE PROF_SIMP%H0"
    DO IPROF = 1, NPROF
       PAS = PROF_PAS(IPROF)
       Y1  = PROF_SIMP%YLIM(IPROF, 1)
       Y2  = PROF_SIMP%YLIM(IPROF, 2)
       ZREF = MINVAL(PROF_COORD(IPROF)%R(:, 2))
       H0  = MAX(Y1, Y2) - ZREF
       PROF_SIMP%H0(IPROF) = H0
       PROF_SIMP%B0(IPROF) = INTERPROFIL(PROF_INIT%B1(IPROF,:), H0, PAS)
       PROF_SIMP%P0(IPROF) = INTERPROFIL(PROF_INIT%P1(IPROF,:), H0, PAS)
       PROF_SIMP%S0(IPROF) = INTERPROFIL(PROF_INIT%S1(IPROF,:), H0, PAS)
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
         PROF_SIMP%H0, &
         PROF_SIMP%B0, &
         PROF_SIMP%S0, &
         PROF_SIMP%P0, &
         PROF_SIMP%XLIM, &
         PROF_SIMP%YLIM, &
         PROF_SIMP%ILIM)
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
    REAL(DOUBLE) :: PAS, H0, B0, S0, Y1, Y2, CV, DZ, ZREF, &
         S1Z0, Z0, S1Z1, Z1, S1Z2, Z2, Z0Z1 
    ! loop on the profil
    LOOP_PROFIL: DO IPROF = 1, NPROF
       PAS = PROF_PAS(IPROF)
       H0  = PROF_SIMP%H0(IPROF)
       B0  = PROF_SIMP%B0(IPROF)
       S0  = PROF_SIMP%S0(IPROF)
       I1  = PROF_SIMP%ILIM(IPROF, 1)
       I2  = PROF_SIMP%ILIM(IPROF, 2)
       Y1  = PROF_SIMP%YLIM(IPROF, 1)
       Y2  = PROF_SIMP%YLIM(IPROF, 2)
       ! profil courlis
       NPOIN = PROF_COURLIS(IPROF)%NBPOINT
       ! cummulate volume of sediment
       CV  = PROF_SIMP%CV(IPROF) + VSED(IPROF)
       IF (ABS(VSED(IPROF)) < ZERO) THEN ! evolution can be neglected
          DZ = W0
       ELSE IF (CV < W0) THEN ! erosion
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
          LOOP_DEP_LEFT: DO IPOIN = 1, I1-1
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = MAX( &
                  PROF_COORD(IPROF)%R(IPOIN,2), Y1 + DZ)
          END DO LOOP_DEP_LEFT
          LOOP_DEP_RIGHT: DO IPOIN = I2+1, NPOIN
             PROF_COURLIS(IPROF)%Z(1, IPOIN) = MAX( &
                  PROF_COORD(IPROF)%R(IPOIN,2), Y2 + DZ)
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
       H0   = PROF_SIMP%H0(IPROF)
       S0   = PROF_SIMP%S0(IPROF)
       B0   = PROF_SIMP%B0(IPROF)
       P0   = PROF_SIMP%P0(IPROF)
       ! check whatever the re-planimetrage is needed
       IF(DZ < CFPLANIM*PAS) CYCLE LOOP_PROFIL
       ! modify the planimetrage for the MINOR BED (LIT MINEUR)
       IF (CV < W0) THEN ! erosion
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
       CPLANIM(IPROF) = CPLANIM(IPROF) + 1
    END DO LOOP_PROFIL
    ! for MASCARET
    IF(NOYAU == NOYAU_MASCARET) THEN
       ! to be implemented
    END IF
  END SUBROUTINE PLANIM_PROFIL_SIMPLE
  !------------------------------------  
END MODULE M_PROFIL_SIMPLE
