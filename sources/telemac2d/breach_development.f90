SUBROUTINE BREACH_DEVELOPMENT(N, CURNBR, TEMPND)
  !=======================================================================
  ! PURPOSE:
  !   Update breach geometry (vertical erosion and lateral widening)
  !   based on empirical or kinetic models defined by OPTERO.
  !=======================================================================
  USE BIEF
  USE DECLARATIONS_TELEMAC2D
  USE DECLARATIONS_SPECIAL
  USE INTERFACE_PARALLEL, ONLY: P_SUM, P_MAX, P_MIN
  
  IMPLICIT NONE
  INTEGER, PARAMETER :: dp = SELECTED_REAL_KIND(15, 307)

  !==== INPUT ====
  INTEGER, INTENT(IN) :: N, CURNBR
  INTEGER, INTENT(IN) :: TEMPND(NPOIN)

  !==== LOCAL VARIABLES ====
  INTEGER :: J, K, B
  REAL(dp), PARAMETER :: PI = 4.0_dp*ATAN(1.0_dp)
  REAL(dp) :: DEUXG
  REAL(dp) :: AT1, AT2, AT3, AT4, ZB, DZ, DPP
  REAL(dp) :: TBR, BITA, BITA1, MAXDH, UCC, DG, CS2
  REAL(dp) :: HAA(NBLS(N)), HVV(NBLS(N)), WDA(NBLS(N)), WDV(NBLS(N))

  !-----------------------------------------------------------------------
  ! INITIALIZATION
  !-----------------------------------------------------------------------
  DEUXG = 2.0_dp*GRAV
  AT1 = TDECBR%R(N)
  AT2 = AT1 + DURBR%R(N)  
  AT3 = AT1 + DURBR%R(N) * 0.10_dp
  AT4 = (AT - AT1) / 3600.0_dp ! in hours
  DPP = 0.0_dp
  DZ  = 0.0_dp

  ! Breach not yet active
  IF (AT <= AT1) RETURN

  !-----------------------------------------------------------------------
  ! === 1. VERTICAL EROSION EVOLUTION ===
  !-----------------------------------------------------------------------
  IF (AT > AT3) THEN
    ZB = ZFINBR%R(N)
  ELSE
    ZB = ZCRBR%R(N) + (ZFINBR%R(N) - ZCRBR%R(N)) * (AT - AT1) &
    / MAX(AT3 - AT1, 1.0E-6_dp)
  END IF

  !-----------------------------------------------------------------------
  ! === 2. LATERAL BREACH EXPANSION ===
  !-----------------------------------------------------------------------

  SELECT CASE (OPTERO%I(N))
  CASE (1)  ! --- No lateral widening ---
    ! Do nothing

  CASE (2)  ! --- Linear (1-stage) ---
    IF (AT > AT2) THEN
      CURBRW%R(N) = FINBRW%R(N)
    ELSE
      CURBRW%R(N) = INIBRW%R(N) + (FINBRW%R(N) - INIBRW%R(N)) * (AT - AT1) &
      / MAX(AT2 - AT1, 1.0E-6_dp)
    END IF

  CASE (3)  ! --- Two-stage linear ---
    IF ((AT - AT1) <= FT1(N)) THEN
      CURBRW%R(N) = CURBRW%R(N) + (DT / 3600.0_dp) * VELS1(N)
    ELSEIF ((AT - AT1) > FT1(N) .AND. AT <= AT2) THEN
      CURBRW%R(N) = CURBRW%R(N) + (DT / 3600.0_dp) * VELS2(N)
    END IF

  CASE (4)  ! --- USBR  formula ---
    CURBRW%R(N) = INIBRW%R(N) + 91.0_dp * AT4

  CASE (5)  ! --- Von Thun & Gillette (1990, non-cohesive) ---
    CURBRW%R(N) = INIBRW%R(N) + (4.0_dp * (ZCRBR%R(N)-ZFINBR%R(N)) + 61.0_dp) &
    * AT4

  CASE (6)  ! --- Von Thun & Gillette (1990, cohesive) ---
    CURBRW%R(N) = INIBRW%R(N) + 4.0_dp * (ZCRBR%R(N) - ZFINBR%R(N)) *AT4

  CASE (7)  ! --- Verheij (2002, non-cohesive) ---
    CURBRW%R(N) = INIBRW%R(N) + 37.20_dp * AT4**0.510_dp

  CASE (8)  ! --- Verheij (2002, cohesive) ---
    CURBRW%R(N) = INIBRW%R(N) + 13.40_dp * SQRT(AT4)

  CASE (9)  ! --- Verheij (2003) - Hydrodynamic formula ---
    DIKE3(N,1:NBLS(N)) = DIKE2(N,NBLS(N):1:-1)
    IF (NBLS(N) <= 0) THEN
      WRITE(LU,*) 'ERROR: NUMBER OF BREACH POINTS NOT CORRECT'
      CALL PLANTE(1)
      STOP
    END IF

    HAA = 0.0_dp; HVV = 0.0_dp; WDA = 0.0_dp; WDV = 0.0_dp
    MAXDH = 0.0_dp

    DO B = 1, NBLS(N)
      ! --- Upstream side ---
      J = DIKE1(N,B)
      IF (J /= 0 .AND. NCSIZE > 1) J = J * MESH%IFAC%I(J)
      IF (J /= 0) THEN
        HAA(B) = ZF%R(J) + H%R(J) + (U%R(J)**2 + V%R(J)**2) / DEUXG
        WDA(B) = H%R(J)
      END IF
      ! --- Downstream side ---
      J = DIKE3(N,B)
      IF (J /= 0 .AND. NCSIZE > 1) J = J * MESH%IFAC%I(J)
      IF (J /= 0) THEN
        HVV(B) = ZF%R(J) + H%R(J) + (U%R(J)**2 + V%R(J)**2) / DEUXG
        WDV(B) = H%R(J)
      END IF
      ! --- Parallel ---
      IF (NCSIZE > 1) THEN
        HAA(B) = P_SUM(HAA(B))
        HVV(B) = P_SUM(HVV(B))
        WDA(B) = P_SUM(WDA(B))
        WDV(B) = P_SUM(WDV(B))
      END IF
      ! --- Compute max head difference ---
      IF (WDA(B) >= WDV(B)) THEN !verifier
        MAXDH = MAX(MAXDH, HAA(B) - HVV(B))
      ELSE
        MAXDH = MAX(MAXDH, HVV(B) - HAA(B))
      END IF
    END DO
    ! --- Verheij 2003 formulation ---
    UCC = LOG(10.0_dp) * UC(N)**2
    DG  = (DT / 3600.0_dp) * SQRT((GRAV * MAXDH)**3)
    CS2 = F2(N) * GRAV * AT4 / UC(N)
    CURBRW%R(N) = CURBRW%R(N) + (F1(N) * F2(N) / UCC) * DG / (1.0_dp + CS2)

  CASE (10)  ! --- Froehlich (2008) - 2D adaptation ---
    TBR = (AT - AT1) / MAX(AT2 - AT1, 1.0E-6_dp)
    BITA1 = 0.50_dp * (1.0_dp + SIN(PI * ((AT - AT1) / (AT3 - AT1) - 0.50_dp)))

    IF (AT >= AT2) THEN
      CURBRW%R(N) = FINBRW%R(N)
      BITA = 1.0_dp
    ELSE
      BITA = 0.50_dp * (1.0_dp + SIN(PI * (TBR - 0.50_dp)))
      CURBRW%R(N) = BITA * (FINBRW%R(N) - INIBRW%R(N)) + INIBRW%R(N)
    END IF

    DPP = MIN(BITA1 * DF(N), DF(N))
    DZ  = DPP - DEPTHN%R(N)
    DEPTHN%R(N) = DPP

  END SELECT

  !-----------------------------------------------------------------------
  ! === 3. UPDATE BED ELEVATION ===
  !-----------------------------------------------------------------------
  CURBRW%R(N) = MIN(CURBRW%R(N), FINBRW%R(N))

  DO J = 1, CURNBR
    K = TEMPND(J)
    IF (OPTERO%I(N) < 10) THEN
      ZF%R(K) = MIN(ZF%R(K), ZB)
    ELSEIF (OPTERO%I(N) == 10) THEN
      ZF%R(K) = ZF%R(K) - ABS(DZ)
      IF (ZF%R(K) <= ZFINBR%R(N)) ZF%R(K) = ZFINBR%R(N)
    END IF
  END DO

END SUBROUTINE BREACH_DEVELOPMENT