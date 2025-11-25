!> @brief MODIFICATION OF THE BOTTOM TOPOGRAPHY FOR BREACHES
SUBROUTINE BREACH
!
  USE BIEF
  USE DECLARATIONS_TELEMAC2D
  USE BREACH_GEOHYDRAULIC_MOD
!
  USE DECLARATIONS_SPECIAL
  USE INTERFACE_PARALLEL, ONLY : P_SUM,P_MAX,P_MIN

  IMPLICIT NONE
! TODO: add logical breach
! TODO MEASURE IMPACT ON TIME CALCULATION OF THESE MODIFICATIONS
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
  !--------------------------------------------------------------------
  ! Parameter
  !--------------------------------------------------------------------

  REAL(dp), PARAMETER :: PI = 4.0_dp * ATAN(1.0_dp)
  REAL(dp) :: DEUXG
  !--------------------------------------------------------------------
  ! Loop indices and temporaries
  !--------------------------------------------------------------------
  INTEGER :: I, J, K, M, B                       ! General loop indices
  INTEGER :: N                                   ! Counter
  INTEGER :: END1, END2, NBPTS, VECZ, CURNBR     ! Geometry counters
  !
  REAL(dp) :: ZC, ZW, ZB                         ! Elevation and water levels
  REAL(dp) :: CS2, DG, UCC                       ! Temporary hydraulic vars
  REAL(dp) :: DHH, MAXDH, DZ                     ! Head differences
  REAL(dp) :: VEL, HEADRIV, HEADFLP, DELTAHEAD   ! Energy head computations
  REAL(dp) :: CURDIS, DIS                        ! Cumulative distances
  REAL(dp) :: CURBR, FINBR, HALF_BREACH          ! Breach width evolution
  REAL(dp) :: END1X, END1Y, END2X, END2Y         ! Endpoint coordinates
  REAL(dp) :: DS1, DS2, DX, DY, DELS             ! Geometry differentials
  REAL(dp) :: U1, U2, V1, V2, INVLEN             ! Unit tangent/normal components
  REAL(dp) :: X1, X2, Y1, Y2                     ! Temporary coordinates
  !--------------------------------------------------------------------
  ! Geohydraulic variables
  !--------------------------------------------------------------------
  INTEGER :: NSAMPLES                           ! Number of Monte Carlo samples
  REAL(dp) :: depth, randval
  REAL(dp) :: prob_seepage, prob_crit_pipe, prob_pipe
  REAL(dp) :: prob_rupture, prob_seep_core
  REAL(dp) :: last_rupt_pip, last_seep_mi
  REAL(dp) :: prob_rupt_pip_t, prob_seep_mi_t

  !--------------------------------------------------------------------
  ! Work arrays (allocated once, reused)
  !--------------------------------------------------------------------
  INTEGER, ALLOCATABLE :: TEMPND(:)     ! Node indices inside breach polygon
  REAL(dp), DIMENSION(:), ALLOCATABLE :: HAA, HVV  ! Upstream / downstream hydraulic heads
  REAL(dp), DIMENSION(:), ALLOCATABLE :: WDA, WDV  ! Temporary storage for breach development
  REAL(dp), DIMENSION(:), ALLOCATABLE :: XL, YL    ! Local coordinates along dike
  REAL(dp), DIMENSION(:), ALLOCATABLE :: XP, YP    ! Polygon coordinates (expanded)
  INTEGER :: NBLS_MAX                            ! Max number of points per breach
  INTEGER :: ISTAT                               ! Allocation status

  DEUXG = 2.0_dp * GRAV    ! 2 * g constant
  !--------------------------------------------------------------------
  ! Local safety: allocate work arrays once according to MAX(NBLS)
  !--------------------------------------------------------------------
  IF (.NOT. DEJALU_BREACH) THEN
    IF (DEBUG > 0) WRITE(LU,*) 'CALLING LECBREACH'
    CALL LECBREACH(T2D_FILES(T2DBRC)%LU)
    IF (DEBUG > 0) WRITE(LU,*) 'BACK FROM LECBREACH'
    DEJALU_BREACH = .TRUE.
    IF (DEBUG > 0) WRITE(LU,*) 'READING BREACH DATA = OK'

    ! compute crest elevation per breach
    DO I = 1, NBRECH
      ZCRBR%R(I) = -HUGE(100.0_dp)
      DO J = 1, NBNDBR%I(I)
        K = INDBR%ADR(I)%P%I(J)
        ZCRBR%R(I) = MAX(ZCRBR%R(I), ZF%R(K)) !TODO verifier
      END DO
      IF (NCSIZE > 1) ZCRBR%R(I) = P_MAX(ZCRBR%R(I))
    END DO
  END IF

  ! quick exit
  IF (NBRECH <= 0) RETURN

  ! allocate reusable arrays based on maximum number of breach points
  IF (ALLOCATED(NBLS)) THEN
    NBLS_MAX = MAXVAL(NBLS)
  ELSE
    NBLS_MAX = 0
  END IF

  IF (NBLS_MAX > 0) THEN
    IF (.NOT. ALLOCATED(HAA)) THEN
      ALLOCATE(HAA(NBLS_MAX), HVV(NBLS_MAX), WDA(NBLS_MAX), WDV(NBLS_MAX))
    END IF
    HAA = 0.0_dp; HVV = 0.0_dp; WDA = 0.0_dp; WDV = 0.0_dp
  END IF

  ! allocate TEMPND once (taille NPOIN)
  IF (.NOT. ALLOCATED(TEMPND)) THEN
    IF (NPOIN > 0) THEN
      ALLOCATE(TEMPND(NPOIN))
    ELSE
      ! garde un vecteur vide si NPOIN inconnu/0
      ALLOCATE(TEMPND(1))
    END IF
  END IF


!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!                Main loop over breaches
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
  DO I = 1, NBRECH
!=====================================================================
!  STEP 1 - DETERMINE NODES INSIDE THE BREACH AREA
!=====================================================================   
    IF(OPTERO%I(I)==1) THEN 
    ! only breach deepening (without widening)
      CURNBR = NBNDBR%I(I)
      DO J = 1, CURNBR
        TEMPND(J) = INDBR%ADR(I)%P%I(J)
      END DO

    ELSEIF(OPTERO%I(I)>=2) THEN ! CASE 2 FOR LATERAL EROSION
      ! FIND NUMBER POINTS IN THE CURRENT BREACH REGION
      CURDIS=0.0_dp
      END1X=0.0_dp; END1Y=0.0_dp
      END2X=0.0_dp; END2Y=0.0_dp
      END1=0    ; END2=0


      ! Local precomputations
      NBPTS = NPONBR%I(I) ! NUMBER OF POINTS IN THE TXT FILE
      IF (NBPTS < 2) THEN
        WRITE(LU,*) 'ERROR: insufficient breach points for dike ', I
        CALL PLANTE(1)
        RETURN
      ENDIF

      HALF_BREACH = 0.50_dp * (FINBRW%R(I) - CURBRW%R(I))
      CURBR = CURBRW%R(I)
      FINBR = FINBRW%R(I)

      ! FIND THE TWO ENDPOINTS OF THE BREACH
      FIRSTEND: DO M = 1, NBPTS-1 ! Find the first breach endpoint (END1)
        CURDIS=CURDIS+PONDSB%ADR(I)%P%R(M) ! Cumulative distance along the dike
        ! Check if the accumulated distance exceeds half the breach width
        IF (CURDIS > HALF_BREACH) THEN
          END1 = M + 1 ! Index of the first endpoint
          DS1 = CURDIS - HALF_BREACH  ! Local distance beyond half-width

          DX = DKAXCR%ADR(I)%P%R(M+1) - DKAXCR%ADR(I)%P%R(M)
          DY = DKAYCR%ADR(I)%P%R(M+1) - DKAYCR%ADR(I)%P%R(M)
          ! Normalize the tangent 
          INVLEN = 1.0_dp / MAX(PONDSB%ADR(I)%P%R(M), 1.D-12)
          U1 = DX * INVLEN
          U2 = DY * INVLEN

          ! Compute the first endpoint coordinates
          IF (CURBR < FINBR) THEN
            ! Normal case: interpolate position along current breach
            END1X = DKAXCR%ADR(I)%P%R(M+1) - U1 * DS1
            END1Y = DKAYCR%ADR(I)%P%R(M+1) - U2 * DS1
          ELSE            ! Safety limit: breach width has reached its final width
            CURBR = FINBR
            END1X = DKAXCR%ADR(I)%P%R(1) - U1 * 0.10_dp * PONDSB%ADR(I)%P%R(1)
            END1Y = DKAYCR%ADR(I)%P%R(1) - U2 * 0.10_dp * PONDSB%ADR(I)%P%R(1)
          ENDIF

         ! Find the second breach endpoint (END2)
          DIS=DS1
          SECONDEND: DO J=M+1,NPONBR%I(I)-1
            DIS=DIS+PONDSB%ADR(I)%P%R(J) ! Continue accumulating distance
            ! Stop when total distance equals the current breach width
            IF (DIS >= CURBR) THEN
              END2 = J ! Index of the second endpoint
              DS2 = DIS - CURBR
              ! Compute local tangent vector
              DX = DKAXCR%ADR(I)%P%R(J+1) - DKAXCR%ADR(I)%P%R(J)
              DY = DKAYCR%ADR(I)%P%R(J+1) - DKAYCR%ADR(I)%P%R(J)
              INVLEN = 1.0_dp / MAX(PONDSB%ADR(I)%P%R(J), 1.D-12)
              U1 = DX * INVLEN
              U2 = DY * INVLEN

              ! Compute the second endpoint coordinates
              IF (CURBR < FINBR) THEN
                END2X = DKAXCR%ADR(I)%P%R(J+1) - U1 * DS2
                END2Y = DKAYCR%ADR(I)%P%R(J+1) - U2 * DS2
              ELSE
                ! Breach has reached final width -> slight extension for stability
                CURBR = FINBR
                END2X = DKAXCR%ADR(I)%P%R(NBPTS) + U1 * 0.10_dp * PONDSB%ADR(I)%P%R(NBPTS-1)
                END2Y = DKAYCR%ADR(I)%P%R(NBPTS) + U2 * 0.10_dp * PONDSB%ADR(I)%P%R(NBPTS-1)
              ENDIF
            EXIT  ! Exit once second endpoint is found
            ENDIF
          ENDDO SECONDEND
          EXIT  ! Exit main loop after both endpoints are located
        ENDIF
      ENDDO FIRSTEND

      ! Validation and memory allocation
      IF (END1 == 0 .OR. END2 == 0) THEN
        WRITE(LU,400) I
        RETURN
      ENDIF

      400 FORMAT(1X, 'BREACH: BREACH WIDTH CANNOT BE GREATER ', &
                     'THAN FINAL WIDTH FOR BREACH: ', 1I6)

      ! Number of local points defining the breach polygon
      VECZ = END2 - END1 + 3
      ! Allocate local arrays for geometry (todo : can be optimized to allocate once)
      ALLOCATE(XL(VECZ), YL(VECZ), XP(2*VECZ), YP(2*VECZ), STAT=ISTAT)
      IF (ISTAT /= 0) THEN
        WRITE(LU,200) ISTAT
        CALL PLANTE(1)
        RETURN
      ENDIF
      200 FORMAT(1X,'ERROR DURING ALLOCATION OF VECTOR: ', &
                    'ERROR CODE: ',1I6)

      ! Build the breach polygon geometry
      XL(1) = END1X    ; YL(1) = END1Y
      XL(VECZ) = END2X ; YL(VECZ) = END2Y
      DO J = 2, VECZ-1
        XL(J) = DKAXCR%ADR(I)%P%R(END1+J-2)
        YL(J) = DKAYCR%ADR(I)%P%R(END1+J-2)
      ENDDO

      ! Compute normals and mirrored points
      X1 = XL(1)  ;  Y1 = YL(1)
      X2 = XL(2)  ;  Y2 = YL(2)
      DX = X2 - X1;  DY = Y2 - Y1
      DELS=SQRT(DX*DX+DY*DY)

      ! Compute unit tangent and perpendicular vectors
      IF(DELS>=1.0E-12_dp) THEN
        U1 = DX/DELS
        U2 = DY/DELS
      ELSE
        WRITE(LU,*) 'PROBLEM IN DEFINITION OF BREACH :',I
        CALL PLANTE(1)
        STOP
      ENDIF

      V1 = -U2
      V2 = U1

      ! Define first polygon edges on both sides of the breach
      XP(1)      = X1 + V1*POLWDT%R(I)*0.50_dp
      YP(1)      = Y1 + V2*POLWDT%R(I)*0.50_dp
      XP(2*VECZ) = X1 - V1*POLWDT%R(I)*0.50_dp
      YP(2*VECZ) = Y1 - V2*POLWDT%R(I)*0.50_dp

      ! Loop over all local points to create the breach shape
      DO M = 2,VECZ
        X2 = XL(M)
        Y2 = YL(M)
        DX = X2 - X1
        DY = Y2 - Y1
        DELS=SQRT(DX*DX+DY*DY)
        IF(DELS>=0.0_dp) THEN
          U1 = DX/DELS
          U2 = DY/DELS
        ELSE
          WRITE(LU,*) 'PROBLEM IN DEFINITION OF BREACH :',I
          CALL PLANTE(1)
          STOP
        ENDIF

        ! Compute perpendicular direction
        V1 = -U2
        V2 = U1
        ! Upper and lower coordinates of the polygon
        XP(M)         = X2 + V1*POLWDT%R(I)*0.50_dp
        YP(M)         = Y2 + V2*POLWDT%R(I)*0.50_dp
        XP(2*VECZ-M+1) = X2 - V1*POLWDT%R(I)*0.50_dp
        YP(2*VECZ-M+1) = Y2 - V2*POLWDT%R(I)*0.50_dp
        X1=X2
        Y1=Y2
      ENDDO

      ! Identify mesh nodes inside the breach polygon
      CURNBR = 0 ! Number of nodes inside the breach area
      DO M = 1, NPOIN
        IF(INPOLY(MESH%X%R(M), MESH%Y%R(M), XP, YP, 2*VECZ)) THEN
          CURNBR = CURNBR +1
          TEMPND(CURNBR) = M
        ENDIF
      ENDDO
    ENDIF ! OPTION FOR LATERAL EROSION

!=====================================================================
!  STEP 2 - BREACH CRITERION EVALUATION
!=====================================================================
    IF (DBREACH%I(I) == 0) THEN ! Breach not yet created
      !---------------------------------------------------------------
      !  STEP 2.1 - Overflow breach criterion evaluation
      !---------------------------------------------------------------
      SELECT CASE(OPTNBR%I(I))

      !------
      CASE(1) ! only time criterion for lateral erosion
        ! No additional action needed
        DBREACH%I(I) = 1

      !------
      CASE(2) 
      ! water level at a given point reaches a certain value.
        ! calcul depth at control point
        ZC = 0.0_dp
        N = 0
        DO J = 1, CURNBR
          K = TEMPND(J)
          IF(H%R(K)>0.0_dp) THEN
            ZW = ZF%R(K)+H%R(K)
            ZC = ZC + ZW
            N = N + 1
          ENDIF
        ENDDO
        IF(NCSIZE>1) THEN
          N = P_SUM(N)
          ZC = P_SUM(ZC)
        ENDIF
        IF(N>1) ZC = ZC/N
        ! compare to threshold
        IF(ZC>ZDECBR%R(I)) THEN
          WRITE(LU,20) I, AT
          TDECBR%R(I) = AT
          DBREACH%I(I) = 1
        ENDIF

        !------
        CASE(3) 
        ! water level at a given point reaches a certain value.
          IF(NUMPSD%I(I)>0) THEN
            ZW = ZF%R(NUMPSD%I(I)) + H%R(NUMPSD%I(I))
          ELSE
            ZW = 0.0_dp
          ENDIF
          ! case where we are between several sub-domains
          IF(NCSIZE>1) THEN
            ZW = P_MAX(ZW)+P_MIN(ZW)
          ENDIF
          IF(ZW>ZDECBR%R(I)) THEN
            WRITE(LU,20) I, AT
            TDECBR%R(I) = AT
            DBREACH%I(I) = 1
          ENDIF

        !------
        CASE(4) 
        ! threshold on free surface + energy difference between flow side
        ! side and floodplain side computed at user-defined node
          ! calcul depth at control point
          IF(NUMPSD%I(I)>0) THEN
            ZW = ZF%R(NUMPSD%I(I)) + H%R(NUMPSD%I(I))
          ELSE
            ZW = 0.0_dp
          ENDIF
          ! case where one of the ends is not in the sub-domain
          IF(NCSIZE>1) ZW = P_MAX(ZW)+P_MIN(ZW)
          ! compute energy difference between flow side and floodplain side
          IF(NUMRIV%I(I)>0) THEN
            VEL = SQRT(U%R(NUMRIV%I(I))**2+V%R(NUMRIV%I(I))**2)
            HEADRIV = ZF%R(NUMRIV%I(I)) + H%R(NUMRIV%I(I)) + VEL/DEUXG
          ELSE
            HEADRIV = 0.0_dp
          ENDIF
          IF(NUMFLP%I(I)>0) THEN
            VEL=SQRT(U%R(NUMFLP%I(I))**2+V%R(NUMFLP%I(I))**2)
            HEADFLP = ZF%R(NUMFLP%I(I)) + H%R(NUMFLP%I(I)) + VEL/DEUXG
          ELSE
            HEADFLP = 0.0_dp
          ENDIF
          ! case where we are between several sub-domains
          IF(NCSIZE>1) THEN
            HEADRIV = P_MAX(HEADRIV) + P_MIN(HEADRIV)
            HEADFLP = P_MAX(HEADFLP) + P_MIN(HEADFLP)
          ENDIF
          DELTAHEAD=ABS(HEADRIV-HEADFLP)
          ! compare to threshold
          IF(ZW>ZDECBR%R(I).AND.DELTAHEAD>THRHEAD%R(I)) THEN
            WRITE(LU,20) I, AT
            TDECBR%R(I) = AT
            DBREACH%I(I) = 1
          ENDIF

        !------
        CASE(5) 
        ! threshold on free surface + energy difference between flow
        ! side and floodplain side computed at the feet of the dike
          ! calcul depth at control point 
          DIKE3(I,1:NBLS(I)) = DIKE2(I,NBLS(I):1:-1)
          ! calcul depth averaged over the breach region
          IF(NUMPSD%I(I)>0) THEN
            ZW = ZF%R(NUMPSD%I(I)) + H%R(NUMPSD%I(I))
          ELSE
            ZW = 0.0_dp
          ENDIF
          ! case where we are between several sub-domains
          IF(NCSIZE>1) THEN
            ZW = P_MAX(ZW)+P_MIN(ZW)
          ENDIF
          DO B = 1, NBLS(I)
            HAA(B) = 0.0_dp
            HVV(B) = 0.0_dp
          ENDDO
          IF(NBLS(I) == 0) THEN
            WRITE(LU,*) 'NUMBER OF BREACH POINTS NOT CORRECT'
            CALL PLANTE(1)
            STOP
          ENDIF
          DHH=0.0_dp
          MAXDH=0.0_dp
          DO B = 1, NBLS(I)
            ! upstream - flow side
            J = DIKE1(I,B)
            ! to handle points at interface IFAC = 1 on only one subdomain
            IF(J/=0.AND.NCSIZE>1) J = J*MESH%IFAC%I(J)
            IF(J/=0) THEN
            ! hydraulic head
              HAA(B) = ZF%R(J)+H%R(J)+(U%R(J)**2 + V%R(J)**2)/DEUXG
            ENDIF
            ! downstream - floodplain side
            J = DIKE3(I,B)
            ! to handle points at interface IFAC = 1 on only one subdomain
            IF(J/=0.AND.NCSIZE>1) J = J*MESH%IFAC%I(J)
            IF(J/=0) THEN
            ! hydraulic head
              HVV(B) = ZF%R(J)+H%R(J)+(U%R(J)**2 + V%R(J)**2)/DEUXG
            ENDIF
            IF(NCSIZE>1) THEN
              HAA(B) = P_SUM(HAA(B))
              HVV(B) = P_SUM(HVV(B))
            ENDIF
            ! max head difference
            IF(ABS(HAA(B)-HVV(B))>MAXDH) THEN
              MAXDH = ABS(HAA(B)-HVV(B))
            ENDIF
          ENDDO
          ! average head difference over the breach length
          IF(NBLS(I)>0) THEN
            DHH = ABS(SUM(HAA)-SUM(HVV))/NBLS(I)
          ENDIF
          ! criteria : threshold on free surface over the dike
          IF(ZW>ZDECBR%R(I).AND.DHH>THRHEAD%R(I)) THEN
            WRITE(LU,20) I, AT
            TDECBR%R(I) = AT
            DBREACH%I(I) = 1
          ENDIF
      END SELECT ! overflow criterion

      !---------------------------------------------------------------
      !  STEP 2.2 - Geohydraulic breach criterion evaluation
      !---------------------------------------------------------------
      IF (OPTNBR%I(I)>1 .AND. OPTNBR_Geo%I(I)==1) THEN
        ! Get depth at dike location
        depth = MAX(ZW - ZFINBR%R(I), 0.0_dp)
        IF (depth>0.0_dp) THEN
          ! Number of Monte-Carlo samples
          SELECT CASE (OPTNBR_Geo%I(I))
          CASE (1)
            NSAMPLES = 10000
          CASE (2)
            NSAMPLES = 1
          CASE DEFAULT
            WRITE(LU,*) 'ERROR: INVALID OPTNBR_Geo FOR BREACH ', I
            CALL PLANTE(1)
            STOP
          END SELECT

          ! Update integral quantities
          int_depth%R(I) = int_depth%R(I) + depth * DT
          time_breach%R(I) = time_breach%R(I) + DT
          ! Store previous cumulative probabilities
          last_rupt_pip = prob_rupt_pip_br%R(I)
          last_seep_mi  = prob_seep_mi_br%R(I)

          ! Compute probabilities for all mechanisms
          prob_seepage   = compute_seepage_probability( &
                            I, NSAMPLES, depth, DT )
          prob_crit_pipe = compute_crit_pipe_probability( &
                            I, NSAMPLES, AT )
          prob_pipe      = compute_piping_probability( &
                            I, NSAMPLES, depth )
          prob_rupture   = compute_rupture_probability( &
                            I, NSAMPLES, depth )
          prob_seep_core = compute_seepage_core_probability( &
                            I, NSAMPLES, depth )

          ! Update cumulative probabilities
          prob_rupt_pip_br%R(I) = prob_seepage * prob_crit_pipe * &
                                  prob_rupture * prob_pipe 
          prob_seep_mi_br%R(I) = prob_seep_core*1

          ! Convert cumulative to timestep probabilities
          prob_rupt_pip_t = conditional_probability( &
                        last_rupt_pip, prob_rupt_pip_br%R(I) )
          prob_seep_mi_t = conditional_probability( &
                        last_seep_mi, prob_seep_mi_br%R(I) )

          ! Trigger breach events
          CALL test_breach( I, prob_rupt_pip_t, prob_rupt_pip_br%R(I), &
                          'RUPTURE AND PIPE', AT )
          CALL test_breach( I, prob_seep_mi_t, prob_seep_mi_br%R(I), &
                          'SEEPAGE AND MICRO-INSTABILITY', AT )                     
        END IF
      END IF
    END IF ! DBREACH = 0

!=====================================================================
!  STEP 3 - MODIFICATION OF THE BOTTOM TOPOGRAPHY
!===================================================================== 
  IF (DBREACH%I(I) == 1 .AND. AT>=TDECBR%R(I)) THEN
    CALL BREACH_DEVELOPMENT(I, CURNBR, TEMPND)
  END IF

!=====================================================================
!  STEP 4 - DEALLOCATION OF LOCAL ARRAYS
!===================================================================== 
    IF (ALLOCATED(XL)) DEALLOCATE(XL, YL, XP, YP)
  ENDDO ! I = 1, NBRECH

!=====================================================================
!  STEP 5 - Optional: release of reusable buffers 
!===================================================================== 
  IF (ALLOCATED(HAA)) DEALLOCATE(HAA, HVV, WDA, WDV)
  IF (ALLOCATED(TEMPND)) DEALLOCATE(TEMPND)

!-----------------------------------------------------------------------
!     MESSAGES
!-----------------------------------------------------------------------
20    FORMAT(1X,'CREATION OF BREACH : ',I4,/,1X,'AT TIME : ',G16.7)
!-----------------------------------------------------------------------

END SUBROUTINE BREACH