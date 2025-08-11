!                   ***************************
                    SUBROUTINE SUSPENSION_ROUSE
!                   ***************************
!
     &(USTAR,HN,NPOIN,KARMAN,ZERO,XWC,ZREF,CSRATIO,OPTROUSE)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Computes the deposition flux and concentration according to
!Rouse profile
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param[in]     USTAR      Shear velocity
!>@param[in]     HN         Water depth
!>@param[in]     NPOIN      Number of points
!>@param[in]     KARMAN     Von Karman constant
!>@param[in]     ZERO       Zero
!>@param[in]     XWC        Settling velocity
!>@param[in]     ZREF       Reference elevation
!>@param[in,out] CSRATIO         Working bief containing the Rouse profile
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
      ! 2/ GLOBAL VARIABLES
      ! -------------------
      TYPE(BIEF_OBJ),   INTENT(IN)    :: USTAR,HN,ZREF
      INTEGER,          INTENT(IN)    :: NPOIN,OPTROUSE
      DOUBLE PRECISION, INTENT(IN)    :: KARMAN,XWC,ZERO
      TYPE(BIEF_OBJ),   INTENT(INOUT) :: CSRATIO
      ! 3/ LOCAL VARIABLES
      ! ------------------
      INTEGER I,ROUSEB
      DOUBLE PRECISION TERM0,TERM1,TERM2,TERM3,TERM4
      DOUBLE PRECISION POLY0,POLY1,POLY2,POLY3,POLY4
      DOUBLE PRECISION B,HB,ROUSE,EXP1,COEFFCONV
!
      INTRINSIC MAX,MIN,LOG
!
!======================================================================!
!======================================================================!
!                               PROGRAM                                !
!======================================================================!
!======================================================================!
!
      IF(OPTROUSE.EQ.1) THEN
        DO I=1,NPOIN
          HB = MAX(HN%R(I),ZREF%R(I))
          TERM0 = HB-ZREF%R(I)
          TERM1 = HB*LOG(HB/ZREF%R(I))
          TERM2 = (HB/ZREF%R(I))*(HB-ZREF%R(I))
          TERM3 = (0.5D0*HB)*((HB**2-ZREF%R(I)**2)/ZREF%R(I)**2)
          TERM4 = (HB/3.0)  *((HB**3-ZREF%R(I)**3)/ZREF%R(I)**3)
          POLY0 = TERM0
          POLY1 = TERM1 - TERM0
          POLY2 = TERM2 - 2.D0*TERM1 + TERM0
          POLY3 = TERM3 - 3.D0*TERM2 + 3.D0*TERM1 - TERM0
          POLY4 = TERM4 - 4.D0*TERM3 + 6.D0*TERM2 - 4.D0*TERM1 + TERM0
!
!         ROUSE NUMBER
!
          ROUSE = XWC / (KARMAN*MAX(USTAR%R(I),ZERO))
          ROUSE = MIN(ROUSE,4.D0)
!
!         REGIME
          ROUSEB = INT(ROUSE)
          COEFFCONV = ROUSE-ROUSEB

          POLY0 = (HB-ZREF%R(I))/MAX(POLY0,ZERO)
          POLY1 = ((HB-ZREF%R(I))**2/ZREF%R(I))/MAX(POLY1,ZERO)
          POLY2 = ((HB-ZREF%R(I))**3/ZREF%R(I)**2)/MAX(POLY2,ZERO)
          POLY3 = ((HB-ZREF%R(I))**4/ZREF%R(I)**3)/MAX(POLY3,ZERO)
          POLY4 = ((HB-ZREF%R(I))**5/ZREF%R(I)**4)/MAX(POLY4,ZERO)

          IF(ROUSEB.EQ.0) THEN
            CSRATIO%R(I) = (1-COEFFCONV)*POLY0+COEFFCONV*POLY1
          ELSEIF(ROUSEB.EQ.1) THEN
            CSRATIO%R(I) = (1-COEFFCONV)*POLY1+COEFFCONV*POLY2
          ELSEIF(ROUSEB.EQ.2) THEN
            CSRATIO%R(I) = (1-COEFFCONV)*POLY2+COEFFCONV*POLY3
          ELSEIF(ROUSEB.EQ.3) THEN
            CSRATIO%R(I) = (1-COEFFCONV)*POLY3+COEFFCONV*POLY4
          ELSEIF(ROUSEB.EQ.4) THEN
            CSRATIO%R(I) = POLY4
          ENDIF
        ENDDO
!     ROUSE NUMBER AND MINIMUM BOUND OF THE EINSTEIN INTEGRAL
      ELSEIF(OPTROUSE.EQ.2) THEN
        DO I=1,NPOIN
!
!         ROUSE NUMBER
!
          ROUSE = XWC / (KARMAN*MAX(USTAR%R(I),ZERO))
!
!         MINIMUM BOUND OF THE EINSTEIN INTEGRAL -->  B = KS/H
!
!         B ALWAYS LESS THAN 1.
          B = ZREF%R(I)/MAX(HN%R(I),ZREF%R(I))
!
!         RATIO BETWEEN REFERENCE CONC. ON BOTTOM AND MEAN CONC.
!         ASSUMING EXPONENTIAL PROFILE WITH EXPONENT ROUSE NUMBER
!         --> CSRATIO
!
          EXP1=ROUSE-1.D0
          IF(ABS(EXP1).GT.1.D-4) THEN
            EXP1=MIN(EXP1,3.D0)
            CSRATIO%R(I)=B*(1.D0-B**EXP1)/EXP1
          ELSE
            CSRATIO%R(I)=-B*LOG(B)
          ENDIF
          CSRATIO%R(I)=MAX(1.D0/MAX(CSRATIO%R(I),ZERO),1.D0)
        ENDDO
      ENDIF
!
!======================================================================!
!======================================================================!
      RETURN
      END
