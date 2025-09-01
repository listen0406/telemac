!> @brief Takes into account the friction due to vegetation
!!
!! @param[in,out] TSTOT  TOTAL PART OF THE SOURCE TERM CONTRIBUTION
!! @param[in]     F      DIRECTIONAL SPECTRUM
!! @param[in]     VARIAN ENERGY SPECTRUM VARIANCE
!! @param[in]     FMOY   MEAN SPECTRAL FRQUENCY FMOY (relative frequency)
!! @param[in]     XKMOY  AVERAGE WAVE NUMBER
!! @param[in]     NF     NUMBER OF FREQUENCIES
!! @param[in]     NDIRE  NUMBER OF DIRECTIONS
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
      SUBROUTINE QVEG
     &   (TSTOT, F, VARIAN, FMOY, XKMOY, NF, NDIRE, NPOIN2)
!
      USE BIEF
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI, GRAVIT, PI, DEPTH, X, Y,
     &                                 WAC_FILES, WACZON, LT, COEVEG,
     &                                 NUMPLAM2, STEMDIAM, BDC, VEGH,
     &                                 TRA40, LIMSINH
!     COEVEG : VEGETATION DISSIPATION COEFFICIENT
!     NUMSQM : NUMBER OF PLANTS PER M2
!     STEMDIAM : STEM DIAMETER
!     BDC : BULK DRAG COEFFICIENT
!     VEGH : VEGETATION HEIGHT
!
      USE INTERFACE_TOMAWAC, EX_QVEG => QVEG
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NF,NDIRE,NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: XKMOY(NPOIN2),VARIAN(NPOIN2)
      DOUBLE PRECISION, INTENT(INOUT) :: TSTOT(NPOIN2,NDIRE,NF)
      DOUBLE PRECISION, INTENT(IN)    :: F(NPOIN2,NDIRE,NF),FMOY(NPOIN2)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER  JP, JF, IP, POLY
      DOUBLE PRECISION C1, CVEG, ALFA, KH, AKH
      DOUBLE PRECISION AUX, NUM, DENUM, SHAKH
      DOUBLE PRECISION, POINTER :: BETA(:)
!     To define the areas
      INTEGER,SAVE :: NPOLY
      INTEGER, ALLOCATABLE,DIMENSION(:),SAVE :: NSOM
      DOUBLE PRECISION, ALLOCATABLE,SAVE :: XSOM(:,:),YSOM(:,:)
!
      IF (LT.EQ.1) THEN
        CALL READ_POLY(WAC_FILES(WACZON),NPOLY,NSOM,XSOM,YSOM)
      ENDIF
!
!-----------------------------------------------------------------------
!
      BETA=>TRA40
      C1 = - SQRT(2.D0/PI)*GRAVIT**2
      CVEG = C1*BDC*STEMDIAM*NUMPLAM2/(DEUPI**3)
!     VEGETATION OVER A CONSTANT DEPTH
!     COMPUTES THE BETA COEFFICIENT : QVEG1 = BETA * F
      DO IP=1,NPOIN2
        ALFA=0.
        DO POLY=1,NPOLY
          IF (INPOLY( X(IP), Y(IP), XSOM(:,POLY), YSOM(:,POLY),
     &        NSOM(POLY))) THEN
            ALFA = VEGH/DEPTH(IP)
          ENDIF
        ENDDO
        KH = XKMOY(IP)*DEPTH(IP)
        AKH = ALFA*KH
        IF (KH.GT.LIMSINH/3.D0) THEN
          BETA(IP)=0.D0
        ELSE
          SHAKH = SINH(AKH)
          NUM = SHAKH*(SHAKH**2 + 3.D0)
          DENUM = 3.D0*XKMOY(IP)*COSH(KH)**3
          AUX = (XKMOY(IP)/FMOY(IP))**3
          BETA(IP) = COEVEG*CVEG*AUX*(NUM/DENUM)*SQRT(VARIAN(IP))
        ENDIF
      ENDDO
!
!     LOOP OVER THE DISCRETISED FREQUENCIES
!
!     TAKES THE SOURCE TERM INTO ACCOUNT
!
      !Abr: the loops are now vectorized. for this test, this leads to the largest speedup
      !I made another version, where the spectral updating is indside the INPOLY statement
      !This might be faster in  case the vegetated areas are small
      DO JF=1,NF
        DO JP=1,NDIRE
          DO IP=1,NPOIN2
            TSTOT(IP,JP,JF) = TSTOT(IP,JP,JF)+BETA(IP)*F(IP,JP,JF)
          ENDDO
        ENDDO
      ENDDO


!
!-----------------------------------------------------------------------
!
      RETURN
      END
