!                   ********************************
                    SUBROUTINE PROD_LOG_ROUSE
!                   ********************************
!     &(ISED)
!
!***********************************************************************
! GAIA
!***********************************************************************
!
!>@brief Computing a correction for the product of log-profiled velocity
!        and rouse-profiled suspension
!
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!>@param [in]     UCONV_TEL   X velocity field of TELEMAC
!>@param [in]     VCONV_TEL   Y velocity field of TELEMAC
!>@param [in]     ICONVF      Advection scheme
!>@param [in]     SOLSYS      Option for the advection (see cvdftr)
!>@param [in]     ISED        number of sediment class
!~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
!
      USE BIEF
      USE DECLARATIONS_GAIA
      USE DECLARATIONS_SPECIAL
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!      TYPE(BIEF_OBJ), INTENT(IN) :: UCONV_TEL,VCONV_TEL,FLBOR_W
!      INTEGER, INTENT(IN) :: ICONVF,SOLSYS,J
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      DOUBLE PRECISION R1,I1,I2,A,B,AUX,LAUX,LL,USTAR,ROUSE
      INTEGER I,ISED,J
!
!-----------------------------------------------------------------------
!
!
      LL=LOG(30.D0)
!     ! change: only for sand
      DO J = 1,NSAND
        ISED = NUM_ISAND_ICLA(J)
        DO I = 1, NPOIN
!
          IF(TOB%R(I).GT.ZERO) THEN
!
!           Here we use TOBCW_MEAN instead of TOB to define USTAR.
!           In case there are no wave effects in the simulation,
!           TOBCW_MEAN = TOB. In case there are waves, the
!           superimposed effects of waves and current are taken
!           into account to establish the suspension concentration
!           profile through USTAR.

            USTAR = SQRT(TOBCW_MEAN%R(I)/XMVE)
!
!           B --> KS/H
!
!           AUX = 1.D0 + KARMAN*SQRT(2.D0/MAX(CF%R(I),ZERO))
!           B = 30.D0*EXP(-AUX)
!
            B = KSR%R(I) /MAX(HN%R(I),1.1D0*KSR%R(I))
            A = ZREF%R(I)/MAX(HN%R(I),1.1D0*ZREF%R(I))
!
!   TAKES MAX VALUE OF A = ZREF/H AND B=KSR/H
            A=MAX(A,B)
!
!   SIMPLIFIED VERSION
            ROUSE=MIN(XWC(ISED)/MAX(USTAR,ZERO),1.D0)/KARMAN
            R1=  1.D0-ROUSE
            LAUX=LOG(A)
!
            IF(ABS(R1).LT.1.D-8) THEN
              I1= -LAUX
              I2= -LAUX**2/2.D0
            ELSE
              AUX=A**R1
              I1=(1.D0-AUX)/R1
              I2=-(I1+LAUX*AUX)/R1
            ENDIF
!
!           AUX=LOG(A/30.D0)
            AUX=LAUX - LL
            LOGROUSE%ADR(ISED)%P%R(I)=-(I2-AUX*I1)/(I1*(AUX+1.D0))
!
          ELSE ! TOB is zero
!
            LOGROUSE%ADR(ISED)%P%R(I)=1.D0
!
          ENDIF
!
!         CHECKS 0
!
          LOGROUSE%ADR(ISED)%P%R(I)=MIN(LOGROUSE%ADR(ISED)%P%R(I),1.D0)
          LOGROUSE%ADR(ISED)%P%R(I)=MAX(LOGROUSE%ADR(ISED)%P%R(I),0.D0)
!
        ENDDO ! NPOIN
      END DO ! NSAND
!
!
      RETURN
      END
