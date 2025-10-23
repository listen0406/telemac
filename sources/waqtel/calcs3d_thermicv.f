!> @brief COMPUTES SOURCE TERMS FOR  WAQ THERMIC PROCESS COUPLED WITH T3D
!!
!! @param[in]     NPOIN3 NUMBER OF NODES IN THE 3D MESH
!! @param[in]     NPOIN2 NUMBER OF NODES IN THE 2D MESH
!! @param[in]     NPLAN  NUMBER OF VERTICAL PLANES
!! @param[in]     Z      Z COORDINATES FOR NODES
!! @param[in]     RHO    WATER DENSITY
!! @param[in]     TA     TRACER
!! @param[in,out] TEXP   EXPLICIT SOURCE TERM
!! @param[in]     LONGIT LONGITUTE TO COMPUTE SOLAR RADIATION
!! @param[in]     LATIT  LATITUDE TO COMPUTE SOLAR RADIATION
!! @param[in]     AT     TIME IN SECONDS
!! @param[in]     MARDAT DATE (YEAR, MONTH, DAY)
!! @param[in]     MARTIM TIME (HOUR, MINUTE, SECOND)
      SUBROUTINE CALCS3D_THERMICV
     & (NPOIN3,NPOIN2,NPLAN,Z,RHO,TA,TEXP,LONGIT,
     &  LATIT,AT,MARDAT,MARTIM)
!
      USE BIEF_DEF
      USE DECLARATIONS_SPECIAL
      USE DECLARATIONS_WAQTEL, ONLY: ZSD,CP_EAU,IND_T,SOLRADMETEO,
     &    MEXTINC,EXTINC
      USE METEO_TELEMAC, ONLY: RAY3,CLDC
      USE EXCHANGE_WITH_ATMOSPHERE
      USE INTERFACE_WAQTEL, EX_CALCS3D_THERMICV => CALCS3D_THERMICV
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)           :: NPOIN2,NPOIN3,NPLAN
      INTEGER, INTENT(IN)           :: MARDAT(3),MARTIM(3)
      DOUBLE PRECISION, INTENT(IN)  :: Z(NPOIN3),RHO(NPOIN3),AT
      DOUBLE PRECISION, INTENT(IN)  :: LATIT(NPOIN2),LONGIT(NPOIN2)
      TYPE(BIEF_OBJ), INTENT(IN)    :: TA
      TYPE(BIEF_OBJ), INTENT(INOUT) :: TEXP
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
!  LOCAL VARIABLES
!
      INTEGER          I,J,IPLAN
      DOUBLE PRECISION LAMB,KD
!
      INTRINSIC EXP
!
!----------------------------------------------------------------------
!
!     EXAMPLE OF PENETRATION OF THE SOLAR RADIATION
!
!     INCIDENT SOLAR RADIATION
!
!     IF(.NOT.SOLRADMETEO) THEN
!       CALL SOLRAD(RAY_SOL,NEBU,MARDAT,MARTIM,AT,LATIT,LONGIT)
!     ELSE
!!      RAY3 READ IN METEO SUBROUTINE
!       RAY_SOL = RAY3
!     ENDIF
!
      IF(MEXTINC.EQ.3) THEN
!       LIGHT EXTINCTION COEFFICIENT GIVEN BY THE USER
        KD = EXTINC
      ELSE
!       FORMULA FOR TURBID WATER WITH SECCHI LENGTH
        KD  = 1.7D0/ZSD        ! 83% OF THE INCIDENT ENERGY IS ABSORBED
      ENDIF
!        SAL = 0.D0
      DO I=1,NPOIN2
        IF(.NOT.SOLRADMETEO) THEN
          CALL SOLRAD(RAY3%R(I),CLDC%R(I),MARDAT,MARTIM,AT,LATIT(I),
     &                LONGIT(I))
        ENDIF
        DO IPLAN=1,NPLAN
          J = I + (IPLAN-1)*NPOIN2
!            TREEL=TA%ADR(IND_T)%P%R(NPOIN3-NPOIN2+I)
!            IF (IND_S.NE.0) THEN
!              SAL = TA%ADR(IND_S)%P%R(NPOIN3-NPOIN2+I)
!            ENDIF
!            RO=RO0*(1.D0-(7.D0*(TREEL-4.D0)**2-750.D0*SAL)*1.D-6)
          LAMB=RHO(NPOIN3-NPOIN2+I)*CP_EAU
          TEXP%ADR(IND_T)%P%R(J) = TEXP%ADR(IND_T)%P%R(J) +
     &      KD*EXP(KD*(Z(J)-Z(I+(NPLAN-1)*NPOIN2)))*RAY3%R(I)/LAMB
!
!           EXAMPLE OF FORMULA FOR TURBID WATER
!           ALL CONSTANTS MAY BE TUNED
!           0.22D0 = 1.D0-0.78D0
!           TEXP%ADR(IND_T)%P%R(J) = TEXP%ADR(IND_T)%P%R(J) +
!           ( 0.78D0*0.66D0 *EXP(0.66D0* (Z(J)-Z(I+(NPLAN-1)*NPOIN2)))
!     &      +0.22D0*0.125D0*EXP(0.125D0*(Z(J)-Z(I+(NPLAN-1)*NPOIN2))))
!     &     *RAY3%R(I)/LAMB
!
!           EXAMPLE OF FORMULA FOR CLEAR WATER
!           ALL CONSTANTS MAY BE TUNED
!           0.42D0 = 1.D0-0.58D0
!           TEXP%ADR(IND_T)%P%R(J) = TEXP%ADR(IND_T)%P%R(J) +
!           ( 0.58D0/0.35D0*EXP((Z(J)-Z(I+(NPLAN-1)*NPOIN2))/0.35D0)
!     &      +0.42D0/23.D0 *EXP((Z(J)-Z(I+(NPLAN-1)*NPOIN2))/23.D0 ))
!     &     *RAY3%R(I)/LAMB
        ENDDO
      ENDDO
!
!-----------------------------------------------------------------------
!
      RETURN
      END
