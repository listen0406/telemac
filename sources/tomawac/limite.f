!> @brief EQUILIBRIUM RANGE SPECTRUM OF PHILLIPS APPLIED AS AN UPPER
!!        LIMIT FOR THE SPECTRUM : E(F)=ALFA*G**2/(2.PI)**4 F**(-5)
!!
!! @param[in,out] F      DIRECTIONAL SPECTRUM
!! @param[in]     FREQ   DISCRETIZED FREQUENCIES
!! @param[in]     NPOIN2 NUMBER OF POINTS IN 2D MESH
!! @param[in,out] NDIRE  NUMBER OF DIRECTIONS
!! @param[in,out] NF     NUMBER OF FREQUENCIES
      SUBROUTINE LIMITE
     &( F     , FREQ  , NPOIN2, NDIRE , NF    )
!
      USE DECLARATIONS_TOMAWAC, ONLY : DEUPI,GRAVIT
!
      USE DECLARATIONS_SPECIAL
      USE INTERFACE_TOMAWAC, EX_LIMITE => LIMITE
      IMPLICIT NONE
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER, INTENT(IN)             :: NF,NDIRE,NPOIN2
      DOUBLE PRECISION, INTENT(IN)    :: FREQ(NF)
      DOUBLE PRECISION, INTENT(INOUT) :: F(NPOIN2,NDIRE,NF)
!
!+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+-+
!
      INTEGER          IP    , JP    , JF
      DOUBLE PRECISION EDEF  , COEF  , DTETAR, EMAX  , REDUC
!
!-----------------------------------------------------------------------
!
      DTETAR=DEUPI/DBLE(NDIRE)
      COEF=0.0081D0*GRAVIT**2/DEUPI**4
!
      DO IP=1, NPOIN2
        DO JF=1, NF
          EDEF=0.0D0
          DO JP=1, NDIRE
            EDEF=EDEF+F(IP,JP,JF)
          ENDDO
          EDEF=EDEF*DTETAR
          EMAX=COEF/FREQ(JF)**5
          IF (EDEF.GT.EMAX) THEN
            REDUC=EMAX/EDEF
            DO JP=1, NDIRE
              F(IP,JP,JF)=F(IP,JP,JF)*REDUC
            ENDDO
          ENDIF
        ENDDO
      ENDDO
!
      RETURN
      END
