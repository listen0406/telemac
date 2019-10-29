!                    *****************
                  SUBROUTINE SETPARCELPROPERTY_ICE2D
!                    *****************
!
     &(KNP,PM,PMS,PMF,THI0P,ICEORGP,HI0,THI0)

      IMPLICIT NONE
      INTEGER, INTENT(IN) :: KNP,ICEORGP(KNP)
      DOUBLE PRECISION, INTENT(IN) ::HI0,THI0,PMS(KNP),PMF(KNP)
      DOUBLE PRECISION, INTENT(OUT) :: PM(KNP),THI0P(KNP)
      INTEGER K

!     SET MASS DENSITY BETWEEN EVERY THERMAL AND DYNAMIC SWITCH
      DO K = 1, KNP
        PM(K) = PMS(K) + PMF(K)

        IF (THI0P(K).GT.THI0) THEN
            THI0P(K) = THI0
        END IF

        IF ( ICEORGP(K).EQ.0) THEN
           THI0P(K)=THI0
        ENDIF

        THI0P(K) = AMAX1(THI0P(K),HI0)
      END DO

      RETURN
      END SUBROUTINE SETPARCELPROPERTY_ICE2D